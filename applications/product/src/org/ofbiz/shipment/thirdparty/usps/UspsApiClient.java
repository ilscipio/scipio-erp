/*
 * Scipio Commerce
 * Copyright (C) Ilscipio GmbH
 *
 * This file is part of Scipio Commerce. Scipio Commerce is free software: you
 * can redistribute it and modify it under the terms of the GNU Affero General
 * Public License, version 3, as published by the Free Software Foundation.
 * Scipio Commerce is distributed in the hope that it will be useful, but
 * WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
 * FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
 * for more details. You should have received a copy of the license with this
 * work (file LICENSE). If not, see <https://www.gnu.org/licenses/agpl-3.0.html>.
 * A commercial license is available from Ilscipio GmbH.
 *
 * SPDX-License-Identifier: AGPL-3.0-only
 */
package org.ofbiz.shipment.thirdparty.usps;

import java.io.IOException;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.ofbiz.base.util.Debug;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

/**
 * Client of the USPS APIs v3 (REST, OAuth 2.0 client credentials). It uses the Java 11 HttpClient.
 * The OAuth token and the label payment token are cached. A token is renewed before it expires.
 * The transport is replaceable, so a test runs without a network call.
 */
public class UspsApiClient {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static final ObjectMapper JSON = new ObjectMapper();

    /** A token is renewed this long before it expires. */
    static final Duration REFRESH_MARGIN = Duration.ofSeconds(120);
    /** USPS payment tokens last 8 hours. The cache keeps one for 7 hours. */
    static final Duration PAYMENT_TOKEN_LIFETIME = Duration.ofHours(7);

    /** The HTTP answer. */
    public static final class Response {
        public final int status;
        public final byte[] body;
        public final Map<String, List<String>> headers;

        public Response(int status, byte[] body, Map<String, List<String>> headers) {
            this.status = status;
            this.body = body != null ? body : new byte[0];
            this.headers = headers != null ? headers : Map.of();
        }

        public String text() {
            return new String(body, StandardCharsets.UTF_8);
        }

        public String header(String name) {
            for (Map.Entry<String, List<String>> e : headers.entrySet()) {
                if (e.getKey() != null && e.getKey().equalsIgnoreCase(name) && !e.getValue().isEmpty()) {
                    return e.getValue().get(0);
                }
            }
            return null;
        }
    }

    /** Sends one HTTP request. */
    public interface Transport {
        Response send(HttpRequest request, Duration timeout) throws IOException, InterruptedException;
    }

    /** A cached token. */
    static final class Token {
        final String value;
        final Instant expiresAt;

        Token(String value, Instant expiresAt) {
            this.value = value;
            this.expiresAt = expiresAt;
        }
    }

    /** The label from the multipart answer of the Labels API. */
    public static final class LabelResult {
        public final JsonNode metadata;
        public final byte[] labelImage;
        public final byte[] receiptImage;

        LabelResult(JsonNode metadata, byte[] labelImage, byte[] receiptImage) {
            this.metadata = metadata;
            this.labelImage = labelImage;
            this.receiptImage = receiptImage;
        }

        public String trackingNumber() {
            return metadata.path("trackingNumber").asText(null);
        }
    }

    private static final Map<String, Token> SHARED_TOKENS = new ConcurrentHashMap<>();
    private static HttpClient sharedHttpClient;

    private final UspsConfig config;
    private final Transport transport;
    private final Clock clock;
    private final Map<String, Token> tokens;

    public UspsApiClient(UspsConfig config, Transport transport, Clock clock, Map<String, Token> tokenCache) {
        this.config = config;
        this.transport = transport;
        this.clock = clock;
        this.tokens = tokenCache;
    }

    /** A client with the real HTTP transport and the token cache that all clients share. */
    public static UspsApiClient create(UspsConfig config) {
        return new UspsApiClient(config, javaHttpTransport(), Clock.systemUTC(), SHARED_TOKENS);
    }

    /** Forget all cached tokens (the shared cache). */
    public static void clearSharedTokens() {
        SHARED_TOKENS.clear();
    }

    private static synchronized Transport javaHttpTransport() {
        if (sharedHttpClient == null) {
            sharedHttpClient = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(30))
                    .followRedirects(HttpClient.Redirect.NEVER).build();
        }
        final HttpClient client = sharedHttpClient;
        return (request, timeout) -> {
            HttpResponse<byte[]> r = client.send(request, HttpResponse.BodyHandlers.ofByteArray());
            return new Response(r.statusCode(), r.body(), r.headers().map());
        };
    }

    public UspsConfig getConfig() {
        return config;
    }

    // ---------------------------------------------------------------- token cache

    private static final Map<String, Object> LOCKS = new ConcurrentHashMap<>();

    private interface TokenSupplier {
        Token get() throws UspsRequestException;
    }

    private boolean valid(Token token, Duration margin) {
        return token != null && token.expiresAt.minus(margin).isAfter(clock.instant());
    }

    /**
     * A cached token. A reader of a valid token does not wait. A new token is requested under a lock of its own key,
     * so a network call never blocks a reader of another key.
     */
    private Token cached(String key, Duration margin, TokenSupplier supplier) throws UspsRequestException {
        Token token = tokens.get(key);
        if (valid(token, margin)) {
            return token;
        }
        Object lock = LOCKS.computeIfAbsent(key, k -> new Object());
        synchronized (lock) {
            token = tokens.get(key);
            if (valid(token, margin)) {
                return token;
            }
            token = supplier.get();
            tokens.put(key, token);
            return token;
        }
    }

    // ---------------------------------------------------------------- OAuth

    private String oauthKey() {
        return "oauth|" + config.baseUrl() + "|" + config.clientId();
    }

    /** The OAuth access token. A cached token is used until shortly before it expires. */
    public String accessToken() throws UspsRequestException {
        config.requireClient();
        return cached(oauthKey(), REFRESH_MARGIN, this::requestToken).value;
    }

    private Token requestToken() throws UspsRequestException {
        String form = "grant_type=client_credentials&client_id=" + enc(config.clientId())
                + "&client_secret=" + enc(config.clientSecret());
        HttpRequest request = HttpRequest.newBuilder(URI.create(config.baseUrl() + "/oauth2/v3/token"))
                .timeout(Duration.ofSeconds(config.timeoutSeconds()))
                .header("Content-Type", "application/x-www-form-urlencoded")
                .header("Accept", "application/json")
                .POST(HttpRequest.BodyPublishers.ofString(form)).build();
        Response response = send(request);
        if (response.status >= 400) {
            throw error("OAuth token request", response);
        }
        JsonNode json = parse(response);
        String value = json.path("access_token").asText(null);
        if (value == null || value.isEmpty()) {
            throw new UspsRequestException("USPS OAuth token response has no access_token.");
        }
        long expiresIn = json.path("expires_in").asLong(3600L);
        return new Token(value, clock.instant().plusSeconds(expiresIn));
    }

    private void invalidateAccessToken() {
        tokens.remove(oauthKey());
    }

    // ---------------------------------------------------------------- payment token (labels)

    /** The cache key has the payment account, so a changed account gets a new token. */
    private String paymentKey() {
        return "pay|" + config.baseUrl() + "|" + config.clientId() + "|" + config.crid() + "|" + config.mid()
                + "|" + config.manifestMid() + "|" + config.paymentAccountType() + "|" + config.paymentAccountNumber();
    }

    /** The payment authorization token. It binds the payment account to the label calls. */
    public String paymentToken() throws UspsRequestException {
        config.requireLabelAccount();
        return cached(paymentKey(), Duration.ZERO, this::requestPaymentToken).value;
    }

    private Token requestPaymentToken() throws UspsRequestException {
        ObjectNode body = JSON.createObjectNode();
        ArrayNode roles = body.putArray("roles");
        for (String role : new String[] {"PAYER", "LABEL_OWNER"}) {
            ObjectNode r = roles.addObject();
            r.put("roleName", role);
            r.put("CRID", config.crid());
            r.put("MID", config.mid());
            r.put("manifestMID", config.manifestMid());
            r.put("accountType", config.paymentAccountType());
            r.put("accountNumber", config.paymentAccountNumber());
        }
        JsonNode json = postJson("/payments/v3/payment-authorization", body);
        String value = json.path("paymentAuthorizationToken").asText(null);
        if (value == null || value.isEmpty()) {
            throw new UspsRequestException("USPS payment authorization response has no paymentAuthorizationToken.");
        }
        return new Token(value, clock.instant().plus(PAYMENT_TOKEN_LIFETIME));
    }

    /** A 401 or 403 that names the payment authorization or a token: the cached payment token is no longer good. */
    static boolean isPaymentRejection(UspsRequestException e) {
        int status = e.getHttpStatus();
        if (status != 401 && status != 403) {
            return false;
        }
        String m = e.getMessage() == null ? "" : e.getMessage().toLowerCase();
        return m.contains("payment") || m.contains("token") || m.contains("authorization");
    }

    // ---------------------------------------------------------------- calls

    public JsonNode getJson(String path, Map<String, String> query) throws UspsRequestException {
        return parse(call("GET", path, query, null, null, "application/json"));
    }

    public JsonNode postJson(String path, JsonNode body) throws UspsRequestException {
        return parse(call("POST", path, null, body, null, "application/json"));
    }

    public JsonNode deleteJson(String path, Map<String, String> headers) throws UspsRequestException {
        return parse(call("DELETE", path, null, null, headers, "application/json"));
    }

    /** Creates a domestic label (POST /labels/v3/label). A rejected payment token is renewed once. */
    public LabelResult createLabel(JsonNode labelRequest) throws UspsRequestException {
        for (int attempt = 0;; attempt++) {
            try {
                return parseLabelResponse(call("POST", "/labels/v3/label", null, labelRequest,
                        Map.of("X-Payment-Authorization-Token", paymentToken()), "multipart/form-data, application/json"));
            } catch (UspsRequestException e) {
                if (attempt == 0 && isPaymentRejection(e)) {
                    Debug.logWarning("USPS: payment token rejected (" + e.getMessage() + "), requesting a new one", module);
                    tokens.remove(paymentKey());
                    continue;
                }
                throw e;
            }
        }
    }

    /** Cancels a label, or asks for a refund (DELETE /labels/v3/label/{trackingNumber}). */
    public JsonNode cancelLabel(String trackingNumber) throws UspsRequestException {
        for (int attempt = 0;; attempt++) {
            try {
                return deleteJson("/labels/v3/label/" + enc(trackingNumber),
                        Map.of("X-Payment-Authorization-Token", paymentToken()));
            } catch (UspsRequestException e) {
                if (attempt == 0 && isPaymentRejection(e)) {
                    tokens.remove(paymentKey());
                    continue;
                }
                throw e;
            }
        }
    }

    /** The longest wait for a Retry-After header, in milliseconds. */
    static volatile long maxRetryWaitMillis = 5000L;

    private Response call(String method, String path, Map<String, String> query, JsonNode body,
            Map<String, String> headers, String accept) throws UspsRequestException {
        boolean authRetried = false;
        boolean rateRetried = false;
        while (true) {
            Response response = send(buildRequest(method, path, query, body, headers, accept, accessToken()));
            if (response.status == 401 && !authRetried) {
                authRetried = true;
                invalidateAccessToken();
                continue;
            }
            if (response.status == 429 && !rateRetried) {
                rateRetried = true;
                Debug.logWarning("USPS: HTTP 429 (rate limit) for " + method + " " + path + ", waiting for Retry-After once", module);
                pause(retryAfterMillis(response));
                continue;
            }
            if (response.status >= 400) {
                if (response.status == 403 || response.status == 429) {
                    Debug.logWarning("USPS: HTTP " + response.status + " for " + method + " " + path, module);
                }
                throw error(method + " " + path, response);
            }
            return response;
        }
    }

    private static long retryAfterMillis(Response response) {
        String v = response.header("Retry-After");
        long seconds = 1;
        if (v != null) {
            try {
                seconds = Long.parseLong(v.trim());
            } catch (NumberFormatException e) {
                seconds = 1;
            }
        }
        return Math.max(0L, Math.min(seconds * 1000L, maxRetryWaitMillis));
    }

    private static void pause(long millis) throws UspsRequestException {
        if (millis <= 0) {
            return;
        }
        try {
            Thread.sleep(millis);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new UspsRequestException("USPS call interrupted", e);
        }
    }

    HttpRequest buildRequest(String method, String path, Map<String, String> query, JsonNode body,
            Map<String, String> headers, String accept, String bearer) {
        StringBuilder url = new StringBuilder(config.baseUrl()).append(path);
        if (query != null && !query.isEmpty()) {
            char sep = '?';
            for (Map.Entry<String, String> e : query.entrySet()) {
                if (e.getValue() == null || e.getValue().isEmpty()) {
                    continue;
                }
                url.append(sep).append(enc(e.getKey())).append('=').append(enc(e.getValue()));
                sep = '&';
            }
        }
        HttpRequest.Builder b = HttpRequest.newBuilder(URI.create(url.toString()))
                .timeout(Duration.ofSeconds(config.timeoutSeconds()))
                .header("Authorization", "Bearer " + bearer)
                .header("Accept", accept);
        if (headers != null) {
            headers.forEach(b::header);
        }
        if (body != null) {
            b.header("Content-Type", "application/json");
            b.method(method, HttpRequest.BodyPublishers.ofString(body.toString()));
        } else {
            b.method(method, HttpRequest.BodyPublishers.noBody());
        }
        return b.build();
    }

    private Response send(HttpRequest request) throws UspsRequestException {
        try {
            return transport.send(request, request.timeout().orElse(Duration.ofSeconds(60)));
        } catch (IOException e) {
            throw new UspsRequestException("USPS connection problem: " + e.getMessage(), e);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new UspsRequestException("USPS call interrupted", e);
        }
    }

    // ---------------------------------------------------------------- parsing

    static String enc(String s) {
        return URLEncoder.encode(s, StandardCharsets.UTF_8).replace("+", "%20");
    }

    static JsonNode parse(Response response) throws UspsRequestException {
        try {
            JsonNode json = JSON.readTree(response.body);
            if (json == null || json.isMissingNode()) {
                throw new UspsRequestException("USPS answer is empty (HTTP " + response.status + ").", response.status);
            }
            return json;
        } catch (IOException e) {
            throw new UspsRequestException("USPS answer is not valid JSON (HTTP " + response.status + "): " + e.getMessage(), e);
        }
    }

    /** Builds the exception for an HTTP error. It reads the message of the USPS ErrorMessage or the OAuth error. */
    static UspsRequestException error(String what, Response response) {
        String detail = "";
        try {
            JsonNode json = JSON.readTree(response.body);
            if (json != null) {
                JsonNode err = json.path("error");
                if (err.isObject()) {
                    detail = err.path("message").asText("");
                    JsonNode first = err.path("errors").path(0);
                    String d = first.path("detail").asText(first.path("title").asText(""));
                    if (!d.isEmpty() && !d.equals(detail)) {
                        detail += (detail.isEmpty() ? "" : ": ") + d;
                    }
                } else if (err.isTextual()) {
                    detail = err.asText() + (json.has("error_description") ? ": " + json.path("error_description").asText() : "");
                } else if (json.has("message")) {
                    detail = json.path("message").asText();
                }
            }
        } catch (IOException e) {
            // no JSON: keep the short text below
        }
        if (detail.isEmpty()) {
            String text = response.text();
            detail = text.length() > 200 ? text.substring(0, 200) : text;
        }
        if (response.status == 429) {
            String retry = response.header("Retry-After");
            return new UspsRequestException("USPS rate limit reached (HTTP 429) for " + what
                    + (retry != null ? ", retry after " + retry + " s" : "") + ". Try again later.", 429);
        }
        return new UspsRequestException("USPS " + what + " failed with HTTP " + response.status
                + (detail.isEmpty() ? "" : ": " + detail), response.status);
    }

    private static final Pattern BOUNDARY = Pattern.compile("boundary=\"?([^\";]+)\"?", Pattern.CASE_INSENSITIVE);
    private static final Pattern PART_NAME = Pattern.compile("name=\"([^\"]+)\"", Pattern.CASE_INSENSITIVE);
    private static final Pattern PART_ENCODING = Pattern.compile("^content-transfer-encoding:\\s*([^\\r\\n;]+)", Pattern.CASE_INSENSITIVE | Pattern.MULTILINE);

    private static int indexOf(byte[] data, byte[] pattern, int from) {
        outer:
        for (int i = Math.max(0, from); i <= data.length - pattern.length; i++) {
            for (int j = 0; j < pattern.length; j++) {
                if (data[i + j] != pattern[j]) {
                    continue outer;
                }
            }
            return i;
        }
        return -1;
    }

    /**
     * Reads the multipart answer of the Labels API: labelMetadata (JSON), labelImage and receiptImage.
     * It works on bytes. A part is cut at the boundary and only the line break before the boundary is removed.
     * A part with Content-Transfer-Encoding base64 is decoded with the strict Base64 decoder.
     * A part with another encoding (binary, 7bit, 8bit) stays as raw bytes.
     * A part without the header is decoded when it is strict Base64 (the USPS spec says image parts are Base64
     * and that the header can be ignored). Else it stays raw.
     */
    static LabelResult parseLabelResponse(Response response) throws UspsRequestException {
        String contentType = response.header("Content-Type");
        if (contentType == null || !contentType.toLowerCase().contains("multipart")) {
            // for example the extra service 415 (label delivery): metadata only
            return new LabelResult(parse(response), null, null);
        }
        Matcher bm = BOUNDARY.matcher(contentType);
        if (!bm.find()) {
            throw new UspsRequestException("USPS label answer has no multipart boundary.");
        }
        byte[] body = response.body;
        byte[] delimiter = ("--" + bm.group(1)).getBytes(StandardCharsets.ISO_8859_1);
        List<Integer> starts = new ArrayList<>();
        for (int i = indexOf(body, delimiter, 0); i >= 0; i = indexOf(body, delimiter, i + delimiter.length)) {
            starts.add(i);
        }
        JsonNode metadata = null;
        byte[] labelImage = null;
        byte[] receiptImage = null;
        for (int n = 0; n + 1 < starts.size(); n++) {
            int partStart = starts.get(n) + delimiter.length;
            if (partStart + 1 < body.length && body[partStart] == '-' && body[partStart + 1] == '-') {
                break; // closing delimiter
            }
            if (partStart + 1 < body.length && body[partStart] == '\r' && body[partStart + 1] == '\n') {
                partStart += 2;
            } else if (partStart < body.length && body[partStart] == '\n') {
                partStart += 1;
            }
            int partEnd = starts.get(n + 1);
            if (partEnd - 2 >= partStart && body[partEnd - 2] == '\r' && body[partEnd - 1] == '\n') {
                partEnd -= 2;
            } else if (partEnd - 1 >= partStart && body[partEnd - 1] == '\n') {
                partEnd -= 1;
            }
            byte[] part = java.util.Arrays.copyOfRange(body, partStart, Math.max(partStart, partEnd));
            int headEnd = indexOf(part, new byte[] {'\r', '\n', '\r', '\n'}, 0);
            int skip = 4;
            if (headEnd < 0) {
                headEnd = indexOf(part, new byte[] {'\n', '\n'}, 0);
                skip = 2;
            }
            if (headEnd < 0) {
                continue;
            }
            String head = new String(part, 0, headEnd, StandardCharsets.ISO_8859_1);
            byte[] content = java.util.Arrays.copyOfRange(part, headEnd + skip, part.length);
            Matcher nm = PART_NAME.matcher(head);
            if (!nm.find()) {
                continue;
            }
            String name = nm.group(1);
            Matcher em = PART_ENCODING.matcher(head);
            String encoding = em.find() ? em.group(1).trim().toLowerCase() : null;
            try {
                if ("labelMetadata".equals(name)) {
                    metadata = JSON.readTree(content);
                } else if ("labelImage".equals(name)) {
                    labelImage = decodePart(content, encoding);
                } else if ("receiptImage".equals(name)) {
                    receiptImage = decodePart(content, encoding);
                }
            } catch (IOException e) {
                throw new UspsRequestException("USPS label metadata is not valid JSON: " + e.getMessage(), e);
            }
        }
        if (metadata == null) {
            throw new UspsRequestException("USPS label answer has no labelMetadata part.");
        }
        return new LabelResult(metadata, labelImage, receiptImage);
    }

    private static byte[] decodePart(byte[] content, String encoding) throws UspsRequestException {
        if (encoding != null && !encoding.equals("base64")) {
            return content; // binary, 7bit, 8bit: raw bytes
        }
        try {
            return Base64.getDecoder().decode(stripLineBreaks(content));
        } catch (IllegalArgumentException e) {
            if (encoding != null) {
                throw new UspsRequestException("USPS label image part says base64 but is not valid Base64: " + e.getMessage(), e);
            }
            return content; // no header and not Base64: keep the raw bytes
        }
    }

    private static byte[] stripLineBreaks(byte[] in) {
        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream(in.length);
        for (byte b : in) {
            if (b != '\r' && b != '\n') {
                out.write(b);
            }
        }
        return out.toByteArray();
    }
}
