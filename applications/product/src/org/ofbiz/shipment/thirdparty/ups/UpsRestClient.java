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
package org.ofbiz.shipment.thirdparty.ups;

import java.io.IOException;
import java.net.URI;
import java.net.URLEncoder;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.LongSupplier;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

/**
 * Client for the UPS REST APIs (OAuth 2.0 client credentials). It gets a bearer token, keeps it in a cache
 * and refreshes it before it expires. The HTTP transport can be replaced, so a test needs no live call.
 */
public class UpsRestClient {

    public static final ObjectMapper JSON = new ObjectMapper();
    /** Seconds before the expiry at which the client gets a new token. */
    static final long REFRESH_MARGIN_SECONDS = 60;
    private static final long DEFAULT_EXPIRES_IN_SECONDS = 3600;

    /** Result of one HTTP call. */
    public static final class HttpResult {
        public final int status;
        public final String body;
        public HttpResult(int status, String body) {
            this.status = status;
            this.body = body;
        }
    }

    /** One HTTP call. The default implementation uses the Java 11 HttpClient. */
    public interface Transport {
        HttpResult send(String method, URI uri, Map<String, String> headers, String body, int timeoutSeconds) throws IOException;
    }

    /** Error from the UPS API or from the transport. */
    public static class UpsApiException extends Exception {
        private static final long serialVersionUID = 1L;
        private final int status;
        public UpsApiException(String message, int status) {
            super(message);
            this.status = status;
        }
        public UpsApiException(String message, Throwable cause) {
            super(message, cause);
            this.status = -1;
        }
        public int getStatus() {
            return status;
        }
    }

    /** Settings of one UPS developer app. */
    public static final class Config {
        public final String baseUrl;
        public final String apiVersion;
        public final String clientId;
        public final String clientSecret;
        public final String merchantId;
        public final int timeoutSeconds;

        public Config(String baseUrl, String apiVersion, String clientId, String clientSecret, String merchantId, int timeoutSeconds) {
            String b = baseUrl == null || baseUrl.isBlank() ? "https://wwwcie.ups.com" : baseUrl.trim();
            while (b.endsWith("/")) {
                b = b.substring(0, b.length() - 1);
            }
            this.baseUrl = b;
            this.apiVersion = apiVersion == null || apiVersion.isBlank() ? "v2409" : apiVersion.trim();
            this.clientId = clientId == null ? "" : clientId.trim();
            this.clientSecret = clientSecret == null ? "" : clientSecret.trim();
            this.merchantId = merchantId == null ? "" : merchantId.trim();
            this.timeoutSeconds = timeoutSeconds > 0 ? timeoutSeconds : 60;
        }

        String cacheKey() {
            return baseUrl + "|" + clientId + "|" + Integer.toHexString(clientSecret.hashCode());
        }
    }

    private static final class CachedToken {
        final String token;
        final long expiresAtMillis;
        CachedToken(String token, long expiresAtMillis) {
            this.token = token;
            this.expiresAtMillis = expiresAtMillis;
        }
    }

    private static final Map<String, CachedToken> TOKENS = new ConcurrentHashMap<>();
    private static final Map<String, Object> LOCKS = new ConcurrentHashMap<>();
    private static volatile HttpClient httpClient;

    private final Config config;
    private final Transport transport;
    private final LongSupplier clock;

    public UpsRestClient(Config config) {
        this(config, defaultTransport(), System::currentTimeMillis);
    }

    public UpsRestClient(Config config, Transport transport, LongSupplier clockMillis) {
        this.config = config;
        this.transport = transport;
        this.clock = clockMillis;
    }

    public Config getConfig() {
        return config;
    }

    /** Encode one path segment (a tracking number can hold characters like a slash). */
    public static String pathSegment(String value) {
        return URLEncoder.encode(value == null ? "" : value, StandardCharsets.UTF_8).replace("+", "%20");
    }

    /** Remove all cached tokens (used by tests). */
    public static void clearTokenCache() {
        TOKENS.clear();
    }

    /** Return a valid bearer token. Fetch a new one when none is cached or the cached one is near its expiry. */
    public String getToken() throws UpsApiException {
        if (config.clientId.isEmpty() || config.clientSecret.isEmpty()) {
            throw new UpsApiException("UPS client id or client secret is not configured", 0);
        }
        String key = config.cacheKey();
        CachedToken cached = TOKENS.get(key);
        if (cached != null && clock.getAsLong() < cached.expiresAtMillis) {
            return cached.token;
        }
        // one lock for each app: other apps and readers of a valid token do not wait for the network call
        Object lock = LOCKS.computeIfAbsent(key, k -> new Object());
        synchronized (lock) {
            cached = TOKENS.get(key);
            if (cached != null && clock.getAsLong() < cached.expiresAtMillis) {
                return cached.token;
            }
            CachedToken fresh = fetchToken();
            TOKENS.put(key, fresh);
            return fresh.token;
        }
    }

    private CachedToken fetchToken() throws UpsApiException {
        Map<String, String> headers = new LinkedHashMap<>();
        String basic = Base64.getEncoder().encodeToString((config.clientId + ":" + config.clientSecret).getBytes(StandardCharsets.UTF_8));
        headers.put("Authorization", "Basic " + basic);
        headers.put("Content-Type", "application/x-www-form-urlencoded");
        headers.put("Accept", "application/json");
        if (!config.merchantId.isEmpty()) {
            headers.put("x-merchant-id", config.merchantId);
        }
        HttpResult res = execute("POST", URI.create(config.baseUrl + "/security/v1/oauth/token"), headers, "grant_type=client_credentials");
        JsonNode root = parse(res);
        String token = root.path("access_token").asText("");
        if (res.status / 100 != 2 || token.isEmpty()) {
            throw new UpsApiException("UPS OAuth token request failed: " + describeError(res, root), res.status);
        }
        long expiresIn = root.path("expires_in").asLong(DEFAULT_EXPIRES_IN_SECONDS);
        if (expiresIn <= 0) {
            expiresIn = DEFAULT_EXPIRES_IN_SECONDS;
        }
        long lifetime = Math.max(1, expiresIn - REFRESH_MARGIN_SECONDS);
        return new CachedToken(token, clock.getAsLong() + lifetime * 1000L);
    }

    /**
     * Call a REST API below base URL + "/api". Path starts with "/". A JSON body is sent when body is not null.
     * One retry follows when UPS answers 401 (token no longer valid).
     */
    public JsonNode call(String method, String path, Map<String, String> query, JsonNode body) throws UpsApiException {
        for (int attempt = 0; ; attempt++) {
            String token = getToken();
            StringBuilder url = new StringBuilder(config.baseUrl).append("/api").append(path);
            if (query != null && !query.isEmpty()) {
                char sep = '?'; // first non-null entry starts the query
                for (Map.Entry<String, String> e : query.entrySet()) {
                    if (e.getKey() == null || e.getValue() == null) {
                        continue;
                    }
                    url.append(sep).append(URLEncoder.encode(e.getKey(), StandardCharsets.UTF_8)).append('=')
                            .append(URLEncoder.encode(e.getValue(), StandardCharsets.UTF_8));
                    sep = '&';
                }
            }
            Map<String, String> headers = new LinkedHashMap<>();
            headers.put("Authorization", "Bearer " + token);
            headers.put("Accept", "application/json");
            headers.put("transId", UUID.randomUUID().toString().replace("-", ""));
            headers.put("transactionSrc", "scipio");
            String bodyString = null;
            if (body != null) {
                headers.put("Content-Type", "application/json");
                bodyString = body.toString();
            }
            HttpResult res = execute(method, URI.create(url.toString()), headers, bodyString);
            if (res.status == 401 && attempt == 0) {
                TOKENS.remove(config.cacheKey());
                continue;
            }
            JsonNode root = parse(res);
            if (res.status / 100 != 2) {
                throw new UpsApiException("UPS API call failed (" + method + " " + path + "): " + describeError(res, root), res.status);
            }
            return root;
        }
    }

    private HttpResult execute(String method, URI uri, Map<String, String> headers, String body) throws UpsApiException {
        try {
            return transport.send(method, uri, headers, body, config.timeoutSeconds);
        } catch (IOException e) {
            throw new UpsApiException("UPS connection error: " + e.getMessage(), e);
        }
    }

    private static JsonNode parse(HttpResult res) {
        if (res.body == null || res.body.isBlank()) {
            return JSON.createObjectNode();
        }
        try {
            return JSON.readTree(res.body);
        } catch (IOException e) {
            return JSON.createObjectNode();
        }
    }

    /** Build an error text from the UPS error body: response.errors[].code and message. */
    static String describeError(HttpResult res, JsonNode root) {
        StringBuilder sb = new StringBuilder("HTTP ").append(res.status);
        JsonNode errors = root.path("response").path("errors");
        if (errors.isArray()) {
            for (JsonNode e : errors) {
                sb.append("; ").append(e.path("code").asText("")).append(' ').append(e.path("message").asText(""));
            }
        }
        return sb.toString().trim();
    }

    /** Transport on the Java 11 HttpClient. */
    public static Transport defaultTransport() {
        return (method, uri, headers, body, timeoutSeconds) -> {
            HttpClient client = httpClient;
            if (client == null) {
                client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(30)).build();
                httpClient = client;
            }
            HttpRequest.Builder rb = HttpRequest.newBuilder(uri).timeout(Duration.ofSeconds(timeoutSeconds));
            headers.forEach(rb::header);
            rb.method(method, body == null ? HttpRequest.BodyPublishers.noBody() : HttpRequest.BodyPublishers.ofString(body, StandardCharsets.UTF_8));
            try {
                HttpResponse<String> r = client.send(rb.build(), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
                return new HttpResult(r.statusCode(), r.body());
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                throw new IOException("interrupted", e);
            }
        };
    }
}
