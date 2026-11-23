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
package org.ofbiz.shipment.thirdparty.dhlde;

import java.io.IOException;
import java.net.URI;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.function.LongSupplier;

import org.ofbiz.shipment.thirdparty.ThirdPartyHttp;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.HttpResult;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.Transport;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

/**
 * Client for the DHL Parcel DE Shipping API v2 (REST). Each call sends the API key in the header dhl-api-key and an
 * OAuth bearer token. The token comes from the DHL authentication API (password grant with the business customer
 * user and password). The client keeps the token in a cache, with one lock for each credential set. The HTTP
 * transport can be replaced, so a test needs no live call.
 */
public class DhlDeRestClient {

    public static final ObjectMapper JSON = ThirdPartyHttp.JSON;
    public static final String PRODUCTION_URL = "https://api-eu.dhl.com";
    public static final String SANDBOX_URL = "https://api-sandbox.dhl.com";
    public static final String SHIPPING_PATH = "/parcel/de/shipping/v2";
    public static final String TOKEN_PATH = "/parcel/de/account/auth/ropc/v1/token";
    /** Seconds before the expiry at which the client gets a new token. */
    static final long REFRESH_MARGIN_SECONDS = 60;
    private static final long DEFAULT_EXPIRES_IN_SECONDS = 1800;

    /** Error from the DHL API or from the transport. */
    public static class DhlDeApiException extends Exception {
        private static final long serialVersionUID = 1L;
        private final int status;
        public DhlDeApiException(String message, int status) {
            super(message);
            this.status = status;
        }
        public DhlDeApiException(String message, Throwable cause) {
            super(message, cause);
            this.status = -1;
        }
        public int getStatus() {
            return status;
        }
    }

    /** Settings of one Parcel DE account. */
    public static final class Config {
        public final String baseUrl;
        public final String apiKey;
        public final String apiSecret;
        public final String userName;
        public final String password;
        public final int timeoutSeconds;

        public Config(String baseUrl, String apiKey, String apiSecret, String userName, String password, int timeoutSeconds) {
            String b = baseUrl == null || baseUrl.isBlank() ? SANDBOX_URL : baseUrl.trim();
            while (b.endsWith("/")) {
                b = b.substring(0, b.length() - 1);
            }
            this.baseUrl = b;
            this.apiKey = apiKey == null ? "" : apiKey.trim();
            this.apiSecret = apiSecret == null ? "" : apiSecret.trim();
            this.userName = userName == null ? "" : userName.trim();
            this.password = password == null ? "" : password;
            this.timeoutSeconds = timeoutSeconds > 0 ? timeoutSeconds : 60;
        }

        String cacheKey() {
            return baseUrl + "|" + apiKey + "|" + userName + "|" + Integer.toHexString(apiSecret.hashCode()) + "|" + Integer.toHexString(password.hashCode());
        }
    }

    private static final ThirdPartyHttp.TokenCache TOKENS = new ThirdPartyHttp.TokenCache();

    private final Config config;
    private final Transport transport;
    private final LongSupplier clock;

    public DhlDeRestClient(Config config) {
        this(config, ThirdPartyHttp.defaultTransport(), System::currentTimeMillis);
    }

    public DhlDeRestClient(Config config, Transport transport, LongSupplier clockMillis) {
        this.config = config;
        this.transport = transport;
        this.clock = clockMillis;
    }

    public Config getConfig() {
        return config;
    }

    /** Encode one path segment or one query value. */
    public static String encode(String value) {
        return URLEncoder.encode(value == null ? "" : value, StandardCharsets.UTF_8).replace("+", "%20");
    }

    /** Remove all cached tokens (used by tests). */
    public static void clearTokenCache() {
        TOKENS.clear();
    }

    /** Return a valid bearer token. Fetch a new one when none is cached or the cached one is near its expiry. */
    public String getToken() throws DhlDeApiException {
        if (config.apiKey.isEmpty() || config.apiSecret.isEmpty() || config.userName.isEmpty() || config.password.isEmpty()) {
            throw new DhlDeApiException("DHL Parcel DE: API key, API secret, user or password is not configured", 0);
        }
        return TOKENS.get(config.cacheKey(), clock, this::fetchToken);
    }

    private ThirdPartyHttp.Token fetchToken() throws DhlDeApiException {
        Map<String, String> headers = new LinkedHashMap<>();
        headers.put("Content-Type", "application/x-www-form-urlencoded");
        headers.put("Accept", "application/json");
        String form = "grant_type=password"
                + "&client_id=" + encode(config.apiKey)
                + "&client_secret=" + encode(config.apiSecret)
                + "&username=" + encode(config.userName)
                + "&password=" + encode(config.password);
        HttpResult res = execute("POST", URI.create(config.baseUrl + TOKEN_PATH), headers, form);
        JsonNode root = ThirdPartyHttp.parse(res);
        String token = root.path("access_token").asText("");
        if (res.status / 100 != 2 || token.isEmpty()) {
            throw new DhlDeApiException("DHL Parcel DE token request failed: " + describeError(res, root), res.status);
        }
        long expiresIn = root.path("expires_in").asLong(DEFAULT_EXPIRES_IN_SECONDS);
        if (expiresIn <= 0) {
            expiresIn = DEFAULT_EXPIRES_IN_SECONDS;
        }
        long lifetime = Math.max(1, expiresIn - REFRESH_MARGIN_SECONDS);
        return new ThirdPartyHttp.Token(token, clock.getAsLong() + lifetime * 1000L);
    }

    /**
     * Call an API below the base URL. Path starts with "/". A JSON body is sent when body is not null. The status 207
     * (several items) counts as an answer: the caller reads the item status. One retry follows on 401.
     */
    public JsonNode call(String method, String path, Map<String, String> query, JsonNode body) throws DhlDeApiException {
        for (int attempt = 0; ; attempt++) {
            String token = getToken();
            StringBuilder url = new StringBuilder(config.baseUrl).append(path);
            if (query != null && !query.isEmpty()) {
                char sep = '?';
                for (Map.Entry<String, String> e : query.entrySet()) {
                    if (e.getKey() == null || e.getValue() == null) {
                        continue;
                    }
                    url.append(sep).append(encode(e.getKey())).append('=').append(encode(e.getValue()));
                    sep = '&';
                }
            }
            Map<String, String> headers = new LinkedHashMap<>();
            headers.put("Authorization", "Bearer " + token);
            headers.put("dhl-api-key", config.apiKey);
            headers.put("Accept", "application/json");
            headers.put("Accept-Language", "en-US");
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
            JsonNode root = ThirdPartyHttp.parse(res);
            if (res.status / 100 != 2) {
                throw new DhlDeApiException("DHL Parcel DE call failed (" + method + " " + path + "): " + describeError(res, root), res.status);
            }
            return root;
        }
    }

    /** Call with the API key only (used by the tracking API). */
    public JsonNode callWithKey(String method, String path, Map<String, String> query) throws DhlDeApiException {
        if (config.apiKey.isEmpty()) {
            throw new DhlDeApiException("DHL Parcel DE: API key is not configured", 0);
        }
        StringBuilder url = new StringBuilder(config.baseUrl).append(path);
        char sep = '?';
        for (Map.Entry<String, String> e : query.entrySet()) {
            if (e.getValue() != null) {
                url.append(sep).append(encode(e.getKey())).append('=').append(encode(e.getValue()));
                sep = '&';
            }
        }
        Map<String, String> headers = new LinkedHashMap<>();
        headers.put("DHL-API-Key", config.apiKey);
        headers.put("Accept", "application/json");
        HttpResult res = execute(method, URI.create(url.toString()), headers, null);
        JsonNode root = ThirdPartyHttp.parse(res);
        if (res.status / 100 != 2) {
            throw new DhlDeApiException("DHL tracking call failed (" + method + " " + path + "): " + describeError(res, root), res.status);
        }
        return root;
    }

    private HttpResult execute(String method, URI uri, Map<String, String> headers, String body) throws DhlDeApiException {
        try {
            return transport.send(method, uri, headers, body, config.timeoutSeconds);
        } catch (IOException e) {
            throw new DhlDeApiException("DHL connection error: " + e.getMessage(), e);
        }
    }

    /**
     * Error text from the body. The shipping API answers with status.detail and with the validation messages of each
     * item. The authentication API answers with error and error_description. Other APIs use title and detail.
     */
    static String describeError(HttpResult res, JsonNode root) {
        StringBuilder sb = new StringBuilder("HTTP ").append(res.status);
        append(sb, root.path("title").asText(""));
        append(sb, root.path("detail").asText(""));
        append(sb, root.path("status").path("detail").asText(""));
        append(sb, root.path("error").asText(""));
        append(sb, root.path("error_description").asText(""));
        for (JsonNode item : root.path("items")) {
            append(sb, item.path("sstatus").path("detail").asText(""));
            for (JsonNode m : item.path("validationMessages")) {
                append(sb, m.path("property").asText("") + " " + m.path("validationMessage").asText(""));
            }
        }
        return sb.toString().trim();
    }

    private static void append(StringBuilder sb, String text) {
        if (text != null && !text.isBlank()) {
            sb.append("; ").append(text.trim());
        }
    }

}
