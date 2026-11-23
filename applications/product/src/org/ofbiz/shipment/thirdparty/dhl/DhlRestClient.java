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
package org.ofbiz.shipment.thirdparty.dhl;

import java.io.IOException;
import java.net.URI;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.UUID;

import org.ofbiz.shipment.thirdparty.ThirdPartyHttp;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.HttpResult;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.Transport;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

/**
 * Client for the DHL Express MyDHL API (REST). The API uses HTTP Basic auth with the API key and the API secret,
 * so the client has no token and no token cache. The HTTP transport can be replaced, so a test needs no live call.
 */
public class DhlRestClient {

    public static final ObjectMapper JSON = ThirdPartyHttp.JSON;
    public static final String PRODUCTION_URL = "https://express.api.dhl.com/mydhlapi";
    public static final String TEST_URL = "https://express.api.dhl.com/mydhlapi/test";

    /** Error from the DHL API or from the transport. */
    public static class DhlApiException extends Exception {
        private static final long serialVersionUID = 1L;
        private final int status;
        public DhlApiException(String message, int status) {
            super(message);
            this.status = status;
        }
        public DhlApiException(String message, Throwable cause) {
            super(message, cause);
            this.status = -1;
        }
        public int getStatus() {
            return status;
        }
    }

    /** Settings of one MyDHL API account. */
    public static final class Config {
        public final String baseUrl;
        public final String apiKey;
        public final String apiSecret;
        public final String accountNumber;
        public final int timeoutSeconds;

        public Config(String baseUrl, String apiKey, String apiSecret, String accountNumber, int timeoutSeconds) {
            String b = baseUrl == null || baseUrl.isBlank() ? TEST_URL : baseUrl.trim();
            while (b.endsWith("/")) {
                b = b.substring(0, b.length() - 1);
            }
            this.baseUrl = b;
            this.apiKey = apiKey == null ? "" : apiKey.trim();
            this.apiSecret = apiSecret == null ? "" : apiSecret.trim();
            this.accountNumber = accountNumber == null ? "" : accountNumber.trim();
            this.timeoutSeconds = timeoutSeconds > 0 ? timeoutSeconds : 60;
        }
    }

    private final Config config;
    private final Transport transport;

    public DhlRestClient(Config config) {
        this(config, ThirdPartyHttp.defaultTransport());
    }

    public DhlRestClient(Config config, Transport transport) {
        this.config = config;
        this.transport = transport;
    }

    public Config getConfig() {
        return config;
    }

    /** Encode one path segment. */
    public static String pathSegment(String value) {
        return URLEncoder.encode(value == null ? "" : value, StandardCharsets.UTF_8).replace("+", "%20");
    }

    /** Value of the Authorization header. */
    String authorization() throws DhlApiException {
        if (config.apiKey.isEmpty() || config.apiSecret.isEmpty()) {
            throw new DhlApiException("DHL Express API key or API secret is not configured", 0);
        }
        return "Basic " + Base64.getEncoder().encodeToString((config.apiKey + ":" + config.apiSecret).getBytes(StandardCharsets.UTF_8));
    }

    /**
     * Call the API. Path starts with "/" and is added to the base URL. A JSON body is sent when body is not null.
     * The method returns the JSON answer (an empty object for an empty body).
     */
    public JsonNode call(String method, String path, Map<String, String> query, JsonNode body) throws DhlApiException {
        StringBuilder url = new StringBuilder(config.baseUrl).append(path);
        if (query != null && !query.isEmpty()) {
            char sep = '?';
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
        headers.put("Authorization", authorization());
        headers.put("Accept", "application/json");
        headers.put("Message-Reference", UUID.randomUUID().toString());
        headers.put("Plugin-Name", "scipio");
        String bodyString = null;
        if (body != null) {
            headers.put("Content-Type", "application/json");
            bodyString = body.toString();
        }
        HttpResult res;
        try {
            res = transport.send(method, URI.create(url.toString()), headers, bodyString, config.timeoutSeconds);
        } catch (IOException e) {
            throw new DhlApiException("DHL connection error: " + e.getMessage(), e);
        }
        JsonNode root = ThirdPartyHttp.parse(res);
        if (res.status / 100 != 2) {
            throw new DhlApiException("DHL API call failed (" + method + " " + path + "): " + describeError(res, root), res.status);
        }
        return root;
    }

    /** Error text from the problem+json body: title, detail and the list additionalDetails. */
    static String describeError(HttpResult res, JsonNode root) {
        StringBuilder sb = new StringBuilder("HTTP ").append(res.status);
        String title = root.path("title").asText("");
        String detail = root.path("detail").asText("");
        if (!title.isEmpty()) {
            sb.append("; ").append(title);
        }
        if (!detail.isEmpty()) {
            sb.append("; ").append(detail);
        }
        JsonNode more = root.path("additionalDetails");
        if (more.isArray()) {
            for (JsonNode m : more) {
                sb.append("; ").append(m.asText(""));
            }
        }
        return sb.toString().trim();
    }

}
