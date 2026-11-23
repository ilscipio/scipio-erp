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
package org.ofbiz.shipment.thirdparty;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.LongSupplier;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

/**
 * Shared HTTP code of the DHL clients: result type, replaceable transport, JSON parse and a token cache with
 * one lock for each key and eviction of old entries.
 */
public final class ThirdPartyHttp {

    public static final ObjectMapper JSON = new ObjectMapper();

    private static volatile HttpClient httpClient;

    private ThirdPartyHttp() {
    }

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

    /** JSON of the body. An empty or invalid body gives an empty object. */
    public static JsonNode parse(HttpResult res) {
        if (res.body == null || res.body.isBlank()) {
            return JSON.createObjectNode();
        }
        try {
            return JSON.readTree(res.body);
        } catch (IOException e) {
            return JSON.createObjectNode();
        }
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

    /** Gets a fresh token. The expiry is in milliseconds on the clock of the cache user. */
    public interface TokenFetcher<E extends Exception> {
        Token fetch() throws E;
    }

    /** A token and its expiry (milliseconds). */
    public static final class Token {
        public final String value;
        public final long expiresAtMillis;
        public Token(String value, long expiresAtMillis) {
            this.value = value;
            this.expiresAtMillis = expiresAtMillis;
        }
    }

    /** Token cache with one lock for each key. A fetch removes the expired entries and their locks. */
    public static final class TokenCache {
        private final Map<String, Token> tokens = new ConcurrentHashMap<>();
        private final Map<String, Object> locks = new ConcurrentHashMap<>();

        public <E extends Exception> String get(String key, LongSupplier clock, TokenFetcher<E> fetcher) throws E {
            Token cached = tokens.get(key);
            if (cached != null && clock.getAsLong() < cached.expiresAtMillis) {
                return cached.value;
            }
            // one lock for each key: other keys and readers of a valid token do not wait for the network call
            Object lock = locks.computeIfAbsent(key, k -> new Object());
            synchronized (lock) {
                cached = tokens.get(key);
                if (cached != null && clock.getAsLong() < cached.expiresAtMillis) {
                    return cached.value;
                }
                Token fresh = fetcher.fetch();
                tokens.put(key, fresh);
                evict(key, clock.getAsLong());
                return fresh.value;
            }
        }

        private void evict(String keepKey, long now) {
            tokens.entrySet().removeIf(e -> !e.getKey().equals(keepKey) && e.getValue().expiresAtMillis <= now);
            locks.keySet().removeIf(k -> !k.equals(keepKey) && !tokens.containsKey(k));
        }

        public void remove(String key) {
            tokens.remove(key);
        }

        public void clear() {
            tokens.clear();
            locks.clear();
        }

        public int size() {
            return tokens.size();
        }

        public int lockCount() {
            return locks.size();
        }
    }
}
