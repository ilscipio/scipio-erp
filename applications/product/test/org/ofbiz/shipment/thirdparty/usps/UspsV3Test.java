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

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.math.BigDecimal;
import java.net.URI;
import java.net.http.HttpRequest;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Queue;
import java.util.concurrent.Flow;

import org.junit.jupiter.api.Test;

import com.fasterxml.jackson.databind.JsonNode;
import com.sun.net.httpserver.HttpServer;

/**
 * USPS APIs v3 tests. They use recorded JSON fixtures (the USPS OpenAPI examples and schemas) and a fake transport.
 * No test calls a live USPS host.
 */
public class UspsV3Test {

    // ------------------------------------------------------------------------------------------ test tools

    private static String fixture(String name) throws IOException {
        Path p = Paths.get("test/org/ofbiz/shipment/thirdparty/usps/fixtures", name);
        if (!Files.exists(p)) {
            p = Paths.get("applications/product").resolve(p);
        }
        return Files.readString(p, StandardCharsets.UTF_8);
    }

    private static UspsApiClient.Response json(int status, String body) {
        return new UspsApiClient.Response(status, body.getBytes(StandardCharsets.UTF_8),
                Map.of("Content-Type", List.of("application/json")));
    }

    private static UspsApiClient.Response fixtureResponse(int status, String name) throws IOException {
        return json(status, fixture(name));
    }

    private static String bodyOf(HttpRequest request) {
        if (request.bodyPublisher().isEmpty()) {
            return "";
        }
        final StringBuilder sb = new StringBuilder();
        request.bodyPublisher().get().subscribe(new Flow.Subscriber<ByteBuffer>() {
            @Override public void onSubscribe(Flow.Subscription s) { s.request(Long.MAX_VALUE); }
            @Override public void onNext(ByteBuffer b) { sb.append(StandardCharsets.UTF_8.decode(b)); }
            @Override public void onError(Throwable t) { throw new IllegalStateException(t); }
            @Override public void onComplete() { }
        });
        return sb.toString();
    }

    /** A clock that a test moves. */
    static final class TestClock extends Clock {
        Instant now = Instant.parse("2026-11-10T08:00:00Z");
        @Override public ZoneOffset getZone() { return ZoneOffset.UTC; }
        @Override public Clock withZone(java.time.ZoneId zone) { return this; }
        @Override public Instant instant() { return now; }
    }

    /** A fake transport: answers by "METHOD path" from queues and records every request. */
    static final class FakeTransport implements UspsApiClient.Transport {
        final Map<String, Queue<UspsApiClient.Response>> answers = new HashMap<>();
        final List<HttpRequest> requests = new ArrayList<>();
        final List<String> bodies = new ArrayList<>();

        FakeTransport on(String methodAndPath, UspsApiClient.Response... responses) {
            answers.computeIfAbsent(methodAndPath, k -> new LinkedList<>()).addAll(List.of(responses));
            return this;
        }

        int count(String methodAndPath) {
            int n = 0;
            for (HttpRequest r : requests) {
                if ((r.method() + " " + r.uri().getPath()).equals(methodAndPath)) {
                    n++;
                }
            }
            return n;
        }

        HttpRequest last(String methodAndPath) {
            HttpRequest found = null;
            for (HttpRequest r : requests) {
                if ((r.method() + " " + r.uri().getPath()).equals(methodAndPath)) {
                    found = r;
                }
            }
            return found;
        }

        String lastBody(String methodAndPath) {
            for (int i = requests.size() - 1; i >= 0; i--) {
                HttpRequest r = requests.get(i);
                if ((r.method() + " " + r.uri().getPath()).equals(methodAndPath)) {
                    return bodies.get(i);
                }
            }
            return null;
        }

        @Override
        public UspsApiClient.Response send(HttpRequest request, Duration timeout) {
            requests.add(request);
            bodies.add(bodyOf(request));
            String key = request.method() + " " + request.uri().getPath();
            Queue<UspsApiClient.Response> q = answers.get(key);
            if (q == null || q.isEmpty()) {
                return json(404, "{\"error\":{\"code\":\"404\",\"message\":\"no fixture for " + key + "\"}}");
            }
            return q.size() > 1 ? q.poll() : q.peek();
        }
    }

    private static UspsConfig config(String... keyValues) {
        final Map<String, String> entity = new HashMap<>();
        final Map<String, String> props = new HashMap<>();
        for (int i = 0; i < keyValues.length; i += 2) {
            if (keyValues[i].startsWith("shipment.")) {
                props.put(keyValues[i], keyValues[i + 1]);
            } else {
                entity.put(keyValues[i], keyValues[i + 1]);
            }
        }
        return new UspsConfig(new UspsConfig.Source() {
            @Override public String entityField(String f) { return entity.get(f); }
            @Override public String property(String k) { return props.get(k); }
        });
    }

    private static UspsConfig fullConfig() {
        return config("accessUserId", "TEST-CLIENT-ID", "accessPassword", "TEST-SECRET", "test", "Y",
                "crid", "12345678", "mid", "123456", "paymentAccountNumber", "1234", "paymentAccountType", "EPS", "labelFormat", "PDF");
    }

    private static UspsApiClient client(UspsConfig cfg, FakeTransport t, TestClock clock) {
        return new UspsApiClient(cfg, t, clock, new HashMap<>());
    }

    private static FakeTransport transportWithToken() throws IOException {
        return new FakeTransport().on("POST /oauth2/v3/token", fixtureResponse(200, "token.json"));
    }

    // ------------------------------------------------------------------------------------------ config

    @Test
    public void configUsesEntityFirstThenProperties() {
        UspsConfig cfg = config("accessUserId", "FROM-ENTITY", "shipment.usps.access.userid", "FROM-PROPS",
                "shipment.usps.access.password", "PW-PROPS", "test", "N");
        assertEquals("FROM-ENTITY", cfg.clientId());
        assertEquals("PW-PROPS", cfg.clientSecret());
        assertEquals(UspsConfig.PRODUCTION_URL, cfg.baseUrl());
        assertEquals("EPS", cfg.paymentAccountType());
        assertEquals("PDF", cfg.labelFormat());
        assertEquals(60, cfg.timeoutSeconds());
    }

    @Test
    public void configTestModeAndOldWebToolsUrl() {
        assertEquals(UspsConfig.TEST_URL, config("test", "Y").baseUrl());
        // a stored Web Tools URL is ignored
        assertEquals(UspsConfig.TEST_URL,
                config("test", "Y", "connectUrl", "http://production.shippingapis.com/ShippingAPI.dll").baseUrl());
        assertEquals("https://example.test", config("connectUrl", "https://example.test/").baseUrl());
    }

    @Test
    public void missingCredentialsGiveAClearError() {
        UspsConfigurationException e = assertThrows(UspsConfigurationException.class, () -> config().requireClient());
        assertTrue(e.getMessage().contains("client ID"));
        e = assertThrows(UspsConfigurationException.class, () -> config("accessUserId", "a", "accessPassword", "b").requireLabelAccount());
        assertTrue(e.getMessage().contains("CRID"));
    }

    // ------------------------------------------------------------------------------------------ mail class

    @Test
    public void mailClassMapping() {
        assertEquals("PRIORITY_MAIL", UspsV3.mailClassFor("PRIORITY"));
        assertEquals("PRIORITY_MAIL_EXPRESS", UspsV3.mailClassFor("Express"));
        assertEquals("USPS_GROUND_ADVANTAGE", UspsV3.mailClassFor("PARCEL"));
        assertEquals("USPS_GROUND_ADVANTAGE", UspsV3.mailClassFor("First Class"));
        assertEquals("MEDIA_MAIL", UspsV3.mailClassFor("Media Mail"));
        assertEquals("USPS_GROUND_ADVANTAGE", UspsV3.mailClassFor("usps_ground_advantage"));
        assertNull(UspsV3.mailClassFor("NOPE"));
        assertNull(UspsV3.mailClassFor(null));
        assertEquals("PRIORITY_MAIL_EXPRESS_INTERNATIONAL", UspsV3.intlMailClassFor("1"));
        assertEquals("PRIORITY_MAIL_INTERNATIONAL", UspsV3.intlMailClassFor("2"));
        assertEquals("FIRST-CLASS_PACKAGE_INTERNATIONAL_SERVICE", UspsV3.intlMailClassFor("15"));
        assertNull(UspsV3.intlMailClassFor("4")); // Global Express Guaranteed ended
    }

    // ------------------------------------------------------------------------------------------ OAuth token

    @Test
    public void tokenIsCachedAndRefreshedBeforeExpiry() throws Exception {
        TestClock clock = new TestClock();
        FakeTransport t = transportWithToken();
        UspsApiClient c = client(fullConfig(), t, clock);

        String first = c.accessToken();
        assertEquals("eyJhbGciOiJSUzI1NiJ9.TEST-ACCESS-TOKEN.signature", first);
        assertEquals(first, c.accessToken());
        assertEquals(1, t.count("POST /oauth2/v3/token"));

        // expires_in is 28799 s. Still valid before the margin.
        clock.now = clock.now.plusSeconds(28799 - 121);
        c.accessToken();
        assertEquals(1, t.count("POST /oauth2/v3/token"));

        // inside the refresh margin: a new token is requested
        clock.now = clock.now.plusSeconds(5);
        c.accessToken();
        assertEquals(2, t.count("POST /oauth2/v3/token"));
    }

    @Test
    public void tokenRequestIsFormEncodedClientCredentials() throws Exception {
        FakeTransport t = transportWithToken();
        client(fullConfig(), t, new TestClock()).accessToken();
        HttpRequest r = t.last("POST /oauth2/v3/token");
        assertEquals("https://apis-tem.usps.com/oauth2/v3/token", r.uri().toString());
        assertEquals("application/x-www-form-urlencoded", r.headers().firstValue("Content-Type").orElse(""));
        String body = t.lastBody("POST /oauth2/v3/token");
        assertTrue(body.contains("grant_type=client_credentials"));
        assertTrue(body.contains("client_id=TEST-CLIENT-ID"));
        assertTrue(body.contains("client_secret=TEST-SECRET"));
    }

    @Test
    public void tokenErrorShowsTheUspsReason() throws Exception {
        FakeTransport t = new FakeTransport().on("POST /oauth2/v3/token", fixtureResponse(401, "token-error.json"));
        UspsRequestException e = assertThrows(UspsRequestException.class, () -> client(fullConfig(), t, new TestClock()).accessToken());
        assertEquals(401, e.getHttpStatus());
        assertTrue(e.getMessage().contains("invalid_client"));
    }

    @Test
    public void expiredTokenOnCallIsRenewedOnce() throws Exception {
        FakeTransport t = transportWithToken()
                .on("GET /addresses/v3/city-state", json(401, "{\"error\":{\"code\":\"401\",\"message\":\"Unauthorized\"}}"),
                        fixtureResponse(200, "city-state.json"));
        UspsApiClient c = client(fullConfig(), t, new TestClock());
        JsonNode r = c.getJson("/addresses/v3/city-state", Map.of("ZIPCode", "10018"));
        assertEquals("NEW YORK", r.path("city").asText());
        assertEquals(2, t.count("POST /oauth2/v3/token"));
    }

    @Test
    public void realTransportSendsTokenRequestToLocalServer() throws Exception {
        // a loopback server stands in for USPS. This is no live call.
        final List<String> seen = new ArrayList<>();
        HttpServer server = HttpServer.create(new java.net.InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/oauth2/v3/token", ex -> {
            seen.add(ex.getRequestHeaders().getFirst("Content-Type") + "|" + new String(ex.getRequestBody().readAllBytes(), StandardCharsets.UTF_8));
            byte[] out = fixture("token.json").getBytes(StandardCharsets.UTF_8);
            ex.getResponseHeaders().add("Content-Type", "application/json");
            ex.sendResponseHeaders(200, out.length);
            ex.getResponseBody().write(out);
            ex.close();
        });
        server.start();
        try {
            UspsConfig cfg = config("accessUserId", "ID", "accessPassword", "SECRET",
                    "connectUrl", "http://127.0.0.1:" + server.getAddress().getPort());
            UspsApiClient c = UspsApiClient.create(cfg);
            UspsApiClient.clearSharedTokens();
            assertEquals("eyJhbGciOiJSUzI1NiJ9.TEST-ACCESS-TOKEN.signature", c.accessToken());
            c.accessToken();
            assertEquals(1, seen.size());
            assertEquals("application/x-www-form-urlencoded|grant_type=client_credentials&client_id=ID&client_secret=SECRET", seen.get(0));
        } finally {
            server.stop(0);
            UspsApiClient.clearSharedTokens();
        }
    }

    // ------------------------------------------------------------------------------------------ rates

    @Test
    public void domesticRateRequestAndSingleRatePreferredOverFlatRate() throws Exception {
        UspsConfig cfg = fullConfig();
        FakeTransport t = transportWithToken().on("POST /prices/v3/total-rates/search", fixtureResponse(200, "total-rates-domestic.json"));
        UspsApiClient c = client(cfg, t, new TestClock());

        JsonNode request = UspsV3.domesticRateRequest(cfg, "78664-1234", "36105", new BigDecimal("3.5"),
                new UspsV3.Dimensions(new BigDecimal("12"), new BigDecimal("9"), new BigDecimal("6")), "PRIORITY_MAIL");
        JsonNode response = c.postJson("/prices/v3/total-rates/search", request);

        JsonNode body = UspsApiClient.JSON.readTree(t.lastBody("POST /prices/v3/total-rates/search"));
        assertEquals("78664", body.path("originZIPCode").asText());
        assertEquals("36105", body.path("destinationZIPCode").asText());
        assertEquals(0, new BigDecimal("3.5").compareTo(body.path("weight").decimalValue()));
        assertEquals("PRIORITY_MAIL", body.path("mailClasses").path(0).asText());
        assertEquals("COMMERCIAL", body.path("priceType").asText());
        assertEquals("EPS", body.path("accountType").asText());
        assertEquals("1234", body.path("accountNumber").asText());
        assertEquals("Bearer eyJhbGciOiJSUzI1NiJ9.TEST-ACCESS-TOKEN.signature",
                t.last("POST /prices/v3/total-rates/search").headers().firstValue("Authorization").orElse(""));

        JsonNode option = UspsV3.pickRateOption(response, "PRIORITY_MAIL");
        assertNotNull(option);
        assertEquals(new BigDecimal("12.40"), UspsV3.optionPrice(option)); // not the 9.17 flat rate option
        assertEquals("05", UspsV3.optionZone(option));
        assertNull(UspsV3.pickRateOption(response, "MEDIA_MAIL"));
    }

    @Test
    public void rateWithoutAccountIsRetail() {
        JsonNode request = UspsV3.domesticRateRequest(config("accessUserId", "a", "accessPassword", "b"), "78664", "36105",
                new BigDecimal("0"), UspsV3.Dimensions.fromConfig(config()), "USPS_GROUND_ADVANTAGE");
        assertEquals("RETAIL", request.path("priceType").asText());
        assertTrue(request.path("accountNumber").isMissingNode());
        assertEquals(0, new BigDecimal("0.01").compareTo(request.path("weight").decimalValue()));
        assertEquals(0, new BigDecimal("12").compareTo(request.path("length").decimalValue()));
    }

    @Test
    public void totalPriceIncludesExtraServices() throws Exception {
        JsonNode response = UspsApiClient.JSON.readTree(fixture("total-rates-domestic.json"));
        JsonNode option = UspsV3.pickRateOption(response, "USPS_CONNECT_LOCAL");
        assertEquals(new BigDecimal("9.17"), UspsV3.optionPrice(option));
    }

    @Test
    public void internationalRate() throws Exception {
        UspsConfig cfg = fullConfig();
        FakeTransport t = transportWithToken()
                .on("POST /international-prices/v3/total-rates/search", fixtureResponse(200, "total-rates-international.json"));
        UspsApiClient c = client(cfg, t, new TestClock());
        JsonNode response = c.postJson("/international-prices/v3/total-rates/search",
                UspsV3.internationalRateRequest(cfg, "22407", "10109", "CA", new BigDecimal("1.2"),
                        UspsV3.Dimensions.fromConfig(cfg), "PRIORITY_MAIL_EXPRESS_INTERNATIONAL"));
        JsonNode body = UspsApiClient.JSON.readTree(t.lastBody("POST /international-prices/v3/total-rates/search"));
        assertEquals("CA", body.path("destinationCountryCode").asText());
        assertEquals("10109", body.path("foreignPostalCode").asText());
        assertEquals("PRIORITY_MAIL_EXPRESS_INTERNATIONAL", body.path("mailClass").asText());
        JsonNode option = UspsV3.pickRateOption(response, "PRIORITY_MAIL_EXPRESS_INTERNATIONAL");
        assertEquals(new BigDecimal("55.95"), UspsV3.optionPrice(option));
    }

    // ------------------------------------------------------------------------------------------ labels

    private static UspsApiClient.Response labelMultipart() throws IOException {
        String boundary = "usps-test-boundary";
        String pdf = Base64.getMimeEncoder(76, "\r\n".getBytes()).encodeToString("%PDF-1.4 test label".getBytes(StandardCharsets.UTF_8));
        String body = "--" + boundary + "\r\n"
                + "Content-Disposition: form-data; name=\"labelMetadata\"\r\n"
                + "Content-Type: application/json\r\n\r\n"
                + fixture("label-metadata.json") + "\r\n"
                + "--" + boundary + "\r\n"
                + "Content-Disposition: attachment; name=\"labelImage\"; filename=\"label.pdf\"\r\n"
                + "Content-Type: application/pdf\r\n"
                + "Content-Transfer-Encoding: base64\r\n\r\n"
                + pdf + "\r\n"
                + "--" + boundary + "--\r\n";
        return new UspsApiClient.Response(200, body.getBytes(StandardCharsets.UTF_8),
                Map.of("Content-Type", List.of("multipart/form-data; boundary=" + boundary)));
    }

    private static UspsV3.LabelParams labelParams() {
        UspsV3.LabelParams p = new UspsV3.LabelParams();
        p.fromAddress = UspsV3.addressNode("Sam Wilson", null, "45 L St SW", null, "Washington", "DC", "20024", null);
        p.toAddress = UspsV3.addressNode("Shield Inc", "Nick Fury", "2700 S Jefferson Ave", "STE 150", "St. Louis", "USA_MO", "63104-2351", null);
        p.mailClass = "USPS_GROUND_ADVANTAGE";
        p.weightLb = new BigDecimal("0.5");
        p.dimensions = new UspsV3.Dimensions(new BigDecimal("9"), new BigDecimal("0.25"), new BigDecimal("6"));
        p.mailingDate = "2026-11-10";
        return p;
    }

    @Test
    public void labelCreateSendsPaymentTokenAndParsesMultipart() throws Exception {
        UspsConfig cfg = fullConfig();
        FakeTransport t = transportWithToken()
                .on("POST /payments/v3/payment-authorization", fixtureResponse(200, "payment-authorization.json"))
                .on("POST /labels/v3/label", labelMultipart());
        UspsApiClient c = client(cfg, t, new TestClock());

        UspsApiClient.LabelResult label = c.createLabel(UspsV3.labelRequest(cfg, labelParams()));
        assertEquals("9405511206213414325732", label.trackingNumber());
        assertEquals(0, new BigDecimal("5.21").compareTo(label.metadata.path("postage").decimalValue()));
        assertEquals("%PDF-1.4 test label", new String(label.labelImage, StandardCharsets.UTF_8));
        assertNull(label.receiptImage);

        // payment authorization body (roles PAYER and LABEL_OWNER)
        JsonNode pay = UspsApiClient.JSON.readTree(t.lastBody("POST /payments/v3/payment-authorization"));
        assertEquals("PAYER", pay.path("roles").path(0).path("roleName").asText());
        assertEquals("LABEL_OWNER", pay.path("roles").path(1).path("roleName").asText());
        assertEquals("12345678", pay.path("roles").path(0).path("CRID").asText());
        assertEquals("123456", pay.path("roles").path(0).path("MID").asText());
        assertEquals("1234", pay.path("roles").path(0).path("accountNumber").asText());

        // label call carries the payment token
        HttpRequest labelCall = t.last("POST /labels/v3/label");
        assertEquals("header.body.signature", labelCall.headers().firstValue("X-Payment-Authorization-Token").orElse(""));

        // label request body
        JsonNode body = UspsApiClient.JSON.readTree(t.lastBody("POST /labels/v3/label"));
        assertEquals("PDF", body.path("imageInfo").path("imageType").asText());
        assertEquals("USPS_GROUND_ADVANTAGE", body.path("packageDescription").path("mailClass").asText());
        assertEquals("SP", body.path("packageDescription").path("rateIndicator").asText());
        assertEquals("lb", body.path("packageDescription").path("weightUOM").asText());
        assertEquals("Nick", body.path("toAddress").path("firstName").asText());
        assertEquals("Fury", body.path("toAddress").path("lastName").asText());
        assertEquals("Shield Inc", body.path("toAddress").path("firm").asText());
        assertEquals("MO", body.path("toAddress").path("state").asText());
        assertEquals("63104", body.path("toAddress").path("ZIPCode").asText());
        assertEquals("2351", body.path("toAddress").path("ZIPPlus4").asText());
        assertEquals("STE 150", body.path("toAddress").path("secondaryAddress").asText());

        // the payment token is cached for the second label
        c.createLabel(UspsV3.labelRequest(cfg, labelParams()));
        assertEquals(1, t.count("POST /payments/v3/payment-authorization"));
        assertEquals(2, t.count("POST /labels/v3/label"));
    }

    @Test
    public void labelFormatZpl() {
        UspsConfig cfg = config("labelFormat", "zpl");
        JsonNode body = UspsV3.labelRequest(cfg, labelParams());
        assertEquals("ZPL203DPI", body.path("imageInfo").path("imageType").asText());
    }

    @Test
    public void labelNeedsPaymentAccount() throws Exception {
        UspsConfig cfg = config("accessUserId", "a", "accessPassword", "b");
        FakeTransport t = transportWithToken();
        UspsApiClient c = client(cfg, t, new TestClock());
        assertThrows(UspsConfigurationException.class, () -> c.createLabel(UspsV3.labelRequest(cfg, labelParams())));
        assertEquals(0, t.count("POST /labels/v3/label"));
    }

    @Test
    public void labelCancelAndRefund() throws Exception {
        UspsConfig cfg = fullConfig();
        FakeTransport t = transportWithToken()
                .on("POST /payments/v3/payment-authorization", fixtureResponse(200, "payment-authorization.json"))
                .on("DELETE /labels/v3/label/9262593519935271903671", fixtureResponse(200, "cancel-canceled.json"))
                .on("DELETE /labels/v3/label/1111", fixtureResponse(200, "cancel-disputed.json"))
                .on("DELETE /labels/v3/label/404", fixtureResponse(400, "error-label-not-found.json"));
        UspsApiClient c = client(cfg, t, new TestClock());

        JsonNode canceled = c.cancelLabel("9262593519935271903671");
        assertEquals("CANCELED", canceled.path("status").asText());
        assertEquals("header.body.signature",
                t.last("DELETE /labels/v3/label/9262593519935271903671").headers().firstValue("X-Payment-Authorization-Token").orElse(""));

        JsonNode disputed = c.cancelLabel("1111");
        assertEquals("DISPUTED", disputed.path("status").asText());
        assertEquals("103789", disputed.path("disputeId").asText());

        UspsRequestException e = assertThrows(UspsRequestException.class, () -> c.cancelLabel("404"));
        assertEquals(400, e.getHttpStatus());
        assertTrue(e.getMessage().contains("Order not found"), e.getMessage());
    }

    // ------------------------------------------------------------------------------------------ tracking, addresses

    @Test
    public void tracking() throws Exception {
        FakeTransport t = transportWithToken().on("GET /tracking/v3/tracking/9400111899223197428490", fixtureResponse(200, "tracking-detail.json"));
        UspsApiClient c = client(fullConfig(), t, new TestClock());
        JsonNode json = c.getJson("/tracking/v3/tracking/9400111899223197428490", Map.of("expand", "DETAIL"));
        assertEquals("expand=DETAIL", t.last("GET /tracking/v3/tracking/9400111899223197428490").uri().getQuery());

        UspsV3.Tracking tracking = UspsV3.parseTracking(json);
        assertTrue(tracking.summary.startsWith("Your item was delivered to an individual"));
        assertEquals(3, tracking.details.size());
        assertEquals("2024-04-05 12:55:00 Delivered, Left with Individual FALMOUTH MA 02540", tracking.details.get(0));
        assertEquals("2024-04-02 09:55:00 USPS in possession of item EDGEWATER NJ 07020", tracking.details.get(2));
    }

    @Test
    public void addressValidation() throws Exception {
        FakeTransport t = transportWithToken().on("GET /addresses/v3/address", fixtureResponse(200, "address.json"));
        UspsApiClient c = client(fullConfig(), t, new TestClock());
        JsonNode json = c.getJson("/addresses/v3/address",
                UspsV3.addressQuery(null, "3120 M St", "Ste 4", "Washington", "DC", null, null));
        String query = t.last("GET /addresses/v3/address").uri().getRawQuery();
        assertTrue(query.contains("streetAddress=3120%20M%20St"), query);
        assertTrue(query.contains("secondaryAddress=Ste%204"), query);
        assertFalse(query.contains("ZIPCode"), query);

        Map<String, Object> out = UspsV3.parseAddress(json);
        assertEquals("ABC CORP", out.get("firmName"));
        assertEquals("3120 M ST NW", out.get("address1"));
        assertEquals("STE 4", out.get("address2"));
        assertEquals("WASHINGTON", out.get("city"));
        assertEquals("DC", out.get("state"));
        assertEquals("20007", out.get("zip5"));
        assertEquals("3702", out.get("zip4"));
        assertTrue(((String) out.get("returnText")).contains("Single Response - exact match"));
    }

    @Test
    public void addressNotFoundGivesTheUspsMessage() throws Exception {
        FakeTransport t = transportWithToken().on("GET /addresses/v3/address", fixtureResponse(404, "error-address-not-found.json"));
        UspsApiClient c = client(fullConfig(), t, new TestClock());
        UspsRequestException e = assertThrows(UspsRequestException.class,
                () -> c.getJson("/addresses/v3/address", Map.of("streetAddress", "1 Nowhere", "city", "X", "state", "DC")));
        assertEquals(404, e.getHttpStatus());
        assertTrue(e.getMessage().contains("There is no match for the address requested."));
    }

    @Test
    public void cityStateLookup() throws Exception {
        FakeTransport t = transportWithToken().on("GET /addresses/v3/city-state", fixtureResponse(200, "city-state.json"));
        JsonNode json = client(fullConfig(), t, new TestClock()).getJson("/addresses/v3/city-state", Map.of("ZIPCode", "10018"));
        Map<String, Object> out = UspsV3.parseCityState(json);
        assertEquals("NEW YORK", out.get("city"));
        assertEquals("NY", out.get("state"));
        assertEquals(URI.create("https://apis-tem.usps.com/addresses/v3/city-state?ZIPCode=10018"),
                t.last("GET /addresses/v3/city-state").uri());
    }

    // ------------------------------------------------------------------------------------------ review fixes

    private static UspsApiClient.Response multipart(String imageHeaders, byte[] image) throws IOException {
        String boundary = "bnd";
        java.io.ByteArrayOutputStream out = new java.io.ByteArrayOutputStream();
        out.write(("--" + boundary + "\r\nContent-Disposition: form-data; name=\"labelMetadata\"\r\nContent-Type: application/json\r\n\r\n"
                + fixture("label-metadata.json") + "\r\n--" + boundary + "\r\nContent-Disposition: attachment; name=\"labelImage\"\r\n"
                + imageHeaders + "\r\n").getBytes(StandardCharsets.ISO_8859_1));
        out.write(image);
        out.write(("\r\n--" + boundary + "--\r\n").getBytes(StandardCharsets.ISO_8859_1));
        return new UspsApiClient.Response(200, out.toByteArray(), Map.of("Content-Type", List.of("multipart/form-data; boundary=" + boundary)));
    }

    @Test
    public void binaryLabelPartStaysRaw() throws Exception {
        // bytes with CR LF, a trailing line break and every value: nothing may be cut or decoded
        byte[] image = new byte[300];
        for (int i = 0; i < image.length; i++) {
            image[i] = (byte) i;
        }
        image[10] = '\r';
        image[11] = '\n';
        image[299] = '\n';
        UspsApiClient.LabelResult r = UspsApiClient.parseLabelResponse(
                multipart("Content-Type: application/pdf\r\nContent-Transfer-Encoding: binary\r\n", image));
        assertArrayEquals(image, r.labelImage);
        assertEquals("9405511206213414325732", r.trackingNumber());
    }

    @Test
    public void zplPartWithoutEncodingHeaderStaysRaw() throws Exception {
        byte[] zpl = "^XA^FO50,50^FDHello^FS^XZ\r\n".getBytes(StandardCharsets.ISO_8859_1);
        UspsApiClient.LabelResult r = UspsApiClient.parseLabelResponse(multipart("Content-Type: application/octet-stream\r\n", zpl));
        assertArrayEquals(zpl, r.labelImage);
    }

    @Test
    public void base64PartIsDecodedStrictly() throws Exception {
        UspsApiClient.LabelResult r = UspsApiClient.parseLabelResponse(multipart(
                "Content-Transfer-Encoding: base64\r\n", Base64.getEncoder().encode("%PDF-1.4".getBytes(StandardCharsets.ISO_8859_1))));
        assertEquals("%PDF-1.4", new String(r.labelImage, StandardCharsets.ISO_8859_1));
        assertThrows(UspsRequestException.class, () -> UspsApiClient.parseLabelResponse(
                multipart("Content-Transfer-Encoding: base64\r\n", "not*base64!".getBytes(StandardCharsets.ISO_8859_1))));
    }

    @Test
    public void rejectedPaymentTokenIsRenewedOnce() throws Exception {
        UspsConfig cfg = fullConfig();
        FakeTransport t = transportWithToken()
                .on("POST /payments/v3/payment-authorization", fixtureResponse(200, "payment-authorization.json"))
                .on("POST /labels/v3/label",
                        json(403, "{\"error\":{\"code\":\"403\",\"message\":\"Invalid payment authorization token\"}}"), labelMultipart());
        UspsApiClient c = client(cfg, t, new TestClock());
        assertEquals("9405511206213414325732", c.createLabel(UspsV3.labelRequest(cfg, labelParams())).trackingNumber());
        assertEquals(2, t.count("POST /payments/v3/payment-authorization"));
        assertEquals(2, t.count("POST /labels/v3/label"));
    }

    @Test
    public void changedPaymentAccountGetsANewToken() throws Exception {
        FakeTransport t = transportWithToken().on("POST /payments/v3/payment-authorization", fixtureResponse(200, "payment-authorization.json"));
        Map<String, UspsApiClient.Token> shared = new HashMap<>();
        TestClock clock = new TestClock();
        new UspsApiClient(fullConfig(), t, clock, shared).paymentToken();
        new UspsApiClient(fullConfig(), t, clock, shared).paymentToken();
        assertEquals(1, t.count("POST /payments/v3/payment-authorization"));
        new UspsApiClient(config("accessUserId", "TEST-CLIENT-ID", "accessPassword", "TEST-SECRET", "test", "Y",
                "crid", "12345678", "mid", "123456", "paymentAccountNumber", "9999"), t, clock, shared).paymentToken();
        assertEquals(2, t.count("POST /payments/v3/payment-authorization"));
    }

    @Test
    public void rateLimitHonoursRetryAfterOnceThenGivesAClearError() throws Exception {
        UspsApiClient.maxRetryWaitMillis = 0;
        UspsApiClient.Response limited = new UspsApiClient.Response(429, "{}".getBytes(), Map.of("Retry-After", List.of("0")));
        FakeTransport t = transportWithToken().on("GET /addresses/v3/city-state", limited, limited);
        UspsApiClient c = client(fullConfig(), t, new TestClock());
        UspsRequestException e = assertThrows(UspsRequestException.class, () -> c.getJson("/addresses/v3/city-state", Map.of("ZIPCode", "1")));
        assertEquals(429, e.getHttpStatus());
        assertTrue(e.getMessage().contains("rate limit"), e.getMessage());
        assertEquals(2, t.count("GET /addresses/v3/city-state"));

        FakeTransport t2 = transportWithToken().on("GET /addresses/v3/city-state", limited, fixtureResponse(200, "city-state.json"));
        assertEquals("NEW YORK", client(fullConfig(), t2, new TestClock()).getJson("/addresses/v3/city-state", Map.of("ZIPCode", "1")).path("city").asText());
    }

    @Test
    public void webToolsRowDoesNotSendItsCredentialsToOAuth() {
        UspsConfig legacy = config("accessUserId", "864HERR03106", "accessPassword", "248TE00CE572",
                "connectUrl", "http://production.shippingapis.com/ShippingAPI.dll");
        assertNull(legacy.clientId());
        assertNull(legacy.clientSecret());
        // properties fallback is used
        UspsConfig withProps = config("accessUserId", "864HERR03106", "accessPassword", "248TE00CE572",
                "connectUrl", "http://production.shippingapis.com/ShippingAPI.dll",
                "shipment.usps.access.userid", "NEW-ID", "shipment.usps.access.password", "NEW-SECRET");
        assertEquals("NEW-ID", withProps.clientId());
        assertEquals("NEW-SECRET", withProps.clientSecret());
        assertThrows(UspsConfigurationException.class, legacy::requireClient);
    }
}
