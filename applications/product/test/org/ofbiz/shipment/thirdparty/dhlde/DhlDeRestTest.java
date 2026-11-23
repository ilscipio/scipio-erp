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

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.math.BigDecimal;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import com.fasterxml.jackson.databind.JsonNode;

import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.Addr;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.CustomsLine;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.ItemResult;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.ShipSpec;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeRestClient.DhlDeApiException;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.HttpResult;

/**
 * DHL Parcel DE Shipping API v2: token client, request mapping and answer mapping. All JSON comes from recorded
 * fixtures (built from the examples of the Parcel DE Shipping OpenAPI file). No test makes a live call.
 */
public class DhlDeRestTest {

    private static final class Call {
        final String method;
        final URI uri;
        final Map<String, String> headers;
        final String body;
        Call(String method, URI uri, Map<String, String> headers, String body) {
            this.method = method;
            this.uri = uri;
            this.headers = headers;
            this.body = body;
        }
    }

    /** Fake transport: answers by URL part from a queue. */
    private static final class FakeTransport implements ThirdPartyHttp.Transport {
        final List<Call> calls = new ArrayList<>();
        final Map<String, List<HttpResult>> answers = new LinkedHashMap<>();

        FakeTransport answer(String pathPart, int status, String body) {
            answers.computeIfAbsent(pathPart, k -> new ArrayList<>()).add(new HttpResult(status, body));
            return this;
        }

        @Override
        public HttpResult send(String method, URI uri, Map<String, String> headers, String body, int timeoutSeconds) throws IOException {
            calls.add(new Call(method, uri, new LinkedHashMap<>(headers), body));
            for (Map.Entry<String, List<HttpResult>> e : answers.entrySet()) {
                if (uri.toString().contains(e.getKey()) && !e.getValue().isEmpty()) {
                    List<HttpResult> list = e.getValue();
                    return list.size() > 1 ? list.remove(0) : list.get(0);
                }
            }
            throw new IOException("no fake answer for " + uri);
        }

        List<Call> callsTo(String part) {
            List<Call> out = new ArrayList<>();
            for (Call c : calls) {
                if (c.uri.toString().contains(part)) {
                    out.add(c);
                }
            }
            return out;
        }
    }

    private static String fixture(String name) throws IOException {
        Path dir = Path.of("").toAbsolutePath();
        while (dir != null) {
            Path f = dir.resolve("applications/product/test/org/ofbiz/shipment/thirdparty/dhlde/fixtures").resolve(name);
            if (Files.exists(f)) {
                return Files.readString(f, StandardCharsets.UTF_8);
            }
            Path g = dir.resolve("test/org/ofbiz/shipment/thirdparty/dhlde/fixtures").resolve(name);
            if (Files.exists(g)) {
                return Files.readString(g, StandardCharsets.UTF_8);
            }
            dir = dir.getParent();
        }
        throw new IOException("fixture not found: " + name);
    }

    private static JsonNode json(String name) throws IOException {
        return DhlDeRestClient.JSON.readTree(fixture(name));
    }

    private final AtomicLong clock = new AtomicLong(1_000_000L);

    private DhlDeRestClient client(FakeTransport t) {
        return new DhlDeRestClient(new DhlDeRestClient.Config("https://api-sandbox.dhl.com/", "test-key", "test-secret", "test-user", "p&ss word", 30), t, clock::get);
    }

    @BeforeEach
    void clean() {
        DhlDeRestClient.clearTokenCache();
    }

    private static Addr addr(String name, String street, String zip, String city, String country) {
        Addr a = new Addr();
        a.name1 = name;
        a.street = street;
        a.postalCode = zip;
        a.city = city;
        a.countryCode = country;
        a.email = "mail@example.com";
        return a;
    }

    private static ShipSpec spec(String product, String consigneeCountry) {
        ShipSpec s = new ShipSpec();
        s.product = product;
        s.billingNumber = "33333333330102";
        s.refNo = "Order No. 1234";
        s.shipper = addr("My Online Shop GmbH", "Strasschensweg 10", "53113", "Bonn", "DE");
        s.consignee = addr("Maria Musterfrau", "Kurt-Schumacher-Str. 20", "53113", "Bonn", consigneeCountry);
        s.weightGrams = 500;
        s.lengthMm = 200;
        s.widthMm = 150;
        s.heightMm = 100;
        return s;
    }

    // ------------------------------------------------------------ token

    @Test
    void tokenRequestIsAPasswordGrantWithEncodedValues() throws Exception {
        FakeTransport t = new FakeTransport().answer(DhlDeRestClient.TOKEN_PATH, 200, fixture("token.json"));
        assertEquals("test-token-1", client(t).getToken());
        Call c = t.calls.get(0);
        assertEquals("POST", c.method);
        assertEquals("https://api-sandbox.dhl.com/parcel/de/account/auth/ropc/v1/token", c.uri.toString());
        assertEquals("grant_type=password&client_id=test-key&client_secret=test-secret&username=test-user&password=p%26ss%20word", c.body);
    }

    @Test
    void tokenIsCachedUntilTheMargin() throws Exception {
        FakeTransport t = new FakeTransport().answer(DhlDeRestClient.TOKEN_PATH, 200, fixture("token.json"));
        DhlDeRestClient c = client(t);
        c.getToken();
        clock.addAndGet((1800 - 61) * 1000L);
        c.getToken();
        assertEquals(1, t.callsTo(DhlDeRestClient.TOKEN_PATH).size());
        clock.addAndGet(2000L);
        c.getToken();
        assertEquals(2, t.callsTo(DhlDeRestClient.TOKEN_PATH).size());
    }

    @Test
    void tokenErrorShowsTheDescription() throws Exception {
        FakeTransport t = new FakeTransport().answer(DhlDeRestClient.TOKEN_PATH, 401, fixture("token_error.json"));
        DhlDeApiException e = assertThrows(DhlDeApiException.class, () -> client(t).getToken());
        assertEquals(401, e.getStatus());
        assertTrue(e.getMessage().contains("invalid_grant"));
        assertTrue(e.getMessage().contains("Invalid username or password"));
    }

    @Test
    void missingCredentialsFailBeforeTheNetwork() {
        FakeTransport t = new FakeTransport();
        DhlDeRestClient c = new DhlDeRestClient(new DhlDeRestClient.Config(null, "k", "s", "", "", 0), t, clock::get);
        assertThrows(DhlDeApiException.class, c::getToken);
        assertTrue(t.calls.isEmpty());
    }

    @Test
    void callSendsKeyAndBearerAndRetriesOnceOn401() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer(DhlDeRestClient.TOKEN_PATH, 200, fixture("token.json"))
                .answer("/orders", 401, "{}")
                .answer("/orders", 200, fixture("order_response.json"));
        client(t).call("POST", DhlDeRestClient.SHIPPING_PATH + "/orders", null, json("order_request_paket.json"));
        assertEquals(2, t.callsTo("/orders").size());
        assertEquals(2, t.callsTo(DhlDeRestClient.TOKEN_PATH).size(), "a new token after the 401");
        Call c = t.callsTo("/orders").get(1);
        assertEquals("Bearer test-token-1", c.headers.get("Authorization"));
        assertEquals("test-key", c.headers.get("dhl-api-key"));
        assertEquals("application/json", c.headers.get("Content-Type"));
    }

    @Test
    void validationErrorGivesTheMessages() throws Exception {
        FakeTransport t = new FakeTransport().answer(DhlDeRestClient.TOKEN_PATH, 200, fixture("token.json"))
                .answer("/orders", 400, fixture("order_error_response.json"));
        DhlDeApiException e = assertThrows(DhlDeApiException.class,
                () -> client(t).call("POST", DhlDeRestClient.SHIPPING_PATH + "/orders", null, json("order_request_paket.json")));
        assertEquals(400, e.getStatus());
        assertTrue(e.getMessage().contains("shipments[0].consignee.postalCode Postal code is invalid"));
    }

    @Test
    void trackingCallUsesOnlyTheApiKey() throws Exception {
        FakeTransport t = new FakeTransport().answer("/track/shipments", 200, fixture("track_response.json"));
        Map<String, String> q = new LinkedHashMap<>();
        q.put("trackingNumber", "340434310428091700");
        q.put("service", "parcel-de");
        JsonNode r = client(t).callWithKey("GET", "/track/shipments", q);
        assertEquals("https://api-sandbox.dhl.com/track/shipments?trackingNumber=340434310428091700&service=parcel-de", t.calls.get(0).uri.toString());
        assertEquals("test-key", t.calls.get(0).headers.get("DHL-API-Key"));
        assertNull(t.calls.get(0).headers.get("Authorization"));
        assertEquals("The shipment is on its way.", DhlDeMapper.trackStatus(r));
        List<Map<String, Object>> events = DhlDeMapper.parseTrack(r);
        assertEquals(2, events.size());
        assertEquals("Bonn", events.get(0).get("location"));
    }

    // ------------------------------------------------------------ mapping

    @Test
    void orderRequestMatchesTheOpenApiExampleForDhlPaket() throws Exception {
        JsonNode expected = json("order_request_paket.json");
        ShipSpec s = spec("V01PAK", "DE");
        s.billingNumber = "33333333330102";
        JsonNode actual = DhlDeMapper.orderRequest(s);
        JsonNode e = expected.path("shipments").path(0);
        JsonNode a = actual.path("shipments").path(0);
        assertEquals(expected.path("profile").asText(), actual.path("profile").asText());
        assertEquals(e.path("product").asText(), a.path("product").asText());
        assertEquals(e.path("billingNumber").asText(), a.path("billingNumber").asText());
        assertEquals(e.path("refNo").asText(), a.path("refNo").asText());
        assertEquals(e.path("details").path("dim"), a.path("details").path("dim"));
        assertEquals(e.path("details").path("weight"), a.path("details").path("weight"));
        assertEquals("DEU", a.path("consignee").path("country").asText());
        assertEquals("DEU", a.path("shipper").path("country").asText());
        assertEquals(e.path("consignee").path("addressStreet").asText(), a.path("consignee").path("addressStreet").asText());
    }

    @Test
    void orderRequestWithCustomsMatchesTheOpenApiExampleShape() throws Exception {
        ShipSpec s = spec("V53WPAK", "GB");
        s.billingNumber = "33333333335301";
        s.customs = true;
        CustomsLine l = new CustomsLine();
        l.description = "Red T-Shirt";
        l.quantity = 1;
        l.hsCode = "61099090";
        l.originCountryCode = "FR";
        l.value = new BigDecimal("10.00");
        l.weightGrams = 400;
        s.customsLines.add(l);
        JsonNode a = DhlDeMapper.orderRequest(s).path("shipments").path(0).path("customs");
        JsonNode e = json("order_request_customs.json").path("shipments").path(0).path("customs");
        assertEquals(e.path("exportType").asText(), a.path("exportType").asText());
        assertEquals(e.path("postalCharges").path("currency").asText(), a.path("postalCharges").path("currency").asText());
        JsonNode ei = e.path("items").path(0);
        JsonNode ai = a.path("items").path(0);
        assertEquals(ei.path("itemDescription").asText(), ai.path("itemDescription").asText());
        assertEquals(ei.path("hsCode").asText(), ai.path("hsCode").asText());
        assertEquals("FRA", ai.path("countryOfOrigin").asText());
        assertEquals(ei.path("itemWeight"), ai.path("itemWeight"));
        assertEquals(10.0, ai.path("itemValue").path("value").asDouble(), 0.001);
    }

    @Test
    void countryCodesBecomeAlpha3() {
        assertEquals("DEU", DhlDeMapper.alpha3("DE"));
        assertEquals("GBR", DhlDeMapper.alpha3("gb"));
        assertEquals("USA", DhlDeMapper.alpha3("US"));
        assertEquals("XX1", DhlDeMapper.alpha3("XX1"));
    }

    @Test
    void billingNumberFollowsTheProcedureOfTheProduct() {
        assertEquals("33333333330102", DhlDeMapper.billingNumberFor("33333333330102", "V01PAK"));
        assertEquals("33333333335302", DhlDeMapper.billingNumberFor("33333333330102", "V53WPAK"));
        assertEquals("33333333336202", DhlDeMapper.billingNumberFor("33333333330102", "V62KP"));
        assertEquals("short", DhlDeMapper.billingNumberFor("short", "V53WPAK"));
        assertEquals("01", DhlDeMapper.procedure("V01PAK"));
    }

    @Test
    void unitsToGramAndMillimetre() {
        assertEquals(1235, DhlDeMapper.toGrams(new BigDecimal("1.2341")));
        assertEquals(305, DhlDeMapper.toMm(new BigDecimal("30.5")));
    }

    @Test
    void successAnswerGivesShipmentNumberRoutingCodeAndLabel() throws Exception {
        List<ItemResult> items = DhlDeMapper.parseItems(json("order_response.json"));
        assertEquals(1, items.size());
        ItemResult r = items.get(0);
        assertTrue(r.ok());
        assertEquals("340434310428091700", r.shipmentNo);
        assertEquals("40327653113+99000943058020", r.routingCode);
        assertEquals("PDF", r.labelFormat);
        assertTrue(r.labelUrl.contains("/labels?token="));
        assertTrue(new String(r.label, StandardCharsets.ISO_8859_1).startsWith("%PDF"));
    }

    @Test
    void errorItemIsNotOkAndHasTheMessages() throws Exception {
        ItemResult r = DhlDeMapper.parseItems(json("order_error_response.json")).get(0);
        assertFalse(r.ok());
        assertEquals(400, r.status);
        assertEquals("Invalid request", r.statusText);
        assertEquals("Error shipments[0].consignee.postalCode Postal code is invalid", r.messages.get(0));
        assertNull(r.label);
    }

    @Test
    void deleteAnswerIsOk() throws Exception {
        ItemResult r = DhlDeMapper.parseItems(json("delete_response.json")).get(0);
        assertTrue(r.ok());
        assertEquals("0034043333301020028792443", r.shipmentNo);
    }

    @Test
    void deleteIsADeleteWithProfileAndShipmentInTheQuery() throws Exception {
        FakeTransport t = new FakeTransport().answer(DhlDeRestClient.TOKEN_PATH, 200, fixture("token.json"))
                .answer("/orders", 200, fixture("delete_response.json"));
        Map<String, String> q = new LinkedHashMap<>();
        q.put("profile", "STANDARD_GRUPPENPROFIL");
        q.put("shipment", "0034043333301020028792443");
        client(t).call("DELETE", DhlDeRestClient.SHIPPING_PATH + "/orders", q, null);
        Call c = t.callsTo("/orders").get(0);
        assertEquals("DELETE", c.method);
        assertEquals("https://api-sandbox.dhl.com/parcel/de/shipping/v2/orders?profile=STANDARD_GRUPPENPROFIL&shipment=0034043333301020028792443", c.uri.toString());
    }

    @Test
    void customsRuleUsesTheEuSet() {
        assertFalse(DhlDeServices.needsCustoms("DE", "AT"));
        assertTrue(DhlDeServices.needsCustoms("DE", "CH"));
        assertTrue(DhlDeServices.needsCustoms("DE", "GB"));
    }

    @Test
    void productFollowsTheDestination() {
        assertEquals("V01PAK", DhlDeServices.chooseProduct("V01PAK", true, "V01PAK", "V53WPAK"));
        assertEquals("V53WPAK", DhlDeServices.chooseProduct("V01PAK", false, "V01PAK", "V53WPAK"));
        assertEquals("V01PAK", DhlDeServices.chooseProduct("V53WPAK", true, "V01PAK", "V53WPAK"));
        assertEquals("V53WPAK", DhlDeServices.chooseProduct("V53WPAK", false, "V01PAK", "V53WPAK"));
        assertEquals("V54EPAK", DhlDeServices.chooseProduct("", false, "V01PAK", "V54EPAK"));
        assertEquals("V62KP", DhlDeServices.chooseProduct("V62KP", true, "V01PAK", "V53WPAK"));
    }

    @Test
    void tokenCacheEvictsExpiredEntriesAndTheirLocks() throws Exception {
        ThirdPartyHttp.TokenCache cache = new ThirdPartyHttp.TokenCache();
        assertEquals("t1", cache.get("k1", clock::get, () -> new ThirdPartyHttp.Token("t1", clock.get() + 1000)));
        assertEquals("t1", cache.get("k1", clock::get, () -> new ThirdPartyHttp.Token("other", clock.get() + 1000)));
        clock.addAndGet(2000);
        assertEquals("t2", cache.get("k2", clock::get, () -> new ThirdPartyHttp.Token("t2", clock.get() + 1000)));
        assertEquals(1, cache.size());
        assertEquals(1, cache.lockCount());
    }
}
