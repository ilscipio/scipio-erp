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

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.math.BigDecimal;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

import com.fasterxml.jackson.databind.JsonNode;

import org.ofbiz.shipment.thirdparty.dhl.DhlRestClient.DhlApiException;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp;
import org.ofbiz.shipment.thirdparty.ThirdPartyHttp.HttpResult;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.Addr;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.CustomsLine;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.Pkg;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.ShipResult;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.ShipSpec;

/**
 * DHL Express (MyDHL API) client and mapper. All JSON comes from recorded fixtures (built from the examples of the
 * MyDHL OpenAPI file). No test makes a live call.
 */
public class DhlRestTest {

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

    /** Fake transport: one fixed answer, all calls recorded. */
    private static final class FakeTransport implements ThirdPartyHttp.Transport {
        final List<Call> calls = new ArrayList<>();
        final int status;
        final String body;
        FakeTransport(int status, String body) {
            this.status = status;
            this.body = body;
        }
        @Override
        public HttpResult send(String method, URI uri, Map<String, String> headers, String body, int timeoutSeconds) {
            calls.add(new Call(method, uri, new LinkedHashMap<>(headers), body));
            return new HttpResult(status, this.body);
        }
    }

    private static String fixture(String name) throws IOException {
        Path dir = Path.of("").toAbsolutePath();
        while (dir != null) {
            Path f = dir.resolve("applications/product/test/org/ofbiz/shipment/thirdparty/dhl/fixtures").resolve(name);
            if (Files.exists(f)) {
                return Files.readString(f, StandardCharsets.UTF_8);
            }
            Path g = dir.resolve("test/org/ofbiz/shipment/thirdparty/dhl/fixtures").resolve(name);
            if (Files.exists(g)) {
                return Files.readString(g, StandardCharsets.UTF_8);
            }
            dir = dir.getParent();
        }
        throw new IOException("fixture not found: " + name);
    }

    private static JsonNode json(String name) throws IOException {
        return DhlRestClient.JSON.readTree(fixture(name));
    }

    private static DhlRestClient client(FakeTransport t) {
        return new DhlRestClient(new DhlRestClient.Config("https://express.api.dhl.com/mydhlapi/test/", "test-key", "test-secret", "123456789", 30), t);
    }

    private static Addr addr(String name, String street, String city, String zip, String country) {
        Addr a = new Addr();
        a.fullName = name;
        a.companyName = name + " GmbH";
        a.line1 = street;
        a.city = city;
        a.postalCode = zip;
        a.countryCode = country;
        a.phone = "+49123456789";
        return a;
    }

    private static Pkg pkg() {
        Pkg p = new Pkg();
        p.weight = new BigDecimal("2.5");
        p.length = new BigDecimal("30");
        p.width = new BigDecimal("20");
        p.height = new BigDecimal("10");
        p.reference = "00001";
        return p;
    }

    private static ShipSpec spec() {
        ShipSpec s = new ShipSpec();
        s.plannedShipping = ZonedDateTime.of(2026, 11, 10, 14, 0, 31, 0, ZoneOffset.ofHours(1));
        s.productCode = "P";
        s.accountNumber = "123456789";
        s.shipper = addr("Sender", "Hauptstr. 1", "Bonn", "53113", "DE");
        s.receiver = addr("Receiver", "Hlavni 2", "Prague", "14800", "CZ");
        s.packages.add(pkg());
        s.description = "Goods";
        s.currencyCode = "EUR";
        s.reference = "S1";
        return s;
    }

    @Test
    void callUsesBasicAuthAndTheBaseUrl() throws Exception {
        FakeTransport t = new FakeTransport(200, fixture("rates_response.json"));
        Map<String, String> q = new LinkedHashMap<>();
        q.put("weight", "2.5");
        q.put("originCityName", "Bad Godesberg");
        client(t).call("GET", "/rates", q, null);
        Call c = t.calls.get(0);
        assertEquals("GET", c.method);
        assertEquals("https://express.api.dhl.com/mydhlapi/test/rates?weight=2.5&originCityName=Bad+Godesberg", c.uri.toString());
        assertEquals("Basic " + Base64.getEncoder().encodeToString("test-key:test-secret".getBytes(StandardCharsets.UTF_8)), c.headers.get("Authorization"));
        assertEquals(36, c.headers.get("Message-Reference").length(), "the API wants 28 to 36 characters");
        assertNull(c.body);
    }

    @Test
    void callWithoutCredentialsFailsBeforeTheNetwork() {
        FakeTransport t = new FakeTransport(200, "{}");
        DhlRestClient c = new DhlRestClient(new DhlRestClient.Config(null, "", "", "1", 0), t);
        DhlApiException e = assertThrows(DhlApiException.class, () -> c.call("GET", "/rates", null, null));
        assertTrue(e.getMessage().contains("not configured"));
        assertTrue(t.calls.isEmpty());
    }

    @Test
    void emptyBaseUrlMeansTheTestHost() {
        assertEquals(DhlRestClient.TEST_URL, new DhlRestClient.Config("", "k", "s", "1", 0).baseUrl);
    }

    @Test
    void errorAnswerGivesStatusTitleAndDetail() throws Exception {
        FakeTransport t = new FakeTransport(422, fixture("error_response.json"));
        DhlApiException e = assertThrows(DhlApiException.class, () -> client(t).call("POST", "/shipments", null, json("ship_response.json")));
        assertEquals(422, e.getStatus());
        assertTrue(e.getMessage().contains("Validation error"));
        assertTrue(e.getMessage().contains("required key [countryCode] not found"));
    }

    @Test
    void rateQueryHasAllRequiredParameters() {
        ShipSpec s = spec();
        Map<String, String> q = DhlRestMapper.rateQuery("123456789", s.shipper, s.receiver, pkg(), s.plannedShipping, true);
        assertEquals("123456789", q.get("accountNumber"));
        assertEquals("DE", q.get("originCountryCode"));
        assertEquals("CZ", q.get("destinationCountryCode"));
        assertEquals("Prague", q.get("destinationCityName"));
        assertEquals("2.5", q.get("weight"));
        assertEquals("2026-11-10", q.get("plannedShippingDate"));
        assertEquals("true", q.get("isCustomsDeclarable"));
        assertEquals("metric", q.get("unitOfMeasurement"));
    }

    @Test
    void ratesTakeTheBillingCurrencyPrice() throws Exception {
        JsonNode rates = json("rates_response.json");
        Map<String, BigDecimal> map = DhlRestMapper.parseRates(rates);
        assertEquals(1, map.size());
        assertEquals(0, new BigDecimal("141.51").compareTo(map.get("N")));
        assertEquals("GBP", DhlRestMapper.rateCurrency(rates, "N"));
        assertEquals("", DhlRestMapper.rateCurrency(rates, "Z"));
    }

    @Test
    void shipRequestHasTheRequiredFields() {
        JsonNode r = DhlRestMapper.shipRequest(spec());
        assertEquals("2026-11-10T14:00:31GMT+01:00", r.path("plannedShippingDateAndTime").asText());
        assertEquals("P", r.path("productCode").asText());
        assertEquals("shipper", r.path("accounts").path(0).path("typeCode").asText());
        assertEquals("123456789", r.path("accounts").path(0).path("number").asText());
        assertFalse(r.path("pickup").path("isRequested").asBoolean(true));
        assertEquals("CZ", r.path("customerDetails").path("receiverDetails").path("postalAddress").path("countryCode").asText());
        assertEquals("Hauptstr. 1", r.path("customerDetails").path("shipperDetails").path("postalAddress").path("addressLine1").asText());
        assertEquals("Receiver GmbH", r.path("customerDetails").path("receiverDetails").path("contactInformation").path("companyName").asText());
        JsonNode c = r.path("content");
        assertEquals(2.5, c.path("packages").path(0).path("weight").asDouble(), 0.0001);
        assertEquals(30, c.path("packages").path(0).path("dimensions").path("length").asInt());
        assertEquals("metric", c.path("unitOfMeasurement").asText());
        assertEquals("DAP", c.path("incoterm").asText());
        assertFalse(c.path("isCustomsDeclarable").asBoolean(true));
        assertTrue(c.path("exportDeclaration").isMissingNode());
        assertEquals("pdf", r.path("outputImageProperties").path("encodingFormat").asText());
    }

    @Test
    void shipRequestForCustomsHasExportLines() {
        ShipSpec s = spec();
        s.customsDeclarable = true;
        s.declaredValue = new BigDecimal("150.00");
        s.invoiceNumber = "S1";
        s.invoiceDate = "2026-11-09";
        CustomsLine l = new CustomsLine();
        l.description = "Red T-Shirt";
        l.unitPrice = new BigDecimal("10");
        l.quantity = 3;
        l.hsCode = "61099090";
        l.originCountryCode = "DE";
        l.netWeight = new BigDecimal("2.4");
        l.grossWeight = new BigDecimal("2.5");
        s.customsLines.add(l);
        JsonNode c = DhlRestMapper.shipRequest(s).path("content");
        assertTrue(c.path("isCustomsDeclarable").asBoolean());
        assertEquals(150.0, c.path("declaredValue").asDouble(), 0.001);
        JsonNode line = c.path("exportDeclaration").path("lineItems").path(0);
        assertEquals(1, line.path("number").asInt());
        assertEquals(3, line.path("quantity").path("value").asInt());
        assertEquals("61099090", line.path("commodityCodes").path(0).path("value").asText());
        assertEquals("DE", line.path("manufacturerCountry").asText());
        assertEquals("S1", c.path("exportDeclaration").path("invoice").path("number").asText());
    }

    @Test
    void shipAnswerGivesTrackingNumbersLabelAndCharge() throws Exception {
        ShipResult r = DhlRestMapper.parseShip(json("ship_response.json"));
        assertEquals("123456790", r.shipmentTrackingNumber);
        assertEquals("PRG200227000256", r.dispatchConfirmationNumber);
        assertEquals(1, r.packages.size());
        assertEquals("JD914600003889482921", r.packages.get(0).trackingNumber);
        assertNotNull(r.label);
        assertTrue(new String(r.label, StandardCharsets.ISO_8859_1).startsWith("%PDF"));
        assertEquals("USD", r.currencyCode);
        assertEquals(0, new BigDecimal("147").compareTo(r.totalCharge));
    }

    @Test
    void trackingAnswerGivesEvents() throws Exception {
        List<Map<String, Object>> events = DhlRestMapper.parseTrack(json("track_response.json"));
        assertEquals(1, events.size());
        assertEquals("PU", events.get(0).get("typeCode"));
        assertEquals("Shipment picked up", events.get(0).get("description"));
        assertEquals("Brisbane-AU", events.get(0).get("location"));
        assertTrue(DhlRestMapper.parseTrack(DhlRestClient.JSON.createObjectNode()).isEmpty());
    }

    @Test
    void cancelPickupIsADeleteWithEncodedNumber() throws Exception {
        FakeTransport t = new FakeTransport(200, "");
        Map<String, String> q = new LinkedHashMap<>();
        q.put("requestorName", "Fred Brent");
        q.put("reason", "Unplanned leave");
        client(t).call("DELETE", "/pickups/" + DhlRestClient.pathSegment("PRG 99/1"), q, null);
        Call c = t.calls.get(0);
        assertEquals("DELETE", c.method);
        assertEquals("https://express.api.dhl.com/mydhlapi/test/pickups/PRG%2099%2F1?requestorName=Fred+Brent&reason=Unplanned+leave", c.uri.toString());
    }

    @Test
    void unitsAndCustomsRule() {
        assertEquals(0, new BigDecimal("1.000").compareTo(DhlServices.toKg(new BigDecimal("1000"), "WT_g")));
        assertEquals(0, new BigDecimal("0.454").compareTo(DhlServices.toKg(BigDecimal.ONE, "WT_lb")));
        assertEquals(0, new BigDecimal("2.5").compareTo(DhlServices.toKg(new BigDecimal("2.5"), null)));
        assertEquals(0, new BigDecimal("25.4").compareTo(DhlServices.toCm(BigDecimal.TEN, "LEN_in")));
        assertEquals(0, new BigDecimal("3.0").compareTo(DhlServices.toCm(new BigDecimal("30"), "LEN_mm")));
        assertFalse(DhlServices.needsCustoms("DE", "FR"));
        assertFalse(DhlServices.needsCustoms("DE", "DE"));
        assertTrue(DhlServices.needsCustoms("DE", "GB"));
        assertTrue(DhlServices.needsCustoms("DE", "US"));
    }

    @Test
    void oldAirborneCodesMapToMyDhlProductCodes() {
        assertEquals("P", DhlServices.productCode("IE"));
        assertEquals("M", DhlServices.productCode("E 10.30 AM"));
        assertEquals("H", DhlServices.productCode("G"));
        assertEquals("P", DhlServices.productCode("P"));
        assertEquals("N", DhlServices.productCode(" N "));
        assertNull(DhlServices.productCode(null));
    }

    @Test
    void oldConnectUrlGivesTheHost() {
        assertEquals(DhlRestClient.TEST_URL, DhlServices.baseUrlFromLegacy("https://eCommerce.airborne.com/ApiLandingTest.asp"));
        assertEquals(DhlRestClient.PRODUCTION_URL, DhlServices.baseUrlFromLegacy("https://eCommerce.airborne.com/ApiLanding.asp"));
    }

    @Test
    void labelMarkerReferenceIsStableAndShort() {
        String r = org.ofbiz.shipment.thirdparty.LabelMarker.reference("10000", "00001");
        assertEquals("SCP-10000-00001", r);
        assertEquals(r, org.ofbiz.shipment.thirdparty.LabelMarker.reference("10000", "00001"));
        assertEquals(35, org.ofbiz.shipment.thirdparty.LabelMarker.reference("1234567890123456789012345", "1234567890123").length());
        assertTrue(org.ofbiz.shipment.thirdparty.LabelMarker.isDefiniteRejection(400));
        assertTrue(org.ofbiz.shipment.thirdparty.LabelMarker.isDefiniteRejection(422));
        assertFalse(org.ofbiz.shipment.thirdparty.LabelMarker.isDefiniteRejection(500));
        assertFalse(org.ofbiz.shipment.thirdparty.LabelMarker.isDefiniteRejection(-1));
        assertFalse(org.ofbiz.shipment.thirdparty.LabelMarker.isDefiniteRejection(408));
    }

    @Test
    void labelViewerContentTypeFollowsTheBytes() {
        assertEquals("application/pdf", org.ofbiz.shipment.shipment.ShipmentEvents.labelContentType("%PDF-1.4".getBytes(StandardCharsets.ISO_8859_1)));
        assertEquals("image/png", org.ofbiz.shipment.shipment.ShipmentEvents.labelContentType(new byte[] {(byte) 0x89, 'P', 'N', 'G', 1}));
        assertEquals("image/gif", org.ofbiz.shipment.shipment.ShipmentEvents.labelContentType("GIF89a".getBytes(StandardCharsets.ISO_8859_1)));
        assertEquals("text/plain", org.ofbiz.shipment.shipment.ShipmentEvents.labelContentType("^XA^FO10".getBytes(StandardCharsets.ISO_8859_1)));
        assertEquals("application/octet-stream", org.ofbiz.shipment.shipment.ShipmentEvents.labelContentType(new byte[] {1, 2, 3, 4}));
    }
}
