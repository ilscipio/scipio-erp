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

import static org.junit.jupiter.api.Assertions.*;

import java.io.IOException;
import java.math.BigDecimal;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicLong;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import com.fasterxml.jackson.databind.JsonNode;

import org.ofbiz.shipment.thirdparty.ups.UpsRestClient.HttpResult;
import org.ofbiz.shipment.thirdparty.ups.UpsRestClient.UpsApiException;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.Addr;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.Pkg;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.ShipResult;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.ShipSpec;

/**
 * UPS REST integration: token client, request mapping and response mapping. All JSON comes from recorded fixtures
 * (built from the UPS OpenAPI examples). No test makes a live call.
 */
public class UpsRestTest {

    /** One recorded request of the fake transport. */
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

    /** Fake transport: answers by URL path from a queue of responses. */
    private static final class FakeTransport implements UpsRestClient.Transport {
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

        List<Call> callsTo(String pathPart) {
            List<Call> out = new ArrayList<>();
            for (Call c : calls) {
                if (c.uri.toString().contains(pathPart)) {
                    out.add(c);
                }
            }
            return out;
        }
    }

    private static String fixture(String name) throws IOException {
        Path dir = Path.of("").toAbsolutePath();
        while (dir != null) {
            Path f = dir.resolve("applications/product/test/org/ofbiz/shipment/thirdparty/ups/fixtures").resolve(name);
            if (Files.exists(f)) {
                return Files.readString(f, StandardCharsets.UTF_8);
            }
            Path g = dir.resolve("test/org/ofbiz/shipment/thirdparty/ups/fixtures").resolve(name);
            if (Files.exists(g)) {
                return Files.readString(g, StandardCharsets.UTF_8);
            }
            dir = dir.getParent();
        }
        throw new IOException("fixture not found: " + name);
    }

    private static JsonNode json(String name) throws IOException {
        return UpsRestClient.JSON.readTree(fixture(name));
    }

    private final AtomicLong clock = new AtomicLong(1_000_000L);

    private UpsRestClient client(FakeTransport t) {
        UpsRestClient.Config cfg = new UpsRestClient.Config("https://wwwcie.ups.com/", "v2409", "test-id", "test-secret", "A1B2C3", 30);
        return new UpsRestClient(cfg, t, clock::get);
    }

    @BeforeEach
    void clean() {
        UpsRestClient.clearTokenCache();
    }

    // ------------------------------------------------------------ token

    @Test
    void tokenRequestUsesBasicAuthAndClientCredentials() throws Exception {
        FakeTransport t = new FakeTransport().answer("/security/v1/oauth/token", 200, fixture("token.json"));
        assertEquals("tok-abc-123", client(t).getToken());
        Call c = t.calls.get(0);
        assertEquals("POST", c.method);
        assertEquals("https://wwwcie.ups.com/security/v1/oauth/token", c.uri.toString());
        assertEquals("Basic " + Base64.getEncoder().encodeToString("test-id:test-secret".getBytes(StandardCharsets.UTF_8)), c.headers.get("Authorization"));
        assertEquals("grant_type=client_credentials", c.body);
        assertEquals("application/x-www-form-urlencoded", c.headers.get("Content-Type"));
        assertEquals("A1B2C3", c.headers.get("x-merchant-id"));
    }

    @Test
    void tokenIsCachedAndRefreshedBeforeExpiry() throws Exception {
        FakeTransport t = new FakeTransport().answer("/security/v1/oauth/token", 200, fixture("token.json"));
        UpsRestClient c = client(t);
        c.getToken();
        clock.addAndGet(14_000_000L); // 14000 s: still valid (expires_in 14399, margin 60)
        c.getToken();
        assertEquals(1, t.callsTo("/oauth/token").size());
        clock.addAndGet(340_000L); // 14340 s: inside the 60 s margin before the expiry
        c.getToken();
        assertEquals(2, t.callsTo("/oauth/token").size());
    }

    @Test
    void tokenErrorGivesClearMessageAndNoCache() throws Exception {
        FakeTransport t = new FakeTransport().answer("/security/v1/oauth/token", 401, fixture("token_error.json"));
        UpsApiException e = assertThrows(UpsApiException.class, () -> client(t).getToken());
        assertTrue(e.getMessage().contains("10400"), e.getMessage());
        assertEquals(401, e.getStatus());
    }

    @Test
    void missingClientCredentialsFailWithoutHttpCall() {
        FakeTransport t = new FakeTransport();
        UpsRestClient c = new UpsRestClient(new UpsRestClient.Config("", "", "", "", "", 0), t, clock::get);
        UpsApiException e = assertThrows(UpsApiException.class, c::getToken);
        assertTrue(e.getMessage().contains("not configured"));
        assertTrue(t.calls.isEmpty());
    }

    @Test
    void apiCallSendsBearerAndRetriesOnceOn401() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/shipments/v2409/void/cancel/1Z2220060292353829", 401, fixture("token_error.json"))
                .answer("/api/shipments/v2409/void/cancel/1Z2220060292353829", 200, fixture("void_response.json"));
        JsonNode r = client(t).call("DELETE", "/shipments/v2409/void/cancel/1Z2220060292353829", null, null);
        assertTrue(UpsRestMapper.voidSucceeded(r));
        assertEquals(2, t.callsTo("/oauth/token").size()); // new token after the 401
        Call api = t.callsTo("/api/shipments").get(0);
        assertEquals("DELETE", api.method);
        assertEquals("Bearer tok-abc-123", api.headers.get("Authorization"));
        assertNotNull(api.headers.get("transId"));
        assertEquals("https://wwwcie.ups.com/api/shipments/v2409/void/cancel/1Z2220060292353829", api.uri.toString());
    }

    // ------------------------------------------------------------ rate

    private static Addr addr(String city, String state, String zip, String country) {
        Addr a = new Addr();
        a.name = "Name";
        a.line("1 Main St");
        a.city = city;
        a.state = state;
        a.postalCode = zip;
        a.countryCode = country;
        return a;
    }

    @Test
    void rateRequestMapsAddressesPackagesAndService() {
        Pkg p = new Pkg();
        p.weight = new java.math.BigDecimal("2.5");
        Addr shipTo = new Addr();
        shipTo.postalCode = "30005";
        shipTo.countryCode = "US";
        shipTo.residential = true;
        JsonNode r = UpsRestMapper.rateRequest("A1B2C3", "01", "03", "03", addr("Timonium", "MD", "21093", "US"), shipTo, null, List.of(p), false);
        JsonNode sh = r.path("RateRequest").path("Shipment");
        assertEquals("A1B2C3", sh.path("Shipper").path("ShipperNumber").asText());
        assertEquals("21093", sh.path("Shipper").path("Address").path("PostalCode").asText());
        assertEquals("MD", sh.path("Shipper").path("Address").path("StateProvinceCode").asText());
        assertEquals("30005", sh.path("ShipTo").path("Address").path("PostalCode").asText());
        assertEquals(" ", sh.path("ShipTo").path("Address").path("AddressLine").get(0).asText()); // blank line: no street
        assertEquals("Y", sh.path("ShipTo").path("Address").path("ResidentialAddressIndicator").asText());
        assertEquals("03", sh.path("Service").path("Code").asText());
        assertEquals("01", r.path("RateRequest").path("PickupType").path("Code").asText());
        assertEquals("03", r.path("RateRequest").path("CustomerClassification").path("Code").asText());
        assertEquals("02", sh.path("Package").get(0).path("PackagingType").path("Code").asText());
        assertEquals("2.5", sh.path("Package").get(0).path("PackageWeight").path("Weight").asText());
        assertEquals("LBS", sh.path("Package").get(0).path("PackageWeight").path("UnitOfMeasurement").path("Code").asText());
        assertEquals("1", sh.path("NumOfPieces").asText());
        assertTrue(sh.path("ShipmentRatingOptions").isMissingNode());
    }

    @Test
    void rateResponseGivesServiceCodeMapWithTotalOrNegotiated() throws Exception {
        Map<String, BigDecimal> total = UpsRestMapper.parseRates(json("rate_shop_response.json"), false);
        assertEquals(new BigDecimal("12.45"), total.get("03"));
        assertEquals(new BigDecimal("31.20"), total.get("02"));
        assertEquals("03", total.keySet().iterator().next()); // order kept: first rate is the first entry
        Map<String, BigDecimal> negotiated = UpsRestMapper.parseRates(json("rate_shop_response.json"), true);
        assertEquals(new BigDecimal("9.80"), negotiated.get("03"));
        assertEquals(new BigDecimal("31.20"), negotiated.get("02")); // no negotiated charge: total charge
    }

    @Test
    void rateResponseWithSingleObjectIsAccepted() throws Exception {
        Map<String, BigDecimal> m = UpsRestMapper.parseRates(json("rate_single_response.json"), false);
        assertEquals(1, m.size());
        assertEquals(new BigDecimal("8.10"), m.get("03"));
    }

    @Test
    void rateCallEndToEndOnFakeTransport() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/rating/v2409/Shop", 200, fixture("rate_shop_response.json"));
        Pkg p = new Pkg();
        p.weight = BigDecimal.ONE;
        JsonNode req = UpsRestMapper.rateRequest("A1B2C3", "01", null, null, addr("A", "MD", "21093", "US"), addr("B", "GA", "30005", "US"), null, List.of(p), true);
        JsonNode res = client(t).call("POST", "/rating/v2409/Shop", null, req);
        assertEquals(2, UpsRestMapper.parseRates(res, true).size());
        Call api = t.callsTo("/api/rating").get(0);
        assertEquals("application/json", api.headers.get("Content-Type"));
        assertEquals("Y", UpsRestClient.JSON.readTree(api.body).path("RateRequest").path("Shipment").path("ShipmentRatingOptions").path("NegotiatedRatesIndicator").asText());
    }

    @Test
    void rateErrorBodyBecomesMessage() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/rating", 400, fixture("rate_error_response.json"));
        UpsApiException e = assertThrows(UpsApiException.class, () -> client(t).call("POST", "/rating/v2409/Rate", null, UpsRestClient.JSON.createObjectNode()));
        assertTrue(e.getMessage().contains("111210"), e.getMessage());
        assertEquals(400, e.getStatus());
    }

    // ------------------------------------------------------------ ship (label)

    private static ShipSpec shipSpec() {
        ShipSpec s = new ShipSpec();
        s.description = "Goods for Shipment 10000";
        s.shipperNumber = "A1B2C3";
        s.billAccountNumber = "A1B2C3";
        s.serviceCode = "03";
        s.currencyCode = "USD";
        s.shipper = addr("Timonium", "MD", "21093", "US");
        s.shipper.phone = "1115554758";
        s.shipTo = addr("Alpharetta", "GA", "30005", "US");
        s.shipTo.residential = true;
        s.shipFrom = s.shipper;
        Pkg p = new Pkg();
        p.weight = new BigDecimal("5");
        p.length = new BigDecimal("10");
        p.width = new BigDecimal("9");
        p.height = new BigDecimal("8");
        p.referenceValue = "00001";
        p.currencyCode = "USD";
        p.insuredValue = new BigDecimal("100");
        p.codFundsCode = "0";
        p.codAmount = new BigDecimal("49.90");
        s.packages.add(p);
        return s;
    }

    @Test
    void shipRequestMapsOneCallForShipmentAndLabel() {
        JsonNode r = UpsRestMapper.shipRequest(shipSpec());
        JsonNode sr = r.path("ShipmentRequest");
        assertEquals("nonvalidate", sr.path("Request").path("RequestOption").asText());
        JsonNode sh = sr.path("Shipment");
        assertEquals("A1B2C3", sh.path("Shipper").path("ShipperNumber").asText());
        assertEquals("1115554758", sh.path("Shipper").path("Phone").path("Number").asText());
        assertEquals("1 Main St", sh.path("ShipTo").path("Address").path("AddressLine").get(0).asText());
        assertEquals("Y", sh.path("ShipTo").path("Address").path("ResidentialAddressIndicator").asText());
        assertTrue(sh.path("ShipTo").path("Residential").isMissingNode());
        assertEquals("01", sh.path("PaymentInformation").path("ShipmentCharge").path("Type").asText());
        assertEquals("A1B2C3", sh.path("PaymentInformation").path("ShipmentCharge").path("BillShipper").path("AccountNumber").asText());
        assertEquals("03", sh.path("Service").path("Code").asText());
        JsonNode pk = sh.path("Package").get(0);
        assertEquals("02", pk.path("Packaging").path("Code").asText());
        assertEquals("5.0", pk.path("PackageWeight").path("Weight").asText());
        assertEquals("10", pk.path("Dimensions").path("Length").asText());
        assertEquals("MK", pk.path("ReferenceNumber").get(0).path("Code").asText());
        assertEquals("100.00", pk.path("PackageServiceOptions").path("DeclaredValue").path("MonetaryValue").asText());
        assertEquals("49.90", pk.path("PackageServiceOptions").path("COD").path("CODAmount").path("MonetaryValue").asText());
        assertEquals("GIF", sr.path("LabelSpecification").path("LabelImageFormat").path("Code").asText());
    }

    @Test
    void shipRequestThirdPartyPayer() {
        ShipSpec s = shipSpec();
        s.billAccountNumber = "THIRD1";
        s.thirdPartyPostalCode = "10001";
        s.thirdPartyCountryCode = "US";
        JsonNode charge = UpsRestMapper.shipRequest(s).path("ShipmentRequest").path("Shipment").path("PaymentInformation").path("ShipmentCharge");
        JsonNode third = charge.path("BillThirdParty").path("BillThirdPartyShipper");
        assertEquals("THIRD1", third.path("AccountNumber").asText());
        assertEquals("10001", third.path("ThirdParty").path("Address").path("PostalCode").asText());
        assertTrue(charge.path("BillShipper").isMissingNode());
    }

    @Test
    void shipRequestInternationalInvoice() {
        ShipSpec s = shipSpec();
        s.serviceCode = "07";
        s.international = true;
        s.invoiceDate = "20241001";
        UpsRestMapper.InvoiceLine l = new UpsRestMapper.InvoiceLine();
        l.quantity = 3;
        l.unitValue = new BigDecimal("12.5");
        s.invoiceLines.add(l);
        JsonNode forms = UpsRestMapper.shipRequest(s).path("ShipmentRequest").path("Shipment").path("ShipmentServiceOptions").path("InternationalForms");
        assertEquals("01", forms.path("FormType").get(0).asText());
        assertEquals("3", forms.path("Product").get(0).path("Unit").path("Number").asText());
        assertEquals("12.50", forms.path("Product").get(0).path("Unit").path("Value").asText());
        assertEquals("SALE", forms.path("ReasonForExport").asText());
        assertTrue(UpsRestMapper.shipRequest(s).path("ShipmentRequest").path("Shipment").path("Package").get(0).path("ReferenceNumber").isMissingNode());
    }

    @Test
    void shipResponseGivesChargesTrackingAndLabel() throws Exception {
        ShipResult r = UpsRestMapper.parseShip(json("ship_response.json"));
        assertEquals("1Z2220060292353829", r.shipmentIdentificationNumber);
        assertEquals(new BigDecimal("11.50"), r.transportationCharge);
        assertEquals(new BigDecimal("2.00"), r.serviceOptionsCharge);
        assertEquals(new BigDecimal("13.50"), r.totalCharge);
        assertEquals("USD", r.currencyCode);
        assertEquals(new BigDecimal("5.0"), r.billingWeight);
        assertEquals("LBS", r.billingWeightUnit);
        assertEquals(1, r.packages.size());
        UpsRestMapper.PackageResult pr = r.packages.get(0);
        assertEquals("1Z2220060292353829", pr.trackingNumber);
        assertEquals("GIF", pr.labelFormat);
        assertEquals("GIF89a", new String(pr.labelImage, 0, 6, StandardCharsets.US_ASCII));
        assertEquals("<HTML>label</HTML>", pr.labelHtml);
        assertEquals(new BigDecimal("2.00"), pr.serviceOptionsCharge);
    }

    @Test
    void shipCallEndToEndOnFakeTransport() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/shipments/v2409/ship", 200, fixture("ship_response.json"));
        JsonNode res = client(t).call("POST", "/shipments/v2409/ship", null, UpsRestMapper.shipRequest(shipSpec()));
        assertEquals("1Z2220060292353829", UpsRestMapper.parseShip(res).shipmentIdentificationNumber);
        assertEquals(1, t.callsTo("/api/shipments/v2409/ship").size());
    }

    // ------------------------------------------------------------ void, track, address validation

    @Test
    void voidResponse() throws Exception {
        JsonNode ok = json("void_response.json");
        assertTrue(UpsRestMapper.voidSucceeded(ok));
        assertEquals("1 Voided", UpsRestMapper.voidStatusDescription(ok));
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/shipments/v2409/void", 400, fixture("void_error_response.json"));
        UpsApiException e = assertThrows(UpsApiException.class, () -> client(t).call("DELETE", "/shipments/v2409/void/cancel/X", null, null));
        assertTrue(e.getMessage().contains("190102"));
    }

    @Test
    void trackResponseGivesActivities() throws Exception {
        List<Map<String, String>> a = UpsRestMapper.parseTrack(json("track_response.json"));
        assertEquals(2, a.size());
        assertEquals("1Z2220060292353829", a.get(0).get("trackingNumber"));
        assertEquals("Delivered", a.get(0).get("status"));
        assertEquals("20240312", a.get(0).get("date"));
        assertEquals("Atlanta", a.get(0).get("city"));
        assertEquals("GA", a.get(0).get("state"));
        assertEquals("Out For Delivery Today", a.get(1).get("status"));
    }

    @Test
    void trackCallUsesGetWithLocaleQuery() throws Exception {
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/track/v1/details/1Z2220060292353829", 200, fixture("track_response.json"));
        Map<String, String> q = new LinkedHashMap<>();
        q.put("locale", "en_US");
        client(t).call("GET", "/track/v1/details/1Z2220060292353829", q, null);
        Call api = t.callsTo("/api/track").get(0);
        assertEquals("GET", api.method);
        assertTrue(api.uri.toString().endsWith("/api/track/v1/details/1Z2220060292353829?locale=en_US"), api.uri.toString());
        assertNull(api.body);
    }

    @Test
    void addressRequestAndResponse() throws Exception {
        JsonNode r = UpsRestMapper.addressRequest("ALISO VIEJO", "CA", "92656-1521", "US");
        JsonNode a = r.path("XAVRequest").path("AddressKeyFormat");
        assertEquals("ALISO VIEJO", a.path("PoliticalDivision2").asText());
        assertEquals("CA", a.path("PoliticalDivision1").asText());
        assertEquals("92656", a.path("PostcodePrimaryLow").asText());
        assertEquals("1521", a.path("PostcodeExtendedLow").asText());
        List<Map<String, String>> m = UpsRestMapper.parseAddressMatches(json("address_response.json"));
        assertEquals(2, m.size());
        assertEquals("1", m.get(0).get("Rank"));
        assertEquals("ALISO VIEJO", m.get(0).get("City"));
        assertEquals("CA", m.get(0).get("StateProvinceCode"));
        assertEquals("92656", m.get(0).get("PostalCodeLowEnd"));
        assertEquals("92653", m.get(1).get("PostalCodeLowEnd"));
    }

    // ------------------------------------------------------------ service level

    @Test
    void stateCodeStripsCountryPrefix() {
        assertEquals("NY", UpsServices.stateCode("USA_NY"));
        assertEquals("CA", UpsServices.stateCode("CA"));
        assertNull(UpsServices.stateCode(null));
    }

    @Test
    void legacyConnectUrlGivesEnvironment() {
        assertEquals("https://wwwcie.ups.com", UpsServices.baseUrlFromLegacy("https://wwwcie.ups.com/ups.app/xml"));
        assertEquals("https://onlinetools.ups.com", UpsServices.baseUrlFromLegacy("https://onlinetools.ups.com/ups.app/xml"));
        assertNull(UpsServices.baseUrlFromLegacy(""));
        assertNull(UpsServices.baseUrlFromLegacy(null));
    }

    @Test
    void pathSegmentIsEncodedAndNullQueryValuesAreSkipped() throws Exception {
        assertEquals("1Z%2FAB%20C", UpsRestClient.pathSegment("1Z/AB C"));
        FakeTransport t = new FakeTransport()
                .answer("/oauth/token", 200, fixture("token.json"))
                .answer("/api/track", 200, fixture("track_response.json"));
        Map<String, String> q = new LinkedHashMap<>();
        q.put("skip", null);
        q.put("locale", "en_US");
        client(t).call("GET", "/track/v1/details/" + UpsRestClient.pathSegment("1Z/9"), q, null);
        assertTrue(t.callsTo("/api/track").get(0).uri.toString().endsWith("/api/track/v1/details/1Z%2F9?locale=en_US"), t.callsTo("/api/track").get(0).uri.toString());
    }
}
