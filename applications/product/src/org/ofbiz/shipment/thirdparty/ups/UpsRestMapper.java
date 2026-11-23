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

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

/**
 * Pure mapping between Scipio values and the JSON of the UPS REST APIs (Rating, Shipping, Tracking,
 * Address Validation). It has no entity access and no network access, so unit tests run without a server.
 */
public final class UpsRestMapper {

    private UpsRestMapper() {
    }

    private static ObjectNode obj() {
        return UpsRestClient.JSON.createObjectNode();
    }

    private static boolean has(String s) {
        return s != null && !s.isBlank();
    }

    // ---------------------------------------------------------------- input types

    /** Party and address of a shipment or rate request. */
    public static final class Addr {
        public String name;
        public String attentionName;
        public String phone;
        public List<String> lines = new ArrayList<>();
        public String city;
        public String state;
        public String postalCode;
        public String countryCode;
        public boolean residential;

        public Addr line(String line) {
            if (has(line)) {
                lines.add(line);
            }
            return this;
        }
    }

    /** One package. */
    public static final class Pkg {
        public String packagingCode = "02";
        public BigDecimal weight;
        public String weightUnit = "LBS";
        public BigDecimal length;
        public BigDecimal width;
        public BigDecimal height;
        public String dimensionUnit = "IN";
        public String referenceValue;
        public BigDecimal insuredValue;
        public String currencyCode;
        public String codFundsCode;
        public BigDecimal codAmount;
    }

    /** One line of an international invoice. */
    public static final class InvoiceLine {
        public String description = "Product Description";
        public int quantity;
        public BigDecimal unitValue;
        public String originCountryCode = "US";
    }

    /** All data of a ship (label) request. */
    public static final class ShipSpec {
        public String description;
        public String shipperNumber;
        public String billAccountNumber;
        public String thirdPartyPostalCode;
        public String thirdPartyCountryCode;
        public String serviceCode;
        public Addr shipper;
        public Addr shipTo;
        public Addr shipFrom;
        public List<Pkg> packages = new ArrayList<>();
        public boolean negotiatedRates = true;
        public boolean international;
        public String invoiceDate;
        public String currencyCode;
        public List<InvoiceLine> invoiceLines = new ArrayList<>();
        public String labelFormat = "GIF";
    }

    // ---------------------------------------------------------------- request builders

    private static ObjectNode address(Addr a, boolean withParty) {
        ObjectNode n = obj();
        if (withParty) {
            n.put("Name", a.name == null ? "" : a.name);
            if (has(a.attentionName)) {
                n.put("AttentionName", a.attentionName);
            }
            if (has(a.phone)) {
                n.putObject("Phone").put("Number", a.phone);
            }
        }
        ObjectNode ad = n.putObject("Address");
        // The Rating API needs an AddressLine. A rate estimate by postal code has no street: send a blank line.
        ArrayNode lines = ad.putArray("AddressLine");
        if (a.lines.isEmpty()) {
            lines.add(" ");
        } else {
            a.lines.stream().limit(3).forEach(lines::add);
        }
        if (has(a.city)) {
            ad.put("City", a.city);
        }
        if (has(a.state)) {
            ad.put("StateProvinceCode", a.state);
        }
        if (has(a.postalCode)) {
            ad.put("PostalCode", a.postalCode);
        }
        if (has(a.countryCode)) {
            ad.put("CountryCode", a.countryCode);
        }
        return n;
    }

    private static String num(BigDecimal v, int scale) {
        return v.setScale(scale, RoundingMode.HALF_UP).toPlainString();
    }

    /** Rating API request body. The request option (Rate or Shop) goes into the URL path, not into the body. */
    public static ObjectNode rateRequest(String shipperNumber, String pickupType, String customerClassification, String serviceCode,
            Addr shipper, Addr shipTo, Addr shipFrom, List<Pkg> packages, boolean negotiatedRates) {
        ObjectNode root = obj();
        ObjectNode rr = root.putObject("RateRequest");
        rr.putObject("Request").putObject("TransactionReference").put("CustomerContext", "Rating and Service");
        if (has(pickupType)) {
            rr.putObject("PickupType").put("Code", pickupType);
        }
        if (has(customerClassification)) {
            rr.putObject("CustomerClassification").put("Code", customerClassification);
        }
        ObjectNode sh = rr.putObject("Shipment");
        ObjectNode shipperNode = address(shipper, true);
        if (has(shipperNumber)) {
            shipperNode.put("ShipperNumber", shipperNumber);
        }
        sh.set("Shipper", shipperNode);
        ObjectNode toNode = address(shipTo, true);
        if (shipTo.residential) {
            ((ObjectNode) toNode.get("Address")).put("ResidentialAddressIndicator", "Y");
        }
        sh.set("ShipTo", toNode);
        if (shipFrom != null) {
            sh.set("ShipFrom", address(shipFrom, true));
        }
        if (has(shipperNumber)) {
            ObjectNode charge = sh.putObject("PaymentDetails").putArray("ShipmentCharge").addObject();
            charge.put("Type", "01");
            charge.putObject("BillShipper").put("AccountNumber", shipperNumber);
        }
        if (has(serviceCode)) {
            sh.putObject("Service").put("Code", serviceCode);
        }
        sh.put("NumOfPieces", String.valueOf(packages.size()));
        if (negotiatedRates && has(shipperNumber)) {
            sh.putObject("ShipmentRatingOptions").put("NegotiatedRatesIndicator", "Y");
        }
        ArrayNode pk = sh.putArray("Package");
        for (Pkg p : packages) {
            ObjectNode pn = pk.addObject();
            pn.putObject("PackagingType").put("Code", p.packagingCode);
            if (p.length != null && p.width != null && p.height != null) {
                ObjectNode d = pn.putObject("Dimensions");
                d.putObject("UnitOfMeasurement").put("Code", p.dimensionUnit);
                d.put("Length", num(p.length, 1));
                d.put("Width", num(p.width, 1));
                d.put("Height", num(p.height, 1));
            }
            ObjectNode w = pn.putObject("PackageWeight");
            w.putObject("UnitOfMeasurement").put("Code", p.weightUnit);
            w.put("Weight", num(p.weight, 1));
        }
        return root;
    }

    /** Shipping API request body (one call makes the shipment and the labels). */
    public static ObjectNode shipRequest(ShipSpec s) {
        ObjectNode root = obj();
        ObjectNode sr = root.putObject("ShipmentRequest");
        ObjectNode req = sr.putObject("Request");
        req.put("RequestOption", "nonvalidate");
        req.putObject("TransactionReference").put("CustomerContext", "Ship");
        ObjectNode sh = sr.putObject("Shipment");
        if (has(s.description)) {
            sh.put("Description", s.description.length() > 50 ? s.description.substring(0, 50) : s.description);
        }
        ObjectNode shipper = address(s.shipper, true);
        shipper.put("ShipperNumber", s.shipperNumber == null ? "" : s.shipperNumber);
        sh.set("Shipper", shipper);
        ObjectNode shipTo = address(s.shipTo, true);
        if (s.shipTo.residential) {
            ((ObjectNode) shipTo.get("Address")).put("ResidentialAddressIndicator", "Y");
        }
        sh.set("ShipTo", shipTo);
        sh.set("ShipFrom", address(s.shipFrom != null ? s.shipFrom : s.shipper, true));
        ObjectNode charge = sh.putObject("PaymentInformation").putObject("ShipmentCharge");
        charge.put("Type", "01");
        if (has(s.thirdPartyPostalCode) && has(s.billAccountNumber)) {
            // account of another party pays: BillThirdParty
            ObjectNode third = charge.putObject("BillThirdParty").putObject("BillThirdPartyShipper");
            third.put("AccountNumber", s.billAccountNumber);
            ObjectNode tp = third.putObject("ThirdParty").putObject("Address");
            tp.put("PostalCode", s.thirdPartyPostalCode);
            tp.put("CountryCode", has(s.thirdPartyCountryCode) ? s.thirdPartyCountryCode : "US");
        } else {
            charge.putObject("BillShipper").put("AccountNumber", has(s.billAccountNumber) ? s.billAccountNumber : s.shipperNumber);
        }
        sh.putObject("Service").put("Code", s.serviceCode);
        if (s.negotiatedRates) {
            sh.putObject("ShipmentRatingOptions").put("NegotiatedRatesIndicator", "Y");
        }
        if (s.international && !s.invoiceLines.isEmpty()) {
            ObjectNode forms = sh.putObject("ShipmentServiceOptions").putObject("InternationalForms");
            forms.putArray("FormType").add("01");
            ArrayNode products = forms.putArray("Product");
            for (InvoiceLine l : s.invoiceLines) {
                ObjectNode p = products.addObject();
                p.put("Description", l.description);
                ObjectNode unit = p.putObject("Unit");
                unit.put("Number", String.valueOf(l.quantity));
                unit.put("Value", l.unitValue == null ? "0" : num(l.unitValue, 2));
                unit.putObject("UnitOfMeasurement").put("Code", "EA");
                p.put("OriginCountryCode", l.originCountryCode);
            }
            if (has(s.invoiceDate)) {
                forms.put("InvoiceDate", s.invoiceDate);
            }
            forms.put("ReasonForExport", "SALE");
            forms.put("CurrencyCode", has(s.currencyCode) ? s.currencyCode : "USD");
        }
        ArrayNode pk = sh.putArray("Package");
        for (Pkg p : s.packages) {
            ObjectNode pn = pk.addObject();
            pn.putObject("Packaging").put("Code", p.packagingCode);
            if (p.length != null && p.width != null && p.height != null) {
                ObjectNode d = pn.putObject("Dimensions");
                d.putObject("UnitOfMeasurement").put("Code", p.dimensionUnit);
                d.put("Length", num(p.length, 0));
                d.put("Width", num(p.width, 0));
                d.put("Height", num(p.height, 0));
            }
            ObjectNode w = pn.putObject("PackageWeight");
            w.putObject("UnitOfMeasurement").put("Code", p.weightUnit);
            w.put("Weight", num(p.weight, 1));
            if (has(p.referenceValue) && !s.international) {
                ObjectNode ref = pn.putArray("ReferenceNumber").addObject();
                ref.put("Code", "MK");
                ref.put("Value", p.referenceValue);
            }
            ObjectNode opts = null;
            if (p.insuredValue != null) {
                opts = pn.putObject("PackageServiceOptions");
                ObjectNode iv = opts.putObject("DeclaredValue");
                iv.put("CurrencyCode", p.currencyCode);
                iv.put("MonetaryValue", num(p.insuredValue, 2));
            }
            if (p.codAmount != null) {
                if (opts == null) {
                    opts = pn.putObject("PackageServiceOptions");
                }
                ObjectNode cod = opts.putObject("COD");
                cod.put("CODFundsCode", p.codFundsCode);
                ObjectNode amount = cod.putObject("CODAmount");
                amount.put("CurrencyCode", p.currencyCode);
                amount.put("MonetaryValue", num(p.codAmount, 2));
            }
        }
        ObjectNode label = sr.putObject("LabelSpecification");
        label.putObject("LabelImageFormat").put("Code", s.labelFormat);
        label.put("HTTPUserAgent", "Mozilla/5.0");
        return root;
    }

    /**
     * Address Validation request. Regional mode (city, state, postal code) replaces the old XML city/state/zip check.
     */
    public static ObjectNode addressRequest(String city, String state, String postalCode, String countryCode) {
        ObjectNode root = obj();
        ObjectNode a = root.putObject("XAVRequest").putObject("AddressKeyFormat");
        if (has(city)) {
            a.put("PoliticalDivision2", city);
        }
        if (has(state)) {
            a.put("PoliticalDivision1", state);
        }
        if (has(postalCode)) {
            String pc = postalCode.trim();
            int dash = pc.indexOf('-');
            a.put("PostcodePrimaryLow", dash > 0 ? pc.substring(0, dash) : pc);
            if (dash > 0) {
                a.put("PostcodeExtendedLow", pc.substring(dash + 1));
            }
        }
        a.put("CountryCode", has(countryCode) ? countryCode : "US");
        return root;
    }

    // ---------------------------------------------------------------- response parsers

    static List<JsonNode> list(JsonNode n) {
        List<JsonNode> out = new ArrayList<>();
        if (n == null || n.isMissingNode() || n.isNull()) {
            return out;
        }
        if (n.isArray()) {
            n.forEach(out::add);
        } else {
            out.add(n);
        }
        return out;
    }

    private static BigDecimal dec(JsonNode n) {
        String t = n == null ? "" : n.asText("");
        if (t.isEmpty()) {
            return null;
        }
        try {
            return new BigDecimal(t);
        } catch (NumberFormatException e) {
            return null;
        }
    }

    /** Map of service code to total charge. Negotiated rates win when preferNegotiated is true and UPS returns them. */
    public static Map<String, BigDecimal> parseRates(JsonNode root, boolean preferNegotiated) {
        Map<String, BigDecimal> rates = new LinkedHashMap<>();
        for (JsonNode rs : list(root.path("RateResponse").path("RatedShipment"))) {
            String code = rs.path("Service").path("Code").asText("");
            BigDecimal total = null;
            if (preferNegotiated) {
                total = dec(rs.path("NegotiatedRateCharges").path("TotalCharge").path("MonetaryValue"));
            }
            if (total == null) {
                total = dec(rs.path("TotalCharges").path("MonetaryValue"));
            }
            if (!code.isEmpty() && total != null) {
                rates.put(code, total);
            }
        }
        return rates;
    }

    /** Result of a ship call. */
    public static final class PackageResult {
        public String trackingNumber;
        public String currencyCode;
        public BigDecimal serviceOptionsCharge;
        public String labelFormat;
        public byte[] labelImage;
        public byte[] labelIntlSignImage;
        public String labelHtml;
    }

    public static final class ShipResult {
        public String shipmentIdentificationNumber;
        public String currencyCode;
        public BigDecimal transportationCharge;
        public BigDecimal serviceOptionsCharge;
        public BigDecimal totalCharge;
        public BigDecimal billingWeight;
        public String billingWeightUnit;
        public String highValueReport;
        public List<PackageResult> packages = new ArrayList<>();
    }

    private static byte[] b64(JsonNode n) {
        String t = n == null ? "" : n.asText("");
        return t.isEmpty() ? null : java.util.Base64.getMimeDecoder().decode(t);
    }

    public static ShipResult parseShip(JsonNode root) {
        JsonNode res = root.path("ShipmentResponse").path("ShipmentResults");
        ShipResult r = new ShipResult();
        r.shipmentIdentificationNumber = res.path("ShipmentIdentificationNumber").asText("");
        JsonNode charges = res.path("ShipmentCharges");
        r.transportationCharge = dec(charges.path("TransportationCharges").path("MonetaryValue"));
        r.serviceOptionsCharge = dec(charges.path("ServiceOptionsCharges").path("MonetaryValue"));
        r.totalCharge = dec(charges.path("TotalCharges").path("MonetaryValue"));
        r.currencyCode = charges.path("TotalCharges").path("CurrencyCode").asText("");
        JsonNode neg = res.path("NegotiatedRateCharges").path("TotalCharge");
        if (!neg.isMissingNode() && dec(neg.path("MonetaryValue")) != null) {
            // the seller pays the negotiated rate
            r.totalCharge = dec(neg.path("MonetaryValue"));
            r.currencyCode = neg.path("CurrencyCode").asText(r.currencyCode);
        }
        JsonNode bw = res.path("BillingWeight");
        r.billingWeight = dec(bw.path("Weight"));
        r.billingWeightUnit = bw.path("UnitOfMeasurement").path("Code").asText("");
        byte[] hv = b64(res.path("ControlLogReceipt").path("GraphicImage"));
        if (hv != null) {
            r.highValueReport = new String(hv, java.nio.charset.StandardCharsets.UTF_8);
        }
        for (JsonNode pr : list(res.path("PackageResults"))) {
            PackageResult p = new PackageResult();
            p.trackingNumber = pr.path("TrackingNumber").asText("");
            p.serviceOptionsCharge = dec(pr.path("ServiceOptionsCharges").path("MonetaryValue"));
            p.currencyCode = pr.path("ServiceOptionsCharges").path("CurrencyCode").asText(r.currencyCode);
            JsonNode label = pr.path("ShippingLabel");
            p.labelFormat = label.path("ImageFormat").path("Code").asText("");
            p.labelImage = b64(label.path("GraphicImage"));
            p.labelIntlSignImage = b64(label.path("InternationalSignatureGraphicImage"));
            byte[] html = b64(label.path("HTMLImage"));
            p.labelHtml = html == null ? null : new String(html, java.nio.charset.StandardCharsets.UTF_8);
            r.packages.add(p);
        }
        return r;
    }

    /** True when the void response reports success (ResponseStatus.Code "1"). */
    public static boolean voidSucceeded(JsonNode root) {
        return "1".equals(root.path("VoidShipmentResponse").path("Response").path("ResponseStatus").path("Code").asText(""));
    }

    public static String voidStatusDescription(JsonNode root) {
        JsonNode st = root.path("VoidShipmentResponse").path("SummaryResult").path("Status");
        return (st.path("Code").asText("") + " " + st.path("Description").asText("")).trim();
    }

    /** One entry per activity of each package: trackingNumber, date, time, status, statusCode, city, state, country. */
    public static List<Map<String, String>> parseTrack(JsonNode root) {
        List<Map<String, String>> out = new ArrayList<>();
        for (JsonNode shipment : list(root.path("trackResponse").path("shipment"))) {
            for (JsonNode pkg : list(shipment.path("package"))) {
                String tn = pkg.path("trackingNumber").asText("");
                for (JsonNode a : list(pkg.path("activity"))) {
                    Map<String, String> m = new LinkedHashMap<>();
                    m.put("trackingNumber", tn);
                    m.put("date", a.path("date").asText(""));
                    m.put("time", a.path("time").asText(""));
                    m.put("status", a.path("status").path("description").asText(""));
                    m.put("statusType", a.path("status").path("type").asText(""));
                    m.put("statusCode", a.path("status").path("statusCode").asText(""));
                    JsonNode ad = a.path("location").path("address");
                    m.put("city", ad.path("city").asText(""));
                    m.put("state", ad.path("stateProvince").asText(""));
                    m.put("country", ad.path("countryCode").asText(ad.path("country").asText("")));
                    out.add(m);
                }
            }
        }
        return out;
    }

    /**
     * Address candidates. Keys keep the names of the old XML service: Rank, Quality, City, StateProvinceCode,
     * PostalCodeLowEnd, PostalCodeHighEnd.
     */
    public static List<Map<String, String>> parseAddressMatches(JsonNode root) {
        List<Map<String, String>> out = new ArrayList<>();
        int rank = 0;
        JsonNode xav = root.path("XAVResponse");
        for (JsonNode c : list(xav.path("Candidate"))) {
            rank++;
            JsonNode a = c.path("AddressKeyFormat");
            Map<String, String> m = new LinkedHashMap<>();
            m.put("Rank", String.valueOf(rank));
            m.put("Quality", xav.has("ValidAddressIndicator") ? "1.0" : "0.5");
            m.put("City", a.path("PoliticalDivision2").asText(""));
            m.put("StateProvinceCode", a.path("PoliticalDivision1").asText(""));
            m.put("PostalCodeLowEnd", a.path("PostcodePrimaryLow").asText(""));
            m.put("PostalCodeHighEnd", a.path("PostcodePrimaryLow").asText(""));
            out.add(m);
        }
        return out;
    }
}
