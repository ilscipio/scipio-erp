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

import java.math.BigDecimal;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

/**
 * Pure mapping between Scipio values and the JSON of the DHL Express MyDHL API. The class has no network access.
 * Units: metric only (kilogram and centimetre). The caller converts the values first.
 */
public final class DhlRestMapper {

    private DhlRestMapper() {
    }

    /** Address and contact of one party. */
    public static final class Addr {
        public String companyName;
        public String fullName;
        public String line1;
        public String line2;
        public String line3;
        public String city;
        public String state;
        public String postalCode;
        public String countryCode;
        public String phone;
        public String email;
    }

    /** One package. Weight in kilogram, size in centimetre. */
    public static final class Pkg {
        public BigDecimal weight;
        public BigDecimal length;
        public BigDecimal width;
        public BigDecimal height;
        public String description;
        public String reference;
    }

    /** One customs line (used when the shipment is customs declarable). */
    public static final class CustomsLine {
        public String description;
        public BigDecimal unitPrice;
        public int quantity = 1;
        public String hsCode;
        public String originCountryCode;
        public BigDecimal netWeight;
        public BigDecimal grossWeight;
    }

    /** All values for the shipment call. */
    public static final class ShipSpec {
        public ZonedDateTime plannedShipping;
        public String productCode;
        public String accountNumber;
        public Addr shipper;
        public Addr receiver;
        public List<Pkg> packages = new ArrayList<>();
        public String description;
        public boolean customsDeclarable;
        public BigDecimal declaredValue;
        public String currencyCode;
        public String incoterm = "DAP";
        public String invoiceNumber;
        public String invoiceDate;
        public List<CustomsLine> customsLines = new ArrayList<>();
        public String labelFormat = "pdf";
        public String reference;
    }

    /** One package of the shipment answer. */
    public static final class PackageResult {
        public String trackingNumber;
    }

    /** Result of the shipment call. */
    public static final class ShipResult {
        public String shipmentTrackingNumber;
        public String dispatchConfirmationNumber;
        public String trackingUrl;
        public List<PackageResult> packages = new ArrayList<>();
        /** The label document (all packages in one file). */
        public byte[] label;
        public String labelFormat;
        public String currencyCode;
        public BigDecimal totalCharge;
        public List<String> warnings = new ArrayList<>();
    }

    private static final DateTimeFormatter PLANNED = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss'GMT'xxx");
    private static final DateTimeFormatter DAY = DateTimeFormatter.ofPattern("yyyy-MM-dd");

    private static final ObjectNodeFactory NODES = new ObjectNodeFactory();

    private static final class ObjectNodeFactory {
        ObjectNode obj() {
            return DhlRestClient.JSON.createObjectNode();
        }
    }

    // ------------------------------------------------------------------ rates

    /** Query parameters of GET /rates (one piece). */
    public static Map<String, String> rateQuery(String accountNumber, Addr origin, Addr destination, Pkg pkg, ZonedDateTime planned, boolean customsDeclarable) {
        Map<String, String> q = new LinkedHashMap<>();
        q.put("accountNumber", accountNumber);
        q.put("originCountryCode", origin.countryCode);
        q.put("originPostalCode", origin.postalCode);
        q.put("originCityName", origin.city);
        q.put("destinationCountryCode", destination.countryCode);
        q.put("destinationPostalCode", destination.postalCode);
        q.put("destinationCityName", destination.city);
        q.put("weight", plain(pkg.weight));
        q.put("length", plain(pkg.length));
        q.put("width", plain(pkg.width));
        q.put("height", plain(pkg.height));
        q.put("plannedShippingDate", planned.format(DAY));
        q.put("isCustomsDeclarable", String.valueOf(customsDeclarable));
        q.put("unitOfMeasurement", "metric");
        return q;
    }

    /**
     * Prices by product code from the answer of /rates. The price in the billing currency (BILLC) wins. Otherwise the
     * first price of the product counts.
     */
    public static Map<String, BigDecimal> parseRates(JsonNode response) {
        Map<String, BigDecimal> out = new LinkedHashMap<>();
        for (JsonNode product : response.path("products")) {
            String code = product.path("productCode").asText("");
            if (code.isEmpty()) {
                continue;
            }
            JsonNode chosen = null;
            for (JsonNode price : product.path("totalPrice")) {
                if (chosen == null) {
                    chosen = price;
                }
                if ("BILLC".equals(price.path("currencyType").asText())) {
                    chosen = price;
                    break;
                }
            }
            if (chosen != null && chosen.has("price")) {
                out.put(code, chosen.get("price").decimalValue());
            }
        }
        return out;
    }

    /** Currency of the chosen price of one product (same choice as parseRates). Empty when unknown. */
    public static String rateCurrency(JsonNode response, String productCode) {
        for (JsonNode product : response.path("products")) {
            if (!productCode.equals(product.path("productCode").asText())) {
                continue;
            }
            String first = "";
            for (JsonNode price : product.path("totalPrice")) {
                if (first.isEmpty()) {
                    first = price.path("priceCurrency").asText("");
                }
                if ("BILLC".equals(price.path("currencyType").asText())) {
                    return price.path("priceCurrency").asText("");
                }
            }
            return first;
        }
        return "";
    }

    // ------------------------------------------------------------------ shipment

    private static ObjectNode party(Addr a) {
        ObjectNode n = NODES.obj();
        ObjectNode postal = n.putObject("postalAddress");
        postal.put("postalCode", nz(a.postalCode));
        postal.put("cityName", nz(a.city));
        postal.put("countryCode", nz(a.countryCode));
        postal.put("addressLine1", nz(a.line1));
        if (a.line2 != null && !a.line2.isBlank()) {
            postal.put("addressLine2", a.line2);
        }
        if (a.line3 != null && !a.line3.isBlank()) {
            postal.put("addressLine3", a.line3);
        }
        if (a.state != null && !a.state.isBlank()) {
            postal.put("provinceCode", a.state);
        }
        ObjectNode contact = n.putObject("contactInformation");
        contact.put("phone", a.phone == null || a.phone.isBlank() ? "0" : a.phone);
        contact.put("companyName", firstNonBlank(a.companyName, a.fullName, "-"));
        contact.put("fullName", firstNonBlank(a.fullName, a.companyName, "-"));
        if (a.email != null && !a.email.isBlank()) {
            contact.put("email", a.email);
        }
        return n;
    }

    /** Body of POST /shipments. */
    public static JsonNode shipRequest(ShipSpec s) {
        ObjectNode root = NODES.obj();
        root.put("plannedShippingDateAndTime", s.plannedShipping.format(PLANNED));
        root.putObject("pickup").put("isRequested", false);
        root.put("productCode", s.productCode);
        ArrayNode accounts = root.putArray("accounts");
        accounts.addObject().put("typeCode", "shipper").put("number", s.accountNumber);
        ObjectNode image = root.putObject("outputImageProperties");
        image.put("encodingFormat", s.labelFormat == null ? "pdf" : s.labelFormat.toLowerCase(java.util.Locale.ROOT));
        image.putArray("imageOptions").addObject().put("typeCode", "label");
        if (s.reference != null && !s.reference.isBlank()) {
            root.putArray("customerReferences").addObject().put("value", s.reference).put("typeCode", "CU");
        }
        ObjectNode customer = root.putObject("customerDetails");
        customer.set("shipperDetails", party(s.shipper));
        customer.set("receiverDetails", party(s.receiver));

        ObjectNode content = root.putObject("content");
        ArrayNode packages = content.putArray("packages");
        for (Pkg p : s.packages) {
            ObjectNode pn = packages.addObject();
            pn.put("weight", p.weight);
            ObjectNode dim = pn.putObject("dimensions");
            dim.put("length", p.length);
            dim.put("width", p.width);
            dim.put("height", p.height);
            if (p.description != null && !p.description.isBlank()) {
                pn.put("description", p.description);
            }
            if (p.reference != null && !p.reference.isBlank()) {
                pn.putArray("customerReferences").addObject().put("value", p.reference).put("typeCode", "CU");
            }
        }
        content.put("isCustomsDeclarable", s.customsDeclarable);
        if (s.declaredValue != null) {
            content.put("declaredValue", s.declaredValue);
            content.put("declaredValueCurrency", s.currencyCode);
        }
        content.put("description", nz(s.description));
        content.put("incoterm", s.incoterm == null ? "DAP" : s.incoterm);
        content.put("unitOfMeasurement", "metric");
        if (s.customsDeclarable) {
            ObjectNode export = content.putObject("exportDeclaration");
            ArrayNode lines = export.putArray("lineItems");
            int n = 1;
            for (CustomsLine l : s.customsLines) {
                ObjectNode ln = lines.addObject();
                ln.put("number", n++);
                ln.put("description", nz(l.description));
                ln.put("price", l.unitPrice);
                ObjectNode qty = ln.putObject("quantity");
                qty.put("value", l.quantity);
                qty.put("unitOfMeasurement", "PCS");
                if (l.hsCode != null && !l.hsCode.isBlank()) {
                    ln.putArray("commodityCodes").addObject().put("typeCode", "outbound").put("value", l.hsCode);
                }
                ln.put("manufacturerCountry", nz(l.originCountryCode));
                ObjectNode w = ln.putObject("weight");
                w.put("netValue", l.netWeight);
                w.put("grossValue", l.grossWeight);
            }
            ObjectNode invoice = export.putObject("invoice");
            invoice.put("number", nz(s.invoiceNumber));
            invoice.put("date", nz(s.invoiceDate));
        }
        return root;
    }

    /** Read the answer of POST /shipments. */
    public static ShipResult parseShip(JsonNode response) {
        ShipResult r = new ShipResult();
        r.shipmentTrackingNumber = response.path("shipmentTrackingNumber").asText("");
        r.dispatchConfirmationNumber = response.path("dispatchConfirmationNumber").asText("");
        r.trackingUrl = response.path("trackingUrl").asText("");
        for (JsonNode p : response.path("packages")) {
            PackageResult pr = new PackageResult();
            pr.trackingNumber = p.path("trackingNumber").asText("");
            r.packages.add(pr);
        }
        for (JsonNode d : response.path("documents")) {
            if ("label".equalsIgnoreCase(d.path("typeCode").asText()) && d.hasNonNull("content")) {
                r.label = Base64.getMimeDecoder().decode(d.get("content").asText());
                r.labelFormat = d.path("imageFormat").asText("PDF");
                break;
            }
        }
        JsonNode chosen = null;
        for (JsonNode c : response.path("shipmentCharges")) {
            if (chosen == null) {
                chosen = c;
            }
            if ("BILLC".equals(c.path("currencyType").asText())) {
                chosen = c;
                break;
            }
        }
        if (chosen != null) {
            r.currencyCode = chosen.path("priceCurrency").asText("");
            if (chosen.has("price")) {
                r.totalCharge = chosen.get("price").decimalValue();
            }
        }
        for (JsonNode w : response.path("warnings")) {
            r.warnings.add(w.asText(""));
        }
        return r;
    }

    // ------------------------------------------------------------------ tracking

    /** Events of the first shipment of a tracking answer. Each event has date, time, typeCode, description, location. */
    public static List<Map<String, Object>> parseTrack(JsonNode response) {
        List<Map<String, Object>> out = new ArrayList<>();
        JsonNode shipment = response.path("shipments").path(0);
        for (JsonNode e : shipment.path("events")) {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("date", e.path("date").asText(""));
            m.put("time", e.path("time").asText(""));
            m.put("typeCode", e.path("typeCode").asText(""));
            m.put("description", e.path("description").asText(""));
            m.put("location", e.path("serviceArea").path(0).path("description").asText(""));
            m.put("signedBy", e.path("signedBy").asText(""));
            out.add(m);
        }
        return out;
    }

    // ------------------------------------------------------------------ helpers

    private static String plain(BigDecimal v) {
        return v == null ? null : v.stripTrailingZeros().toPlainString();
    }

    private static String nz(String v) {
        return v == null ? "" : v;
    }

    private static String firstNonBlank(String... values) {
        for (String v : values) {
            if (v != null && !v.isBlank()) {
                return v;
            }
        }
        return "";
    }
}
