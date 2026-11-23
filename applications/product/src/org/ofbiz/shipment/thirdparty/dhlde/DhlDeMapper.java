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

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

/**
 * Pure mapping between Scipio values and the JSON of the DHL Parcel DE Shipping API v2. The class has no network
 * access. The API wants ISO alpha-3 country codes, millimetre and gram.
 */
public final class DhlDeMapper {

    private DhlDeMapper() {
    }

    /** Address of one party. The country is an ISO alpha-2 code. The mapper converts it. */
    public static final class Addr {
        public String name1;
        public String name2;
        public String street;
        public String additional;
        public String postalCode;
        public String city;
        public String state;
        public String countryCode;
        public String phone;
        public String email;
        public String contactName;
    }

    /** One customs line (non-EU destination). */
    public static final class CustomsLine {
        public String description;
        public int quantity = 1;
        public String hsCode;
        public String originCountryCode;
        public BigDecimal value;
        public int weightGrams;
    }

    /** All values for one shipment of the order call. */
    public static final class ShipSpec {
        public String profile = "STANDARD_GRUPPENPROFIL";
        public String product = "V01PAK";
        public String billingNumber;
        public String refNo;
        public Addr shipper;
        public Addr consignee;
        public int weightGrams;
        public int lengthMm;
        public int widthMm;
        public int heightMm;
        public boolean customs;
        public String currencyCode = "EUR";
        public BigDecimal postalCharges = BigDecimal.ONE;
        public List<CustomsLine> customsLines = new ArrayList<>();
    }

    /** Result of one item of the answer. */
    public static final class ItemResult {
        public String shipmentNo;
        public String routingCode;
        public int status;
        public String statusText;
        public byte[] label;
        public String labelUrl;
        public String labelFormat;
        public List<String> messages = new ArrayList<>();
        public boolean ok() {
            return status / 100 == 2;
        }
    }

    /** Procedure number (2 digits) of the product. The billing number holds it at the characters 11 and 12. */
    public static String procedure(String product) {
        if (product == null || product.length() < 3) {
            return "";
        }
        return product.substring(1, 3);
    }

    /**
     * Billing number of a product from the configured billing number (14 characters: EKP 10, procedure 2,
     * participation 2). When the procedure differs, the mapper replaces the procedure and keeps the EKP and the participation.
     */
    public static String billingNumberFor(String configured, String product) {
        if (configured == null || configured.length() != 14) {
            return configured;
        }
        String proc = procedure(product);
        if (proc.isEmpty() || proc.equals(configured.substring(10, 12))) {
            return configured;
        }
        return configured.substring(0, 10) + proc + configured.substring(12);
    }

    /** ISO alpha-2 to alpha-3. An unknown code stays as it is. */
    public static String alpha3(String alpha2) {
        if (alpha2 == null || alpha2.length() != 2) {
            return alpha2;
        }
        try {
            return new Locale("", alpha2.toUpperCase(Locale.ROOT)).getISO3Country();
        } catch (java.util.MissingResourceException e) {
            return alpha2;
        }
    }

    public static int toGrams(BigDecimal kg) {
        return kg.multiply(new BigDecimal("1000")).setScale(0, RoundingMode.CEILING).intValue();
    }

    public static int toMm(BigDecimal cm) {
        return cm.multiply(BigDecimal.TEN).setScale(0, RoundingMode.CEILING).intValue();
    }

    private static ObjectNode address(Addr a, boolean consignee) {
        ObjectNode n = DhlDeRestClient.JSON.createObjectNode();
        n.put("name1", nz(a.name1));
        if (a.name2 != null && !a.name2.isBlank()) {
            n.put("name2", a.name2);
        }
        n.put("addressStreet", nz(a.street));
        if (consignee && a.additional != null && !a.additional.isBlank()) {
            n.put("additionalAddressInformation1", a.additional);
        }
        if (a.postalCode != null && !a.postalCode.isBlank()) {
            n.put("postalCode", a.postalCode);
        }
        n.put("city", nz(a.city));
        if (consignee && a.state != null && !a.state.isBlank()) {
            n.put("state", a.state);
        }
        n.put("country", alpha3(a.countryCode));
        if (a.contactName != null && !a.contactName.isBlank()) {
            n.put("contactName", a.contactName);
        }
        if (a.email != null && !a.email.isBlank()) {
            n.put("email", a.email);
        }
        if (consignee && a.phone != null && !a.phone.isBlank()) {
            n.put("phone", a.phone);
        }
        return n;
    }

    /** Body of POST /orders with one shipment. */
    public static JsonNode orderRequest(ShipSpec s) {
        ObjectNode root = DhlDeRestClient.JSON.createObjectNode();
        root.put("profile", s.profile);
        ArrayNode shipments = root.putArray("shipments");
        ObjectNode sh = shipments.addObject();
        sh.put("product", s.product);
        sh.put("billingNumber", s.billingNumber);
        if (s.refNo != null && !s.refNo.isBlank()) {
            sh.put("refNo", s.refNo.length() > 35 ? s.refNo.substring(0, 35) : s.refNo);
        }
        sh.set("shipper", address(s.shipper, false));
        sh.set("consignee", address(s.consignee, true));
        ObjectNode details = sh.putObject("details");
        ObjectNode dim = details.putObject("dim");
        dim.put("uom", "mm");
        dim.put("height", s.heightMm);
        dim.put("length", s.lengthMm);
        dim.put("width", s.widthMm);
        ObjectNode weight = details.putObject("weight");
        weight.put("uom", "g");
        weight.put("value", s.weightGrams);
        if (s.customs) {
            ObjectNode c = sh.putObject("customs");
            c.put("exportType", "COMMERCIAL_GOODS");
            ObjectNode postal = c.putObject("postalCharges");
            postal.put("currency", s.currencyCode);
            postal.put("value", s.postalCharges);
            ArrayNode items = c.putArray("items");
            for (CustomsLine l : s.customsLines) {
                ObjectNode i = items.addObject();
                i.put("itemDescription", nz(l.description));
                i.put("packagedQuantity", l.quantity);
                if (l.hsCode != null && !l.hsCode.isBlank()) {
                    i.put("hsCode", l.hsCode);
                }
                i.put("countryOfOrigin", alpha3(l.originCountryCode));
                ObjectNode v = i.putObject("itemValue");
                v.put("currency", s.currencyCode);
                v.put("value", l.value);
                ObjectNode w = i.putObject("itemWeight");
                w.put("uom", "g");
                w.put("value", l.weightGrams);
            }
        }
        return root;
    }

    /** Read the items of an answer of POST /orders, GET /orders or DELETE /orders. */
    public static List<ItemResult> parseItems(JsonNode response) {
        List<ItemResult> out = new ArrayList<>();
        for (JsonNode it : response.path("items")) {
            ItemResult r = new ItemResult();
            r.shipmentNo = it.path("shipmentNo").asText("");
            r.routingCode = it.path("routingCode").asText("");
            r.status = it.path("sstatus").path("status").asInt(it.path("sstatus").path("statusCode").asInt(0));
            r.statusText = it.path("sstatus").path("detail").asText(it.path("sstatus").path("title").asText(""));
            JsonNode label = it.path("label");
            if (label.hasNonNull("b64")) {
                r.label = Base64.getMimeDecoder().decode(label.get("b64").asText());
            }
            r.labelUrl = label.path("url").asText("");
            r.labelFormat = label.path("fileFormat").asText("");
            for (JsonNode m : it.path("validationMessages")) {
                r.messages.add((m.path("validationState").asText("") + " " + m.path("property").asText("") + " "
                        + m.path("validationMessage").asText("")).trim());
            }
            out.add(r);
        }
        return out;
    }

    /** Events of the first shipment of an answer of the DHL tracking API. */
    public static List<Map<String, Object>> parseTrack(JsonNode response) {
        List<Map<String, Object>> out = new ArrayList<>();
        JsonNode shipment = response.path("shipments").path(0);
        for (JsonNode e : shipment.path("events")) {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("timestamp", e.path("timestamp").asText(""));
            m.put("statusCode", e.path("statusCode").asText(""));
            m.put("status", e.path("status").asText(""));
            m.put("description", e.path("description").asText(""));
            m.put("location", e.path("location").path("address").path("addressLocality").asText(""));
            out.add(m);
        }
        return out;
    }

    /** Status text of the first shipment of an answer of the DHL tracking API. */
    public static String trackStatus(JsonNode response) {
        JsonNode s = response.path("shipments").path(0).path("status");
        String d = s.path("description").asText("");
        return d.isEmpty() ? s.path("status").asText("") : d;
    }

    private static String nz(String v) {
        return v == null ? "" : v;
    }
}
