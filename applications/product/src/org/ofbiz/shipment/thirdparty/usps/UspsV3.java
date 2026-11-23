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

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.time.LocalDate;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;

/**
 * Mapping between the Scipio service attributes and the JSON of the USPS APIs v3.
 * The methods have no side effect and make no call, so a unit test runs them with JSON fixtures.
 */
public final class UspsV3 {

    /** Mail class of the old Web Tools service names and of the new mail class names. */
    public static final String GROUND_ADVANTAGE = "USPS_GROUND_ADVANTAGE";

    private UspsV3() {
    }

    // ---------------------------------------------------------------- mail class

    /**
     * Maps a carrierServiceCode (CarrierShipmentMethod) to a USPS v3 domestic mail class.
     * It accepts the old Web Tools names (PRIORITY, EXPRESS, PARCEL, FIRST CLASS ...) and the v3 mail class names.
     * Returns null when the code is not known.
     */
    public static String mailClassFor(String serviceCode) {
        if (serviceCode == null) {
            return null;
        }
        String raw = serviceCode.trim().toUpperCase(Locale.ROOT);
        if (raw.isEmpty()) {
            return null;
        }
        if (raw.matches("[A-Z0-9_-]+") && (raw.contains("_") || raw.contains("-"))) {
            return raw; // already a v3 mail class
        }
        String s = raw.replaceAll("[^A-Z0-9]+", " ").trim();
        switch (s) {
        case "PRIORITY": case "PRIORITY MAIL":
            return "PRIORITY_MAIL";
        case "EXPRESS": case "PRIORITY EXPRESS": case "PRIORITY MAIL EXPRESS":
            return "PRIORITY_MAIL_EXPRESS";
        case "PARCEL": case "STANDARD POST": case "RETAIL GROUND": case "GROUND": case "GROUND ADVANTAGE":
        case "USPS GROUND ADVANTAGE": case "FIRST CLASS": case "FIRST CLASS PACKAGE": case "ONLINE": case "ALL":
            return GROUND_ADVANTAGE;
        case "MEDIA": case "MEDIA MAIL":
            return "MEDIA_MAIL";
        case "LIBRARY": case "LIBRARY MAIL":
            return "LIBRARY_MAIL";
        case "BPM": case "BOUND PRINTED MATTER":
            return "BOUND_PRINTED_MATTER";
        default:
            return null;
        }
    }

    /**
     * Maps a carrierServiceCode to a USPS v3 international mail class. It accepts the old numeric
     * IntlRateV2 service IDs and the v3 names. Returns null when the code is not known or the service ended.
     */
    public static String intlMailClassFor(String serviceCode) {
        if (serviceCode == null) {
            return null;
        }
        String raw = serviceCode.trim().toUpperCase(Locale.ROOT);
        switch (raw) {
        case "1": case "10": case "EXPRESS": case "EXPRESS MAIL INTERNATIONAL":
            return "PRIORITY_MAIL_EXPRESS_INTERNATIONAL";
        case "2": case "8": case "9": case "11": case "16": case "PRIORITY": case "PRIORITY MAIL INTERNATIONAL":
            return "PRIORITY_MAIL_INTERNATIONAL";
        case "13": case "14": case "15": case "FIRST CLASS": case "FIRST-CLASS":
            return "FIRST-CLASS_PACKAGE_INTERNATIONAL_SERVICE";
        default:
            if (raw.matches("[A-Z0-9_-]+") && raw.contains("_") && !raw.startsWith("GLOBAL_EXPRESS")) {
                return raw;
            }
            return null; // includes Global Express Guaranteed (ended 2024-09-29) and unknown codes
        }
    }

    // ---------------------------------------------------------------- rates

    /** The package size in inches used for the rate when the package has no size. */
    public static final class Dimensions {
        public final BigDecimal length;
        public final BigDecimal width;
        public final BigDecimal height;

        public Dimensions(BigDecimal length, BigDecimal width, BigDecimal height) {
            this.length = length;
            this.width = width;
            this.height = height;
        }

        public static Dimensions fromConfig(UspsConfig cfg) {
            return new Dimensions(dim(cfg, "length", "12"), dim(cfg, "width", "9"), dim(cfg, "height", "6"));
        }

        private static BigDecimal dim(UspsConfig cfg, String name, String def) {
            try {
                BigDecimal v = new BigDecimal(cfg.property("shipment.usps.default." + name, def));
                return v.signum() > 0 ? v : new BigDecimal(def);
            } catch (NumberFormatException e) {
                return new BigDecimal(def);
            }
        }
    }

    /** Pounds and ounces to decimal pounds (at least 0.01). */
    public static BigDecimal toPounds(BigDecimal pounds, BigDecimal ounces) {
        BigDecimal w = (pounds != null ? pounds : BigDecimal.ZERO)
                .add((ounces != null ? ounces : BigDecimal.ZERO).divide(new BigDecimal("16"), 4, RoundingMode.HALF_UP));
        return atLeastHundredth(w);
    }

    static BigDecimal atLeastHundredth(BigDecimal w) {
        w = w.setScale(2, RoundingMode.CEILING);
        return w.compareTo(new BigDecimal("0.01")) < 0 ? new BigDecimal("0.01") : w;
    }

    private static String zip5(String zip) {
        return zip == null ? null : zip.trim().substring(0, Math.min(5, zip.trim().length()));
    }

    /** Body for POST /prices/v3/total-rates/search. */
    public static ObjectNode domesticRateRequest(UspsConfig cfg, String originZip, String destinationZip,
            BigDecimal weightLb, Dimensions dims, String mailClass) {
        ObjectNode n = UspsApiClient.JSON.createObjectNode();
        n.put("originZIPCode", zip5(originZip));
        n.put("destinationZIPCode", zip5(destinationZip));
        n.put("weight", atLeastHundredth(weightLb));
        n.put("length", dims.length);
        n.put("width", dims.width);
        n.put("height", dims.height);
        n.putArray("mailClasses").add(mailClass);
        addPriceType(cfg, n);
        n.put("mailingDate", LocalDate.now().toString());
        return n;
    }

    /** Body for POST /international-prices/v3/total-rates/search. */
    public static ObjectNode internationalRateRequest(UspsConfig cfg, String originZip, String foreignPostalCode,
            String countryCode, BigDecimal weightLb, Dimensions dims, String mailClass) {
        ObjectNode n = UspsApiClient.JSON.createObjectNode();
        n.put("originZIPCode", zip5(originZip));
        n.put("foreignPostalCode", foreignPostalCode == null || foreignPostalCode.isBlank() ? "00000" : foreignPostalCode.trim());
        n.put("destinationCountryCode", countryCode);
        n.put("weight", atLeastHundredth(weightLb));
        n.put("length", dims.length);
        n.put("width", dims.width);
        n.put("height", dims.height);
        n.put("mailClass", mailClass);
        addPriceType(cfg, n);
        n.put("mailingDate", LocalDate.now().toString());
        return n;
    }

    private static void addPriceType(UspsConfig cfg, ObjectNode n) {
        if (cfg.hasPaymentAccount()) {
            // an account number gives the contract prices of the seller
            n.put("priceType", "COMMERCIAL");
            n.put("accountType", cfg.paymentAccountType());
            n.put("accountNumber", cfg.paymentAccountNumber());
        } else {
            n.put("priceType", "RETAIL");
        }
    }

    /**
     * The best rate option of a total-rates answer for a mail class. A single piece option (rate indicator SP or PA)
     * is preferred over a flat rate option. Among equal kinds the cheapest option wins. Returns null when none matches.
     */
    public static JsonNode pickRateOption(JsonNode response, String mailClass) {
        JsonNode options = response == null ? null : response.path("rateOptions");
        if (options == null || !options.isArray()) {
            return null;
        }
        JsonNode best = null;
        boolean bestSingle = false;
        BigDecimal bestPrice = null;
        for (JsonNode option : options) {
            JsonNode rate = option.path("rates").path(0);
            if (rate.isMissingNode()) {
                continue;
            }
            String rateClass = rate.path("mailClass").asText("");
            if (mailClass != null && !rateClass.isEmpty() && !mailClass.equalsIgnoreCase(rateClass)) {
                continue;
            }
            BigDecimal price = optionPrice(option);
            if (price == null) {
                continue;
            }
            String indicator = rate.path("rateIndicator").asText("");
            boolean single = "SP".equals(indicator) || "PA".equals(indicator) || indicator.isEmpty();
            if (best == null || (single && !bestSingle) || (single == bestSingle && price.compareTo(bestPrice) < 0)) {
                best = option;
                bestSingle = single;
                bestPrice = price;
            }
        }
        return best;
    }

    /** totalPrice (with extra services) when present, else totalBasePrice, else the sum of the rate prices. */
    public static BigDecimal optionPrice(JsonNode option) {
        for (String field : new String[] {"totalPrice", "totalBasePrice"}) {
            JsonNode v = option.path(field);
            if (v.isNumber()) {
                return v.decimalValue().setScale(2, RoundingMode.HALF_UP);
            }
        }
        BigDecimal sum = null;
        for (JsonNode rate : option.path("rates")) {
            if (rate.path("price").isNumber()) {
                sum = (sum == null ? BigDecimal.ZERO : sum).add(rate.path("price").decimalValue());
            }
        }
        return sum == null ? null : sum.setScale(2, RoundingMode.HALF_UP);
    }

    /** The zone of the first rate of an option, or null. */
    public static String optionZone(JsonNode option) {
        String zone = option.path("rates").path(0).path("zone").asText("");
        return zone.isEmpty() ? null : zone;
    }

    // ---------------------------------------------------------------- tracking

    /** The tracking summary and the event lines (newest first, as USPS sends them). */
    public static final class Tracking {
        public final String summary;
        public final List<String> details;

        Tracking(String summary, List<String> details) {
            this.summary = summary;
            this.details = details;
        }
    }

    /** Reads the answer of GET /tracking/v3/tracking/{number}?expand=DETAIL. */
    public static Tracking parseTracking(JsonNode json) {
        String summary = json.path("statusSummary").asText("");
        if (summary.isEmpty()) {
            summary = json.path("status").asText("");
        }
        List<String> details = new ArrayList<>();
        for (JsonNode ev : json.path("trackingEvents")) {
            String place = join(" ", ev.path("eventCity").asText(""), ev.path("eventState").asText(""), ev.path("eventZIP").asText(""));
            String line = join(" ", ev.path("eventTimestamp").asText("").replace('T', ' '), ev.path("eventType").asText(""), place);
            if (!line.isEmpty()) {
                details.add(line);
            }
        }
        return new Tracking(summary, details);
    }

    private static String join(String sep, String... parts) {
        StringBuilder sb = new StringBuilder();
        for (String p : parts) {
            if (p != null && !p.trim().isEmpty()) {
                if (sb.length() > 0) {
                    sb.append(sep);
                }
                sb.append(p.trim());
            }
        }
        return sb.toString();
    }

    // ---------------------------------------------------------------- addresses

    /** Query of GET /addresses/v3/address from the service attributes (address1 is the street, address2 the unit). */
    public static Map<String, String> addressQuery(String firm, String address1, String address2, String city,
            String state, String zip5, String zip4) {
        Map<String, String> q = new LinkedHashMap<>();
        q.put("firm", firm);
        q.put("streetAddress", address1);
        q.put("secondaryAddress", address2);
        q.put("city", city);
        q.put("state", state);
        q.put("ZIPCode", zip5);
        q.put("ZIPPlus4", zip4);
        return q;
    }

    /** Reads the answer of GET /addresses/v3/address into the OUT attributes of uspsAddressValidation. */
    public static Map<String, Object> parseAddress(JsonNode json) {
        Map<String, Object> out = new LinkedHashMap<>();
        JsonNode a = json.path("address");
        putIfSet(out, "firmName", json.path("firm").asText(""));
        out.put("address1", a.path("streetAddress").asText(""));
        putIfSet(out, "address2", a.path("secondaryAddress").asText(""));
        out.put("city", a.path("city").asText(""));
        out.put("state", a.path("state").asText(""));
        out.put("zip5", a.path("ZIPCode").asText(""));
        out.put("zip4", a.path("ZIPPlus4").asText(""));
        List<String> text = new ArrayList<>();
        for (JsonNode c : json.path("corrections")) {
            String t = c.path("text").asText("");
            if (!t.isEmpty()) {
                text.add(t);
            }
        }
        for (JsonNode m : json.path("matches")) {
            String t = m.path("text").asText("");
            if (!t.isEmpty()) {
                text.add(t);
            }
        }
        for (JsonNode w : json.path("warnings")) {
            if (w.isTextual() && !w.asText().isEmpty()) {
                text.add(w.asText());
            }
        }
        if (!text.isEmpty()) {
            out.put("returnText", String.join(" ", text));
        }
        return out;
    }

    /** Reads the answer of GET /addresses/v3/city-state (city, state). */
    public static Map<String, Object> parseCityState(JsonNode json) {
        Map<String, Object> out = new LinkedHashMap<>();
        out.put("city", json.path("city").asText(""));
        out.put("state", json.path("state").asText(""));
        return out;
    }

    private static void putIfSet(Map<String, Object> out, String key, String value) {
        if (value != null && !value.isEmpty()) {
            out.put(key, value);
        }
    }

    // ---------------------------------------------------------------- labels

    /** The input of a domestic label. */
    public static final class LabelParams {
        public ObjectNode fromAddress;
        public ObjectNode toAddress;
        public String mailClass;
        public String rateIndicator;
        public BigDecimal weightLb;
        public Dimensions dimensions;
        public String processingCategory = "MACHINABLE";
        public String mailingDate;
        public List<Integer> extraServices = new ArrayList<>();
        public BigDecimal packageValue;
    }

    /** A USPS v3 address object. Name text is split into first and last name; one word goes to the firm. */
    public static ObjectNode addressNode(String name, String attnName, String street, String secondary, String city,
            String state, String zip, String phone) {
        ObjectNode n = UspsApiClient.JSON.createObjectNode();
        String person = attnName != null && !attnName.trim().isEmpty() ? attnName.trim() : (name == null ? "" : name.trim());
        String firm = attnName != null && !attnName.trim().isEmpty() && name != null ? name.trim() : null;
        int cut = person.lastIndexOf(' ');
        if (cut > 0) {
            n.put("firstName", person.substring(0, cut).trim());
            n.put("lastName", person.substring(cut + 1).trim());
        } else if (!person.isEmpty()) {
            firm = firm != null ? firm : person;
        }
        if (firm != null && !firm.isEmpty()) {
            n.put("firm", firm);
        }
        n.put("streetAddress", street);
        if (secondary != null && !secondary.trim().isEmpty()) {
            n.put("secondaryAddress", secondary.trim());
        }
        n.put("city", city);
        if (state != null) {
            int us = state.indexOf('_'); // OFBiz geo ids like USA_MD
            n.put("state", us >= 0 ? state.substring(us + 1) : state);
        }
        String z = zip == null ? "" : zip.trim();
        n.put("ZIPCode", z.length() > 5 ? z.substring(0, 5) : z);
        String plus4 = z.replaceAll("[^0-9]", "");
        if (plus4.length() >= 9) {
            n.put("ZIPPlus4", plus4.substring(5, 9));
        }
        if (phone != null && !phone.trim().isEmpty()) {
            n.put("phone", phone.trim());
        }
        return n;
    }

    /** Body for POST /labels/v3/label. */
    public static ObjectNode labelRequest(UspsConfig cfg, LabelParams p) {
        ObjectNode n = UspsApiClient.JSON.createObjectNode();
        ObjectNode image = n.putObject("imageInfo");
        String format = cfg.labelFormat();
        image.put("imageType", format);
        if (format.startsWith("ZPL") || format.startsWith("EPL") || "PDF".equals(format)) {
            image.put("labelType", "4X6LABEL");
        }
        image.put("receiptOption", "NONE");
        n.set("toAddress", p.toAddress);
        n.set("fromAddress", p.fromAddress);
        ObjectNode d = n.putObject("packageDescription");
        d.put("mailClass", p.mailClass);
        d.put("rateIndicator", p.rateIndicator != null ? p.rateIndicator
                : ("PRIORITY_MAIL_EXPRESS".equals(p.mailClass) ? "PA" : "SP"));
        d.put("weightUOM", "lb");
        d.put("weight", atLeastHundredth(p.weightLb));
        d.put("dimensionsUOM", "in");
        d.put("length", p.dimensions.length);
        d.put("height", p.dimensions.height);
        d.put("width", p.dimensions.width);
        d.put("processingCategory", p.processingCategory);
        d.put("mailingDate", p.mailingDate != null ? p.mailingDate : LocalDate.now().toString());
        ArrayNode extra = d.putArray("extraServices");
        for (Integer code : p.extraServices) {
            extra.add(code);
        }
        d.put("destinationEntryFacilityType", "NONE");
        if (p.packageValue != null) {
            d.putObject("packageOptions").put("packageValue", p.packageValue);
        }
        return n;
    }
}
