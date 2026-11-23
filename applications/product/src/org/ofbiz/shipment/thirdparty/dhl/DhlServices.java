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
import java.math.RoundingMode;
import java.text.SimpleDateFormat;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilGenerics;
import org.ofbiz.base.util.UtilMisc;
import org.ofbiz.base.util.UtilProperties;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.entity.util.EntityUtilProperties;
import org.ofbiz.party.contact.ContactMechWorker;
import org.ofbiz.product.store.ProductStoreWorker;
import org.ofbiz.service.DispatchContext;
import org.ofbiz.service.ServiceUtil;
import org.ofbiz.shipment.shipment.ShipmentServices;
import org.ofbiz.shipment.thirdparty.LabelMarker;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestClient.DhlApiException;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.Addr;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.CustomsLine;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.Pkg;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.ShipResult;
import org.ofbiz.shipment.thirdparty.dhl.DhlRestMapper.ShipSpec;

import com.fasterxml.jackson.databind.JsonNode;

/**
 * DHL Express services on the MyDHL API (REST). The old Airborne XML gateway is gone.
 * The service names did not change. See README.md in this package.
 */
public class DhlServices {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static final String resourceError = "ProductUiLabels";

    /** EU member states: a shipment inside this set needs no customs declaration. */
    private static final Set<String> EU = new TreeSet<>(List.of("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "GR", "HU",
            "IE", "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE"));

    /** Creates the REST client from a config. A test replaces the factory. */
    static volatile Function<DhlRestClient.Config, DhlRestClient> clientFactory = DhlRestClient::new;

    // ------------------------------------------------------------------ configuration

    /**
     * The config of one call: the gateway row is read once. A field of the ShipmentGatewayDhl row wins. When it is
     * empty, the shipment.properties key is the fallback.
     */
    static final class Cfg {
        final Delegator delegator;
        final GenericValue row;
        final String resource;

        Cfg(Delegator delegator, GenericValue row, String resource) {
            this.delegator = delegator;
            this.row = row;
            this.resource = resource;
        }

        static Cfg of(Delegator delegator, String configId, String resource) {
            GenericValue row = null;
            if (UtilValidate.isNotEmpty(configId)) {
                try {
                    row = EntityQuery.use(delegator).from("ShipmentGatewayDhl").where("shipmentGatewayConfigId", configId).queryOne();
                } catch (GenericEntityException e) {
                    Debug.logError(e, module);
                }
            }
            return new Cfg(delegator, row, resource);
        }

        String get(String field, String propKey, String defaultValue) {
            String v = "";
            if (row != null && row.get(field) != null) {
                v = row.get(field).toString().trim();
            }
            if (UtilValidate.isEmpty(v)) {
                String p = EntityUtilProperties.getPropertyValue(UtilValidate.isNotEmpty(resource) ? resource : "shipment.properties", propKey, delegator);
                v = p == null ? "" : p.trim();
            }
            return UtilValidate.isEmpty(v) ? defaultValue : v;
        }
    }

    private static volatile boolean testHostWarned = false;

    /**
     * Base URL: the baseUrl field, then the properties key. An upgraded row has only the old connectUrl of the Airborne
     * gateway: a URL with "Test" gives the test host, any other URL gives the production host. The service logs a warning
     * that names the host. Without any value the test host is used and a warning says so.
     */
    static String baseUrl(Cfg c) {
        String v = c.get("baseUrl", "shipment.dhl.base.url", "");
        if (UtilValidate.isNotEmpty(v)) {
            return v;
        }
        String old = c.row != null && c.row.getString("connectUrl") != null ? c.row.getString("connectUrl") : "";
        if (UtilValidate.isNotEmpty(old)) {
            String derived = baseUrlFromLegacy(old);
            Debug.logWarning("DHL baseUrl is empty: derived the host " + derived + " from the retired connectUrl " + old + ". Set baseUrl.", module);
            return derived;
        }
        Debug.logWarning("DHL baseUrl is empty: using the TEST host " + DhlRestClient.TEST_URL + ". A production install must set baseUrl.", module);
        return DhlRestClient.TEST_URL;
    }

    static String baseUrlFromLegacy(String connectUrl) {
        return connectUrl != null && connectUrl.toLowerCase(Locale.ROOT).contains("test") ? DhlRestClient.TEST_URL : DhlRestClient.PRODUCTION_URL;
    }

    static DhlRestClient.Config loadConfig(Cfg c) {
        int timeout = 60;
        try {
            timeout = Integer.parseInt(c.get("connectTimeout", "shipment.dhl.connect.timeout", "60"));
        } catch (NumberFormatException e) {
            Debug.logWarning("Invalid DHL connect timeout, using 60 seconds", module);
        }
        String baseUrl = baseUrl(c);
        if (baseUrl.contains("/test") && !testHostWarned) {
            testHostWarned = true;
            Debug.logWarning("DHL Express uses the TEST host " + baseUrl + ". Set baseUrl to " + DhlRestClient.PRODUCTION_URL + " for production.", module);
        }
        return new DhlRestClient.Config(baseUrl,
                c.get("apiKey", "shipment.dhl.api.key", ""),
                c.get("apiSecret", "shipment.dhl.api.secret", ""),
                c.get("accountNumber", "shipment.dhl.account.number", ""),
                timeout);
    }

    private static DhlRestClient client(Cfg c) {
        return clientFactory.apply(loadConfig(c));
    }

    private static DhlRestClient client(Delegator delegator, String configId, String resource) {
        return client(Cfg.of(delegator, configId, resource));
    }

    /** Old Airborne service codes of the seed data to MyDHL product codes. A code of the new list passes unchanged. */
    static final Map<String, String> LEGACY_PRODUCT_CODES = Map.of("IE", "P", "E SAT", "P", "E 10.30 AM", "M", "E", "Y", "S", "H", "G", "H");

    static String productCode(String carrierServiceCode) {
        String mapped = carrierServiceCode == null ? null : LEGACY_PRODUCT_CODES.get(carrierServiceCode.trim());
        if (mapped != null) {
            Debug.logWarning("DHL carrierServiceCode " + carrierServiceCode + " is an old Airborne code. Using the MyDHL product code " + mapped
                    + ". Change the CarrierShipmentMethod row.", module);
            return mapped;
        }
        return carrierServiceCode == null ? null : carrierServiceCode.trim();
    }

    private static final long RATE_CACHE_TTL_MILLIS = 5 * 60 * 1000L;
    private static final Map<String, Object[]> RATE_CACHE = new java.util.concurrent.ConcurrentHashMap<>();

    private static JsonNode cachedRates(String key) {
        Object[] hit = RATE_CACHE.get(key);
        return hit != null && System.currentTimeMillis() - (Long) hit[1] < RATE_CACHE_TTL_MILLIS ? (JsonNode) hit[0] : null;
    }

    private static void cacheRates(String key, JsonNode rates) {
        if (RATE_CACHE.size() > 500) {
            long now = System.currentTimeMillis();
            RATE_CACHE.values().removeIf(v -> now - (Long) v[1] >= RATE_CACHE_TTL_MILLIS);
            if (RATE_CACHE.size() > 500) {
                RATE_CACHE.clear();
            }
        }
        RATE_CACHE.put(key, new Object[] {rates, System.currentTimeMillis()});
    }

    static void clearRateCache() {
        RATE_CACHE.clear();
    }

    private static Map<String, Object> apiFailure(String what, DhlApiException e, boolean failure) {
        Debug.logError(e, "DHL " + what + ": " + e.getMessage(), module);
        String msg = "DHL " + what + " failed: " + e.getMessage();
        return failure ? ServiceUtil.returnFailure(msg) : ServiceUtil.returnError(msg);
    }

    // ------------------------------------------------------------------ unit and address helpers

    /** Weight in kilogram. Unknown or empty unit means kilogram. */
    static BigDecimal toKg(BigDecimal weight, String weightUomId) {
        if (weight == null) {
            return null;
        }
        BigDecimal kg;
        if ("WT_g".equals(weightUomId)) {
            kg = weight.divide(new BigDecimal("1000"), 6, RoundingMode.HALF_UP);
        } else if ("WT_lb".equals(weightUomId)) {
            kg = weight.multiply(new BigDecimal("0.45359237"));
        } else if ("WT_oz".equals(weightUomId)) {
            kg = weight.multiply(new BigDecimal("0.028349523"));
        } else {
            kg = weight;
        }
        return kg.setScale(3, RoundingMode.HALF_UP);
    }

    /** Length in centimetre. Unknown or empty unit means centimetre. */
    static BigDecimal toCm(BigDecimal length, String lengthUomId) {
        if (length == null) {
            return null;
        }
        BigDecimal cm;
        if ("LEN_mm".equals(lengthUomId)) {
            cm = length.divide(BigDecimal.TEN, 3, RoundingMode.HALF_UP);
        } else if ("LEN_m".equals(lengthUomId)) {
            cm = length.multiply(new BigDecimal("100"));
        } else if ("LEN_in".equals(lengthUomId)) {
            cm = length.multiply(new BigDecimal("2.54"));
        } else if ("LEN_ft".equals(lengthUomId)) {
            cm = length.multiply(new BigDecimal("30.48"));
        } else {
            cm = length;
        }
        return cm.setScale(1, RoundingMode.HALF_UP);
    }

    private static String phone(GenericValue telecom) {
        if (telecom == null) {
            return null;
        }
        String number = (telecom.getString("countryCode") == null ? "" : telecom.getString("countryCode"))
                + (telecom.getString("areaCode") == null ? "" : telecom.getString("areaCode"))
                + (telecom.getString("contactNumber") == null ? "" : telecom.getString("contactNumber"));
        return number.replace("-", "").replace(" ", "");
    }

    private static String stateCode(String stateProvinceGeoId) {
        if (stateProvinceGeoId == null) {
            return null;
        }
        int i = stateProvinceGeoId.lastIndexOf('_');
        return i >= 0 ? stateProvinceGeoId.substring(i + 1) : stateProvinceGeoId;
    }

    private static Addr toAddr(GenericValue postal, String countryCode, String phoneNumber) {
        Addr a = new Addr();
        a.fullName = postal.getString("toName");
        a.companyName = postal.getString("attnName");
        a.phone = phoneNumber;
        a.line1 = postal.getString("address1");
        a.line2 = postal.getString("address2");
        a.city = postal.getString("city");
        a.state = stateCode(postal.getString("stateProvinceGeoId"));
        a.postalCode = postal.getString("postalCode");
        a.countryCode = countryCode;
        return a;
    }

    static boolean needsCustoms(String fromCountry, String toCountry) {
        if (fromCountry == null || toCountry == null || fromCountry.equals(toCountry)) {
            return false;
        }
        return !(EU.contains(fromCountry) && EU.contains(toCountry));
    }

    private static BigDecimal decimalProperty(Delegator delegator, String key, String fallback) {
        String v = EntityUtilProperties.getPropertyValue("shipment.properties", key, fallback, delegator);
        try {
            return new BigDecimal(v.trim());
        } catch (NumberFormatException e) {
            return new BigDecimal(fallback);
        }
    }

    private static BigDecimal orDefault(BigDecimal v, BigDecimal fallback) {
        return v == null || v.signum() <= 0 ? fallback : v;
    }

    private static String firstNonEmpty(String... values) {
        for (String v : values) {
            if (UtilValidate.isNotEmpty(v)) {
                return v;
            }
        }
        return "";
    }

    // ------------------------------------------------------------------ rate estimate

    /** Rate estimate with GET /rates. One piece: the whole shippable weight. The result has dhlRateCodeMap (product code to price). */
    public static Map<String, Object> dhlRateEstimate(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String carrierPartyId = (String) context.get("carrierPartyId");
        String shipmentMethodTypeId = (String) context.get("shipmentMethodTypeId");
        String shippingContactMechId = (String) context.get("shippingContactMechId");
        String productStoreId = (String) context.get("productStoreId");
        String resource = (String) context.get("serviceConfigProps");
        String configId = (String) context.get("shipmentGatewayConfigId");
        BigDecimal shippableWeight = (BigDecimal) context.get("shippableWeight");

        if ("NO_SHIPPING".equals(shipmentMethodTypeId)) {
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("shippingEstimateAmount", null);
            return result;
        }
        try {
            GenericValue method = EntityQuery.use(delegator).from("CarrierShipmentMethod")
                    .where("shipmentMethodTypeId", shipmentMethodTypeId, "partyId", carrierPartyId, "roleTypeId", "CARRIER").queryOne();
            if (method == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNoCarrierShipmentMethod",
                        UtilMisc.toMap("carrierPartyId", carrierPartyId, "shipmentMethodTypeId", shipmentMethodTypeId), locale));
            }
            String productCode = productCode(method.getString("carrierServiceCode"));

            DhlRestClient restClient = client(delegator, configId, resource);
            if (UtilValidate.isEmpty(restClient.getConfig().accountNumber)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlGatewayNotAvailable", locale));
            }
            GenericValue shipToAddress = shippingContactMechId == null ? null
                    : EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", shippingContactMechId).queryOne();
            if (shipToAddress == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUnableFoundShipToAddresss", locale));
            }
            GenericValue destCountry = shipToAddress.getRelatedOne("CountryGeo", true);
            GenericValue shipFrom = (GenericValue) context.get("shipFromAddress");
            if (shipFrom == null) {
                GenericValue productStore = ProductStoreWorker.getProductStore(productStoreId, delegator);
                if (productStore != null && productStore.get("inventoryFacilityId") != null) {
                    GenericValue fcm = ContactMechWorker.getFacilityContactMechByPurpose(delegator, productStore.getString("inventoryFacilityId"),
                            UtilMisc.toList("SHIP_ORIG_LOCATION", "PRIMARY_LOCATION"));
                    if (fcm != null) {
                        shipFrom = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", fcm.getString("contactMechId")).queryOne();
                    }
                }
            }
            if (shipFrom == null || destCountry == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUnableFoundShipToAddresss", locale));
            }
            GenericValue originCountry = shipFrom.getRelatedOne("CountryGeo", true);

            // weight: shippable weight, else the package weights, else the default
            BigDecimal weight = shippableWeight;
            List<BigDecimal> packageWeights = UtilGenerics.checkList(context.get("packageWeights"));
            if ((weight == null || weight.signum() <= 0) && UtilValidate.isNotEmpty(packageWeights)) {
                weight = BigDecimal.ZERO;
                for (BigDecimal w : packageWeights) {
                    weight = weight.add(w);
                }
            }
            if (weight == null || weight.signum() <= 0) {
                weight = decimalProperty(delegator, "shipment.default.weight.value", "1");
            }
            Pkg pkg = new Pkg();
            pkg.weight = weight.setScale(3, RoundingMode.HALF_UP).max(new BigDecimal("0.1"));
            pkg.length = decimalProperty(delegator, "shipment.dhl.estimate.length", "20");
            pkg.width = decimalProperty(delegator, "shipment.dhl.estimate.width", "15");
            pkg.height = decimalProperty(delegator, "shipment.dhl.estimate.height", "10");

            Addr origin = toAddr(shipFrom, originCountry.getString("geoCode"), null);
            Addr dest = toAddr(shipToAddress, destCountry.getString("geoCode"), null);
            Map<String, String> query = DhlRestMapper.rateQuery(restClient.getConfig().accountNumber, origin, dest, pkg,
                    ZonedDateTime.now(ZoneId.systemDefault()).plusDays(1), needsCustoms(origin.countryCode, dest.countryCode));
            // short cache: the same cart is rated many times while the buyer clicks through the checkout
            String cacheKey = restClient.getConfig().baseUrl + "|" + query;
            JsonNode response = cachedRates(cacheKey);
            if (response == null) {
                try {
                    response = restClient.call("GET", "/rates", query, null);
                } catch (DhlApiException e) {
                    // Important: DO NOT returnError here (it could roll back a transaction of the caller)
                    return apiFailure("rate request", e, true);
                }
                cacheRates(cacheKey, response);
            }
            Map<String, BigDecimal> rateMap = DhlRestMapper.parseRates(response);
            BigDecimal price = UtilValidate.isNotEmpty(productCode) ? rateMap.get(productCode) : null;
            if (price == null) {
                Debug.logInfo("DHL rates for product code " + productCode + ": " + rateMap, module);
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRateNotAvailable", locale));
            }
            Debug.logVerbose("DHL rate " + price + " " + DhlRestMapper.rateCurrency(response, productCode) + " for product " + productCode, module);
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("dhlRateCodeMap", new HashMap<String, BigDecimal>(rateMap));
            result.put("shippingEstimateAmount", price);
            return result;
        } catch (GenericEntityException e) {
            Debug.logError(e, "Failed to get DHL rate estimate: " + e.getMessage(), module);
            return ServiceUtil.returnError(e.getMessage());
        }
    }

    // ------------------------------------------------------------------ account registration (retired)

    /** DEPRECATED. The ShipIT account registration of the old XML gateway does not exist in the MyDHL API. */
    public static Map<String, Object> dhlRegisterInquire(DispatchContext dctx, Map<String, ? extends Object> context) {
        return ServiceUtil.returnError("DEPRECATED: the MyDHL API has no account registration. Set apiKey, apiSecret and accountNumber in ShipmentGatewayDhl");
    }

    // ------------------------------------------------------------------ shipment confirm (label)

    /**
     * POST /shipments: one call makes the shipment and the label. The service stores the tracking numbers and the
     * label on the route segment and sets SHRSCS_CONFIRMED. The dispatch confirmation number goes to trackingDigest.
     */
    public static Map<String, Object> dhlShipmentConfirm(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");

        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        if (UtilValidate.isEmpty(configId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlGatewayNotAvailable", locale));
        }
        final String segmentIdForRef = shipmentRouteSegmentId;
        try {
            GenericValue shipment = EntityQuery.use(delegator).from("Shipment").where("shipmentId", shipmentId).queryOne();
            if (shipment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentNotFoundId", locale) + " " + shipmentId);
            }
            GenericValue segment = EntityQuery.use(delegator).from("ShipmentRouteSegment")
                    .where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (segment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (!"DHL".equals(segment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            if (UtilValidate.isNotEmpty(segment.getString("carrierServiceStatusId")) && !"SHRSCS_NOT_STARTED".equals(segment.getString("carrierServiceStatusId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlRouteSegmentStatusNotStarted",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId,
                                "shipmentRouteSegmentStatus", segment.getString("carrierServiceStatusId")), locale));
            }
            GenericValue originPostal = segment.getRelatedOne("OriginPostalAddress", false);
            GenericValue destPostal = segment.getRelatedOne("DestPostalAddress", false);
            if (originPostal == null || destPostal == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue originCountry = originPostal.getRelatedOne("CountryGeo", false);
            GenericValue destCountry = destPostal.getRelatedOne("CountryGeo", false);
            if (originCountry == null || destCountry == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue method = EntityQuery.use(delegator).from("CarrierShipmentMethod").where("partyId", segment.get("carrierPartyId"),
                    "roleTypeId", "CARRIER", "shipmentMethodTypeId", segment.get("shipmentMethodTypeId")).queryOne();
            if (method == null || UtilValidate.isEmpty(method.getString("carrierServiceCode"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNoCarrierShipmentMethod",
                        UtilMisc.toMap("carrierPartyId", segment.get("carrierPartyId"), "shipmentMethodTypeId", segment.get("shipmentMethodTypeId")), locale));
            }
            List<GenericValue> packageSegs = segment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(packageSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (LabelMarker.isPending(segment)) {
                return ServiceUtil.returnError("DHL: " + LabelMarker.pendingText(segment));
            }
            Cfg cfgRow = Cfg.of(delegator, configId, resource);
            DhlRestClient restClient = client(cfgRow);
            if (UtilValidate.isEmpty(restClient.getConfig().accountNumber)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlGatewayNotAvailable", locale));
            }

            String currency = firstNonEmpty(segment.getString("currencyUomId"), shipment.getString("currencyUomId"),
                    EntityUtilProperties.getPropertyValue("general", "currency.uom.id.default", "EUR", delegator));
            ShipSpec spec = new ShipSpec();
            spec.plannedShipping = ZonedDateTime.now(ZoneId.systemDefault()).plusHours(1);
            spec.productCode = productCode(method.getString("carrierServiceCode"));
            spec.accountNumber = restClient.getConfig().accountNumber;
            spec.shipper = toAddr(originPostal, originCountry.getString("geoCode"), phone(segment.getRelatedOne("OriginTelecomNumber", false)));
            spec.receiver = toAddr(destPostal, destCountry.getString("geoCode"), phone(segment.getRelatedOne("DestTelecomNumber", false)));
            spec.currencyCode = currency;
            spec.description = "Goods of shipment " + shipmentId;
            String reference = LabelMarker.reference(shipmentId, segmentIdForRef);
            spec.reference = reference;
            spec.labelFormat = cfgRow.get("labelImageFormat", "shipment.dhl.label.image.format", "pdf");
            spec.customsDeclarable = needsCustoms(originCountry.getString("geoCode"), destCountry.getString("geoCode"));
            for (GenericValue psr : packageSegs) {
                GenericValue sp = psr.getRelatedOne("ShipmentPackage", false);
                Pkg p = new Pkg();
                p.weight = toKg(sp.getBigDecimal("weight"), sp.getString("weightUomId"));
                if (p.weight == null || p.weight.signum() <= 0) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsWeightValueNotFound",
                            UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId,
                                    "shipmentPackageSeqId", sp.getString("shipmentPackageSeqId")), locale));
                }
                GenericValue size = sp.getRelatedOne("ShipmentBoxType", false);
                if (size == null) {
                    size = sp;
                }
                String lengthUom = size.getString("dimensionUomId");
                p.length = orDefault(toCm(size.getBigDecimal("boxLength"), lengthUom), decimalProperty(delegator, "shipment.dhl.estimate.length", "20"));
                p.width = orDefault(toCm(size.getBigDecimal("boxWidth"), lengthUom), decimalProperty(delegator, "shipment.dhl.estimate.width", "15"));
                p.height = orDefault(toCm(size.getBigDecimal("boxHeight"), lengthUom), decimalProperty(delegator, "shipment.dhl.estimate.height", "10"));
                p.reference = sp.getString("shipmentPackageSeqId");
                spec.packages.add(p);
            }
            if (spec.customsDeclarable) {
                BigDecimal total = BigDecimal.ZERO;
                for (GenericValue item : shipment.getRelated("ShipmentItem", null, null, false)) {
                    List<GenericValue> issuances = item.getRelated("ItemIssuance", null, null, false);
                    if (issuances.isEmpty()) {
                        continue;
                    }
                    GenericValue orderItem = issuances.get(0).getRelatedOne("OrderItem", false);
                    GenericValue product = item.getRelatedOne("Product", false);
                    if (orderItem == null || orderItem.getBigDecimal("unitPrice") == null || item.getBigDecimal("quantity") == null) {
                        return ServiceUtil.returnError("DHL: customs data is incomplete for shipment item " + item.getString("shipmentItemSeqId")
                                + " of shipment " + shipmentId + " (order item, unit price or quantity is missing)");
                    }
                    CustomsLine line = new CustomsLine();
                    line.description = product != null && product.getString("productName") != null ? product.getString("productName") : "Goods";
                    line.unitPrice = orderItem.getBigDecimal("unitPrice");
                    line.quantity = item.getBigDecimal("quantity").setScale(0, RoundingMode.CEILING).intValue();
                    line.originCountryCode = originCountry.getString("geoCode");
                    spec.customsLines.add(line);
                    total = total.add(line.unitPrice.multiply(item.getBigDecimal("quantity")));
                }
                if (spec.customsLines.isEmpty()) {
                    return ServiceUtil.returnError("DHL: a shipment to " + destCountry.getString("geoCode") + " needs customs lines, but the shipment has no items");
                }
                // the package weight is shared by the lines
                BigDecimal share = spec.packages.stream().map(p -> p.weight).reduce(BigDecimal.ZERO, BigDecimal::add)
                        .divide(new BigDecimal(spec.customsLines.size()), 3, RoundingMode.HALF_UP);
                for (CustomsLine l : spec.customsLines) {
                    l.netWeight = share;
                    l.grossWeight = share;
                }
                spec.declaredValue = total.setScale(2, RoundingMode.HALF_UP);
                spec.invoiceNumber = shipmentId;
                spec.invoiceDate = new SimpleDateFormat("yyyy-MM-dd").format(shipment.getTimestamp("createdDate") != null
                        ? shipment.getTimestamp("createdDate") : new java.util.Date());
            }

            // the call is not idempotent: write the pending marker (own transaction) before it
            LabelMarker.mark(segment, reference);
            JsonNode response;
            try {
                response = restClient.call("POST", "/shipments", null, DhlRestMapper.shipRequest(spec));
            } catch (DhlApiException e) {
                if (LabelMarker.isDefiniteRejection(e.getStatus())) {
                    LabelMarker.clear(segment);
                }
                return apiFailure("shipment (label) request", e, false);
            }
            ShipResult result = DhlRestMapper.parseShip(response);
            if (UtilValidate.isEmpty(result.shipmentTrackingNumber)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlShipmentLabelError", locale)
                        + " (the pending marker " + reference + " stays on the route segment)");
            }
            applyShipResult(segment, packageSegs, result);
            Map<String, Object> ok = ServiceUtil.returnSuccess(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlShipmentConfirmed", locale));
            if (!result.warnings.isEmpty()) {
                ok.put("warnings", result.warnings);
            }
            return ok;
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL shipment confirm: data error: " + e);
        }
    }

    /** Store the result on the route segment and the package route segments. Status becomes SHRSCS_CONFIRMED. */
    static void applyShipResult(GenericValue segment, List<GenericValue> packageSegs, ShipResult result) throws GenericEntityException {
        if (UtilValidate.isNotEmpty(result.currencyCode) && result.totalCharge != null) {
            segment.set("currencyUomId", result.currencyCode);
            segment.set("actualCost", result.totalCharge);
        }
        segment.set("trackingIdNumber", result.shipmentTrackingNumber);
        // this also removes the pending marker
        segment.set("trackingDigest", UtilValidate.isNotEmpty(result.dispatchConfirmationNumber) ? result.dispatchConfirmationNumber : null);
        segment.put("carrierServiceStatusId", "SHRSCS_CONFIRMED");
        segment.store();
        for (int i = 0; i < packageSegs.size(); i++) {
            GenericValue seg = packageSegs.get(i);
            String tracking = i < result.packages.size() && UtilValidate.isNotEmpty(result.packages.get(i).trackingNumber)
                    ? result.packages.get(i).trackingNumber : result.shipmentTrackingNumber;
            seg.set("trackingCode", tracking);
            // one label file holds the labels of all packages: it is stored on the first package
            if (i == 0 && result.label != null) {
                seg.setBytes("labelImage", result.label);
            }
            seg.store();
        }
    }

    // ------------------------------------------------------------------ cancel pickup

    /**
     * DELETE /pickups/{dispatchConfirmationNumber}. The MyDHL API has no call to delete a shipment or a label: only a
     * pickup booking can be cancelled. Without the IN value dispatchConfirmationNumber the service reads trackingDigest
     * of the route segment. The route segment status does not change.
     */
    public static Map<String, Object> dhlCancelPickup(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        String number = (String) context.get("dispatchConfirmationNumber");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        try {
            if (UtilValidate.isEmpty(number)) {
                GenericValue segment = EntityQuery.use(delegator).from("ShipmentRouteSegment")
                        .where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
                if (segment == null || !"DHL".equals(segment.getString("carrierPartyId"))) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                            UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
                }
                number = segment.getString("trackingDigest");
            }
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL cancel pickup: data error: " + e);
        }
        if (UtilValidate.isEmpty(number)) {
            return ServiceUtil.returnError("DHL cancel pickup: no dispatch confirmation number (no pickup was booked)");
        }
        String requestor = context.get("requestorName") != null ? (String) context.get("requestorName") : "Scipio";
        String reason = context.get("reason") != null ? (String) context.get("reason") : "Cancelled in Scipio";
        DhlRestClient restClient = client(delegator, configId, resource);
        try {
            restClient.call("DELETE", "/pickups/" + DhlRestClient.pathSegment(number),
                    UtilMisc.toMap("requestorName", requestor, "reason", reason), null);
        } catch (DhlApiException e) {
            return apiFailure("cancel pickup request", e, false);
        }
        return ServiceUtil.returnSuccess("DHL pickup " + number + " cancelled");
    }

    // ------------------------------------------------------------------ tracking

    /** GET /shipments/{number}/tracking. The result has the list trackingActivities (date, time, typeCode, description, location, signedBy). */
    public static Map<String, Object> dhlTrackShipment(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        String trackingNumber;
        try {
            GenericValue segment = EntityQuery.use(delegator).from("ShipmentRouteSegment")
                    .where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (segment == null || !"DHL".equals(segment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            trackingNumber = segment.getString("trackingIdNumber");
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL tracking: data error: " + e);
        }
        if (UtilValidate.isEmpty(trackingNumber)) {
            return ServiceUtil.returnError("DHL tracking: the route segment has no tracking number");
        }
        DhlRestClient restClient = client(delegator, configId, resource);
        JsonNode response;
        try {
            response = restClient.call("GET", "/shipments/" + DhlRestClient.pathSegment(trackingNumber) + "/tracking",
                    UtilMisc.toMap("trackingView", "all-checkpoints", "levelOfDetail", "shipment"), null);
        } catch (DhlApiException e) {
            return apiFailure("tracking request", e, false);
        }
        Map<String, Object> result = ServiceUtil.returnSuccess();
        result.put("trackingActivities", new ArrayList<>(DhlRestMapper.parseTrack(response)));
        return result;
    }
}
