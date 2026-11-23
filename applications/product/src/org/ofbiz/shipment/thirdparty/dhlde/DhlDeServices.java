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
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilMisc;
import org.ofbiz.base.util.UtilProperties;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.entity.util.EntityUtilProperties;
import org.ofbiz.service.DispatchContext;
import org.ofbiz.service.ServiceUtil;
import org.ofbiz.shipment.shipment.ShipmentServices;
import org.ofbiz.shipment.thirdparty.LabelMarker;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.Addr;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.CustomsLine;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.ItemResult;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeMapper.ShipSpec;
import org.ofbiz.shipment.thirdparty.dhlde.DhlDeRestClient.DhlDeApiException;

import com.fasterxml.jackson.databind.JsonNode;

/**
 * DHL Germany (Parcel DE Shipping API v2): create a shipment and its label, delete a shipment, get a label again and
 * track a shipment. This replaces the retired business customer SOAP interface (GVAPI). See README.md in this package.
 */
public class DhlDeServices {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static final String resourceError = "ProductUiLabels";

    private static final Set<String> EU = new TreeSet<>(List.of("AT", "BE", "BG", "HR", "CY", "CZ", "DK", "EE", "FI", "FR", "DE", "GR", "HU",
            "IE", "IT", "LV", "LT", "LU", "MT", "NL", "PL", "PT", "RO", "SK", "SI", "ES", "SE"));

    /** Creates the REST client from a config. A test replaces the factory. */
    static volatile Function<DhlDeRestClient.Config, DhlDeRestClient> clientFactory = DhlDeRestClient::new;

    // ------------------------------------------------------------------ configuration

    /**
     * The config of one call: the gateway row is read once. A field of the ShipmentGatewayDhlDe row wins. When it is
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
                    row = EntityQuery.use(delegator).from("ShipmentGatewayDhlDe").where("shipmentGatewayConfigId", configId).queryOne();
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

    private static volatile boolean sandboxWarned = false;

    static DhlDeRestClient.Config loadConfig(Cfg c) {
        int timeout = 60;
        try {
            timeout = Integer.parseInt(c.get("connectTimeout", "shipment.dhlde.connect.timeout", "60"));
        } catch (NumberFormatException e) {
            Debug.logWarning("Invalid DHL Parcel DE connect timeout, using 60 seconds", module);
        }
        String baseUrl = c.get("baseUrl", "shipment.dhlde.base.url", "");
        if (UtilValidate.isEmpty(baseUrl)) {
            Debug.logWarning("DHL Parcel DE baseUrl is empty: using the SANDBOX host " + DhlDeRestClient.SANDBOX_URL
                    + ". A production install must set baseUrl to " + DhlDeRestClient.PRODUCTION_URL + ".", module);
            baseUrl = DhlDeRestClient.SANDBOX_URL;
        } else if (baseUrl.contains("sandbox") && !sandboxWarned) {
            sandboxWarned = true;
            Debug.logWarning("DHL Parcel DE uses the SANDBOX host " + baseUrl + ". Set baseUrl to " + DhlDeRestClient.PRODUCTION_URL + " for production.", module);
        }
        return new DhlDeRestClient.Config(baseUrl,
                c.get("apiKey", "shipment.dhlde.api.key", ""),
                c.get("apiSecret", "shipment.dhlde.api.secret", ""),
                c.get("userName", "shipment.dhlde.user.name", ""),
                c.get("password", "shipment.dhlde.password", ""),
                timeout);
    }

    private static DhlDeRestClient client(Cfg c) {
        return clientFactory.apply(loadConfig(c));
    }

    private static final Set<String> DOMESTIC_ONLY = Set.of("V01PAK", "V62KP", "V62WP");
    private static final Set<String> INTERNATIONAL_ONLY = Set.of("V53WPAK", "V54EPAK", "V66WPI");

    /**
     * Product by destination. A domestic destination (same country as the origin) needs a domestic product, any other
     * destination needs an international product. The product of the shipment method stays when it fits. Else the
     * config fields product (default V01PAK) and internationalProduct (default V53WPAK) apply.
     */
    static String chooseProduct(String code, boolean domestic, String domesticDefault, String internationalDefault) {
        String c = UtilValidate.isEmpty(code) ? "" : code.trim();
        if (domestic) {
            return c.isEmpty() || INTERNATIONAL_ONLY.contains(c) ? domesticDefault : c;
        }
        return c.isEmpty() || DOMESTIC_ONLY.contains(c) ? internationalDefault : c;
    }

    /** Real shipping cost of the shipment: the route segment cost, else the shipping charges of the orders. */
    static BigDecimal shippingCost(Delegator delegator, GenericValue shipment, GenericValue segment) throws GenericEntityException {
        BigDecimal cost = segment.getBigDecimal("actualTransportCost");
        if (cost != null && cost.signum() > 0) {
            return cost;
        }
        Set<String> orderIds = new TreeSet<>();
        for (GenericValue issuance : shipment.getRelated("ItemIssuance", null, null, false)) {
            if (issuance.getString("orderId") != null) {
                orderIds.add(issuance.getString("orderId"));
            }
        }
        BigDecimal sum = BigDecimal.ZERO;
        for (String orderId : orderIds) {
            for (GenericValue adj : EntityQuery.use(delegator).from("OrderAdjustment")
                    .where("orderId", orderId, "orderAdjustmentTypeId", "SHIPPING_CHARGES").queryList()) {
                if (adj.getBigDecimal("amount") != null) {
                    sum = sum.add(adj.getBigDecimal("amount"));
                }
            }
        }
        return sum.setScale(2, RoundingMode.HALF_UP);
    }

    private static DhlDeRestClient client(Delegator delegator, String configId, String resource) {
        return client(Cfg.of(delegator, configId, resource));
    }

    private static Map<String, Object> apiFailure(String what, DhlDeApiException e) {
        Debug.logError(e, "DHL Parcel DE " + what + ": " + e.getMessage(), module);
        return ServiceUtil.returnError("DHL Parcel DE " + what + " failed: " + e.getMessage());
    }

    private static boolean isDhlCarrier(GenericValue segment) {
        String c = segment.getString("carrierPartyId");
        return "DHL".equals(c) || "DHL_DE".equals(c);
    }

    private static GenericValue loadSegment(Delegator delegator, String shipmentId, String segmentId) throws GenericEntityException {
        return EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId).queryOne();
    }

    private static Addr toAddr(GenericValue postal, String countryCode, GenericValue telecom) {
        Addr a = new Addr();
        a.name1 = postal.getString("toName");
        a.name2 = postal.getString("attnName");
        a.street = postal.getString("address1");
        a.additional = postal.getString("address2");
        a.postalCode = postal.getString("postalCode");
        a.city = postal.getString("city");
        String state = postal.getString("stateProvinceGeoId");
        a.state = state == null ? null : state.substring(state.lastIndexOf('_') + 1);
        a.countryCode = countryCode;
        if (telecom != null) {
            String n = (telecom.getString("countryCode") == null ? "" : telecom.getString("countryCode"))
                    + (telecom.getString("areaCode") == null ? "" : telecom.getString("areaCode"))
                    + (telecom.getString("contactNumber") == null ? "" : telecom.getString("contactNumber"));
            a.phone = n.replace("-", "").replace(" ", "");
        }
        return a;
    }

    // ------------------------------------------------------------------ create shipment and label

    /**
     * POST /orders: one call makes the shipment and the label (includeDocs=include, PDF). The service stores the
     * shipment number, the routing code and the label on the route segment and sets SHRSCS_CONFIRMED.
     * The API makes one shipment for one parcel, so the route segment must have one package.
     */
    public static Map<String, Object> dhlDeShipmentCreate(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String segmentId = (String) context.get("shipmentRouteSegmentId");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        if (UtilValidate.isEmpty(configId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlGatewayNotAvailable", locale));
        }
        try {
            GenericValue shipment = EntityQuery.use(delegator).from("Shipment").where("shipmentId", shipmentId).queryOne();
            GenericValue segment = shipment == null ? null : loadSegment(delegator, shipmentId, segmentId);
            if (segment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId), locale));
            }
            if (!isDhlCarrier(segment)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId), locale));
            }
            String status = segment.getString("carrierServiceStatusId");
            if (UtilValidate.isNotEmpty(status) && !"SHRSCS_NOT_STARTED".equals(status)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlRouteSegmentStatusNotStarted",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus", status), locale));
            }
            GenericValue originPostal = segment.getRelatedOne("OriginPostalAddress", false);
            GenericValue destPostal = segment.getRelatedOne("DestPostalAddress", false);
            if (originPostal == null || destPostal == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId), locale));
            }
            GenericValue originCountry = originPostal.getRelatedOne("CountryGeo", false);
            GenericValue destCountry = destPostal.getRelatedOne("CountryGeo", false);
            if (originCountry == null || destCountry == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId), locale));
            }
            List<GenericValue> packageSegs = segment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(packageSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId), locale));
            }
            if (packageSegs.size() > 1) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlMultiplePackagesNotSupported", locale));
            }
            if (LabelMarker.isPending(segment)) {
                return ServiceUtil.returnError("DHL Parcel DE: " + LabelMarker.pendingText(segment));
            }
            GenericValue method = EntityQuery.use(delegator).from("CarrierShipmentMethod").where("partyId", segment.get("carrierPartyId"),
                    "roleTypeId", "CARRIER", "shipmentMethodTypeId", segment.get("shipmentMethodTypeId")).queryOne();

            Cfg cfgRow = Cfg.of(delegator, configId, resource);
            ShipSpec spec = new ShipSpec();
            spec.profile = cfgRow.get("profile", "shipment.dhlde.profile", "STANDARD_GRUPPENPROFIL");
            boolean domestic = originCountry.getString("geoCode").equals(destCountry.getString("geoCode"));
            spec.product = chooseProduct(method == null ? null : method.getString("carrierServiceCode"), domestic,
                    cfgRow.get("product", "shipment.dhlde.product", "V01PAK"),
                    cfgRow.get("internationalProduct", "shipment.dhlde.product.international", "V53WPAK"));
            String billing = cfgRow.get("billingNumber", "shipment.dhlde.billing.number", "");
            if (UtilValidate.isEmpty(billing)) {
                return ServiceUtil.returnError("DHL Parcel DE: the billing number is not configured (ShipmentGatewayDhlDe.billingNumber)");
            }
            spec.billingNumber = DhlDeMapper.billingNumberFor(billing, spec.product);
            String reference = LabelMarker.reference(shipmentId, segmentId);
            spec.refNo = reference;
            spec.shipper = toAddr(originPostal, originCountry.getString("geoCode"), segment.getRelatedOne("OriginTelecomNumber", false));
            spec.consignee = toAddr(destPostal, destCountry.getString("geoCode"), segment.getRelatedOne("DestTelecomNumber", false));
            spec.currencyCode = UtilValidate.isNotEmpty(segment.getString("currencyUomId")) ? segment.getString("currencyUomId") : "EUR";

            GenericValue sp = packageSegs.get(0).getRelatedOne("ShipmentPackage", false);
            BigDecimal kg = toKg(sp.getBigDecimal("weight"), sp.getString("weightUomId"));
            if (kg == null || kg.signum() <= 0) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsWeightValueNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId,
                                "shipmentPackageSeqId", sp.getString("shipmentPackageSeqId")), locale));
            }
            spec.weightGrams = DhlDeMapper.toGrams(kg);
            GenericValue size = sp.getRelatedOne("ShipmentBoxType", false);
            if (size == null) {
                size = sp;
            }
            String lengthUom = size.getString("dimensionUomId");
            spec.lengthMm = DhlDeMapper.toMm(orDefault(toCm(size.getBigDecimal("boxLength"), lengthUom), 30));
            spec.widthMm = DhlDeMapper.toMm(orDefault(toCm(size.getBigDecimal("boxWidth"), lengthUom), 20));
            spec.heightMm = DhlDeMapper.toMm(orDefault(toCm(size.getBigDecimal("boxHeight"), lengthUom), 10));

            spec.customs = needsCustoms(originCountry.getString("geoCode"), destCountry.getString("geoCode"));
            if (spec.customs) {
                for (GenericValue item : shipment.getRelated("ShipmentItem", null, null, false)) {
                    List<GenericValue> issuances = item.getRelated("ItemIssuance", null, null, false);
                    if (issuances.isEmpty()) {
                        continue;
                    }
                    GenericValue orderItem = issuances.get(0).getRelatedOne("OrderItem", false);
                    GenericValue product = item.getRelatedOne("Product", false);
                    if (orderItem == null || orderItem.getBigDecimal("unitPrice") == null || item.getBigDecimal("quantity") == null) {
                        return ServiceUtil.returnError("DHL Parcel DE: customs data is incomplete for shipment item " + item.getString("shipmentItemSeqId")
                                + " of shipment " + shipmentId + " (order item, unit price or quantity is missing)");
                    }
                    CustomsLine line = new CustomsLine();
                    line.description = product != null && product.getString("productName") != null ? product.getString("productName") : "Goods";
                    line.quantity = item.getBigDecimal("quantity").setScale(0, RoundingMode.CEILING).intValue();
                    line.value = orderItem.getBigDecimal("unitPrice").multiply(item.getBigDecimal("quantity")).setScale(2, RoundingMode.HALF_UP);
                    line.originCountryCode = originCountry.getString("geoCode");
                    spec.customsLines.add(line);
                }
                if (spec.customsLines.isEmpty()) {
                    return ServiceUtil.returnError("DHL Parcel DE: a shipment to " + destCountry.getString("geoCode") + " needs customs lines, but the shipment has no items");
                }
                spec.postalCharges = shippingCost(delegator, shipment, segment);
                int share = Math.max(1, spec.weightGrams / spec.customsLines.size());
                for (CustomsLine l : spec.customsLines) {
                    l.weightGrams = share;
                }
            }

            DhlDeRestClient restClient = client(cfgRow);
            // the call is not idempotent: write the pending marker (own transaction) before it
            LabelMarker.mark(segment, reference);
            JsonNode response;
            try {
                response = restClient.call("POST", DhlDeRestClient.SHIPPING_PATH + "/orders",
                        UtilMisc.toMap("includeDocs", "include", "docFormat", "PDF", "validate", "false"), DhlDeMapper.orderRequest(spec));
            } catch (DhlDeApiException e) {
                if (LabelMarker.isDefiniteRejection(e.getStatus())) {
                    LabelMarker.clear(segment);
                }
                return apiFailure("shipment request", e);
            }
            List<ItemResult> items = DhlDeMapper.parseItems(response);
            if (items.isEmpty() || !items.get(0).ok() || UtilValidate.isEmpty(items.get(0).shipmentNo)) {
                if (!items.isEmpty() && LabelMarker.isDefiniteRejection(items.get(0).status)) {
                    LabelMarker.clear(segment);
                }
                String why = items.isEmpty() ? "no item in the answer (the pending marker " + reference + " stays)" : items.get(0).statusText + " " + items.get(0).messages;
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlShipmentLabelError", locale) + " " + why);
            }
            ItemResult item = items.get(0);
            storeResult(segment, packageSegs.get(0), item);
            return ServiceUtil.returnSuccess(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlShipmentConfirmed", locale));
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL Parcel DE shipment create: data error: " + e);
        }
    }

    /** Store shipment number, routing code and label. Status becomes SHRSCS_CONFIRMED. */
    static void storeResult(GenericValue segment, GenericValue packageSeg, ItemResult item) throws GenericEntityException {
        segment.set("trackingIdNumber", item.shipmentNo);
        // this also removes the pending marker
        segment.set("trackingDigest", UtilValidate.isNotEmpty(item.routingCode) ? item.routingCode : null);
        segment.put("carrierServiceStatusId", "SHRSCS_CONFIRMED");
        segment.store();
        packageSeg.set("trackingCode", item.shipmentNo);
        if (item.label != null) {
            packageSeg.setBytes("labelImage", item.label);
        }
        packageSeg.store();
    }

    // ------------------------------------------------------------------ delete shipment

    /** DELETE /orders: only possible before the end-of-day manifest. Status becomes SHRSCS_VOIDED. */
    public static Map<String, Object> dhlDeShipmentDelete(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String segmentId = (String) context.get("shipmentRouteSegmentId");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        try {
            GenericValue segment = loadSegment(delegator, shipmentId, segmentId);
            if (segment == null || !isDhlCarrier(segment)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId), locale));
            }
            String status = segment.getString("carrierServiceStatusId");
            if (!"SHRSCS_CONFIRMED".equals(status) && !"SHRSCS_ACCEPTED".equals(status)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentStatusMustBeConfirmedOrAccepted",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus", status), locale));
            }
            String shipmentNo = segment.getString("trackingIdNumber");
            if (UtilValidate.isEmpty(shipmentNo)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingIdNumberWasNotSet", locale));
            }
            DhlDeRestClient restClient = client(delegator, configId, resource);
            JsonNode response;
            try {
                response = restClient.call("DELETE", DhlDeRestClient.SHIPPING_PATH + "/orders", UtilMisc.toMap("profile",
                        Cfg.of(delegator, configId, resource).get("profile", "shipment.dhlde.profile", "STANDARD_GRUPPENPROFIL"), "shipment", shipmentNo), null);
            } catch (DhlDeApiException e) {
                return apiFailure("delete request", e);
            }
            List<ItemResult> items = DhlDeMapper.parseItems(response);
            if (items.isEmpty() || !items.get(0).ok()) {
                String why = items.isEmpty() ? "no item in the answer" : items.get(0).statusText + " " + items.get(0).messages;
                return ServiceUtil.returnError("DHL Parcel DE delete failed: " + why);
            }
            segment.put("carrierServiceStatusId", "SHRSCS_VOIDED");
            segment.store();
            return ServiceUtil.returnSuccess("DHL shipment " + shipmentNo + " deleted");
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL Parcel DE shipment delete: data error: " + e);
        }
    }

    // ------------------------------------------------------------------ get the label again

    /** GET /orders: fetch the label of a shipment that exists and store it again on the first package. */
    public static Map<String, Object> dhlDeLabelGet(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String segmentId = (String) context.get("shipmentRouteSegmentId");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        try {
            GenericValue segment = loadSegment(delegator, shipmentId, segmentId);
            if (segment == null || !isDhlCarrier(segment)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId), locale));
            }
            String shipmentNo = segment.getString("trackingIdNumber");
            if (UtilValidate.isEmpty(shipmentNo)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingIdNumberWasNotSet", locale));
            }
            List<GenericValue> packageSegs = segment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(packageSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", segmentId), locale));
            }
            DhlDeRestClient restClient = client(delegator, configId, resource);
            JsonNode response;
            try {
                response = restClient.call("GET", DhlDeRestClient.SHIPPING_PATH + "/orders",
                        UtilMisc.toMap("shipment", shipmentNo, "docFormat", "PDF", "includeDocs", "include"), null);
            } catch (DhlDeApiException e) {
                return apiFailure("label request", e);
            }
            List<ItemResult> items = DhlDeMapper.parseItems(response);
            if (items.isEmpty() || !items.get(0).ok() || items.get(0).label == null) {
                return ServiceUtil.returnError("DHL Parcel DE label request: the answer has no label");
            }
            GenericValue first = packageSegs.get(0);
            first.setBytes("labelImage", items.get(0).label);
            first.store();
            return ServiceUtil.returnSuccess("DHL label of shipment " + shipmentNo + " stored");
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL Parcel DE label get: data error: " + e);
        }
    }

    // ------------------------------------------------------------------ tracking

    /**
     * Tracking with the DHL Shipment Tracking API (GET /track/shipments, service parcel-de, API key only). The result
     * has trackingSummary and the list trackingActivities. This API is not part of the Parcel DE Shipping OpenAPI file.
     */
    public static Map<String, Object> dhlDeTrack(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String segmentId = (String) context.get("shipmentRouteSegmentId");
        Map<String, Object> gateway = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String configId = (String) gateway.get("shipmentGatewayConfigId");
        String resource = (String) gateway.get("configProps");
        String trackingNumber;
        try {
            GenericValue segment = loadSegment(delegator, shipmentId, segmentId);
            if (segment == null || !isDhlCarrier(segment)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentDhlNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", segmentId, "shipmentId", shipmentId), locale));
            }
            trackingNumber = segment.getString("trackingIdNumber");
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError("DHL Parcel DE tracking: data error: " + e);
        }
        if (UtilValidate.isEmpty(trackingNumber)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingIdNumberWasNotSet", locale));
        }
        DhlDeRestClient restClient = client(delegator, configId, resource);
        JsonNode response;
        try {
            response = restClient.callWithKey("GET", "/track/shipments", UtilMisc.toMap("trackingNumber", trackingNumber, "service", "parcel-de"));
        } catch (DhlDeApiException e) {
            return apiFailure("tracking request", e);
        }
        Map<String, Object> result = ServiceUtil.returnSuccess();
        result.put("trackingSummary", DhlDeMapper.trackStatus(response));
        result.put("trackingActivities", new ArrayList<>(DhlDeMapper.parseTrack(response)));
        return result;
    }

    // ------------------------------------------------------------------ helpers

    static boolean needsCustoms(String fromCountry, String toCountry) {
        if (fromCountry == null || toCountry == null || fromCountry.equals(toCountry)) {
            return false;
        }
        return !(EU.contains(fromCountry) && EU.contains(toCountry));
    }

    static BigDecimal toKg(BigDecimal weight, String weightUomId) {
        if (weight == null) {
            return null;
        }
        if ("WT_g".equals(weightUomId)) {
            return weight.divide(new BigDecimal("1000"), 6, RoundingMode.HALF_UP);
        } else if ("WT_lb".equals(weightUomId)) {
            return weight.multiply(new BigDecimal("0.45359237"));
        } else if ("WT_oz".equals(weightUomId)) {
            return weight.multiply(new BigDecimal("0.028349523"));
        }
        return weight;
    }

    static BigDecimal toCm(BigDecimal length, String lengthUomId) {
        if (length == null) {
            return null;
        }
        if ("LEN_mm".equals(lengthUomId)) {
            return length.divide(BigDecimal.TEN, 3, RoundingMode.HALF_UP);
        } else if ("LEN_m".equals(lengthUomId)) {
            return length.multiply(new BigDecimal("100"));
        } else if ("LEN_in".equals(lengthUomId)) {
            return length.multiply(new BigDecimal("2.54"));
        } else if ("LEN_ft".equals(lengthUomId)) {
            return length.multiply(new BigDecimal("30.48"));
        }
        return length;
    }

    private static BigDecimal orDefault(BigDecimal v, int fallbackCm) {
        return v == null || v.signum() <= 0 ? new BigDecimal(fallbackCm) : v;
    }
}
