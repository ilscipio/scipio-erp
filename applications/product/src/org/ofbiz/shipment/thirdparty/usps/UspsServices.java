/*******************************************************************************
 * Licensed to the Apache Software Foundation (ASF) under one
 * or more contributor license agreements.  See the NOTICE file
 * distributed with this work for additional information
 * regarding copyright ownership.  The ASF licenses this file
 * to you under the Apache License, Version 2.0 (the
 * "License"); you may not use this file except in compliance
 * with the License.  You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing,
 * software distributed under the License is distributed on an
 * "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
 * KIND, either express or implied.  See the License for the
 * specific language governing permissions and limitations
 * under the License.
 *******************************************************************************/
/*
 * Changes to this file: Copyright (C) Ilscipio GmbH. The changes are licensed
 * under the GNU Affero General Public License, version 3, or a commercial
 * license from Ilscipio GmbH (file LICENSE). The original code stays under
 * the Apache License, version 2.0, as stated above.
 */

package org.ofbiz.shipment.thirdparty.usps;

import java.io.FileOutputStream;
import java.io.IOException;
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilGenerics;
import org.ofbiz.base.util.UtilMisc;
import org.ofbiz.base.util.UtilProperties;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.party.contact.ContactMechWorker;
import org.ofbiz.product.store.ProductStoreWorker;
import org.ofbiz.service.DispatchContext;
import org.ofbiz.service.GenericServiceException;
import org.ofbiz.service.LocalDispatcher;
import org.ofbiz.service.ModelService;
import org.ofbiz.service.ServiceUtil;
import org.ofbiz.shipment.shipment.ShipmentServices;
import org.ofbiz.shipment.shipment.ShipmentWorker;

import com.fasterxml.jackson.databind.JsonNode;

/**
 * USPS services on the USPS APIs v3 (REST + OAuth 2.0). USPS Web Tools (XML) ended on 2026-01-25.
 * The service names and attributes are the same as with Web Tools. Only the transport and the mapping changed.
 * A service without a v3 equivalent returns a clear error. See README.md in this package.
 */
public class UspsServices {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());
    public final static String resourceError = "ProductUiLabels";
    public final static String shipmentPropertiesFile = "shipment.properties";

    static final String NO_V3_EQUIVALENT = "This USPS service is not available. USPS Web Tools ended on 2026-01-25"
            + " and the USPS APIs v3 have no equivalent: ";

    private static List<String> domesticCountries = new LinkedList<String>();
    // Countries treated as domestic for rate enquiries
    static {
        domesticCountries.add("USA");
        domesticCountries.add("ASM");
        domesticCountries.add("GU");
        domesticCountries = Collections.unmodifiableList(domesticCountries);
    }

    // ------------------------------------------------------------------------------------------ helpers

    private static UspsApiClient client(Delegator delegator, Map<String, ? extends Object> context) {
        return UspsApiClient.create(UspsConfig.forGateway(delegator,
                (String) context.get("shipmentGatewayConfigId"), (String) context.get("configProps")));
    }

    private static UspsApiClient client(Delegator delegator, String shipmentGatewayConfigId, String resource) {
        return UspsApiClient.create(UspsConfig.forGateway(delegator, shipmentGatewayConfigId, resource));
    }

    private static void logRequestError(UspsRequestException e) {
        if (e instanceof UspsConfigurationException) {
            Debug.logError(e.getMessage(), module);
        } else {
            Debug.logError(e, module);
        }
    }

    private static Map<String, Object> notAvailable(String serviceName, String hint) {
        return ServiceUtil.returnError(NO_V3_EQUIVALENT + serviceName + ". " + hint);
    }

    private static BigDecimal toDecimal(Object value) {
        if (value == null || value.toString().trim().isEmpty()) {
            return null;
        }
        return new BigDecimal(value.toString().trim());
    }

    /** The ZIP of the inventory facility of a product store (SHIP_ORIG_LOCATION, else PRIMARY_LOCATION). */
    private static String originationZip(Delegator delegator, String productStoreId) {
        GenericValue productStore = ProductStoreWorker.getProductStore(productStoreId, delegator);
        if (productStore != null && productStore.get("inventoryFacilityId") != null) {
            GenericValue facilityContactMech = ContactMechWorker.getFacilityContactMechByPurpose(delegator,
                    productStore.getString("inventoryFacilityId"), UtilMisc.toList("SHIP_ORIG_LOCATION", "PRIMARY_LOCATION"));
            if (facilityContactMech != null) {
                try {
                    GenericValue shipFromAddress = EntityQuery.use(delegator).from("PostalAddress")
                            .where("contactMechId", facilityContactMech.getString("contactMechId")).queryOne();
                    if (shipFromAddress != null) {
                        return shipFromAddress.getString("postalCode");
                    }
                } catch (GenericEntityException e) {
                    Debug.logError(e, module);
                }
            }
        }
        return null;
    }

    private static String carrierServiceCode(Delegator delegator, Map<String, ? extends Object> context) {
        try {
            GenericValue carrierShipmentMethod = EntityQuery.use(delegator).from("CarrierShipmentMethod")
                    .where("shipmentMethodTypeId", (String) context.get("shipmentMethodTypeId"), "partyId",
                            (String) context.get("carrierPartyId"), "roleTypeId", (String) context.get("carrierRoleTypeId"))
                    .queryOne();
            if (carrierShipmentMethod != null) {
                return carrierShipmentMethod.getString("carrierServiceCode");
            }
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
        }
        return null;
    }

    private static BigDecimal maxEstimateWeight(UspsConfig cfg) {
        String s = cfg.get("maxEstimateWeight", "shipment.usps.max.estimate.weight", "70");
        try {
            return new BigDecimal(s);
        } catch (NumberFormatException e) {
            Debug.logWarning("Error parsing max estimate weight string [" + s + "], using default instead", module);
            return new BigDecimal("70");
        }
    }

    /** The weights in pounds of the packages of an estimate. */
    private static List<BigDecimal> estimatePackageWeights(DispatchContext dctx, Map<String, ? extends Object> context, UspsConfig cfg) {
        BigDecimal shippableWeight = (BigDecimal) context.get("shippableWeight");
        List<Map<String, Object>> shippableItemInfo = UtilGenerics.checkList(context.get("shippableItemInfo"));
        List<Map<String, BigDecimal>> packages = ShipmentWorker.getPackageSplit(dctx, shippableItemInfo, maxEstimateWeight(cfg));
        boolean isOnePackage = packages.size() == 1; // use shippableWeight if there's only one package
        List<BigDecimal> weights = new ArrayList<>();
        for (Map<String, BigDecimal> packageMap : packages) {
            BigDecimal packageWeight = isOnePackage ? shippableWeight
                    : ShipmentWorker.calcPackageWeight(dctx, packageMap, shippableItemInfo, BigDecimal.ZERO, null);
            if (packageWeight.compareTo(BigDecimal.ZERO) != 0) {
                weights.add(packageWeight);
            }
        }
        return weights;
    }

    /** Weight of a shipment package in pounds. */
    private static BigDecimal packageWeightPounds(LocalDispatcher dispatcher, GenericValue shipmentPackage, Locale locale)
            throws UspsRequestException {
        String weightStr = shipmentPackage.getString("weight");
        if (UtilValidate.isEmpty(weightStr)) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsWeightNotFound",
                    UtilMisc.toMap("shipmentId", shipmentPackage.getString("shipmentId"),
                            "shipmentPackageSeqId", shipmentPackage.getString("shipmentPackageSeqId")), locale));
        }
        BigDecimal weight;
        try {
            weight = new BigDecimal(weightStr);
        } catch (NumberFormatException nfe) {
            throw new UspsRequestException("Package weight is not a number: " + weightStr);
        }
        String weightUomId = shipmentPackage.getString("weightUomId");
        if (UtilValidate.isEmpty(weightUomId) || "WT_lb".equals(weightUomId)) {
            return weight;
        }
        try {
            Map<String, Object> result = dispatcher.runSync("convertUom", UtilMisc.<String, Object>toMap(
                    "uomId", weightUomId, "uomIdTo", "WT_lb", "originalValue", weight));
            if (ServiceUtil.isError(result)) {
                throw new UspsRequestException(ServiceUtil.getErrorMessage(result));
            }
            if (ModelService.RESPOND_SUCCESS.equals(result.get(ModelService.RESPONSE_MESSAGE)) && result.get("convertedValue") != null) {
                return (BigDecimal) result.get("convertedValue");
            }
        } catch (GenericServiceException ex) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsWeightConversionError",
                    UtilMisc.toMap("errorString", ex.getMessage()), locale));
        }
        throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsWeightUnsupported",
                UtilMisc.toMap("weightUomId", weightUomId, "shipmentId", shipmentPackage.getString("shipmentId"),
                        "shipmentPackageSeqId", shipmentPackage.getString("shipmentPackageSeqId"), "weightUom", "WT_lb"), locale));
    }

    /** Package size in inches: the box type of the package, else the default size of the configuration. */
    private static UspsV3.Dimensions packageDimensions(GenericValue shipmentPackage, UspsConfig cfg) {
        try {
            if (shipmentPackage != null && UtilValidate.isNotEmpty(shipmentPackage.getString("shipmentBoxTypeId"))) {
                GenericValue box = shipmentPackage.getRelatedOne("ShipmentBoxType", true);
                if (box != null) {
                    BigDecimal l = box.getBigDecimal("boxLength");
                    BigDecimal w = box.getBigDecimal("boxWidth");
                    BigDecimal h = box.getBigDecimal("boxHeight");
                    if (l != null && w != null && h != null && l.signum() > 0 && w.signum() > 0 && h.signum() > 0) {
                        if ("LEN_cm".equals(box.getString("dimensionUomId"))) {
                            BigDecimal f = new BigDecimal("0.393701");
                            return new UspsV3.Dimensions(l.multiply(f).setScale(2, RoundingMode.CEILING),
                                    w.multiply(f).setScale(2, RoundingMode.CEILING), h.multiply(f).setScale(2, RoundingMode.CEILING));
                        }
                        return new UspsV3.Dimensions(l, w, h);
                    }
                }
            }
        } catch (GenericEntityException e) {
            Debug.logWarning("USPS: cannot read the box type of the package: " + e.getMessage(), module);
        }
        return UspsV3.Dimensions.fromConfig(cfg);
    }

    // A short rate cache: the same package on the same route gets the same price for a few minutes.
    static final long RATE_CACHE_TTL_MILLIS = 5 * 60 * 1000L;
    private static final java.util.concurrent.ConcurrentHashMap<String, Object[]> RATE_CACHE = new java.util.concurrent.ConcurrentHashMap<>();

    private interface RateCall {
        JsonNode call() throws UspsRequestException;
    }

    /** The cached rate option for a key, or the result of the call (a null result is not cached). */
    private static JsonNode cachedOption(String key, RateCall call) throws UspsRequestException {
        long now = System.currentTimeMillis();
        Object[] hit = RATE_CACHE.get(key);
        if (hit != null && now - (Long) hit[1] < RATE_CACHE_TTL_MILLIS) {
            return (JsonNode) hit[0];
        }
        JsonNode option = call.call();
        if (option != null) {
            if (RATE_CACHE.size() > 1000) {
                RATE_CACHE.clear();
            }
            RATE_CACHE.put(key, new Object[] {option, now});
        }
        return option;
    }

    static void clearRateCache() {
        RATE_CACHE.clear();
    }

    private static String zip5(String zip) {
        return zip == null ? "" : zip.trim().substring(0, Math.min(5, zip.trim().length()));
    }

    private static String rateKey(String scope, UspsConfig cfg, String origin, String destination, BigDecimal weightLb,
            UspsV3.Dimensions dims, String mailClass) {
        return scope + "|" + cfg.baseUrl() + "|" + cfg.paymentAccountNumber() + "|" + zip5(origin) + "|" + zip5(destination) + "|"
                + weightLb.setScale(2, RoundingMode.CEILING) + "|" + dims.length + "x" + dims.width + "x" + dims.height + "|" + mailClass;
    }

    /** Price and zone of the best rate option for one package. Throws when USPS has no price. */
    private static JsonNode domesticRate(UspsApiClient client, String originZip, String destinationZip, BigDecimal weightLb,
            UspsV3.Dimensions dims, String mailClass) throws UspsRequestException {
        JsonNode option = cachedOption(rateKey("dom", client.getConfig(), originZip, destinationZip, weightLb, dims, mailClass), () ->
                UspsV3.pickRateOption(client.postJson("/prices/v3/total-rates/search",
                        UspsV3.domesticRateRequest(client.getConfig(), originZip, destinationZip, weightLb, dims, mailClass)), mailClass));
        if (option == null) {
            throw new UspsRequestException("USPS has no " + mailClass + " rate for this package.");
        }
        return option;
    }

    // ------------------------------------------------------------------------------------------ rates

    public static Map<String, Object> uspsRateInquire(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");

        // check for 0 weight
        BigDecimal shippableWeight = (BigDecimal) context.get("shippableWeight");
        if (shippableWeight.compareTo(BigDecimal.ZERO) == 0) {
            return ServiceUtil.returnFailure(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsShippableWeightMustGreaterThanZero", locale));
        }

        String originationZip = originationZip(delegator, (String) context.get("productStoreId"));
        if (UtilValidate.isEmpty(originationZip)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineOriginationZip", locale));
        }

        String destinationZip = null;
        String shippingContactMechId = (String) context.get("shippingContactMechId");
        if (UtilValidate.isNotEmpty(shippingContactMechId)) {
            try {
                GenericValue shipToAddress = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", shippingContactMechId).queryOne();
                if (shipToAddress != null) {
                    if (!domesticCountries.contains(shipToAddress.getString("countryGeoId"))) {
                        return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                                "FacilityShipmentUspsRateInquiryOnlyInUsDestinations", locale));
                    }
                    destinationZip = shipToAddress.getString("postalCode");
                }
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
            }
        }
        if (UtilValidate.isEmpty(destinationZip)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineDestinationZip", locale));
        }

        String mailClass = UspsV3.mailClassFor(carrierServiceCode(delegator, context));
        if (mailClass == null) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineServiceCode", locale));
        }

        UspsApiClient client = client(delegator, context);
        UspsV3.Dimensions dims = UspsV3.Dimensions.fromConfig(client.getConfig());
        BigDecimal estimateAmount = BigDecimal.ZERO;
        try {
            for (BigDecimal packageWeight : estimatePackageWeights(dctx, context, client.getConfig())) {
                estimateAmount = estimateAmount.add(UspsV3.optionPrice(
                        domesticRate(client, originationZip, destinationZip, packageWeight, dims, mailClass)));
            }
        } catch (UspsRequestException e) {
            if (e.getHttpStatus() == 0 || e.getHttpStatus() >= 500 || e instanceof UspsConfigurationException || e.getHttpStatus() == 401
                    || e.getHttpStatus() == 403 || e.getHttpStatus() == 429) {
                logRequestError(e);
                return ServiceUtil.returnFailure(UtilProperties.getMessage(resourceError,
                        "FacilityShipmentUspsRateDomesticSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
            }
            Debug.logInfo("USPS: no valid postage rate (cause: " + e.getMessage() + ")", module);
            return ServiceUtil.returnFailure(UtilProperties.getMessage(resourceError, "FacilityShipmentRateNotAvailable", locale));
        }

        Map<String, Object> result = ServiceUtil.returnSuccess();
        result.put("shippingEstimateAmount", estimateAmount);
        return result;
    }

    public static Map<String, Object> uspsInternationalRateInquire(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");

        BigDecimal shippableWeight = (BigDecimal) context.get("shippableWeight");
        if (shippableWeight.compareTo(BigDecimal.ZERO) == 0) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsShippableWeightMustGreaterThanZero", locale));
        }

        String countryCode = null;
        String foreignPostalCode = null;
        String shippingContactMechId = (String) context.get("shippingContactMechId");
        if (UtilValidate.isNotEmpty(shippingContactMechId)) {
            try {
                GenericValue shipToAddress = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", shippingContactMechId).queryOne();
                if (shipToAddress != null) {
                    if (domesticCountries.contains(shipToAddress.get("countryGeoId"))) {
                        return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                                "FacilityShipmentUspsRateInternationCannotBeUsedForUsDestinations", locale));
                    }
                    foreignPostalCode = shipToAddress.getString("postalCode");
                    if (UtilValidate.isNotEmpty(shipToAddress.getString("countryGeoId"))) {
                        GenericValue countryGeo = shipToAddress.getRelatedOne("CountryGeo", true);
                        if (countryGeo != null) {
                            countryCode = countryGeo.getString("geoCode"); // ISO 3166 alpha-2
                        }
                    }
                } else {
                    Debug.logError("Could not find ship-to address for contactMechId '" + shippingContactMechId + "'", module);
                }
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
            }
        }
        if (UtilValidate.isEmpty(countryCode)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineDestinationCountry", locale));
        }

        String serviceCode = carrierServiceCode(delegator, context);
        if (UtilValidate.isEmpty(serviceCode)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineServiceCode", locale));
        }
        String mailClass = UspsV3.intlMailClassFor(serviceCode);
        if (mailClass == null) {
            return ServiceUtil.returnError("USPS service code [" + serviceCode + "] has no international mail class in the USPS APIs v3"
                    + " (Global Express Guaranteed ended on 2024-09-29). Use PRIORITY_MAIL_INTERNATIONAL, PRIORITY_MAIL_EXPRESS_INTERNATIONAL"
                    + " or FIRST-CLASS_PACKAGE_INTERNATIONAL_SERVICE.");
        }
        String originZip = originationZip(delegator, (String) context.get("productStoreId"));
        if (UtilValidate.isEmpty(originZip)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsUnableDetermineOriginationZip", locale));
        }

        UspsApiClient client = client(delegator, context);
        UspsV3.Dimensions dims = UspsV3.Dimensions.fromConfig(client.getConfig());
        BigDecimal estimateAmount = BigDecimal.ZERO;
        try {
            final String cc = countryCode;
            final String fpc = foreignPostalCode;
            for (BigDecimal packageWeight : estimatePackageWeights(dctx, context, client.getConfig())) {
                JsonNode option = cachedOption(rateKey("intl|" + cc + "|" + fpc, client.getConfig(), originZip, "", packageWeight, dims, mailClass), () ->
                        UspsV3.pickRateOption(client.postJson("/international-prices/v3/total-rates/search",
                                UspsV3.internationalRateRequest(client.getConfig(), originZip, fpc, cc,
                                        packageWeight, dims, mailClass)), mailClass));
                if (option == null) {
                    Debug.logInfo("USPS International Rate Calculation returned no " + mailClass + " rate", module);
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRateNotAvailable", locale));
                }
                estimateAmount = estimateAmount.add(UspsV3.optionPrice(option));
            }
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRateInternationalSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }

        Map<String, Object> result = ServiceUtil.returnSuccess();
        result.put("shippingEstimateAmount", estimateAmount);
        return result;
    }

    /** Direct domestic rate for one package (pounds and ounces). */
    public static Map<String, Object> uspsDomesticRate(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String serviceName = (String) context.get("service");
        String mailClass = UspsV3.mailClassFor(serviceName);
        if (mailClass == null) {
            return ServiceUtil.returnError("Unknown USPS service [" + serviceName + "]. Use PRIORITY, EXPRESS, PARCEL, FIRST CLASS, MEDIA, LIBRARY, BPM"
                    + " or a USPS APIs v3 mail class such as USPS_GROUND_ADVANTAGE.");
        }
        BigDecimal weight;
        try {
            weight = UspsV3.toPounds(toDecimal(context.get("pounds")), toDecimal(context.get("ounces")));
        } catch (NumberFormatException e) {
            return ServiceUtil.returnError("Pounds and ounces must be numbers.");
        }
        UspsApiClient client = client(delegator, context);
        try {
            JsonNode option = domesticRate(client, (String) context.get("originZip"), (String) context.get("destinationZip"), weight,
                    UspsV3.Dimensions.fromConfig(client.getConfig()), mailClass);
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("zone", UspsV3.optionZone(option) != null ? UspsV3.optionZone(option) : "");
            result.put("postage", UspsV3.optionPrice(option).toPlainString());
            // The USPS APIs v3 send no APO/FPO restriction codes: restrictionCodes and restrictionDesc stay empty.
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRateDomesticSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    // ------------------------------------------------------------------------------------------ tracking, addresses

    public static Map<String, Object> uspsTrackConfirm(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String trackingId = (String) context.get("trackingId");
        if (UtilValidate.isEmpty(trackingId)) {
            return ServiceUtil.returnError("A tracking number is required.");
        }
        try {
            JsonNode json = client(delegator, context).getJson("/tracking/v3/tracking/" + UspsApiClient.enc(trackingId.trim()),
                    Map.of("expand", "DETAIL"));
            UspsV3.Tracking tracking = UspsV3.parseTracking(json);
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("trackingSummary", tracking.summary);
            result.put("trackingDetailList", tracking.details);
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsTrackingSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    public static Map<String, Object> uspsAddressValidation(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String state = (String) context.get("state");
        String city = (String) context.get("city");
        String zip5 = (String) context.get("zip5");
        if ((UtilValidate.isEmpty(state) && UtilValidate.isEmpty(city) && UtilValidate.isEmpty(zip5)) ||    // No state, city or zip5
             (UtilValidate.isEmpty(zip5) && (UtilValidate.isEmpty(state) || UtilValidate.isEmpty(city)))) {  // Both state and city are required if no zip5
            Debug.logError("USPS address validation requires either zip5 or city and state", module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsAddressValidationStateAndCityOrZipRqd", locale));
        }
        try {
            JsonNode json = client(delegator, context).getJson("/addresses/v3/address", UspsV3.addressQuery(
                    (String) context.get("firmName"), (String) context.get("address1"), (String) context.get("address2"),
                    city, state, zip5, (String) context.get("zip4")));
            if (json.path("address").isMissingNode()) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                        "FacilityShipmentUspsAddressValidationIncompleteResponse", locale));
            }
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.putAll(UspsV3.parseAddress(json));
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsAddressValidationSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    public static Map<String, Object> uspsCityStateLookup(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String zip5 = (String) context.get("zip5");
        try {
            JsonNode json = client(delegator, context).getJson("/addresses/v3/city-state", Map.of("ZIPCode", zip5 == null ? "" : zip5.trim()));
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.putAll(UspsV3.parseCityState(json));
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsCityStateLookupSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    // ------------------------------------------------------------------------------------------ deprecated (no v3 equivalent)

    /** Deprecated: the Priority Mail service standard of Web Tools has no equivalent in the USPS APIs v3 services in use. */
    public static Map<String, Object> uspsPriorityMailStandard(DispatchContext dctx, Map<String, ? extends Object> context) {
        return notAvailable("uspsPriorityMailStandard", "The USPS Service Standards API (GET /service-standards/v3/standards) is not connected yet.");
    }

    /** Deprecated: same as uspsPriorityMailStandard. */
    public static Map<String, Object> uspsPackageServicesStandard(DispatchContext dctx, Map<String, ? extends Object> context) {
        return notAvailable("uspsPackageServicesStandard", "The USPS Service Standards API (GET /service-standards/v3/standards) is not connected yet.");
    }

    /** Deprecated: the international label (Express and Priority Mail International) is not connected. */
    public static Map<String, Object> uspsPriorityMailInternationalLabel(DispatchContext dctx, Map<String, ? extends Object> context) {
        return notAvailable("uspsPriorityMailInternationalLabel", "The USPS International Labels API (POST /international-labels/v3/international-label)"
                + " needs customs data and is not connected yet.");
    }

    // ------------------------------------------------------------------------------------------ shipment route segment

    private static final class Segment {
        GenericValue routeSegment;
        GenericValue origin;
        GenericValue destination;
        String mailClass;
        List<GenericValue> packageRouteSegs;
    }

    private static Segment loadSegment(Delegator delegator, String shipmentId, String shipmentRouteSegmentId, Locale locale)
            throws UspsRequestException, GenericEntityException {
        Segment s = new Segment();
        s.routeSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment")
                .where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
        Map<String, Object> ids = UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId);
        if (s.routeSegment == null) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound", ids, locale));
        }
        if (!"USPS".equals(s.routeSegment.getString("carrierPartyId"))) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsNotRouteSegmentCarrier", ids, locale));
        }
        s.origin = s.routeSegment.getRelatedOne("OriginPostalAddress", false);
        if (s.origin == null) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentRouteSegmentOriginPostalAddressNotFound", ids, locale));
        }
        if (!"USA".equals(s.origin.getString("countryGeoId"))) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRouteSegmentOriginCountryGeoNotInUsa", ids, locale));
        }
        if (UtilValidate.isEmpty(s.origin.getString("postalCode"))) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsRouteSegmentOriginZipCodeMissing",
                    UtilMisc.toMap("contactMechId", s.origin.getString("contactMechId")), locale));
        }
        s.destination = s.routeSegment.getRelatedOne("DestPostalAddress", false);
        if (s.destination == null) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentRouteSegmentDestPostalAddressNotFound", ids, locale));
        }
        if (!"USA".equals(s.destination.getString("countryGeoId"))) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRouteSegmentOriginCountryGeoNotInUsa", ids, locale));
        }
        if (UtilValidate.isEmpty(s.destination.getString("postalCode"))) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsRouteSegmentDestinationZipCodeMissing",
                    UtilMisc.toMap("contactMechId", s.destination.getString("contactMechId")), locale));
        }
        String shipmentMethodTypeId = s.routeSegment.getString("shipmentMethodTypeId");
        String partyId = s.routeSegment.getString("carrierPartyId");
        Map<String, Object> methodIds = UtilMisc.toMap("carrierPartyId", partyId, "shipmentMethodTypeId", shipmentMethodTypeId);
        GenericValue carrierShipmentMethod = EntityQuery.use(delegator).from("CarrierShipmentMethod")
                .where("partyId", partyId, "roleTypeId", "CARRIER", "shipmentMethodTypeId", shipmentMethodTypeId).queryOne();
        if (carrierShipmentMethod == null) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsNoCarrierShipmentMethod", methodIds, locale));
        }
        String serviceType = carrierShipmentMethod.getString("carrierServiceCode");
        if (UtilValidate.isEmpty(serviceType)) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsNoCarrierServiceCodeFound", methodIds, locale));
        }
        s.mailClass = UspsV3.mailClassFor(serviceType);
        if (s.mailClass == null) {
            throw new UspsRequestException("USPS service code [" + serviceType + "] has no mail class in the USPS APIs v3.");
        }
        s.packageRouteSegs = s.routeSegment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
        if (UtilValidate.isEmpty(s.packageRouteSegs)) {
            throw new UspsRequestException(UtilProperties.getMessage(resourceError, "FacilityShipmentPackageRouteSegsNotFound", ids, locale));
        }
        return s;
    }

    public static Map<String, Object> uspsUpdateShipmentRateInfo(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        LocalDispatcher dispatcher = dctx.getDispatcher();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");

        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsGatewayNotAvailable", locale));
        }
        try {
            Segment seg = loadSegment(delegator, shipmentId, shipmentRouteSegmentId, locale);
            UspsApiClient client = client(delegator, shipmentGatewayConfigId, resource);
            BigDecimal actualTransportCost = BigDecimal.ZERO;
            String carrierDeliveryZone = null;
            for (GenericValue shipmentPackageRouteSeg : seg.packageRouteSegs) {
                GenericValue shipmentPackage = shipmentPackageRouteSeg.getRelatedOne("ShipmentPackage", false);
                JsonNode option = domesticRate(client, seg.origin.getString("postalCode"), seg.destination.getString("postalCode"),
                        packageWeightPounds(dispatcher, shipmentPackage, locale), packageDimensions(shipmentPackage, client.getConfig()), seg.mailClass);
                BigDecimal postage = UspsV3.optionPrice(option);
                actualTransportCost = actualTransportCost.add(postage);
                shipmentPackageRouteSeg.setString("packageTransportCost", postage.toPlainString());
                shipmentPackageRouteSeg.store();
                carrierDeliveryZone = UspsV3.optionZone(option);
            }
            // The USPS APIs v3 send no APO/FPO restriction codes: they are cleared.
            seg.routeSegment.set("carrierDeliveryZone", carrierDeliveryZone);
            seg.routeSegment.set("carrierRestrictionCodes", null);
            seg.routeSegment.set("carrierRestrictionDesc", null);
            seg.routeSegment.setString("actualTransportCost", actualTransportCost.toPlainString());
            seg.routeSegment.store();
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRateDomesticSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        } catch (GenericEntityException gee) {
            Debug.logInfo(gee, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsRateDomesticReadingError", UtilMisc.toMap("errorString", gee.getMessage()), locale));
        }
        return ServiceUtil.returnSuccess();
    }

    // ------------------------------------------------------------------------------------------ labels

    private static UspsV3.LabelParams labelParams(GenericValue origin, GenericValue destination, String mailClass,
            BigDecimal weightLb, UspsV3.Dimensions dims) {
        UspsV3.LabelParams p = new UspsV3.LabelParams();
        p.fromAddress = UspsV3.addressNode(origin.getString("toName"), origin.getString("attnName"), origin.getString("address1"),
                origin.getString("address2"), origin.getString("city"), origin.getString("stateProvinceGeoId"), origin.getString("postalCode"), null);
        p.toAddress = UspsV3.addressNode(destination.getString("toName"), destination.getString("attnName"), destination.getString("address1"),
                destination.getString("address2"), destination.getString("city"), destination.getString("stateProvinceGeoId"), destination.getString("postalCode"), null);
        p.mailClass = mailClass;
        p.weightLb = weightLb;
        p.dimensions = dims;
        return p;
    }

    /**
     * Creates a domestic label for each package of a USPS route segment (USPS APIs v3 Labels).
     * The service keeps its Web Tools name. The tracking number and the label image go to ShipmentPackageRouteSeg.
     */
    public static Map<String, Object> uspsDeliveryConfirmation(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        LocalDispatcher dispatcher = dctx.getDispatcher();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");

        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUspsGatewayNotAvailable", locale));
        }
        try {
            Segment seg = loadSegment(delegator, shipmentId, shipmentRouteSegmentId, locale);
            UspsApiClient client = client(delegator, shipmentGatewayConfigId, resource);
            for (GenericValue shipmentPackageRouteSeg : seg.packageRouteSegs) {
                if (UtilValidate.isNotEmpty(shipmentPackageRouteSeg.getString("trackingCode"))) {
                    continue; // already has a label: a retry must not buy a second one
                }
                GenericValue shipmentPackage = shipmentPackageRouteSeg.getRelatedOne("ShipmentPackage", false);
                UspsV3.LabelParams p = labelParams(seg.origin, seg.destination, seg.mailClass,
                        packageWeightPounds(dispatcher, shipmentPackage, locale), packageDimensions(shipmentPackage, client.getConfig()));
                UspsApiClient.LabelResult label = client.createLabel(UspsV3.labelRequest(client.getConfig(), p));
                boolean noImage = label.labelImage == null || label.labelImage.length == 0;
                boolean noTracking = UtilValidate.isEmpty(label.trackingNumber());
                if (noImage || noTracking) {
                    // USPS charged the label already: cancel it, else the seller pays for a label that is lost
                    if (!noTracking) {
                        try {
                            client.cancelLabel(label.trackingNumber());
                        } catch (UspsRequestException ce) {
                            Debug.logError("USPS: label " + label.trackingNumber() + " is incomplete and the cancel failed: " + ce.getMessage(), module);
                        }
                    } else {
                        Debug.logError("USPS: the label answer has no tracking number, the label cannot be cancelled", module);
                    }
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, noImage
                            ? "FacilityShipmentUspsDeliveryConfirmationResponseIncompleteElementDeliveryConfirmationLabel"
                            : "FacilityShipmentUspsDeliveryConfirmationResponsenIncompleteElementDeliveryConfirmationNumber", locale));
                }
                shipmentPackageRouteSeg.setBytes("labelImage", label.labelImage);
                shipmentPackageRouteSeg.set("trackingCode", label.trackingNumber());
                shipmentPackageRouteSeg.store();
            }
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsDeliveryConfirmationSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        } catch (GenericEntityException gee) {
            Debug.logError(gee, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsDeliveryConfirmationReadingError", UtilMisc.toMap("errorString", gee.getMessage()), locale));
        }
        return ServiceUtil.returnSuccess();
    }

    /**
     * Creates one domestic label from address and package attributes (USPS APIs v3, POST /labels/v3/label).
     * It needs CRID, MID and the payment account of the gateway config.
     */
    public static Map<String, Object> uspsLabelCreate(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String mailClass = UspsV3.mailClassFor((String) context.get("mailClass"));
        if (mailClass == null) {
            return ServiceUtil.returnError("Unknown USPS mail class [" + context.get("mailClass") + "].");
        }
        UspsApiClient client = client(delegator, context);
        UspsV3.LabelParams p = new UspsV3.LabelParams();
        p.fromAddress = UspsV3.addressNode((String) context.get("fromName"), (String) context.get("fromFirm"), (String) context.get("fromStreet"),
                (String) context.get("fromStreet2"), (String) context.get("fromCity"), (String) context.get("fromState"),
                (String) context.get("fromZip"), (String) context.get("fromPhone"));
        p.toAddress = UspsV3.addressNode((String) context.get("toName"), (String) context.get("toFirm"), (String) context.get("toStreet"),
                (String) context.get("toStreet2"), (String) context.get("toCity"), (String) context.get("toState"),
                (String) context.get("toZip"), (String) context.get("toPhone"));
        p.mailClass = mailClass;
        p.rateIndicator = (String) context.get("rateIndicator");
        p.weightLb = (BigDecimal) context.get("weightLb");
        UspsV3.Dimensions defaults = UspsV3.Dimensions.fromConfig(client.getConfig());
        p.dimensions = new UspsV3.Dimensions(
                context.get("length") != null ? (BigDecimal) context.get("length") : defaults.length,
                context.get("width") != null ? (BigDecimal) context.get("width") : defaults.width,
                context.get("height") != null ? (BigDecimal) context.get("height") : defaults.height);
        if (UtilValidate.isNotEmpty((String) context.get("processingCategory"))) {
            p.processingCategory = (String) context.get("processingCategory");
        }
        p.mailingDate = (String) context.get("mailingDate");
        List<Object> extra = UtilGenerics.checkList(context.get("extraServices"));
        if (extra != null) {
            for (Object code : extra) {
                p.extraServices.add(Integer.valueOf(code.toString().trim()));
            }
        }
        p.packageValue = (BigDecimal) context.get("packageValue");
        try {
            UspsApiClient.LabelResult label = client.createLabel(UspsV3.labelRequest(client.getConfig(), p));
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("trackingNumber", label.trackingNumber());
            result.put("labelImage", label.labelImage);
            result.put("labelImageType", client.getConfig().labelFormat());
            if (label.metadata.path("postage").isNumber()) {
                result.put("postage", label.metadata.path("postage").decimalValue());
            }
            result.put("zone", label.metadata.path("zone").asText(""));
            result.put("labelMetadata", UspsApiClient.JSON.convertValue(label.metadata, LinkedHashMap.class));
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsDeliveryConfirmationSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    /** Cancels a domestic label, or asks for a refund of a label that was manifested (DELETE /labels/v3/label/{trackingNumber}). */
    public static Map<String, Object> uspsLabelCancel(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String trackingNumber = (String) context.get("trackingNumber");
        if (UtilValidate.isEmpty(trackingNumber)) {
            return ServiceUtil.returnError("A tracking number is required.");
        }
        try {
            JsonNode json = client(delegator, context).cancelLabel(trackingNumber.trim());
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("status", json.path("status").asText(""));
            String disputeId = json.path("disputeId").asText(json.path("disputeID").asText(""));
            if (!disputeId.isEmpty()) {
                result.put("disputeId", disputeId);
            }
            return result;
        } catch (UspsRequestException e) {
            logRequestError(e);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUspsDeliveryConfirmationSendingError", UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    // ------------------------------------------------------------------------------------------ utilities

    /** Writes the label images of a route segment into files (the image type decides nothing: the bytes are as USPS sent them). */
    public static Map<String, Object> uspsDumpShipmentLabelImages(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");
        try {
            GenericValue shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment")
                    .where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            List<GenericValue> packageRouteSegs = shipmentRouteSegment.getRelated("ShipmentPackageRouteSeg", null,
                    UtilMisc.toList("+shipmentPackageSeqId"), false);
            for (GenericValue shipmentPackageRouteSeg : packageRouteSegs) {
                byte[] labelImageBytes = shipmentPackageRouteSeg.getBytes("labelImage");
                if (labelImageBytes == null) {
                    continue;
                }
                String ext = looksLikePdf(labelImageBytes) ? ".pdf" : (looksLikeGif(labelImageBytes) ? ".gif" : ".bin");
                String outFileName = "UspsLabelImage" + shipmentId + "_" + shipmentRouteSegmentId + "_"
                        + shipmentPackageRouteSeg.getString("shipmentPackageSeqId") + ext;
                try (FileOutputStream fileOut = new FileOutputStream(outFileName)) {
                    fileOut.write(labelImageBytes);
                } catch (IOException e) {
                    Debug.logInfo(e, module);
                }
            }
        } catch (GenericEntityException e) {
            Debug.logInfo(e, module);
            return ServiceUtil.returnError(e.getMessage());
        }
        return ServiceUtil.returnSuccess();
    }

    private static boolean looksLikePdf(byte[] b) {
        return b.length > 4 && b[0] == '%' && b[1] == 'P' && b[2] == 'D' && b[3] == 'F';
    }

    private static boolean looksLikeGif(byte[] b) {
        return b.length > 3 && b[0] == 'G' && b[1] == 'I' && b[2] == 'F';
    }

    /*
     * Converts decimal pounds to pounds and ounces as an Integer array, ounces are rounded up to the nearest whole number
     */
    public static Integer[] convertPoundsToPoundsOunces(BigDecimal decimalPounds) {
        if (decimalPounds == null) return null;
        Integer[] poundsOunces = new Integer[2];
        poundsOunces[0] = Integer.valueOf(decimalPounds.setScale(0, RoundingMode.FLOOR).toPlainString());
        // (weight % 1) * 16 rounded up to nearest whole number
        poundsOunces[1] = Integer.valueOf(decimalPounds.remainder(BigDecimal.ONE).multiply(new BigDecimal("16")).setScale(0, RoundingMode.CEILING).toPlainString());
        return poundsOunces;
    }
}
