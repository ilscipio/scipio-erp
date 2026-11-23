/*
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
 */
/*
 * Changes to this file: Copyright (C) Ilscipio GmbH. The changes are licensed
 * under the GNU Affero General Public License, version 3, or a commercial
 * license from Ilscipio GmbH (file LICENSE). The original code stays under
 * the Apache License, version 2.0, as stated above.
 */
package org.ofbiz.shipment.thirdparty.ups;

import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.math.BigDecimal;
import java.math.MathContext;
import java.math.RoundingMode;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.StringUtil;
import org.ofbiz.base.util.UtilGenerics;
import org.ofbiz.base.util.UtilIO;
import org.ofbiz.base.util.UtilMisc;
import org.ofbiz.base.util.UtilNumber;
import org.ofbiz.base.util.UtilProperties;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.base.util.string.FlexibleStringExpander;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.condition.EntityCondition;
import org.ofbiz.entity.condition.EntityOperator;
import org.ofbiz.entity.tenant.TenantFiles;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.entity.util.EntityUtil;
import org.ofbiz.entity.util.EntityUtilProperties;
import org.ofbiz.party.contact.ContactMechWorker;
import org.ofbiz.product.store.ProductStoreWorker;
import org.ofbiz.service.DispatchContext;
import org.ofbiz.service.GenericServiceException;
import org.ofbiz.service.LocalDispatcher;
import org.ofbiz.service.ModelService;
import org.ofbiz.service.ServiceUtil;
import org.ofbiz.shipment.shipment.ShipmentServices;
import org.ofbiz.shipment.shipment.ShipmentWorker;
import org.ofbiz.shipment.thirdparty.ups.UpsRestClient.UpsApiException;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.Addr;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.Pkg;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.ShipResult;
import org.ofbiz.shipment.thirdparty.ups.UpsRestMapper.ShipSpec;

import com.fasterxml.jackson.databind.JsonNode;

/**
 * UPS services on the UPS REST APIs (OAuth 2.0 client credentials). The XML API with access key ended in 2024.
 *
 * <p>The service names and their IN and OUT attributes did not change. Only the transport and the mapping changed.
 * See README.md in this directory.</p>
 */
public class UpsServices {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    // SCIPIO: 2018-10-09: Fixed variable initialization to use final
    public static final Map<String, String> unitsUpsToOfbiz;
    public static final Map<String, String> unitsOfbizToUps;
    static {
        Map<String, String> upsToOfbiz = new HashMap<String, String>();
        Map<String, String> ofbizToUps = new HashMap<String, String>();
        upsToOfbiz.put("LBS", "WT_lb");
        upsToOfbiz.put("KGS", "WT_kg");

        for (Map.Entry<String, String> entry: upsToOfbiz.entrySet()) {
            ofbizToUps.put(entry.getValue(), entry.getKey());
        }

        unitsUpsToOfbiz = Collections.unmodifiableMap(upsToOfbiz);
        unitsOfbizToUps = Collections.unmodifiableMap(ofbizToUps);
    }
    public static final int decimals = UtilNumber.getBigDecimalScale("order.decimals");
    public static final RoundingMode rounding = UtilNumber.getRoundingMode("order.rounding");
    public static final MathContext generalRounding = new MathContext(10);
    public static final int returnServiceCode = 8;
    public static final String dateFormatString = "yyyyMMdd";
    public static final String resourceError = "ProductUiLabels";
    public static final String resourceOrder = "OrderUiLabels";

    /** Marker in trackingDigest: the REST Shipping API has no digest. The label exists after the confirm. */
    static final String REST_DIGEST_PREFIX = "REST:";

    /** Factory of the REST client. A test replaces it, so no live call happens. */
    static volatile Function<UpsRestClient.Config, UpsRestClient> clientFactory = UpsRestClient::new;

    // ------------------------------------------------------------------ configuration

    /**
     * Value of a new config field. The ShipmentGatewayUps field wins. When it is empty, the shipment.properties key
     * is the fallback. Without a gateway config id, only the properties are read.
     */
    private static String cfg(Delegator delegator, String configId, String field, String resource, String propKey, String defaultValue) {
        String v = "";
        if (UtilValidate.isNotEmpty(configId)) {
            v = getShipmentGatewayConfigValue(delegator, configId, field, resource, propKey);
        }
        if (UtilValidate.isEmpty(v)) {
            String p = EntityUtilProperties.getPropertyValue(UtilValidate.isNotEmpty(resource) ? resource : "shipment.properties", propKey, delegator);
            v = p == null ? "" : p.trim();
        }
        return UtilValidate.isEmpty(v) ? defaultValue : v;
    }

    /** Config of the REST client. The shipper number goes into the config as merchant id (header x-merchant-id of the token call). */
    static UpsRestClient.Config loadConfig(Delegator delegator, String configId, String resource) {
        int timeout = 60;
        try {
            timeout = Integer.parseInt(cfg(delegator, configId, "connectTimeout", resource, "shipment.ups.connect.timeout", "60"));
        } catch (NumberFormatException e) {
            Debug.logWarning("Invalid UPS connect timeout, using 60 seconds", module);
        }
        return new UpsRestClient.Config(
                baseUrl(delegator, configId, resource),
                cfg(delegator, configId, "apiVersion", resource, "shipment.ups.api.version", "v2409"),
                cfg(delegator, configId, "clientId", resource, "shipment.ups.client.id", ""),
                cfg(delegator, configId, "clientSecret", resource, "shipment.ups.client.secret", ""),
                cfg(delegator, configId, "shipperNumber", resource, "shipment.ups.shipper.number", ""),
                timeout);
    }

    /**
     * Base URL: the baseUrl field, then the properties key. An upgraded row has only the old connectUrl: its host
     * gives the environment (wwwcie is test, onlinetools is production). Without any value, the test host is used
     * and a warning says so.
     */
    private static String baseUrl(Delegator delegator, String configId, String resource) {
        String v = cfg(delegator, configId, "baseUrl", resource, "shipment.ups.base.url", "");
        if (UtilValidate.isNotEmpty(v)) {
            return v;
        }
        String old = UtilValidate.isNotEmpty(configId) ? getShipmentGatewayConfigValue(delegator, configId, "connectUrl", resource, "shipment.ups.connect.url") : "";
        String derived = baseUrlFromLegacy(old);
        if (derived != null) {
            Debug.logWarning("UPS baseUrl is empty: derived " + derived + " from the retired connectUrl. Set baseUrl.", module);
            return derived;
        }
        Debug.logWarning("UPS baseUrl is empty: using the TEST host https://wwwcie.ups.com. Set baseUrl for production.", module);
        return "https://wwwcie.ups.com";
    }

    static String baseUrlFromLegacy(String connectUrl) {
        if (connectUrl == null) {
            return null;
        }
        if (connectUrl.contains("wwwcie.ups.com")) {
            return "https://wwwcie.ups.com";
        }
        if (connectUrl.contains("onlinetools.ups.com")) {
            return "https://onlinetools.ups.com";
        }
        return null;
    }

    private static UpsRestClient client(Delegator delegator, String configId, String resource) {
        return clientFactory.apply(loadConfig(delegator, configId, resource));
    }

    // ------------------------------------------------------------------ helpers

    private static void saveCert(boolean save, String path, String fileName, String content) {
        if (save && content != null) {
            saveBytes(path, fileName, content.getBytes(UtilIO.getUtf8()));
        }
    }

    private static void saveBytes(String path, String fileName, byte[] bytes) {
        File dir = new File(path);
        if (!dir.exists()) {
            dir.mkdirs();
        }
        try (FileOutputStream out = new FileOutputStream(new File(dir, fileName))) {
            out.write(bytes);
            out.flush();
        } catch (IOException e) {
            Debug.logInfo(e, "Could not save UPS file " + fileName, module);
        }
    }

    /** UPS uses the state code without the Scipio country prefix (USA_NY gives NY). */
    static String stateCode(String stateProvinceGeoId) {
        if (stateProvinceGeoId == null) {
            return null;
        }
        int i = stateProvinceGeoId.lastIndexOf('_');
        return i >= 0 ? stateProvinceGeoId.substring(i + 1) : stateProvinceGeoId;
    }

    private static String phone(GenericValue telecom) {
        if (telecom == null) {
            return null;
        }
        String number = (telecom.getString("areaCode") == null ? "" : telecom.getString("areaCode"))
                + (telecom.getString("contactNumber") == null ? "" : telecom.getString("contactNumber"));
        // no country code if not specified or the US country code (UPS wants it this way)
        if (UtilValidate.isNotEmpty(telecom.getString("countryCode")) && !"001".equals(telecom.getString("countryCode"))) {
            number = telecom.getString("countryCode") + number;
        }
        number = StringUtil.replaceString(number, "-", "");
        return StringUtil.replaceString(number, " ", "");
    }

    private static Addr toAddr(GenericValue postal, String countryCode, String phoneNumber) {
        Addr a = new Addr();
        a.name = postal.getString("toName");
        a.attentionName = postal.getString("attnName");
        a.phone = phoneNumber;
        a.line(postal.getString("address1")).line(postal.getString("address2"));
        a.city = postal.getString("city");
        a.state = stateCode(postal.getString("stateProvinceGeoId"));
        a.postalCode = postal.getString("postalCode");
        a.countryCode = countryCode;
        return a;
    }

    private static BigDecimal dimension(BigDecimal v) {
        return v == null ? null : v.setScale(0, RoundingMode.HALF_UP);
    }

    /** Base package data (type, size, weight) from a ShipmentPackage. */
    private static Pkg toPkg(GenericValue shipmentPackage) throws GenericEntityException {
        Pkg p = new Pkg();
        GenericValue shipmentBoxType = shipmentPackage.getRelatedOne("ShipmentBoxType", false);
        List<GenericValue> carrierBoxTypes = shipmentPackage.getRelated("CarrierShipmentBoxType", UtilMisc.toMap("partyId", "UPS"), null, false);
        GenericValue carrierBoxType = carrierBoxTypes.isEmpty() ? null : carrierBoxTypes.get(0);
        if (carrierBoxType != null && carrierBoxType.get("packagingTypeCode") != null) {
            p.packagingCode = carrierBoxType.getString("packagingTypeCode");
        }
        GenericValue sizeSource = null;
        if (shipmentBoxType != null) {
            sizeSource = shipmentBoxType;
        } else if (UtilValidate.isNotEmpty(shipmentPackage.getBigDecimal("boxLength"))
                && UtilValidate.isNotEmpty(shipmentPackage.getBigDecimal("boxWidth"))
                && UtilValidate.isNotEmpty(shipmentPackage.getBigDecimal("boxHeight"))) {
            sizeSource = shipmentPackage;
        }
        if (sizeSource != null) {
            p.length = dimension(sizeSource.getBigDecimal("boxLength"));
            p.width = dimension(sizeSource.getBigDecimal("boxWidth"));
            p.height = dimension(sizeSource.getBigDecimal("boxHeight"));
            GenericValue dimensionUom = sizeSource.getRelatedOne("DimensionUom", false);
            if (dimensionUom != null && dimensionUom.getString("abbreviation") != null) {
                p.dimensionUnit = dimensionUom.getString("abbreviation").toUpperCase(Locale.ROOT);
            }
        }
        String weightUom = shipmentPackage.getString("weightUomId") == null ? null : unitsOfbizToUps.get(shipmentPackage.getString("weightUomId"));
        if (weightUom != null) {
            p.weightUnit = weightUom;
        }
        BigDecimal weight = shipmentPackage.getBigDecimal("weight");
        p.weight = weight == null ? null : weight.setScale(0, RoundingMode.CEILING);
        p.referenceValue = shipmentPackage.getString("shipmentPackageSeqId");
        return p;
    }

    private static Map<String, Object> apiFailure(String what, UpsApiException e, boolean failure) {
        Debug.logError(e, "UPS " + what + ": " + e.getMessage(), module);
        String msg = "UPS " + what + " failed: " + e.getMessage();
        return failure ? ServiceUtil.returnFailure(msg) : ServiceUtil.returnError(msg);
    }

    private static BigDecimal decimal(String value, String fallback) {
        try {
            return new BigDecimal(value);
        } catch (NumberFormatException e) {
            return new BigDecimal(fallback);
        }
    }

    // ------------------------------------------------------------------ rate

    public static Map<String, Object> upsRateInquire(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        // prepare the data
        String shippingContactMechId = (String) context.get("shippingContactMechId");
        String shippingOriginContactMechId = (String) context.get("shippingOriginContactMechId");
        // obtain the ship-to address
        GenericValue shipToAddress = null;
        if (shippingContactMechId != null) {
            try {
                shipToAddress = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", shippingContactMechId).queryOne();
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
            }
        }
        if (shipToAddress == null) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUnableFoundShipToAddresss", locale));
        }

        // obtain the ship from address if provided
        GenericValue shipFromAddress = null;
        if (shippingOriginContactMechId != null) {
            try {
                shipFromAddress = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", shippingOriginContactMechId).queryOne();
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUnableFoundShipToAddresssForDropShipping", locale));
            }
        }

        GenericValue destCountryGeo = null;
        try {
            destCountryGeo = shipToAddress.getRelatedOne("CountryGeo", false);
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(e.getMessage());
        }
        if (UtilValidate.isEmpty(destCountryGeo)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipToAddresssNoDestionationCountry", locale));
        }
        Map<String, Object> cxt = UtilMisc.toMap("serviceConfigProps", context.get("serviceConfigProps"), "upsRateInquireMode", context.get("upsRateInquireMode"),
                "productStoreId", context.get("productStoreId"), "carrierRoleTypeId", context.get("carrierRoleTypeId"));
        cxt.put("carrierPartyId", context.get("carrierPartyId"));
        cxt.put("shipmentMethodTypeId", context.get("shipmentMethodTypeId"));
        cxt.put("shippingPostalCode", shipToAddress.getString("postalCode"));
        cxt.put("shippingCountryCode",destCountryGeo.getString("geoCode"));
        cxt.put("packageWeights", context.get("packageWeights"));
        cxt.put("shippableItemInfo", context.get("shippableItemInfo"));
        cxt.put("shippableTotal", context.get("shippableTotal"));
        cxt.put("shippableQuantity", context.get("shippableQuantity"));
        cxt.put("shippableWeight", context.get("shippableWeight"));
        cxt.put("isResidentialAddress", context.get("isResidentialAddress"));
        cxt.put("shipFromAddress", shipFromAddress);
        cxt.put("shipmentGatewayConfigId", context.get("shipmentGatewayConfigId"));
        try {
            return dctx.getDispatcher().runSync("upsRateEstimateByPostalCode", cxt);

        } catch (GenericServiceException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRateEstimateError",
                    UtilMisc.toMap("errorString", e.getMessage()), locale));
        }
    }

    private static List<Pkg> estimatePackages(DispatchContext dctx, List<Map<String, Object>> shippableItemInfo, List<BigDecimal> packageWeights,
            BigDecimal maxWeight, BigDecimal minWeight, String totalWeightStr) {
        List<Pkg> out = new ArrayList<>();
        // Passing in a list of package weights overrides the calculation of same via shippableItemInfo
        if (UtilValidate.isNotEmpty(packageWeights)) {
            for (BigDecimal w : packageWeights) {
                Pkg p = new Pkg();
                p.weight = w;
                out.add(p);
            }
            return out;
        }
        List<Map<String, BigDecimal>> packages = ShipmentWorker.getPackageSplit(dctx, shippableItemInfo, maxWeight);
        if (UtilValidate.isNotEmpty(packages)) {
            for (Map<String, BigDecimal> packageMap : packages) {
                BigDecimal w = ShipmentWorker.calcPackageWeight(dctx, packageMap, shippableItemInfo, BigDecimal.ZERO, null); // SCIPIO: null detailLogLevel to prevent duplicate logging
                Pkg p = new Pkg();
                p.weight = w.compareTo(BigDecimal.ZERO) > 0 && w.compareTo(minWeight) > 0 ? w : minWeight;
                // If product is in a shippable package then there is one product per package map
                if (packageMap.size() == 1) {
                    String productId = packageMap.keySet().iterator().next();
                    Map<String, Object> info = ShipmentWorker.getProductItemInfo(shippableItemInfo, productId);
                    if (info != null && "Y".equalsIgnoreCase((String) info.get("inShippingBox"))
                            && info.get("shippingDepth") != null && info.get("shippingWidth") != null && info.get("shippingHeight") != null) {
                        p.length = new BigDecimal(info.get("shippingDepth").toString());
                        p.width = new BigDecimal(info.get("shippingWidth").toString());
                        p.height = new BigDecimal(info.get("shippingHeight").toString());
                    }
                }
                out.add(p);
            }
        } else {
            // Add a dummy package
            BigDecimal w = BigDecimal.ONE;
            try {
                w = new BigDecimal(totalWeightStr);
            } catch (NumberFormatException e) {
                Debug.logError(e, module);
            }
            Pkg p = new Pkg();
            p.packagingCode = "00";
            p.weight = w;
            out.add(p);
        }
        return out;
    }

    public static Map<String, Object> upsRateInquireByPostalCode(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        // prepare the data
        String serviceConfigProps = (String) context.get("serviceConfigProps");
        String shipmentGatewayConfigId = (String) context.get("shipmentGatewayConfigId");
        String upsRateInquireMode = (String) context.get("upsRateInquireMode");
        String productStoreId = (String) context.get("productStoreId");
        String carrierRoleTypeId = (String) context.get("carrierRoleTypeId");
        String carrierPartyId = (String) context.get("carrierPartyId");
        String shipmentMethodTypeId = (String) context.get("shipmentMethodTypeId");
        String shippingPostalCode = (String) context.get("shippingPostalCode");
        String shippingCountryCode = (String) context.get("shippingCountryCode");
        List<BigDecimal> packageWeights = UtilGenerics.checkList(context.get("packageWeights"));
        List<Map<String, Object>> shippableItemInfo = UtilGenerics.checkList(context.get("shippableItemInfo"));
        String isResidentialAddress = (String)context.get("isResidentialAddress");

        // Important: DO NOT returnError here or you could trigger a transaction rollback and break other services.
        if (UtilValidate.isEmpty(shippingPostalCode)) {
            return ServiceUtil.returnFailure(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsCannotRateEstimatePostalCodeMissing", locale));
        }
        if (serviceConfigProps == null) {
            serviceConfigProps = "shipment.properties";
        }
        if (upsRateInquireMode == null || !"Shop".equals(upsRateInquireMode)) {
            // can be either Rate || Shop
            Debug.logWarning("No upsRateInquireMode set, defaulting to 'Rate'", module);
            upsRateInquireMode = "Rate";
        }

        // grab the pickup type; if none is defined we will assume daily pickup
        String pickupType = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "shipperPickupType", serviceConfigProps, "shipment.ups.shipper.pickup.type", "01");

        // if we're drop shipping from a supplier, then the address is given to us
        GenericValue shipFromAddress = (GenericValue) context.get("shipFromAddress");
        if (shipFromAddress == null) {
            // locate the ship-from address based on the product store's default facility
            GenericValue productStore = ProductStoreWorker.getProductStore(productStoreId, delegator);
            if (productStore != null && productStore.get("inventoryFacilityId") != null) {
                GenericValue facilityContactMech = ContactMechWorker.getFacilityContactMechByPurpose(delegator, productStore.getString("inventoryFacilityId"), UtilMisc.toList("SHIP_ORIG_LOCATION", "PRIMARY_LOCATION"));
                if (facilityContactMech != null) {
                    try {
                        shipFromAddress = EntityQuery.use(delegator).from("PostalAddress").where("contactMechId", facilityContactMech.getString("contactMechId")).queryOne();
                    } catch (GenericEntityException e) {
                        Debug.logError(e, module);
                    }
                }
            }
        }
        if (shipFromAddress == null) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUnableFoundShipToAddresss", locale));
        }

        // locate the service code
        String serviceCode = null;
        if (!"Shop".equals(upsRateInquireMode)) {
            // locate the CarrierShipmentMethod record
            GenericValue carrierShipmentMethod = null;
            try {
                carrierShipmentMethod = EntityQuery.use(delegator).from("CarrierShipmentMethod")
                        .where("shipmentMethodTypeId", shipmentMethodTypeId, "partyId", carrierPartyId, "roleTypeId", carrierRoleTypeId)
                        .queryOne();
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
            }
            if (carrierShipmentMethod == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsUnableToLocateShippingMethodRequested", locale));
            }
            // service code is 'carrierServiceCode'
            serviceCode = carrierShipmentMethod.getString("carrierServiceCode");
        }

        Addr shipper;
        try {
            shipper = toAddr(shipFromAddress, shipFromAddress.getRelatedOne("CountryGeo", true).getString("geoCode"), null);
            shipper.name = null;
            shipper.attentionName = null;
        } catch (GenericEntityException e) {
            return ServiceUtil.returnError(e.getMessage());
        }
        Addr shipTo = new Addr();
        shipTo.postalCode = shippingPostalCode;
        shipTo.countryCode = UtilValidate.isNotEmpty(shippingCountryCode) ? shippingCountryCode : shipper.countryCode;
        shipTo.residential = "Y".equals(isResidentialAddress);

        // package info
        BigDecimal maxWeight = decimal(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "maxEstimateWeight", serviceConfigProps, "shipment.ups.max.estimate.weight", "99"), "99");
        BigDecimal minWeight = decimal(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "minEstimateWeight", serviceConfigProps, "shipment.ups.min.estimate.weight", ".1"), "0.1");
        String totalWeightStr = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "minEstimateWeight", serviceConfigProps, "shipment.ups.min.estimate.weight", "1");
        List<Pkg> packages = estimatePackages(dctx, shippableItemInfo, packageWeights, maxWeight, minWeight, totalWeightStr);

        UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, serviceConfigProps);
        JsonNode request = UpsRestMapper.rateRequest(restClient.getConfig().merchantId, pickupType, null, serviceCode, shipper, shipTo, null, packages, false);
        try {
            JsonNode response = restClient.call("POST", "/rating/" + restClient.getConfig().apiVersion + "/" + upsRateInquireMode, null, request);
            Map<String, BigDecimal> rateMap = UpsRestMapper.parseRates(response, false);
            if (rateMap.isEmpty()) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRateNotAvailable", locale));
            }
            Debug.logInfo("UPS Rate Map : " + rateMap, module);
            Map<String, Object> resp = ServiceUtil.returnSuccess();
            resp.put("upsRateCodeMap", new HashMap<String, BigDecimal>(rateMap));
            resp.put("shippingEstimateAmount", rateMap.values().iterator().next());
            return resp;
        } catch (UpsApiException e) {
            return apiFailure("rate request", e, true);
        }
    }

    // ------------------------------------------------------------------ ship (confirm and accept)

    /**
     * UPS Shipment Confirm. The REST Shipping API makes the shipment and the labels in one call, so this service sends
     * that call and stores the costs, the tracking numbers and the labels. The route segment status becomes
     * SHRSCS_CONFIRMED. upsShipmentAccept then sets SHRSCS_ACCEPTED without a UPS call.
     */
    public static Map<String, Object> upsShipmentConfirm(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        LocalDispatcher dispatcher = dctx.getDispatcher();
        Locale locale = (Locale) context.get("locale");
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");

        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsGatewayNotAvailable", locale));
        }
        boolean saveCert = "true".equals(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertInfo", resource, "shipment.ups.save.certification.info", "true"));
        String savePath = TenantFiles.scopePath(FlexibleStringExpander.expandString(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertPath", resource, "shipment.ups.save.certification.path", ""), context), delegator); // SCIPIO: 4.0.0: per store (G7)

        try {
            GenericValue shipment = EntityQuery.use(delegator).from("Shipment").where("shipmentId", shipmentId).queryOne();
            if (shipment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentNotFoundId", locale) + " " + shipmentId);
            }
            GenericValue shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (!"UPS".equals(shipmentRouteSegment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            if (UtilValidate.isNotEmpty(shipmentRouteSegment.getString("carrierServiceStatusId")) && !"SHRSCS_NOT_STARTED".equals(shipmentRouteSegment.getString("carrierServiceStatusId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentStatusNotStarted",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus", shipmentRouteSegment.getString("carrierServiceStatusId")), locale));
            }

            // origin and destination
            GenericValue originPostalAddress = shipmentRouteSegment.getRelatedOne("OriginPostalAddress", false);
            if (originPostalAddress == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentOriginPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue originTelecomNumber = shipmentRouteSegment.getRelatedOne("OriginTelecomNumber", false);
            if (originTelecomNumber == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentOriginTelecomNumberNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue originCountryGeo = originPostalAddress.getRelatedOne("CountryGeo", false);
            if (originCountryGeo == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentOriginCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue destPostalAddress = shipmentRouteSegment.getRelatedOne("DestPostalAddress", false);
            if (destPostalAddress == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue destTelecomNumber = shipmentRouteSegment.getRelatedOne("DestTelecomNumber", false);
            if (destTelecomNumber == null) {
                Debug.logError("DestTelecomNumber not found for ShipmentRouteSegment with shipmentId " + shipmentId + " and shipmentRouteSegmentId " + shipmentRouteSegmentId, module);
            }
            GenericValue destCountryGeo = destPostalAddress.getRelatedOne("CountryGeo", false);
            if (destCountryGeo == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentRouteSegmentDestCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue carrierShipmentMethod = EntityQuery.use(delegator).from("CarrierShipmentMethod").where("partyId", shipmentRouteSegment.get("carrierPartyId"), "roleTypeId", "CARRIER", "shipmentMethodTypeId", shipmentRouteSegment.get("shipmentMethodTypeId")).queryOne();
            if (carrierShipmentMethod == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentCarrierShipmentMethodNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId, "carrierPartyId", shipmentRouteSegment.get("carrierPartyId"), "shipmentMethodTypeId", shipmentRouteSegment.get("shipmentMethodTypeId")), locale));
            }
            List<GenericValue> shipmentPackageRouteSegs = shipmentRouteSegment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(shipmentPackageRouteSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }

            List<GenericValue> itemIssuances = shipment.getRelated("ItemIssuance", null, null, false);
            Set<String> orderIdSet = new TreeSet<String>();
            for (GenericValue itemIssuance: itemIssuances) {
                orderIdSet.add(itemIssuance.getString("orderId"));
            }
            String ordersDescription = "";
            if (orderIdSet.size() > 1) {
                StringBuilder odBuf = new StringBuilder(UtilProperties.getMessage(resourceOrder, "OrderOrders", locale) + " ");
                for (String orderId: orderIdSet) {
                    if (odBuf.length() > 0) {
                        odBuf.append(", ");
                    }
                    odBuf.append(orderId);
                }
                ordersDescription = odBuf.toString();
            } else if (orderIdSet.size() > 0) {
                ordersDescription = UtilProperties.getMessage(resourceOrder, "OrderOrder", locale) + " " + orderIdSet.iterator().next();
            }

            // COD Support: only when all orders of the shipment were paid only with EXT_COD
            boolean allowCOD = "true".equalsIgnoreCase(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "codAllowCod", resource, "shipment.ups.cod.allowCOD", "true"));
            if (allowCOD) {
                List<GenericValue> opps = EntityQuery.use(delegator).from("OrderPaymentPreference")
                        .where(EntityCondition.makeCondition("orderId", EntityOperator.IN, orderIdSet)).queryList();
                List<String> paymentMethodTypeIds = EntityUtil.getFieldListFromEntityList(opps, "paymentMethodTypeId", true);
                if (paymentMethodTypeIds.size() > 1 || !paymentMethodTypeIds.contains("EXT_COD")) {
                    allowCOD = false;
                }
            }
            String codSurchargeCurrencyUomId = null;
            String codFundsCode = null;
            boolean codApplyFirst = false;
            boolean codApplyAll = false;
            boolean codSplit = false;
            BigDecimal codSurchargePackageAmount = null;
            if (allowCOD) {
                String codSurchargeAmount = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "codSurchargeAmount", resource, "shipment.ups.cod.surcharge.amount", "");
                if (UtilValidate.isEmpty(codSurchargeAmount)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsSurchargeAmountIsNotConfigurated", locale));
                }
                codSurchargeCurrencyUomId = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "codSurchargeCurrencyUomId", resource, "shipment.ups.cod.surcharge.currencyUomId", "");
                if (UtilValidate.isEmpty(codSurchargeCurrencyUomId)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsSurchargeCurrencyIsNotConfigurated", locale));
                }
                String applyTo = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "codSurchargeApplyToPackage", resource, "shipment.ups.cod.surcharge.applyToPackages", "");
                if (UtilValidate.isEmpty(applyTo)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsApplyToPackagesIsNotConfigured", locale));
                }
                codFundsCode = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "codFundsCode", resource, "shipment.ups.cod.codFundsCode", "");
                if (UtilValidate.isEmpty(codFundsCode)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsCodFundsCodeIsNotConfigured", locale));
                }
                codApplyFirst = "first".equalsIgnoreCase(applyTo);
                codApplyAll = "all".equalsIgnoreCase(applyTo);
                codSplit = "split".equalsIgnoreCase(applyTo);
                if ("none".equalsIgnoreCase(applyTo)) {
                    codSurchargeAmount = "0";
                }
                codSurchargePackageAmount = new BigDecimal(codSurchargeAmount).setScale(decimals, rounding);
                if (codSplit) {
                    codSurchargePackageAmount = codSurchargePackageAmount.divide(new BigDecimal(shipmentPackageRouteSegs.size()), decimals, rounding);
                }
            }

            // currency: route segment, then shipment, then the default currency
            String currencyCode;
            if (UtilValidate.isNotEmpty(shipmentRouteSegment.getString("currencyUomId"))) {
                currencyCode = shipmentRouteSegment.getString("currencyUomId");
            } else if (UtilValidate.isNotEmpty(shipment.getString("currencyUomId"))) {
                currencyCode = shipment.getString("currencyUomId");
            } else {
                currencyCode = EntityUtilProperties.getPropertyValue("general", "currency.uom.id.default", "USD", delegator);
            }

            // ---- build the ship spec
            UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, resource);
            ShipSpec spec = new ShipSpec();
            spec.description = "Goods for Shipment " + shipment.get("shipmentId") + " from " + ordersDescription;
            spec.shipperNumber = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "shipperNumber", resource, "shipment.ups.shipper.number", "");
            if (UtilValidate.isEmpty(spec.shipperNumber)) {
                spec.shipperNumber = restClient.getConfig().merchantId;
            }
            if (UtilValidate.isEmpty(spec.shipperNumber)) {
                return ServiceUtil.returnError("UPS shipper number is not configured (ShipmentGatewayUps.shipperNumber or shipment.ups.shipper.number)");
            }
            spec.shipper = toAddr(originPostalAddress, originCountryGeo.getString("geoCode"), phone(originTelecomNumber));
            spec.shipTo = toAddr(destPostalAddress, destCountryGeo.getString("geoCode"), phone(destTelecomNumber));
            spec.shipTo.residential = UtilValidate.isNotEmpty(shipmentRouteSegment.getString("homeDeliveryType"));
            spec.shipFrom = toAddr(originPostalAddress, originCountryGeo.getString("geoCode"), phone(originTelecomNumber));
            spec.serviceCode = carrierShipmentMethod.getString("carrierServiceCode");
            spec.currencyCode = currencyCode;

            String thirdPartyAccountNumber = shipmentRouteSegment.getString("thirdPartyAccountNumber");
            if (UtilValidate.isEmpty(thirdPartyAccountNumber)) {
                spec.billAccountNumber = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "billShipperAccountNumber", resource, "shipment.ups.bill.shipper.account.number", spec.shipperNumber);
            } else {
                // paid by another shipper: UPS needs the postal code and the country code of the third party
                String thirdPartyPostalCode = shipmentRouteSegment.getString("thirdPartyPostalCode");
                if (UtilValidate.isEmpty(thirdPartyPostalCode)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentThirdPartyPostalCodeNotFound",
                            UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
                }
                String thirdPartyCountryGeoCode = shipmentRouteSegment.getString("thirdPartyCountryGeoCode");
                if (UtilValidate.isEmpty(thirdPartyCountryGeoCode)) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentThirdPartyCountryNotFound",
                            UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
                }
                spec.billAccountNumber = thirdPartyAccountNumber;
                spec.thirdPartyPostalCode = thirdPartyPostalCode;
                spec.thirdPartyCountryCode = thirdPartyCountryGeoCode;
            }

            // international invoice for the international service codes
            List<String> internationalServiceCodes = UtilMisc.toList("07", "08", "54", "65");
            spec.international = internationalServiceCodes.contains(spec.serviceCode);
            if (spec.international) {
                for (GenericValue shipmentItem : shipment.getRelated("ShipmentItem", null, null, false)) {
                    UpsRestMapper.InvoiceLine line = new UpsRestMapper.InvoiceLine();
                    line.quantity = shipmentItem.getBigDecimal("quantity").setScale(decimals, rounding).intValue();
                    List<GenericValue> issuances = shipmentItem.getRelated("ItemIssuance", null, null, false);
                    GenericValue orderItem = EntityUtil.getFirst(issuances).getRelatedOne("OrderItem", false);
                    line.unitValue = orderItem.getBigDecimal("unitPrice");
                    spec.invoiceLines.add(line);
                }
                spec.invoiceDate = new SimpleDateFormat(dateFormatString).format(shipment.getTimestamp("createdDate"));
            }

            // packages
            int index = 0;
            for (GenericValue shipmentPackageRouteSeg : shipmentPackageRouteSegs) {
                GenericValue shipmentPackage = shipmentPackageRouteSeg.getRelatedOne("ShipmentPackage", false);
                Pkg p = toPkg(shipmentPackage);
                if (p.weight == null) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsWeightValueNotFound",
                            UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentPackageSeqId", shipmentPackage.getString("shipmentPackageSeqId")), locale));
                }
                p.currencyCode = currencyCode;
                p.insuredValue = shipmentPackage.getBigDecimal("insuredValue");
                if (allowCOD) {
                    p.codFundsCode = codFundsCode;
                    Map<String, Object> packageValueResult = dispatcher.runSync("getShipmentPackageValueFromOrders", UtilMisc.toMap("shipmentId", shipmentId, "shipmentPackageSeqId", shipmentPackage.get("shipmentPackageSeqId"), "currencyUomId", currencyCode,
                            "userLogin", context.get("userLogin")));
                    if (ServiceUtil.isError(packageValueResult)) {
                        return packageValueResult;
                    }
                    BigDecimal packageValue = (BigDecimal) packageValueResult.get("packageValue");
                    // convert the COD surcharge to the shipment currency, if necessary
                    Map<String, Object> convertUomResult = dispatcher.runSync("convertUom", UtilMisc.<String, Object>toMap("uomId", codSurchargeCurrencyUomId, "uomIdTo", currencyCode, "originalValue", codSurchargePackageAmount));
                    if (ServiceUtil.isError(convertUomResult)) {
                        return convertUomResult;
                    }
                    if (convertUomResult.containsKey("convertedValue")) {
                        codSurchargePackageAmount = ((BigDecimal) convertUomResult.get("convertedValue")).setScale(decimals, rounding);
                    }
                    if (codApplyAll || codSplit || (codApplyFirst && index == 0)) {
                        packageValue = packageValue.add(codSurchargePackageAmount);
                    }
                    p.codAmount = packageValue.setScale(decimals, rounding);
                }
                spec.packages.add(p);
                index++;
            }

            JsonNode request = UpsRestMapper.shipRequest(spec);
            String baseName = shipmentId + "_" + shipmentRouteSegmentId;
            saveCert(saveCert, savePath, "UpsShipRequest" + baseName + ".json", request.toString());
            JsonNode response;
            try {
                response = restClient.call("POST", "/shipments/" + restClient.getConfig().apiVersion + "/ship", null, request);
            } catch (UpsApiException e) {
                return apiFailure("shipment (label) request", e, false);
            }
            // the label images stay out of the saved file: they are saved as image files below
            saveCert(saveCert, savePath, "UpsShipResponse" + baseName + ".json", response.toString());
            ShipResult result = UpsRestMapper.parseShip(response);
            if (UtilValidate.isEmpty(result.shipmentIdentificationNumber)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentConfirmFailed", locale));
            }
            List<Object> errorList = applyShipResult(shipmentRouteSegment, shipmentPackageRouteSegs, result, locale);
            if (saveCert) {
                for (UpsRestMapper.PackageResult pr : result.packages) {
                    if (pr.labelImage != null) {
                        saveBytes(savePath, "label" + pr.trackingNumber + "." + (UtilValidate.isEmpty(pr.labelFormat) ? "gif" : pr.labelFormat.toLowerCase(Locale.ROOT)), pr.labelImage);
                    }
                }
            }
            StringBuilder successString = new StringBuilder(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentConfirmSucceeded", locale));
            if (!errorList.isEmpty()) {
                successString.append(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentConfirmError", locale));
                for (Iterator<Object> it = errorList.iterator(); it.hasNext();) {
                    successString.append(it.next());
                    if (it.hasNext()) {
                        successString.append(", ");
                    }
                }
            }
            return ServiceUtil.returnSuccess(successString.toString());
        } catch (GenericEntityException | GenericServiceException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorDataShipmentConfirm",
                    UtilMisc.toMap("errorString", e.toString()), locale));
        }
    }

    /**
     * Store the result of the REST ship call on the route segment and the package route segments, and set the status
     * SHRSCS_CONFIRMED. Returns the list of warnings.
     */
    static List<Object> applyShipResult(GenericValue shipmentRouteSegment, List<GenericValue> shipmentPackageRouteSegs, ShipResult result, Locale locale)
            throws GenericEntityException {
        List<Object> errorList = new LinkedList<Object>();
        if (UtilValidate.isNotEmpty(result.currencyCode)) {
            String oldCurrency = shipmentRouteSegment.getString("currencyUomId");
            if (UtilValidate.isNotEmpty(oldCurrency) && !result.currencyCode.equals(oldCurrency)) {
                errorList.add(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsCurrencyDoesNotMatch",
                        UtilMisc.toMap("currency1", result.currencyCode, "currency2", oldCurrency), locale));
            }
            shipmentRouteSegment.set("currencyUomId", result.currencyCode);
        }
        shipmentRouteSegment.set("actualTransportCost", result.transportationCharge != null ? result.transportationCharge : BigDecimal.ZERO);
        shipmentRouteSegment.set("actualServiceCost", result.serviceOptionsCharge != null ? result.serviceOptionsCharge : BigDecimal.ZERO);
        if (result.totalCharge != null) {
            shipmentRouteSegment.set("actualCost", result.totalCharge);
        }
        if (result.billingWeight != null) {
            shipmentRouteSegment.set("billingWeight", result.billingWeight);
            shipmentRouteSegment.set("billingWeightUomId", unitsUpsToOfbiz.get(result.billingWeightUnit));
        }
        shipmentRouteSegment.set("trackingIdNumber", result.shipmentIdentificationNumber);
        shipmentRouteSegment.set("trackingDigest", REST_DIGEST_PREFIX + result.shipmentIdentificationNumber);
        if (result.highValueReport != null) {
            shipmentRouteSegment.set("upsHighValueReport", result.highValueReport);
        }
        shipmentRouteSegment.put("carrierServiceStatusId", "SHRSCS_CONFIRMED");
        shipmentRouteSegment.store();

        Iterator<GenericValue> segIter = shipmentPackageRouteSegs.iterator();
        for (UpsRestMapper.PackageResult pr : result.packages) {
            if (!segIter.hasNext()) {
                errorList.add(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorMorePackageResultsWereReturned",
                        UtilMisc.toMap("trackingNumber", pr.trackingNumber, "ServiceOptionsCharges", String.valueOf(pr.serviceOptionsCharge) + pr.currencyCode), locale));
                continue;
            }
            // the packages come back in the order we sent them
            GenericValue seg = segIter.next();
            seg.set("trackingCode", pr.trackingNumber);
            seg.set("boxNumber", "");
            seg.set("currencyUomId", pr.currencyCode);
            seg.set("packageServiceCost", pr.serviceOptionsCharge != null ? pr.serviceOptionsCharge : BigDecimal.ZERO);
            if (pr.labelImage != null) {
                seg.setBytes("labelImage", pr.labelImage);
            }
            if (pr.labelIntlSignImage != null) {
                seg.set("labelIntlSignImage", pr.labelIntlSignImage);
            }
            if (pr.labelHtml != null) {
                seg.set("labelHtml", pr.labelHtml);
            }
            seg.store();
        }
        if (segIter.hasNext()) {
            errorList.add(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorMorePackageOnThisShipment", locale));
            while (segIter.hasNext()) {
                errorList.add(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorNoPackageResultsWereReturned",
                        UtilMisc.toMap("shipmentPackageSeqId", segIter.next().getString("shipmentPackageSeqId")), locale));
            }
        }
        return errorList;
    }

    /**
     * UPS Shipment Accept. The REST Shipping API has no separate accept step: upsShipmentConfirm already made the labels.
     * This service sends no UPS call. It checks that the confirm stored the labels, then sets SHRSCS_ACCEPTED.
     */
    public static Map<String, Object> upsShipmentAccept(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");
        try {
            GenericValue shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (!"UPS".equals(shipmentRouteSegment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            if (!"SHRSCS_CONFIRMED".equals(shipmentRouteSegment.getString("carrierServiceStatusId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentStatusNotConfirmed",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus", shipmentRouteSegment.getString("carrierServiceStatusId")), locale));
            }
            List<GenericValue> shipmentPackageRouteSegs = shipmentRouteSegment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(shipmentPackageRouteSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (UtilValidate.isEmpty(shipmentRouteSegment.getString("trackingDigest"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingDigestWasNotSet", locale));
            }
            for (GenericValue seg : shipmentPackageRouteSegs) {
                if (UtilValidate.isEmpty(seg.getString("trackingCode"))) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorNoPackageResultsWereReturned",
                            UtilMisc.toMap("shipmentPackageSeqId", seg.getString("shipmentPackageSeqId")), locale));
                }
            }
            shipmentRouteSegment.put("carrierServiceStatusId", "SHRSCS_ACCEPTED");
            shipmentRouteSegment.store();
            return ServiceUtil.returnSuccess(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentAcceptSucceeded", locale));
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorDataShipmentAccept",
                    UtilMisc.toMap("errorString", e.toString()), locale));
        }
    }

    // ------------------------------------------------------------------ void

    public static Map<String, Object> upsVoidShipment(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");

        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsGatewayNotAvailable", locale));
        }
        boolean saveCert = "true".equals(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertInfo", resource, "shipment.ups.save.certification.info", "true"));
        String savePath = TenantFiles.scopePath(FlexibleStringExpander.expandString(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertPath", resource, "shipment.ups.save.certification.path", ""), context), delegator); // SCIPIO: 4.0.0: per store (G7)
        try {
            GenericValue shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (!"UPS".equals(shipmentRouteSegment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            if (!"SHRSCS_CONFIRMED".equals(shipmentRouteSegment.getString("carrierServiceStatusId"))
                    && !"SHRSCS_ACCEPTED".equals(shipmentRouteSegment.getString("carrierServiceStatusId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentStatusMustBeConfirmedOrAccepted",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus",
                                shipmentRouteSegment.getString("carrierServiceStatusId")), locale));
            }
            if (UtilValidate.isEmpty(shipmentRouteSegment.getString("trackingIdNumber"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingIdNumberWasNotSet", locale));
            }
            UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, resource);
            JsonNode response;
            try {
                response = restClient.call("DELETE", "/shipments/" + restClient.getConfig().apiVersion + "/void/cancel/" + UpsRestClient.pathSegment(shipmentRouteSegment.getString("trackingIdNumber")), null, null);
            } catch (UpsApiException e) {
                return apiFailure("void request", e, false);
            }
            saveCert(saveCert, savePath, "UpsVoidResponse" + shipmentId + "_" + shipmentRouteSegmentId + ".json", response.toString());
            String statusText = UpsRestMapper.voidStatusDescription(response);
            Map<String, Object> labelArgs = UtilMisc.toMap("statusTypeCode", "", "statusTypeDescription", "", "statusCodeCode", statusText, "statusCodeDescription", "");
            if (UpsRestMapper.voidSucceeded(response)) {
                shipmentRouteSegment.put("carrierServiceStatusId", "SHRSCS_VOIDED");
                shipmentRouteSegment.store();
                return ServiceUtil.returnSuccess(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentVoidSucceeded", labelArgs, locale));
            }
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentVoidFailed", labelArgs, locale));
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorDataShipmentVoid",
                    UtilMisc.toMap("errorString", e.toString()), locale));
        }
    }

    // ------------------------------------------------------------------ track

    /** Track the shipment. The result has the success message and, as an extra OUT value, the list "trackingActivities". */
    public static Map<String, Object> upsTrackShipment(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");

        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsGatewayNotAvailable", locale));
        }
        boolean saveCert = "true".equals(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertInfo", resource, "shipment.ups.save.certification.info", "true"));
        String savePath = TenantFiles.scopePath(FlexibleStringExpander.expandString(getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "saveCertPath", resource, "shipment.ups.save.certification.path", ""), context), delegator); // SCIPIO: 4.0.0: per store (G7)
        try {
            GenericValue shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            if (!"UPS".equals(shipmentRouteSegment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            if (!"SHRSCS_ACCEPTED".equals(shipmentRouteSegment.getString("carrierServiceStatusId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentStatusNotAccepted",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId, "shipmentRouteSegmentStatus", shipmentRouteSegment.getString("carrierServiceStatusId")), locale));
            }
            if (UtilValidate.isEmpty(shipmentRouteSegment.getString("trackingIdNumber"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsTrackingIdNumberWasNotSet", locale));
            }
            UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, resource);
            JsonNode response;
            try {
                response = restClient.call("GET", "/track/v1/details/" + UpsRestClient.pathSegment(shipmentRouteSegment.getString("trackingIdNumber")),
                        UtilMisc.toMap("locale", "en_US"), null);
            } catch (UpsApiException e) {
                return apiFailure("track request", e, false);
            }
            saveCert(saveCert, savePath, "UpsTrackResponse" + shipmentId + "_" + shipmentRouteSegmentId + ".json", response.toString());
            Map<String, Object> result = ServiceUtil.returnSuccess(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsShipmentTrackSucceeded", locale));
            result.put("trackingActivities", UpsRestMapper.parseTrack(response));
            return result;
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorDataShipmentTrack",
                    UtilMisc.toMap("errorString", e.toString()), locale));
        }
    }

    // ------------------------------------------------------------------ address validation

    public static Map<String, Object> upsAddressValidation(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        Locale locale = (Locale) context.get("locale");
        String city = (String) context.get("city");
        String stateProvinceGeoId = (String) context.get("stateProvinceGeoId");
        String postalCode = (String) context.get("postalCode");
        String shipmentGatewayConfigId = (String) context.get("shipmentGatewayConfigId");
        String resource = (String) context.get("serviceConfigProps");

        if (UtilValidate.isEmpty(city) && UtilValidate.isEmpty(postalCode)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError,
                    "FacilityShipmentUpsAddressValidationRequireCityOrPostalCode", locale));
        }
        UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, resource);
        // regional request: city, state and postal code (a street level check needs an address line)
        JsonNode request = UpsRestMapper.addressRequest(city, stateCode(stateProvinceGeoId), postalCode, "US");
        try {
            JsonNode response = restClient.call("POST", "/addressvalidation/v2/1", UtilMisc.toMap("regionalrequestindicator", "True"), request);
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("matches", UpsRestMapper.parseAddressMatches(response));
            return result;
        } catch (UpsApiException e) {
            return apiFailure("address validation", e, false);
        }
    }

    // ------------------------------------------------------------------ return label

    /**
     * DEPRECATED. The old service made a return label (ShipConfirm with return service) and sent it by e-mail.
     * The UPS REST integration has no return label e-mail. The service returns an error.
     */
    public static Map<String, Object> upsEmailReturnLabel(DispatchContext dctx, Map<String, ? extends Object> context) {
        return ServiceUtil.returnError("upsEmailReturnLabel is deprecated: the UPS REST integration has no return label e-mail. "
                + "Make a return shipment with the UPS web tools, or call the UPS Shipping API with a return service.");
    }

    // ------------------------------------------------------------------ alternate rates

    public static Map<String, Object> upsShipmentAlternateRatesInquiry(DispatchContext dctx, Map<String, ? extends Object> context) {
        Delegator delegator = dctx.getDelegator();
        String shipmentId = (String) context.get("shipmentId");
        String shipmentRouteSegmentId = (String) context.get("shipmentRouteSegmentId");
        Locale locale = (Locale) context.get("locale");
        String productStoreId = (String) context.get("productStoreId");
        List<Map<String, Object>> shippingRates = new LinkedList<Map<String,Object>>();
        Map<String, Object> shipmentGatewayConfig = ShipmentServices.getShipmentGatewayConfigFromShipment(delegator, shipmentId, locale);
        String shipmentGatewayConfigId = (String) shipmentGatewayConfig.get("shipmentGatewayConfigId");
        String resource = (String) shipmentGatewayConfig.get("configProps");
        if (UtilValidate.isEmpty(shipmentGatewayConfigId) && UtilValidate.isEmpty(resource)) {
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsGatewayNotAvailable", locale));
        }
        try {
            GenericValue shipmentRouteSegment;
            if (shipmentRouteSegmentId != null) {
                shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId).queryOne();
            } else {
                shipmentRouteSegment = EntityQuery.use(delegator).from("ShipmentRouteSegment").where(EntityCondition.makeCondition("shipmentId", EntityOperator.EQUALS, shipmentId)).queryFirst();
            }
            if (shipmentRouteSegment == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "ProductShipmentRouteSegmentNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            shipmentRouteSegmentId = shipmentRouteSegment.getString("shipmentRouteSegmentId");
            if (!"UPS".equals(shipmentRouteSegment.getString("carrierPartyId"))) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNotRouteSegmentCarrier",
                        UtilMisc.toMap("shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentId", shipmentId), locale));
            }
            GenericValue originPostalAddress = shipmentRouteSegment.getRelatedOne("OriginPostalAddress", false);
            if (originPostalAddress == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentOriginPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue originTelecomNumber = shipmentRouteSegment.getRelatedOne("OriginTelecomNumber", false);
            if (originTelecomNumber == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentOriginTelecomNumberNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue originCountryGeo = originPostalAddress.getRelatedOne("CountryGeo", false);
            if (originCountryGeo == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentOriginCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue destPostalAddress = shipmentRouteSegment.getRelatedOne("DestPostalAddress", false);
            if (destPostalAddress == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentDestPostalAddressNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            GenericValue destTelecomNumber = shipmentRouteSegment.getRelatedOne("DestTelecomNumber", false);
            GenericValue destCountryGeo = destPostalAddress.getRelatedOne("CountryGeo", false);
            if (destCountryGeo == null) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsRouteSegmentDestCountryGeoNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            String pickupType = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "shipperPickupType", resource, "shipment.ups.shipper.pickup.type", "01");
            String customerClassification = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, "customerClassification", resource, "shipment.ups.customerclassification", "01");

            List<GenericValue> shipmentPackageRouteSegs = shipmentRouteSegment.getRelated("ShipmentPackageRouteSeg", null, UtilMisc.toList("+shipmentPackageSeqId"), false);
            if (UtilValidate.isEmpty(shipmentPackageRouteSegs)) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsPackageRouteSegsNotFound",
                        UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId), locale));
            }
            List<Pkg> packages = new ArrayList<>();
            for (GenericValue shipmentPackageRouteSeg : shipmentPackageRouteSegs) {
                GenericValue shipmentPackage = shipmentPackageRouteSeg.getRelatedOne("ShipmentPackage", false);
                Pkg p = toPkg(shipmentPackage);
                if (p.weight == null) {
                    return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsWeightValueNotFound",
                            UtilMisc.toMap("shipmentId", shipmentId, "shipmentRouteSegmentId", shipmentRouteSegmentId, "shipmentPackageSeqId", shipmentPackage.getString("shipmentPackageSeqId")), locale));
                }
                packages.add(p);
            }
            Addr shipper = toAddr(originPostalAddress, originCountryGeo.getString("geoCode"), phone(originTelecomNumber));
            Addr shipTo = toAddr(destPostalAddress, destCountryGeo.getString("geoCode"), phone(destTelecomNumber));
            shipTo.residential = UtilValidate.isNotEmpty(shipmentRouteSegment.getString("homeDeliveryType"));
            Addr shipFrom = toAddr(originPostalAddress, originCountryGeo.getString("geoCode"), phone(originTelecomNumber));

            UpsRestClient restClient = client(delegator, shipmentGatewayConfigId, resource);
            // "Shop" gets the estimates for all possible UPS shipping methods
            JsonNode request = UpsRestMapper.rateRequest(restClient.getConfig().merchantId, pickupType, customerClassification, null, shipper, shipTo, shipFrom, packages, true);
            Map<String, BigDecimal> upsRateCodeMap;
            try {
                JsonNode response = restClient.call("POST", "/rating/" + restClient.getConfig().apiVersion + "/Shop", null, request);
                upsRateCodeMap = UpsRestMapper.parseRates(response, true);
            } catch (UpsApiException e) {
                return apiFailure("rate request", e, true);
            }
            if (upsRateCodeMap.isEmpty()) {
                return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsNoRateAvailable", locale));
            }
            // Filtering out rates of shipping methods which are not configured in ProductStoreShipmentMeth entity.
            List<GenericValue> productStoreShipmentMethods = EntityQuery.use(delegator).from("ProductStoreShipmentMethView").where("productStoreId", productStoreId).queryList();
            for (GenericValue psm : productStoreShipmentMethods) {
                if (!"UPS".equals(psm.get("partyId"))) {
                    continue;
                }
                GenericValue carrierShipmentMethod = EntityQuery.use(delegator).from("CarrierShipmentMethod")
                        .where("shipmentMethodTypeId", psm.getString("shipmentMethodTypeId"), "partyId", psm.getString("partyId"), "roleTypeId", psm.getString("roleTypeId"))
                        .queryOne();
                if (carrierShipmentMethod == null) {
                    continue;
                }
                String serviceCode = carrierShipmentMethod.getString("carrierServiceCode");
                if (serviceCode != null && upsRateCodeMap.containsKey(serviceCode)) {
                    Map<String, Object> thisUpsRateCodeMap = new HashMap<String, Object>();
                    thisUpsRateCodeMap.put(serviceCode, upsRateCodeMap.get(serviceCode));
                    shippingRates.add(thisUpsRateCodeMap);
                }
            }
            return UtilMisc.toMap("shippingRates", shippingRates, ModelService.RESPONSE_MESSAGE, ModelService.RESPOND_SUCCESS);
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(UtilProperties.getMessage(resourceError, "FacilityShipmentUpsErrorDataShipmentAlternateRate",
                    UtilMisc.toMap("errorString", e.toString()), locale));
        }
    }

    // ------------------------------------------------------------------ config access (entity field, then properties)

    private static String getShipmentGatewayConfigValue(Delegator delegator, String shipmentGatewayConfigId, String shipmentGatewayConfigParameterName,
            String resource, String parameterName) {
        String returnValue = "";
        if (UtilValidate.isNotEmpty(shipmentGatewayConfigId)) {
            try {
                GenericValue ups = EntityQuery.use(delegator).from("ShipmentGatewayUps").where("shipmentGatewayConfigId", shipmentGatewayConfigId).queryOne();
                if (UtilValidate.isNotEmpty(ups)) {
                    Object upsField = ups.get(shipmentGatewayConfigParameterName);
                    if (upsField != null) {
                        returnValue = upsField.toString().trim();
                    }
                }
            } catch (GenericEntityException e) {
                Debug.logError(e, module);
            }
        } else {
            String value = EntityUtilProperties.getPropertyValue(resource, parameterName, delegator);
            if (value != null) {
                returnValue = value.trim();
            }
        }
        return returnValue;
    }

    private static String getShipmentGatewayConfigValue(Delegator delegator, String shipmentGatewayConfigId, String shipmentGatewayConfigParameterName,
            String resource, String parameterName, String defaultValue) {
        String returnValue = getShipmentGatewayConfigValue(delegator, shipmentGatewayConfigId, shipmentGatewayConfigParameterName, resource, parameterName);
        if (UtilValidate.isEmpty(returnValue)) {
            returnValue = defaultValue;
        }
        return returnValue;
    }
}
