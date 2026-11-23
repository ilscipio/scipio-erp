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

import java.util.Locale;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.entity.util.EntityUtilProperties;

/**
 * Settings of the USPS APIs v3 integration. A value comes from the ShipmentGatewayUsps entity first.
 * When the entity field is empty, the value comes from the shipment.properties key.
 */
public class UspsConfig {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static final String PRODUCTION_URL = "https://apis.usps.com";
    public static final String TEST_URL = "https://apis-tem.usps.com";
    public static final String DEFAULT_PROPERTIES = "shipment.properties";

    /** Where the values come from. A test gives a map based source. */
    public interface Source {
        /** A field of the ShipmentGatewayUsps entity, or null. */
        String entityField(String fieldName);

        /** A key of the properties file, or null. */
        String property(String key);
    }

    private final Source source;

    public UspsConfig(Source source) {
        this.source = source;
    }

    /** Settings for a gateway config id (entity first) with the properties file as fallback. */
    public static UspsConfig forGateway(Delegator delegator, String shipmentGatewayConfigId, String resource) {
        final String res = UtilValidate.isEmpty(resource) ? DEFAULT_PROPERTIES : resource;
        final GenericValue gateway = loadGateway(delegator, shipmentGatewayConfigId);
        return new UspsConfig(new Source() {
            @Override
            public String entityField(String fieldName) {
                if (gateway == null) {
                    return null;
                }
                Object value = gateway.get(fieldName);
                return value != null ? value.toString() : null;
            }

            @Override
            public String property(String key) {
                String value = EntityUtilProperties.getPropertyValue(res, key, delegator);
                if (UtilValidate.isEmpty(value) && !DEFAULT_PROPERTIES.equals(res)) {
                    value = EntityUtilProperties.getPropertyValue(DEFAULT_PROPERTIES, key, delegator);
                }
                return value;
            }
        });
    }

    private static GenericValue loadGateway(Delegator delegator, String shipmentGatewayConfigId) {
        if (UtilValidate.isEmpty(shipmentGatewayConfigId)) {
            return null;
        }
        try {
            return EntityQuery.use(delegator).from("ShipmentGatewayUsps")
                    .where("shipmentGatewayConfigId", shipmentGatewayConfigId).queryOne();
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return null;
        }
    }

    /** The entity field, else the property, else the default. Blank values count as empty. */
    public String get(String entityField, String propertyKey, String defaultValue) {
        String value = entityField != null ? trimToNull(source.entityField(entityField)) : null;
        if (value == null && propertyKey != null) {
            value = trimToNull(source.property(propertyKey));
        }
        return value != null ? value : defaultValue;
    }

    /** A value that is only in the properties file. */
    public String property(String key, String defaultValue) {
        String value = trimToNull(source.property(key));
        return value != null ? value : defaultValue;
    }

    private static String trimToNull(String s) {
        if (s == null) {
            return null;
        }
        s = s.trim();
        return s.isEmpty() ? null : s;
    }

    public boolean isTest() {
        return "Y".equalsIgnoreCase(get("test", "shipment.usps.test", "Y"));
    }

    /**
     * The API base URL without a trailing slash. A URL of the old Web Tools (shippingapis.com) is ignored,
     * because that service no longer exists.
     */
    public String baseUrl() {
        String url = get("connectUrl", "shipment.usps.connect.url", null);
        if (url != null && url.toLowerCase(Locale.ROOT).contains("shippingapis.com")) {
            Debug.logWarning("USPS: the connect URL [" + url + "] is a Web Tools URL (turned off 2026-01-25). Using the USPS APIs v3 host.", module);
            url = null;
        }
        if (url == null) {
            url = isTest() ? TEST_URL : PRODUCTION_URL;
        }
        while (url.endsWith("/")) {
            url = url.substring(0, url.length() - 1);
        }
        return url;
    }

    public int timeoutSeconds() {
        String value = get("connectTimeout", "shipment.usps.connect.timeout", "60");
        try {
            int seconds = Integer.parseInt(value.contains(".") ? value.substring(0, value.indexOf('.')) : value);
            return seconds > 0 ? seconds : 60;
        } catch (NumberFormatException e) {
            Debug.logWarning("USPS: bad timeout [" + value + "], using 60 seconds", module);
            return 60;
        }
    }

    private static boolean isWebToolsUrl(String url) {
        return url != null && url.toLowerCase(Locale.ROOT).contains("shippingapis.com");
    }

    private static volatile boolean legacyWarned;

    private void warnLegacy() {
        if (!legacyWarned) {
            legacyWarned = true;
            Debug.logWarning("USPS: the config still points to Web Tools (shippingapis.com). Its user ID and password are Web Tools credentials"
                    + " and are not sent to OAuth. Set the OAuth client ID and secret.", module);
        }
    }

    /**
     * A credential. A row of the entity that still has the Web Tools URL holds Web Tools credentials. They must not go
     * to OAuth: the value then comes from the properties file only. When the properties file has the Web Tools URL
     * too, there is no credential.
     */
    private String credential(String entityField, String propertyKey) {
        if (isWebToolsUrl(trimToNull(source.property("shipment.usps.connect.url")))) {
            warnLegacy();
            return null;
        }
        if (isWebToolsUrl(trimToNull(source.entityField("connectUrl")))) {
            warnLegacy();
            return trimToNull(source.property(propertyKey));
        }
        return get(entityField, propertyKey, null);
    }

    public String clientId() {
        return credential("accessUserId", "shipment.usps.access.userid");
    }

    public String clientSecret() {
        return credential("accessPassword", "shipment.usps.access.password");
    }

    public String crid() {
        return get("crid", "shipment.usps.crid", null);
    }

    public String mid() {
        return get("mid", "shipment.usps.mid", null);
    }

    public String manifestMid() {
        return get("manifestMid", "shipment.usps.manifestmid", mid());
    }

    public String paymentAccountNumber() {
        return get("paymentAccountNumber", "shipment.usps.payment.account.number", null);
    }

    /** EPS, PERMIT or METER. */
    public String paymentAccountType() {
        return get("paymentAccountType", "shipment.usps.payment.account.type", "EPS").toUpperCase(Locale.ROOT);
    }

    /** The label image type of the USPS Labels API: PDF, ZPL203DPI, ZPL300DPI, PNG, JPG, TIFF. */
    public String labelFormat() {
        String value = get("labelFormat", "shipment.usps.label.format", "PDF").toUpperCase(Locale.ROOT);
        return "ZPL".equals(value) ? "ZPL203DPI" : value;
    }

    public boolean hasPaymentAccount() {
        return paymentAccountNumber() != null;
    }

    /** Fails with a clear message when the OAuth client is not set. */
    public void requireClient() throws UspsConfigurationException {
        if (clientId() == null || clientSecret() == null) {
            throw new UspsConfigurationException("USPS OAuth client ID and client secret are not set (accessUserId and accessPassword"
                    + " of ShipmentGatewayUsps, or shipment.usps.access.userid and shipment.usps.access.password).");
        }
    }

    /** Fails with a clear message when the label payment account is not set. */
    public void requireLabelAccount() throws UspsConfigurationException {
        if (crid() == null || mid() == null || paymentAccountNumber() == null) {
            throw new UspsConfigurationException("USPS labels need CRID, MID and the payment account number (crid, mid and paymentAccountNumber"
                    + " of ShipmentGatewayUsps, or the shipment.usps.crid, shipment.usps.mid and shipment.usps.payment.account.number keys).");
        }
    }
}
