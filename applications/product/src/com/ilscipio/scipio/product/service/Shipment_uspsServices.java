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
package com.ilscipio.scipio.product.service;

import com.ilscipio.scipio.service.def.*;

/**
 * Auto-generated annotation-based service definitions.
 *
 * <p>Generated from services.xml by convertXmlToAnnotation Gradle task.</p>
 *
 * <p>SCIPIO: 4.0.0: Auto-generated.</p>
 */
public class Shipment_uspsServices {

    @Service(
        name = "uspsRateInquire",
        description = "USPS APIs v3 domestic rate estimate (Prices API total-rates)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsRateInquire",
        implemented = {@Implements(service = "calcShipmentEstimateInterface")}
    )
    public interface UspsRateInquire {}

    @Service(
        name = "uspsInternationalRateInquire",
        description = "USPS APIs v3 international rate estimate (International Prices API total-rates)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsInternationalRateInquire",
        implemented = {@Implements(service = "calcShipmentEstimateInterface")}
    )
    public interface UspsInternationalRateInquire {}

    @Service(
        name = "uspsTrackConfirm",
        description = "USPS APIs v3 tracking (Tracking API)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsTrackConfirm",
        attributes = {
            @Attribute(name = "trackingId", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "trackingSummary", type = "String", mode = "OUT"),
            @Attribute(name = "trackingDetailList", type = "List", mode = "OUT", optional = "true")
        }
    )
    public interface UspsTrackConfirm {}

    @Service(
        name = "uspsAddressValidation",
        description = "USPS APIs v3 address validation (Addresses API)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsAddressValidation",
        attributes = {
            @Attribute(name = "firmName", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "address1", type = "String", mode = "INOUT"),
            @Attribute(name = "address2", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "city", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "state", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "zip5", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "zip4", type = "String", mode = "INOUT", optional = "true"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "returnText", type = "String", mode = "OUT", optional = "true")
        }
    )
    public interface UspsAddressValidation {}

    @Service(
        name = "uspsCityStateLookup",
        description = "USPS APIs v3 city and state of a ZIP code (Addresses API)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsCityStateLookup",
        attributes = {
            @Attribute(name = "zip5", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "city", type = "String", mode = "OUT"),
            @Attribute(name = "state", type = "String", mode = "OUT")
        }
    )
    public interface UspsCityStateLookup {}

    @Service(
        name = "uspsPriorityMailStandard",
        description = "DEPRECATED: no USPS APIs v3 equivalent (USPS Web Tools ended 2026-01-25). Returns an error.",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsPriorityMailStandard",
        attributes = {
            @Attribute(name = "originZip", type = "String", mode = "IN"),
            @Attribute(name = "destinationZip", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "days", type = "String", mode = "OUT")
        }
    )
    public interface UspsPriorityMailStandard {}

    @Service(
        name = "uspsPackageServicesStandard",
        description = "DEPRECATED: no USPS APIs v3 equivalent (USPS Web Tools ended 2026-01-25). Returns an error.",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsPackageServicesStandard",
        attributes = {
            @Attribute(name = "originZip", type = "String", mode = "IN"),
            @Attribute(name = "destinationZip", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "days", type = "String", mode = "OUT")
        }
    )
    public interface UspsPackageServicesStandard {}

    @Service(
        name = "uspsDomesticRate",
        description = "USPS APIs v3 domestic rate of one package. restrictionCodes and restrictionDesc stay empty (no v3 equivalent)",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsDomesticRate",
        attributes = {
            @Attribute(name = "service", type = "String", mode = "IN"),
            @Attribute(name = "originZip", type = "String", mode = "IN"),
            @Attribute(name = "destinationZip", type = "String", mode = "IN"),
            @Attribute(name = "pounds", type = "String", mode = "IN"),
            @Attribute(name = "ounces", type = "String", mode = "IN"),
            @Attribute(name = "container", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "size", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "machinable", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "zone", type = "String", mode = "OUT"),
            @Attribute(name = "postage", type = "String", mode = "OUT"),
            @Attribute(name = "restrictionCodes", type = "String", mode = "OUT", optional = "true"),
            @Attribute(name = "restrictionDesc", type = "String", mode = "OUT", optional = "true")
        }
    )
    public interface UspsDomesticRate {}

    @Service(
        name = "uspsUpdateShipmentRateInfo",
        description = "USPS APIs v3 rates for the packages of a shipment route segment",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsUpdateShipmentRateInfo",
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface UspsUpdateShipmentRateInfo {}

    @Service(
        name = "uspsDeliveryConfirmation",
        description = "USPS APIs v3 domestic labels (Labels API) for the packages of a shipment route segment. Needs CRID, MID and a payment account",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsDeliveryConfirmation",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface UspsDeliveryConfirmation {}

    @Service(
        name = "uspsPriorityMailInternationalLabel",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsPriorityMailInternationalLabel",
        description = "DEPRECATED: the international label is not connected to the USPS APIs v3 yet. Returns an error.",
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface UspsPriorityMailInternationalLabel {}

    @Service(
        name = "uspsLabelCreate",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsLabelCreate",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "CREATE"),
        description = "Create a USPS domestic label (USPS APIs v3 Labels API). Needs CRID, MID and a payment account in the gateway config",
        attributes = {
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "configProps", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "mailClass", type = "String", mode = "IN"),
            @Attribute(name = "rateIndicator", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "processingCategory", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "mailingDate", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "weightLb", type = "BigDecimal", mode = "IN"),
            @Attribute(name = "length", type = "BigDecimal", mode = "IN", optional = "true"),
            @Attribute(name = "width", type = "BigDecimal", mode = "IN", optional = "true"),
            @Attribute(name = "height", type = "BigDecimal", mode = "IN", optional = "true"),
            @Attribute(name = "packageValue", type = "BigDecimal", mode = "IN", optional = "true"),
            @Attribute(name = "extraServices", type = "List", mode = "IN", optional = "true"),
            @Attribute(name = "fromName", type = "String", mode = "IN"),
            @Attribute(name = "fromFirm", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "fromStreet", type = "String", mode = "IN"),
            @Attribute(name = "fromStreet2", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "fromCity", type = "String", mode = "IN"),
            @Attribute(name = "fromState", type = "String", mode = "IN"),
            @Attribute(name = "fromZip", type = "String", mode = "IN"),
            @Attribute(name = "fromPhone", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "toName", type = "String", mode = "IN"),
            @Attribute(name = "toFirm", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "toStreet", type = "String", mode = "IN"),
            @Attribute(name = "toStreet2", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "toCity", type = "String", mode = "IN"),
            @Attribute(name = "toState", type = "String", mode = "IN"),
            @Attribute(name = "toZip", type = "String", mode = "IN"),
            @Attribute(name = "toPhone", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "trackingNumber", type = "String", mode = "OUT"),
            @Attribute(name = "labelImage", type = "Object", mode = "OUT", optional = "true"),
            @Attribute(name = "labelImageType", type = "String", mode = "OUT", optional = "true"),
            @Attribute(name = "postage", type = "BigDecimal", mode = "OUT", optional = "true"),
            @Attribute(name = "zone", type = "String", mode = "OUT", optional = "true"),
            @Attribute(name = "labelMetadata", type = "Map", mode = "OUT", optional = "true")
        }
    )
    public interface UspsLabelCreate {}

    @Service(
        name = "uspsLabelCancel",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.usps.UspsServices",
        invoke = "uspsLabelCancel",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        description = "Cancel a USPS domestic label, or ask for a refund when the label was manifested (USPS APIs v3 Labels API)",
        attributes = {
            @Attribute(name = "trackingNumber", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "configProps", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "status", type = "String", mode = "OUT"),
            @Attribute(name = "disputeId", type = "String", mode = "OUT", optional = "true")
        }
    )
    public interface UspsLabelCancel {}

}
