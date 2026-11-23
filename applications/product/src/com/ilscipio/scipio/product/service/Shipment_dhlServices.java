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
public class Shipment_dhlServices {

    /**
     * DHL ShipIt Register Account inquire tool
     */
    @Service(
        name = "dhlRegisterAccount",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhl.DhlServices",
        invoke = "dhlRegisterInquire",
        description = "DEPRECATED: the MyDHL API has no account registration. Returns an error",
        attributes = {
            @Attribute(name = "postalCode", type = "String", mode = "IN"),
            @Attribute(name = "shipmentGatewayConfigId", type = "String", mode = "IN"),
            @Attribute(name = "configProps", type = "String", mode = "IN"),
            @Attribute(name = "shippingKey", type = "String", mode = "OUT")
        }
    )
    public interface DhlRegisterAccount {}

    /**
     * DHL ShipIt rate inquire tool
     */
    @Service(
        name = "dhlRateEstimate",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhl.DhlServices",
        invoke = "dhlRateEstimate",
        description = "DHL Express rate estimate (MyDHL API GET /rates)",
        implemented = {@Implements(service = "calcShipmentEstimateInterface")},
        attributes = {
            @Attribute(name = "dhlRateCodeMap", type = "Map", mode = "OUT")
        }
    )
    public interface DhlRateEstimate {}

    /**
     * DHL Shipment Confirm
     */
    @Service(
        name = "dhlShipmentConfirm",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhl.DhlServices",
        invoke = "dhlShipmentConfirm",
        description = "DHL Express Shipment Confirm (MyDHL API POST /shipments): makes the shipment and the label, status SHRSCS_CONFIRMED",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlShipmentConfirm {}

    /**
     * DHL Express cancel pickup. The MyDHL API cannot delete a shipment: only a pickup booking.
     */
    @Service(
        name = "dhlCancelPickup",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhl.DhlServices",
        invoke = "dhlCancelPickup",
        description = "DHL Express cancel pickup (MyDHL API DELETE /pickups). The API has no call to delete a shipment or a label",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        attributes = {
            @Attribute(name = "dispatchConfirmationNumber", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "requestorName", type = "String", mode = "IN", optional = "true"),
            @Attribute(name = "reason", type = "String", mode = "IN", optional = "true")
        },
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlCancelPickup {}

    /**
     * DHL Express tracking
     */
    @Service(
        name = "dhlTrackShipment",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhl.DhlServices",
        invoke = "dhlTrackShipment",
        description = "DHL Express tracking (MyDHL API GET /shipments/{number}/tracking)",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "VIEW"),
        attributes = {
            @Attribute(name = "trackingActivities", type = "List", mode = "OUT", optional = "true")
        },
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlTrackShipment {}

}
