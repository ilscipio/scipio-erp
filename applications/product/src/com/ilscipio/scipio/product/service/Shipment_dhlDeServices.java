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
 * DHL Germany (Parcel DE Shipping API v2) service definitions. They replace the retired business customer SOAP interface.
 */
public class Shipment_dhlDeServices {

    @Service(
        name = "dhlDeShipmentCreate",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhlde.DhlDeServices",
        invoke = "dhlDeShipmentCreate",
        description = "DHL Germany: create the shipment and the label (Parcel DE Shipping API v2 POST /orders). Status becomes SHRSCS_CONFIRMED",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlDeShipmentCreate {}

    @Service(
        name = "dhlDeShipmentDelete",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhlde.DhlDeServices",
        invoke = "dhlDeShipmentDelete",
        description = "DHL Germany: delete a shipment before the manifest (DELETE /orders). Status becomes SHRSCS_VOIDED",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "UPDATE"),
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlDeShipmentDelete {}

    @Service(
        name = "dhlDeLabelGet",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhlde.DhlDeServices",
        invoke = "dhlDeLabelGet",
        description = "DHL Germany: get the label of an existing shipment again (GET /orders)",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "VIEW"),
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlDeLabelGet {}

    @Service(
        name = "dhlDeTrack",
        engine = "java",
        location = "org.ofbiz.shipment.thirdparty.dhlde.DhlDeServices",
        invoke = "dhlDeTrack",
        description = "DHL Germany: tracking (DHL Shipment Tracking API, service parcel-de)",
        auth = "true",
        permissionService = @PermissionService(service = "facilityGenericPermission", mainAction = "VIEW"),
        attributes = {
            @Attribute(name = "trackingSummary", type = "String", mode = "OUT", optional = "true"),
            @Attribute(name = "trackingActivities", type = "List", mode = "OUT", optional = "true")
        },
        entityAttributes = {
            @EntityAttributes(entityName = "ShipmentRouteSegment", mode = "IN", include = "pk")
        }
    )
    public interface DhlDeTrack {}

}
