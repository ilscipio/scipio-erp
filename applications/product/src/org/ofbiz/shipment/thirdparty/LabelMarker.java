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
package org.ofbiz.shipment.thirdparty;

import org.ofbiz.base.util.Debug;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.transaction.GenericTransactionException;
import org.ofbiz.entity.transaction.TransactionUtil;

/**
 * Pending marker for a label request. A label call is not idempotent: a retry after an unknown result can make a
 * second shipment. So the service writes the marker PENDING:reference in trackingDigest of the route segment, in its
 * own transaction, before the call. A retry with the marker is refused. The same reference goes to the carrier as the
 * customer reference, so the seller can look the shipment up at the carrier.
 */
public final class LabelMarker {

    public static final String PREFIX = "PENDING:";
    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    private LabelMarker() {
    }

    /** Reference for one route segment. It is the same on each retry. The maximum length is 35 (Parcel DE refNo). */
    public static String reference(String shipmentId, String shipmentRouteSegmentId) {
        String ref = "SCP-" + shipmentId + "-" + shipmentRouteSegmentId;
        return ref.length() > 35 ? ref.substring(0, 35) : ref;
    }

    public static boolean isPending(GenericValue segment) {
        String d = segment.getString("trackingDigest");
        return d != null && d.startsWith(PREFIX);
    }

    /** Text for the error of a refused retry. */
    public static String pendingText(GenericValue segment) {
        String ref = segment.getString("trackingDigest").substring(PREFIX.length());
        return "an earlier label request has an unknown result (reference " + ref + "). Look the reference up at the carrier. "
                + "When the carrier has no shipment, clear trackingDigest of the route segment and try again";
    }

    /** True for a status that shows the carrier did not create a shipment (a 4xx answer, but not 408 or 429-retry-unknown). */
    public static boolean isDefiniteRejection(int httpStatus) {
        return httpStatus >= 400 && httpStatus < 500 && httpStatus != 408;
    }

    /** Write the marker in its own transaction, so a later rollback of the service keeps it. */
    public static void mark(GenericValue segment, String reference) throws GenericEntityException {
        setDigest(segment, PREFIX + reference);
    }

    /** Remove the marker (in its own transaction). */
    public static void clear(GenericValue segment) throws GenericEntityException {
        setDigest(segment, null);
    }

    private static void setDigest(GenericValue segment, String value) throws GenericEntityException {
        javax.transaction.Transaction parent = null;
        boolean began = false;
        try {
            parent = TransactionUtil.suspend();
            began = TransactionUtil.begin();
            segment.set("trackingDigest", value);
            segment.store();
            TransactionUtil.commit(began);
        } catch (GenericTransactionException e) {
            Debug.logError(e, "Could not write the label marker", module);
            try {
                TransactionUtil.rollback(began, "label marker", e);
            } catch (GenericTransactionException e2) {
                Debug.logError(e2, module);
            }
            throw new GenericEntityException("Could not write the label marker: " + e.getMessage(), e);
        } finally {
            if (parent != null) {
                try {
                    TransactionUtil.resume(parent);
                } catch (GenericTransactionException e) {
                    Debug.logError(e, module);
                }
            }
        }
    }
}
