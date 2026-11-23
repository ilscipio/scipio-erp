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

import org.ofbiz.base.util.GeneralException;

/**
 * Error from a USPS APIs v3 call (transport, HTTP status or response content).
 */
@SuppressWarnings("serial")
public class UspsRequestException extends GeneralException {

    private final int httpStatus;

    public UspsRequestException(String msg) {
        super(msg);
        this.httpStatus = 0;
    }

    public UspsRequestException(String msg, Throwable t) {
        super(msg, t);
        this.httpStatus = 0;
    }

    public UspsRequestException(String msg, int httpStatus) {
        super(msg);
        this.httpStatus = httpStatus;
    }

    /** The HTTP status of the failed call, or 0 when there was none. */
    public int getHttpStatus() {
        return httpStatus;
    }
}
