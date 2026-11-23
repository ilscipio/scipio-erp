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
package com.ilscipio.scipio.accounting.external.datev.export;

import java.io.IOException;
import java.io.OutputStream;
import java.sql.Timestamp;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import javax.servlet.http.HttpServletRequest;
import javax.servlet.http.HttpServletResponse;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilDateTime;
import org.ofbiz.base.util.UtilHttp;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.service.GenericServiceException;
import org.ofbiz.service.LocalDispatcher;
import org.ofbiz.service.ServiceUtil;

/** Download of a DATEV export (parameters organizationPartyId, fromDate, thruDate, dataCategory, includeExported, markExported). */
public class DatevExportEvents {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static String download(HttpServletRequest request, HttpServletResponse response) {
        LocalDispatcher dispatcher = (LocalDispatcher) request.getAttribute("dispatcher");
        GenericValue userLogin = (GenericValue) request.getSession().getAttribute("userLogin");
        Map<String, Object> in = new HashMap<>();
        in.put("organizationPartyId", request.getParameter("organizationPartyId"));
        in.put("dataCategory", request.getParameter("dataCategory"));
        in.put("fromDate", toTimestamp(request.getParameter("fromDate"), false));
        in.put("thruDate", toTimestamp(request.getParameter("thruDate"), true));
        in.put("includeExported", "Y".equals(request.getParameter("includeExported")));
        in.put("markExported", "Y".equals(request.getParameter("markExported")));
        in.put("userLogin", userLogin);
        in.put("locale", UtilHttp.getLocale(request));
        in.put("timeZone", UtilHttp.getTimeZone(request));
        try {
            Map<String, Object> result = dispatcher.runSync("exportDatev", in);
            if (ServiceUtil.isError(result)) {
                request.setAttribute("_ERROR_MESSAGE_", ServiceUtil.getErrorMessage(result));
                return "error";
            }
            byte[] content = (byte[]) result.get("content");
            response.setContentType((String) result.get("contentType"));
            response.setContentLength(content.length);
            UtilHttp.setContentDisposition(response, (String) result.get("fileName"));
            @SuppressWarnings("unchecked")
            List<String> warnings = (List<String>) result.get("warnings");
            if (UtilValidate.isNotEmpty(warnings)) {
                response.setHeader("X-Datev-Warnings", String.valueOf(warnings.size()));
                Debug.logWarning("DATEV export " + result.get("fileName") + ": " + warnings, module);
            }
            try (OutputStream out = response.getOutputStream()) {
                out.write(content);
                out.flush();
            }
            return "success";
        } catch (GenericServiceException | IOException e) {
            Debug.logError(e, module);
            request.setAttribute("_ERROR_MESSAGE_", e.getMessage());
            return "error";
        }
    }

    /** yyyy-MM-dd or a full timestamp; thru dates without time end the day (the service takes whole days anyway). */
    static Timestamp toTimestamp(String value, boolean end) {
        if (UtilValidate.isEmpty(value)) {
            return null;
        }
        String v = value.trim();
        if (v.length() == 10) {
            Timestamp day = Timestamp.valueOf(v + " 00:00:00");
            return end ? UtilDateTime.getDayEnd(day) : day;
        }
        return Timestamp.valueOf(v.length() == 16 ? v + ":00" : v);
    }
}
