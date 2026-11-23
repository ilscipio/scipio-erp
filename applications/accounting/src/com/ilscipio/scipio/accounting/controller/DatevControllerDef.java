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
package com.ilscipio.scipio.accounting.controller;

import com.ilscipio.scipio.accounting.external.datev.export.DatevExportEvents;
import com.ilscipio.scipio.ce.webapp.control.def.Event;
import com.ilscipio.scipio.ce.webapp.control.def.Request;
import com.ilscipio.scipio.ce.webapp.control.def.Response;
import com.ilscipio.scipio.ce.webapp.control.def.View;
import javax.servlet.http.HttpServletRequest;
import javax.servlet.http.HttpServletResponse;

/** DATEV export: settings of the organization and the download of the EXTF files. */
public class DatevControllerDef {

    @View(
        name = "DatevExport",
        type = "screen",
        page = "component://accounting/widget/external/DatevScreens.xml#DatevExport",
        controller = "accounting"
    )
    public static final String VIEW_DATEVEXPORT = "DatevExport";

    @Request(uri = "DatevExport", controller = "accounting", secure = "true", auth = "true")
    @Response(name = "success", type = "view", value = "DatevExport")
    public interface DatevExport {}

    /** Downloads the EXTF file or the ZIP (organizationPartyId, fromDate, thruDate, dataCategory, includeExported, markExported). */
    @Request(uri = "exportDatevFile", controller = "accounting", secure = "true", auth = "true")
    @Response(name = "success", type = "none")
    @Response(name = "error", type = "view", value = "DatevExport")
    public static String exportDatevFile(HttpServletRequest request, HttpServletResponse response) throws Exception {
        return DatevExportEvents.download(request, response);
    }

    @Request(uri = "updateDatevExportSetting", controller = "accounting", secure = "true", auth = "true")
    @Response(name = "success", type = "view", value = "DatevExport")
    @Response(name = "error", type = "view", value = "DatevExport")
    @Event(type = "service", invoke = "updateDatevExportSetting")
    public static String updateDatevExportSetting(HttpServletRequest request, HttpServletResponse response) throws Exception {
        return "success"; // Event handled by @Event annotation
    }
}
