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
// DATEV export screen: settings of the organization, the default period (last month) and the exported batches.
import java.time.LocalDate

String orgId = context.organizationPartyId ?: parameters.organizationPartyId
context.organizationPartyId = orgId
if (orgId) {
    context.datevSetting = from("DatevExportSetting").where("organizationPartyId", orgId).queryOne()
    context.datevBatches = from("DatevExportBatch").where("organizationPartyId", orgId).orderBy("-createdDate").maxRows(20).queryList()
    context.datevPartyAccountCount = from("DatevPartyAccount").where("organizationPartyId", orgId).queryCount()
}
LocalDate firstOfThisMonth = LocalDate.now().withDayOfMonth(1)
context.defaultFromDate = parameters.fromDate ?: firstOfThisMonth.minusMonths(1).toString()
context.defaultThruDate = parameters.thruDate ?: firstOfThisMonth.minusDays(1).toString()
