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
package com.ilscipio.scipio.accounting.service;

import com.ilscipio.scipio.service.def.*;

/**
 * Auto-generated annotation-based service definitions.
 *
 * <p>Generated from services.xml by convertXmlToAnnotation Gradle task.</p>
 *
 * <p>SCIPIO: 4.0.0: Auto-generated.</p>
 */
public class DatevServices {

    @Service(
        name = "importDatevInterface",
        engine = "interface",
        attributes = {
            @Attribute(name = "dataCategory", type = "org.ofbiz.entity.GenericValue", mode = "IN"),
            @Attribute(name = "uploadedFile", type = "java.nio.ByteBuffer", mode = "IN"),
            @Attribute(name = "_uploadedFile_size", type = "String", mode = "IN"),
            @Attribute(name = "_uploadedFile_fileName", type = "String", mode = "IN"),
            @Attribute(name = "_uploadedFile_contentType", type = "String", mode = "IN"),
            @Attribute(name = "operationResults", type = "com.ilscipio.scipio.accounting.external.BaseOperationResults", mode = "OUT", optional = "true"),
            @Attribute(name = "operationStats", type = "java.util.List", mode = "OUT")
        }
    )
    public interface ImportDatevInterface {}

    /**
     * Imports transactions entries in Datev format from a csv
     */
    @Service(
        name = "importDatevTransactionEntries",
        engine = "java",
        location = "com.ilscipio.scipio.accounting.external.datev.DatevServices",
        invoke = "importDatev",
        description = "Imports transactions entries in Datev format from a csv",
        auth = "true",
        implemented = {@Implements(service = "importDatevInterface")},
        attributes = {
            @Attribute(name = "orgPartyId", type = "String", mode = "INOUT"),
            @Attribute(name = "topGlAccountId", type = "String", mode = "INOUT")
        },
        permissionService = @PermissionService(service = "acctgTransactionPermissionCheck", mainAction = "CREATE")
    )
    public interface ImportDatevTransactionEntries {}

    /**
     * Imports contacts in Datev format from a csv
     */
    @Service(
        name = "importDatevContacts",
        engine = "java",
        location = "com.ilscipio.scipio.accounting.external.datev.DatevServices",
        invoke = "importDatev",
        description = "Imports contacts in Datev format from a csv",
        auth = "true",
        implemented = {@Implements(service = "importDatevInterface")},
        attributes = {
            @Attribute(name = "orgPartyId", type = "String", mode = "INOUT"),
            @Attribute(name = "topGlAccountId", type = "String", mode = "INOUT")
        },
        permissionService = @PermissionService(service = "partyBasePermissionCheck", mainAction = "CREATE")
    )
    public interface ImportDatevContacts {}

    /**
     * Exports the Buchungsstapel of the current fiscal year up to today (old service name; use exportDatev)
     */
    @Service(
        name = "exportDatevTransactionEntries",
        engine = "java",
        location = "com.ilscipio.scipio.accounting.external.datev.export.DatevExportServices",
        invoke = "exportDatevTransactionEntries",
        description = "Exports the DATEV Buchungsstapel (EXTF) of the current fiscal year up to today",
        auth = "true",
        attributes = {
            @Attribute(name = "organizationPartyId", type = "String", mode = "IN"),
            @Attribute(name = "transactionEntries", type = "java.nio.ByteBuffer", mode = "OUT")
        },
        permissionService = @PermissionService(service = "acctgTransactionPermissionCheck", mainAction = "VIEW")
    )
    public interface ExportDatevTransactionEntries {}

    /**
     * Exports the posted ledger of an organization in the DATEV-Format (EXTF, header version 700)
     */
    @Service(
        name = "exportDatev",
        engine = "java",
        location = "com.ilscipio.scipio.accounting.external.datev.export.DatevExportServices",
        invoke = "exportDatev",
        description = "Exports the posted ledger of an organization as DATEV EXTF files: Buchungsstapel, Debitoren/Kreditoren, Kontenbeschriftungen, or all three in a ZIP. Works with every chart of accounts (reads GlAccount.accountCode).",
        auth = "true",
        attributes = {
            @Attribute(name = "organizationPartyId", type = "String", mode = "IN"),
            @Attribute(name = "fromDate", type = "Timestamp", mode = "IN", optional = "true", description = "First transaction date; needed for BOOKINGS and ALL"),
            @Attribute(name = "thruDate", type = "Timestamp", mode = "IN", optional = "true", description = "Last transaction date (whole day); same fiscal year as fromDate"),
            @Attribute(name = "dataCategory", type = "String", mode = "IN", optional = "true", defaultValue = "ALL", description = "BOOKINGS, DEBTORS_CREDITORS, ACCOUNT_LABELS or ALL (ZIP)"),
            @Attribute(name = "includeExported", type = "Boolean", mode = "IN", optional = "true", defaultValue = "false", description = "Also export transactions of an earlier marked batch"),
            @Attribute(name = "markExported", type = "Boolean", mode = "IN", optional = "true", defaultValue = "false", description = "Record a DatevExportBatch and mark its transactions, so the next export skips them"),
            @Attribute(name = "content", type = "Object", mode = "OUT", description = "byte[]"),
            @Attribute(name = "fileName", type = "String", mode = "OUT"),
            @Attribute(name = "contentType", type = "String", mode = "OUT"),
            @Attribute(name = "rowCount", type = "Integer", mode = "OUT"),
            @Attribute(name = "transCount", type = "Integer", mode = "OUT"),
            @Attribute(name = "debitTotal", type = "java.math.BigDecimal", mode = "OUT"),
            @Attribute(name = "accountTotals", type = "Map", mode = "OUT", optional = "true", description = "DATEV account -> [debit, credit] of the exported rows"),
            @Attribute(name = "datevExportBatchId", type = "String", mode = "OUT", optional = "true"),
            @Attribute(name = "warnings", type = "List", mode = "OUT", optional = "true")
        },
        permissionService = @PermissionService(service = "acctgTransactionPermissionCheck", mainAction = "VIEW")
    )
    public interface ExportDatev {}

    /**
     * Creates or updates the DATEV export settings of an organization
     */
    @Service(
        name = "updateDatevExportSetting",
        engine = "java",
        location = "com.ilscipio.scipio.accounting.external.datev.export.DatevExportServices",
        invoke = "updateDatevExportSetting",
        description = "Creates or updates the DATEV export settings of an organization",
        auth = "true",
        defaultEntityName = "DatevExportSetting",
        entityAttributes = {
            @EntityAttributes(include = "pk", mode = "IN", optional = "false"),
            @EntityAttributes(include = "nonpk", mode = "IN", optional = "true")
        },
        permissionService = @PermissionService(service = "acctgPrefPermissionCheck", mainAction = "UPDATE")
    )
    public interface UpdateDatevExportSetting {}

}
