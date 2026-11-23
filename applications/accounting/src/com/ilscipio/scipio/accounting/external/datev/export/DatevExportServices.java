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

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.math.BigDecimal;
import java.nio.ByteBuffer;
import java.sql.Timestamp;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TimeZone;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilDateTime;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.service.DispatchContext;
import org.ofbiz.service.ServiceUtil;

/** Services of the DATEV export (EXTF files). */
public class DatevExportServices {

    private static final Debug.OfbizLogger module = Debug.getOfbizLogger(java.lang.invoke.MethodHandles.lookup().lookupClass());

    public static final String CONTENT_CSV = "text/csv; charset=windows-1252";
    public static final String CONTENT_ZIP = "application/zip";

    private static final DateTimeFormatter FILE_DATE = DateTimeFormatter.ofPattern("yyyyMMdd");

    /**
     * Exports the posted ledger of an organization for a period. dataCategory: BOOKINGS, DEBTORS_CREDITORS,
     * ACCOUNT_LABELS or ALL (a ZIP with the three files; master data only for the accounts in the bookings).
     */
    public static Map<String, Object> exportDatev(DispatchContext dctx, Map<String, Object> context) {
        Delegator delegator = dctx.getDelegator();
        String organizationPartyId = (String) context.get("organizationPartyId");
        String dataCategory = UtilValidate.isNotEmpty((String) context.get("dataCategory")) ? (String) context.get("dataCategory") : "ALL";
        boolean includeExported = Boolean.TRUE.equals(context.get("includeExported"));
        boolean markExported = Boolean.TRUE.equals(context.get("markExported"));
        GenericValue userLogin = (GenericValue) context.get("userLogin");
        TimeZone timeZone = (TimeZone) context.get("timeZone");
        ZoneId zone = (timeZone != null) ? timeZone.toZoneId() : ZoneId.systemDefault();
        String exportedBy = (userLogin != null) ? userLogin.getString("userLoginId") : null;

        try {
            DatevExporter exporter = new DatevExporter(delegator, organizationPartyId, zone);
            LocalDate fromDate = toDate((Timestamp) context.get("fromDate"), zone);
            LocalDate thruDate = toDate((Timestamp) context.get("thruDate"), zone);
            String suffix = organizationPartyId;
            DatevWriter bookings = null;
            boolean needBookings = "BOOKINGS".equals(dataCategory) || "ALL".equals(dataCategory);
            if (needBookings) {
                if (fromDate == null || thruDate == null) {
                    return ServiceUtil.returnError("The DATEV Buchungsstapel needs a from date and a thru date");
                }
                bookings = exporter.exportBookings(fromDate, thruDate, includeExported, exportedBy);
                if (bookings == null) {
                    return ServiceUtil.returnError(exporter.getErrors());
                }
                suffix = organizationPartyId + "_" + fromDate.format(FILE_DATE) + "_" + thruDate.format(FILE_DATE);
            }

            byte[] content;
            String fileName;
            String contentType = CONTENT_CSV;
            int rowCount = 0;
            switch (dataCategory) {
            case "BOOKINGS":
                content = bookings.toBytes();
                fileName = bookings.getFileName(suffix);
                rowCount = bookings.getRowCount();
                break;
            case "DEBTORS_CREDITORS": {
                DatevWriter w = exporter.exportPersonalAccounts(false, exportedBy);
                content = w.toBytes();
                fileName = w.getFileName(suffix);
                rowCount = w.getRowCount();
                break;
            }
            case "ACCOUNT_LABELS": {
                DatevWriter w = exporter.exportAccountLabels(false, exportedBy);
                content = w.toBytes();
                fileName = w.getFileName(suffix);
                rowCount = w.getRowCount();
                break;
            }
            case "ALL": {
                DatevWriter parties = exporter.exportPersonalAccounts(true, exportedBy);
                DatevWriter labels = exporter.exportAccountLabels(true, exportedBy);
                content = zip(new DatevWriter[] {bookings, parties, labels}, suffix, exporter.getWarnings());
                fileName = "DATEV_" + suffix + ".zip";
                contentType = CONTENT_ZIP;
                rowCount = bookings.getRowCount();
                break;
            }
            default:
                return ServiceUtil.returnError("Unknown DATEV data category [" + dataCategory + "]");
            }
            if (!exporter.getErrors().isEmpty()) {
                return ServiceUtil.returnError(exporter.getErrors());
            }

            String batchId = null;
            if (markExported && bookings != null && !exporter.getExportedTransIds().isEmpty()) {
                batchId = markExported(delegator, organizationPartyId, fromDate, thruDate, zone, exporter, bookings.getRowCount(), fileName, exportedBy);
            }

            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("content", content);
            result.put("fileName", fileName);
            result.put("contentType", contentType);
            result.put("rowCount", rowCount);
            result.put("transCount", exporter.getExportedTransIds().size());
            result.put("debitTotal", exporter.getDebitTotal());
            result.put("warnings", new ArrayList<>(exporter.getWarnings()));
            result.put("accountTotals", exporter.getAccountTotals());
            if (batchId != null) {
                result.put("datevExportBatchId", batchId);
            }
            return result;
        } catch (GenericEntityException | IOException | RuntimeException e) {
            Debug.logError(e, "DATEV export of " + organizationPartyId + " failed", module);
            return ServiceUtil.returnError("DATEV export failed: " + e.getMessage());
        }
    }

    /** Creates or updates the DatevExportSetting of an organization; checks the numbers DATEV allows. */
    public static Map<String, Object> updateDatevExportSetting(DispatchContext dctx, Map<String, Object> context) {
        Delegator delegator = dctx.getDelegator();
        try {
            GenericValue setting = delegator.makeValue("DatevExportSetting");
            setting.setPKFields(context);
            setting.setNonPKFields(context);
            List<String> errors = new ArrayList<>();
            String consultant = setting.getString("consultantNumber");
            if (UtilValidate.isNotEmpty(consultant) && (!consultant.matches("\\d{4,7}") || Long.parseLong(consultant) < 1001)) {
                errors.add("Beraternummer: 1001 to 9999999");
            }
            String client = setting.getString("clientNumber");
            if (UtilValidate.isNotEmpty(client) && (!client.matches("\\d{1,5}") || Long.parseLong(client) < 1)) {
                errors.add("Mandantennummer: 1 to 99999");
            }
            Long length = setting.getLong("accountLength");
            if (length != null && (length < 4 || length > 8)) {
                errors.add("Sachkontenlänge: 4 to 8");
            }
            String dictation = setting.getString("dictationCode");
            if (UtilValidate.isNotEmpty(dictation) && !dictation.matches("([A-Z]{2}){1,2}")) {
                errors.add("Diktatkürzel: 2 or 4 capital letters");
            }
            String fy = setting.getString("fiscalYearStart");
            if (UtilValidate.isNotEmpty(fy) && !fy.matches("(0[1-9]|1[0-2])(0[1-9]|[12][0-9]|3[01])")) {
                errors.add("Fiscal year start: MMdd, e.g. 0101");
            }
            if (!errors.isEmpty()) {
                return ServiceUtil.returnError(errors);
            }
            delegator.createOrStore(setting);
            return ServiceUtil.returnSuccess();
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(e.getMessage());
        }
    }

    /** Old service name: the Buchungsstapel of the current fiscal year up to today as a ByteBuffer. */
    public static Map<String, Object> exportDatevTransactionEntries(DispatchContext dctx, Map<String, Object> context) {
        try {
            String organizationPartyId = (String) context.get("organizationPartyId");
            DatevExporter exporter = new DatevExporter(dctx.getDelegator(), organizationPartyId, ZoneId.systemDefault());
            LocalDate today = LocalDate.now();
            DatevWriter writer = exporter.exportBookings(exporter.getFiscalYearStart(today), today, true,
                    context.get("userLogin") != null ? ((GenericValue) context.get("userLogin")).getString("userLoginId") : null);
            if (writer == null) {
                return ServiceUtil.returnError(exporter.getErrors());
            }
            Map<String, Object> result = ServiceUtil.returnSuccess();
            result.put("transactionEntries", ByteBuffer.wrap(writer.toBytes()));
            return result;
        } catch (GenericEntityException e) {
            Debug.logError(e, module);
            return ServiceUtil.returnError(e.getMessage());
        }
    }

    private static String markExported(Delegator delegator, String organizationPartyId, LocalDate fromDate, LocalDate thruDate, ZoneId zone,
            DatevExporter exporter, int rowCount, String fileName, String exportedBy) throws GenericEntityException {
        String batchId = delegator.getNextSeqId("DatevExportBatch");
        delegator.create("DatevExportBatch", "datevExportBatchId", batchId, "organizationPartyId", organizationPartyId,
                "fromDate", Timestamp.valueOf(fromDate.atStartOfDay(zone).toLocalDateTime()),
                "thruDate", Timestamp.valueOf(thruDate.atStartOfDay(zone).toLocalDateTime()),
                "transCount", (long) exporter.getExportedTransIds().size(), "rowCount", (long) rowCount, "debitTotal", exporter.getDebitTotal(),
                "fileName", fileName, "createdDate", UtilDateTime.nowTimestamp(), "createdByUserLogin", exportedBy);
        for (String transId : exporter.getExportedTransIds()) {
            GenericValue attr = delegator.makeValue("AcctgTransAttribute", "acctgTransId", transId, "attrName", DatevExporter.ATTR_EXPORT_BATCH);
            attr.set("attrValue", batchId);
            delegator.createOrStore(attr);
        }
        return batchId;
    }

    private static byte[] zip(DatevWriter[] writers, String suffix, List<String> warnings) throws IOException {
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        try (ZipOutputStream zip = new ZipOutputStream(bytes)) {
            if (warnings != null && !warnings.isEmpty()) {
                // Notes for the person who imports the files (VAT rows that could not be folded, entries without a party, ...)
                zip.putNextEntry(new ZipEntry("DATEV_Hinweise_" + suffix + ".txt"));
                zip.write(String.join("\r\n", warnings).concat("\r\n").getBytes(java.nio.charset.StandardCharsets.UTF_8));
                zip.closeEntry();
            }
            for (DatevWriter writer : writers) {
                if (writer == null) {
                    continue;
                }
                zip.putNextEntry(new ZipEntry(writer.getFileName(suffix)));
                zip.write(writer.toBytes());
                zip.closeEntry();
            }
        }
        return bytes.toByteArray();
    }

    private static LocalDate toDate(Timestamp ts, ZoneId zone) {
        return (ts != null) ? ts.toInstant().atZone(zone).toLocalDate() : null;
    }
}
