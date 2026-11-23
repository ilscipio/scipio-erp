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
package com.ilscipio.scipio.accounting.external.datev.export.test;

import java.math.BigDecimal;
import java.nio.charset.Charset;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.service.testtools.OFBizTestCase;

import com.ilscipio.scipio.accounting.external.datev.export.DatevBooking;
import com.ilscipio.scipio.accounting.external.datev.export.DatevBookingBuilder;
import com.ilscipio.scipio.accounting.external.datev.export.DatevEntry;
import com.ilscipio.scipio.accounting.external.datev.export.DatevEntry.Function;
import com.ilscipio.scipio.accounting.external.datev.export.DatevExporter;
import com.ilscipio.scipio.accounting.external.datev.export.DatevFormat;
import com.ilscipio.scipio.accounting.external.datev.export.DatevWriter;

/** DATEV export: VAT folding, pairing, file format, and an export of the demo ledger. */
public class DatevExportTests extends OFBizTestCase {

    private String taxGeo = "DEU";
    private String taxAuth = "DEU_BZSt";

    public DatevExportTests(String name) {
        super(name);
    }

    private static DatevEntry e(String account, boolean debit, String amount, Function f, String key, String rate, boolean personal) {
        return new DatevEntry(account, debit, new BigDecimal(amount), f, key, rate != null ? new BigDecimal(rate) : null, personal, null);
    }

    private static List<DatevEntry> list(DatevEntry... entries) {
        List<DatevEntry> l = new ArrayList<>();
        for (DatevEntry x : entries) {
            l.add(x);
        }
        return l;
    }

    /** Sales invoice 100 + 19 % VAT on an automatic account: one gross row, no BU key, VAT on the Gegenkonto side. */
    public void testSalesInvoiceAutomaticAccount() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("10000", true, "119.00", Function.NONE, null, null, true),
                e("4400", false, "100.00", Function.AUTO, "3", "19", false),
                e("3806", false, "19.00", Function.TAX, "3", "19", false)), true, warnings);
        assertEquals(warnings.toString(), 0, warnings.size());
        assertEquals(1, rows.size());
        DatevBooking r = rows.get(0);
        assertEquals(0, new BigDecimal("119.00").compareTo(r.getAmount()));
        assertTrue(r.isDebit());
        assertEquals("10000", r.getAccount());
        assertEquals("4400", r.getContraAccount());
        assertNull(r.getBookingKey());
    }

    /** Normal revenue account: the gross row carries the BU key of the VAT account. */
    public void testSalesInvoiceKeyOnNormalAccount() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("1200", true, "107.00", Function.NONE, null, null, false),
                e("4200", false, "100.00", Function.NONE, null, null, false),
                e("3801", false, "7.00", Function.TAX, "2", "7", false)), true, warnings);
        assertEquals(1, rows.size());
        assertEquals("2", rows.get(0).getBookingKey());
        assertEquals("4200", rows.get(0).getContraAccount());
        assertEquals(0, new BigDecimal("107.00").compareTo(rows.get(0).getAmount()));
    }

    /** Two rates on one invoice: each VAT goes to the net amount of its own rate. */
    public void testMixedRates() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("10001", true, "232.95", Function.NONE, null, null, true),
                e("4400", false, "100.00", Function.AUTO, "3", "19", false),
                e("4300", false, "105.00", Function.AUTO, "2", "7", false),
                e("3806", false, "19.00", Function.TAX, "3", "19", false),
                e("3801", false, "7.35", Function.TAX, "2", "7", false),
                e("4200", false, "1.60", Function.NONE, null, null, false)), true, warnings);
        Map<String, BigDecimal> byAccount = totals(rows);
        assertEquals(0, new BigDecimal("119.00").compareTo(byAccount.get("4400")));
        assertEquals(0, new BigDecimal("112.35").compareTo(byAccount.get("4300")));
        assertEquals(0, new BigDecimal("1.60").compareTo(byAccount.get("4200")));
        assertFalse("no VAT row", byAccount.containsKey("3806") || byAccount.containsKey("3801"));
    }

    /** A VAT amount that matches no net amount stays its own row, and the net automatic account gets BU 40. */
    public void testUnmatchedVat() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("10000", true, "125.00", Function.NONE, null, null, true),
                e("4400", false, "100.00", Function.AUTO, "3", "19", false),
                e("3806", false, "25.00", Function.TAX, "3", "19", false)), true, warnings);
        assertEquals(1, warnings.size());
        assertEquals(2, rows.size());
        for (DatevBooking r : rows) {
            if ("4400".equals(r.getContraAccount())) {
                assertEquals(DatevBookingBuilder.KEY_CANCEL_AUTOMATIC, r.getBookingKey());
            }
        }
        assertEquals(0, new BigDecimal("25.00").compareTo(totals(rows).get("3806")));
    }

    /** A 0 % automatic account (e.g. tax-free intra-EU supply) keeps its automatic: no BU 40. */
    public void testZeroRateAutomaticKeepsAutomatic() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("10000", true, "500.00", Function.NONE, null, null, true),
                e("4125", false, "500.00", Function.AUTO, null, "0", false)), true, warnings);
        assertEquals(1, rows.size());
        assertNull(rows.get(0).getBookingKey());
    }

    /** VAT folding off: the VAT stays a row of its own. */
    public void testNoFolding() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                e("1200", true, "119.00", Function.NONE, null, null, false),
                e("4200", false, "100.00", Function.NONE, null, null, false),
                e("3806", false, "19.00", Function.TAX, "3", "19", false)), false, warnings);
        assertEquals(2, rows.size());
        assertEquals(0, new BigDecimal("19.00").compareTo(totals(rows).get("3806")));
    }

    /** Many debits against many credits: the rows are split, the sum per account stays the same. */
    public void testManyToMany() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(
                DatevEntry.of("1000", true, "50.00"), DatevEntry.of("1001", true, "70.00"),
                DatevEntry.of("2000", false, "30.00"), DatevEntry.of("2001", false, "90.00")), true, warnings);
        assertEquals(warnings.toString(), 0, warnings.size());
        Map<String, BigDecimal> debit = new HashMap<>();
        Map<String, BigDecimal> credit = new HashMap<>();
        for (DatevBooking r : rows) {
            (r.isDebit() ? debit : credit).merge(r.getAccount(), r.getAmount(), BigDecimal::add);
            (r.isDebit() ? credit : debit).merge(r.getContraAccount(), r.getAmount(), BigDecimal::add);
        }
        assertEquals(0, new BigDecimal("50.00").compareTo(debit.get("1000")));
        assertEquals(0, new BigDecimal("70.00").compareTo(debit.get("1001")));
        assertEquals(0, new BigDecimal("30.00").compareTo(credit.get("2000")));
        assertEquals(0, new BigDecimal("90.00").compareTo(credit.get("2001")));
    }

    /** A payment application from the unapplied receivable to the receivable of the same Debitor makes no row. */
    public void testSameAccountRowDropped() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(e("10000", true, "50.00", Function.NONE, null, null, true),
                e("10000", false, "50.00", Function.NONE, null, null, true)), true, warnings);
        assertEquals(0, rows.size());
    }

    /** Negative amounts change the side. */
    public void testNegativeAmount() {
        List<String> warnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(list(DatevEntry.of("1800", true, "-10.00"), DatevEntry.of("1600", false, "-10.00")), true, warnings);
        assertEquals(1, rows.size());
        assertEquals("1600", rows.get(0).getAccount());
        assertTrue(rows.get(0).isDebit());
        assertEquals(0, BigDecimal.TEN.compareTo(rows.get(0).getAmount()));
    }

    /** File layout: header with 31 fields, the column line of the format, rows with all columns, CRLF, Windows-1252. */
    public void testWriterLayout() {
        DatevWriter.Header h = new DatevWriter.Header();
        h.consultantNumber = "29098";
        h.clientNumber = "55003";
        h.fiscalYearStart = LocalDate.of(2026, 1, 1);
        h.fromDate = LocalDate.of(2026, 1, 1);
        h.thruDate = LocalDate.of(2026, 1, 31);
        h.batchName = "Scipio Jänner;2026";
        h.dictationCode = "sc";
        h.chartCode = "04";
        h.created = LocalDateTime.of(2026, 2, 1, 10, 0);
        DatevWriter w = new DatevWriter(DatevFormat.BOOKINGS, h);
        String[] v = w.newRow();
        DatevFormat f = DatevFormat.BOOKINGS;
        v[f.indexOf("Umsatz (ohne Soll/Haben-Kz)")] = DatevWriter.amount(new BigDecimal("1234.5"));
        v[f.indexOf("Soll/Haben-Kennzeichen")] = "S";
        v[f.indexOf("Konto")] = "10000";
        v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")] = "4400";
        v[f.indexOf("Belegdatum")] = "1501";
        v[f.indexOf("Belegfeld 1")] = DatevWriter.documentField("RE 2026.001/ä", 36);
        v[f.indexOf("Buchungstext")] = "Müller \"Bau\" GmbH";
        w.writeRow(v);
        String text = w.getText();
        String[] lines = text.split("\r\n", -1);
        assertEquals("header, columns, one row, end", 4, lines.length);
        assertEquals("", lines[3]);
        String[] header = lines[0].split(";", -1);
        assertEquals(31, header.length);
        assertEquals("\"EXTF\"", header[0]);
        assertEquals("700", header[1]);
        assertEquals("21", header[2]);
        assertEquals("\"Buchungsstapel\"", header[3]);
        assertEquals("13", header[4]);
        assertEquals("20260201100000000", header[5]);
        assertEquals("29098", header[10]);
        assertEquals("20260101", header[12]);
        assertEquals("4", header[13]);
        assertEquals("\"Scipio Jnner2026\"", header[16]);
        assertEquals("\"SC\"", header[17]);
        assertEquals("\"04\"", header[26]);
        assertEquals(125, lines[1].split(";", -1).length);
        assertTrue(lines[1].startsWith("Umsatz (ohne Soll/Haben-Kz);Soll/Haben-Kennzeichen;WKZ Umsatz;Kurs;Basis-Umsatz;WKZ Basis-Umsatz;Konto;Gegenkonto (ohne BU-Schlüssel);BU-Schlüssel;Belegdatum;Belegfeld 1"));
        assertTrue(lines[2].startsWith("1234,50;\"S\";\"\";;;\"\";10000;4400;\"\";1501;\"RE2026001/\";\"\";;\"Müller \"\"Bau\"\" GmbH\";"));
        byte[] bytes = w.toBytes();
        assertEquals(text, new String(bytes, Charset.forName("windows-1252")));
    }

    public void testFormatColumnCounts() {
        assertEquals(125, DatevFormat.BOOKINGS.getColumnCount());
        assertEquals(254, DatevFormat.DEBTORS_CREDITORS.getColumnCount());
        assertEquals(4, DatevFormat.ACCOUNT_LABELS.getColumnCount());
        assertEquals(124, DatevFormat.BOOKINGS.indexOf("Abw. Skontokonto"));
    }

    /**
     * Export of the demo ledger of Company (US chart, 6-digit codes): no errors, every row balanced, and the totals per
     * account equal the posted entries.
     */
    public void testExportDemoLedger() throws Exception {
        GenericValue setting = delegator.makeValue("DatevExportSetting", "organizationPartyId", "Company", "consultantNumber", "1001", "clientNumber", "1",
                "accountLength", 6L, "personalAccounts", "N");
        delegator.createOrStore(setting);
        DatevExporter exporter = new DatevExporter(delegator, "Company", ZoneId.systemDefault());
        LocalDate from = exporter.getFiscalYearStart(LocalDate.of(2009, 6, 1));
        DatevWriter w = exporter.exportBookings(from, from.plusYears(1).minusDays(1), true, "test");
        assertNotNull("errors: " + exporter.getErrors(), w);
        assertTrue("rows exported", w.getRowCount() > 0);
        for (String line : w.getText().split("\r\n")) {
            assertTrue(line.startsWith("\"EXTF\"") || line.split(";", -1).length == 125);
        }
        // The posted debit entries of the exported transactions equal the debit totals per account
        Map<String, BigDecimal> expected = new HashMap<>();
        for (String transId : exporter.getExportedTransIds()) {
            for (GenericValue entry : EntityQuery.use(delegator).from("AcctgTransEntry").where("acctgTransId", transId, "organizationPartyId", "Company").queryList()) {
                GenericValue gl = entry.getRelatedOne("GlAccount", true);
                String code = String.valueOf(Long.parseLong(gl.getString("accountCode")));
                BigDecimal amount = entry.getBigDecimal("amount");
                boolean debit = "D".equals(entry.getString("debitCreditFlag")) ^ amount.signum() < 0;
                expected.merge(code + (debit ? "D" : "C"), amount.abs(), BigDecimal::add);
            }
        }
        // Net balance per account (rows from an account to itself are dropped, they carry no value)
        java.util.Set<String> codes = new java.util.HashSet<>();
        for (String k : expected.keySet()) {
            codes.add(k.substring(0, k.length() - 1));
        }
        codes.addAll(exporter.getAccountTotals().keySet());
        for (String code : codes) {
            BigDecimal net = expected.getOrDefault(code + "D", BigDecimal.ZERO).subtract(expected.getOrDefault(code + "C", BigDecimal.ZERO));
            BigDecimal[] t = exporter.getAccountTotals().getOrDefault(code, new BigDecimal[] {BigDecimal.ZERO, BigDecimal.ZERO});
            assertEquals("net balance of " + code, 0, net.compareTo(t[0].subtract(t[1])));
        }
    }

    /**
     * With the SKR04 addon (accountingde) loaded: posts a sales invoice with 19 % and 7 % items, its payment, and a
     * purchase invoice for DECompany, exports them and checks the DATEV rows: Debitor/Kreditor numbers, gross amounts on
     * the automatic revenue accounts without BU key, OPOS document number on the payment, no VAT rows for the sale.
     */
    public void testChartSalesPaymentPurchase() throws Exception {
        String[] c = chart();
        if (c == null) {
            return; // no DATEV chart addon loaded
        }
        taxGeo = c[11];
        taxAuth = c[12];
        BigDecimal std = new BigDecimal(c[4]).movePointLeft(2);
        BigDecimal red = new BigDecimal(c[5]).movePointLeft(2);
        BigDecimal taxStd = new BigDecimal("100.00").multiply(std).setScale(2);
        BigDecimal taxRed = new BigDecimal("50.00").multiply(red).setScale(2, java.math.RoundingMode.HALF_UP);
        BigDecimal total = new BigDecimal("150.00").add(taxStd).add(taxRed);
        BigDecimal taxPurchase = new BigDecimal("200.00").multiply(std).setScale(2);
        GenericValue admin = EntityQuery.use(delegator).from("UserLogin").where("userLoginId", "system").queryOne();
        String orgId = c[1];
        String customer = (String) dispatcher.runSync("createPartyGroup", map("groupName", "DATEV Testkunde GmbH", "userLogin", admin)).get("partyId");
        String vendor = (String) dispatcher.runSync("createPartyGroup", map("groupName", "DATEV Testlieferant AG", "userLogin", admin)).get("partyId");
        java.sql.Timestamp now = org.ofbiz.base.util.UtilDateTime.nowTimestamp();

        // Sales invoice: 100.00 at 19 % and 50.00 at 7 %
        String sales = (String) dispatcher.runSync("createInvoice", map("invoiceTypeId", "SALES_INVOICE", "partyIdFrom", orgId, "partyId", customer,
                "statusId", "INVOICE_IN_PROCESS", "currencyUomId", "EUR", "invoiceDate", now, "description", "DATEV Test Rechnung", "userLogin", admin)).get("invoiceId");
        item(sales, "00001", "INV_FPROD_ITEM", "100.00", null, null, admin);
        item(sales, "00002", "ITM_SALES_TAX", taxStd.toPlainString(), "00001", c[2], admin);
        item(sales, "00003", "INV_FPROD_ITEM", "50.00", null, null, admin);
        item(sales, "00004", "ITM_SALES_TAX", taxRed.toPlainString(), "00003", c[3], admin);
        assertService(dispatcher.runSync("setInvoiceStatus", map("invoiceId", sales, "statusId", "INVOICE_READY", "userLogin", admin)));

        // Payment of the customer, applied to the invoice
        String methodId = delegator.getNextSeqId("PaymentMethod");
        delegator.create("PaymentMethod", "paymentMethodId", methodId, "paymentMethodTypeId", "EFT_ACCOUNT", "partyId", customer, "fromDate", now);
        String payment = (String) dispatcher.runSync("createPayment", map("paymentTypeId", "CUSTOMER_PAYMENT", "paymentMethodTypeId", "EFT_ACCOUNT", "paymentMethodId", methodId,
                "partyIdFrom", customer, "partyIdTo", orgId, "amount", total, "currencyUomId", "EUR", "effectiveDate", now,
                "statusId", "PMNT_NOT_PAID", "userLogin", admin)).get("paymentId");
        assertService(dispatcher.runSync("createPaymentApplication", map("paymentId", payment, "invoiceId", sales, "amountApplied", total, "userLogin", admin)));
        assertService(dispatcher.runSync("setPaymentStatus", map("paymentId", payment, "statusId", "PMNT_RECEIVED", "userLogin", admin)));

        // Purchase invoice: 200.00 + 19 % VAT
        String purchase = (String) dispatcher.runSync("createInvoice", map("invoiceTypeId", "PURCHASE_INVOICE", "partyIdFrom", vendor, "partyId", orgId,
                "statusId", "INVOICE_IN_PROCESS", "currencyUomId", "EUR", "invoiceDate", now, "referenceNumber", "LF-2026-0815", "userLogin", admin)).get("invoiceId");
        item(purchase, "00001", "PINV_SUPLPRD_ITEM", "200.00", null, null, admin);
        item(purchase, "00002", "PITM_SALES_TAX", taxPurchase.toPlainString(), "00001", null, admin);
        assertService(dispatcher.runSync("setInvoiceStatus", map("invoiceId", purchase, "statusId", "INVOICE_READY", "userLogin", admin)));

        // Post everything that the services left unposted
        for (GenericValue t : EntityQuery.use(delegator).from("AcctgTrans").where(org.ofbiz.entity.condition.EntityCondition.makeCondition(
                org.ofbiz.entity.condition.EntityCondition.makeCondition("invoiceId", org.ofbiz.entity.condition.EntityOperator.IN, java.util.Arrays.asList(sales, purchase)),
                org.ofbiz.entity.condition.EntityOperator.OR, org.ofbiz.entity.condition.EntityCondition.makeCondition("paymentId", payment))).queryList()) {
            if (!"Y".equals(t.getString("isPosted"))) {
                assertService(dispatcher.runSync("postAcctgTrans", map("acctgTransId", t.getString("acctgTransId"), "userLogin", admin)));
            }
        }

        List<GenericValue> posted = EntityQuery.use(delegator).from("AcctgTrans").where(org.ofbiz.entity.condition.EntityCondition.makeCondition(
                org.ofbiz.entity.condition.EntityCondition.makeCondition("invoiceId", org.ofbiz.entity.condition.EntityOperator.IN, java.util.Arrays.asList(sales, purchase)),
                org.ofbiz.entity.condition.EntityOperator.OR, org.ofbiz.entity.condition.EntityCondition.makeCondition("paymentId", payment))).queryList();
        assertTrue("posted transactions: " + posted.size(), posted.size() >= 3);
        // Without consultant and client number the Buchungsstapel is refused
        GenericValue setting = EntityQuery.use(delegator).from("DatevExportSetting").where("organizationPartyId", orgId).queryOne();
        if (setting == null || setting.get("consultantNumber") == null) {
            DatevExporter refused = new DatevExporter(delegator, orgId, ZoneId.systemDefault());
            assertNull(refused.exportBookings(LocalDate.now(), LocalDate.now(), true, "test"));
            assertEquals(1, refused.getErrors().size());
        }
        delegator.createOrStore(delegator.makeValue("DatevExportSetting", "organizationPartyId", orgId, "consultantNumber", "29098", "clientNumber", "55003",
                "accountLength", 4L, "chartCode", c[0].substring(3, 5), "personalAccounts", "Y", "foldTax", "Y"));
        DatevExporter exporter = new DatevExporter(delegator, orgId, ZoneId.systemDefault());
        LocalDate today = LocalDate.now();
        DatevWriter w = exporter.exportBookings(today, today, true, "test");
        assertNotNull("errors: " + exporter.getErrors(), w);
        String debtor = exporter.getPersonalAccount(customer, DatevExporter.ROLE_DEBTOR);
        String creditor = exporter.getPersonalAccount(vendor, DatevExporter.ROLE_CREDITOR);
        assertTrue("Debitor " + debtor, debtor.matches("[1-6]\\d{4}"));
        assertTrue("Kreditor " + creditor, creditor.matches("[7-9]\\d{4}"));

        DatevFormat f = DatevFormat.BOOKINGS;
        List<String[]> mine = new ArrayList<>();
        for (String line : w.getText().split("\r\n")) {
            String[] v = line.split(";", -1);
            if (v.length == 125 && (v[f.indexOf("Konto")].equals(debtor) || v[f.indexOf("Konto")].equals(creditor)
                    || v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")].equals(debtor) || v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")].equals(creditor))) {
                mine.add(v);
            }
        }
        StringBuilder dump = new StringBuilder();
        for (String[] v : mine) {
            dump.append(String.join(";", java.util.Arrays.copyOfRange(v, 0, 14))).append('\n');
        }
        org.ofbiz.base.util.Debug.logInfo("DATEV " + c[0] + " test rows (Debitor " + debtor + ", Kreditor " + creditor + "):\n" + dump + "warnings: " + exporter.getWarnings()
                + "\nfile:\n" + w.getText().replaceAll("(;\"\"|;)+\r\n", "\n"), "DatevExportTests");
        String d = DatevWriter.amount(new BigDecimal("100.00").add(taxStd));
        assertTrue(dump.toString(), contains(mine, d, debtor, c[6], "\"\""));
        assertTrue(dump.toString(), contains(mine, DatevWriter.amount(new BigDecimal("50.00").add(taxRed)), debtor, c[7], "\"\""));
        assertEquals("no VAT row for the sale: " + dump, 3, mine.stream().filter(v -> v[f.indexOf("Konto")].equals(debtor) || v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")].equals(debtor)).count());
        assertTrue("payment on the Debitor with the invoice number: " + dump, containsDoc(mine, DatevWriter.amount(total), debtor, sales));
        assertTrue("purchase net against the Kreditor: " + dump, contains(mine, "200,00", creditor, c[9], "\"\""));
        assertTrue("purchase VAT: " + dump, contains(mine, DatevWriter.amount(taxPurchase), creditor, c[10], "\"\""));
    }

    /** The loaded DATEV chart addon: prefix, org, std rate id, red rate id, std %, red %, revenue std, revenue red, bank, purchase account, input VAT, geo, authority, output VAT. */
    private String[] chart() throws Exception {
        String[][] charts = {
            {"SKR04_", "DECompany", "VAT_DE_19", "VAT_DE_7", "19", "7", "4400", "4300", "1800", "5100", "1400", "DEU", "DEU_BZSt", "3800"},
            {"SKR03_", "DECompany", "VAT_DE_19", "VAT_DE_7", "19", "7", "8400", "8300", "1200", "3000", "1570", "DEU", "DEU_BZSt", "1770"},
            {"SKR07_", "ATCompany", "VAT_AT_20", "VAT_AT_10", "20", "10", "4000", "4100", "2800", "5150", "2500", "AUT", "AUT_BMF", "3500"}};
        String[] c = null;
        for (String[] x : charts) {
            if (EntityQuery.use(delegator).from("GlAccount").where("glAccountId", x[0] + x[6]).queryOne() != null) {
                c = x;
            }
        }
        return c;
    }

    /**
     * Tax cases the chart data must support: purchase VAT with a tax authority, sales VAT without a rate id, a rate
     * without taxGlAccountId (EINV_DE_19), and a customer return with VAT. Every transaction must post (balanced,
     * accounts found) and the VAT must land on the expected account.
     */
    public void testChartTaxEdgeCases() throws Exception {
        String[] c = chart();
        if (c == null) {
            return;
        }
        taxGeo = c[11];
        taxAuth = c[12];
        String orgId = c[1];
        GenericValue admin = EntityQuery.use(delegator).from("UserLogin").where("userLoginId", "system").queryOne();
        String customer = (String) dispatcher.runSync("createPartyGroup", map("groupName", "DATEV Edge Kunde", "userLogin", admin)).get("partyId");
        String vendor = (String) dispatcher.runSync("createPartyGroup", map("groupName", "DATEV Edge Lieferant", "userLogin", admin)).get("partyId");
        java.sql.Timestamp now = org.ofbiz.base.util.UtilDateTime.nowTimestamp();

        // 1. Purchase VAT with tax authority, no rate id: input VAT account
        String purchase = invoice("PURCHASE_INVOICE", vendor, orgId, now, admin);
        item(purchase, "00001", "PINV_SUPLPRD_ITEM", "100.00", null, null, admin);
        itemAuth(purchase, "00002", "PITM_SALES_TAX", "10.00", "00001", admin);
        ready(purchase, admin);
        assertPostedWith(purchase, c[0] + c[10], "10.00");

        // 2. Sales VAT with tax authority but without rate id
        String sales = invoice("SALES_INVOICE", orgId, customer, now, admin);
        item(sales, "00001", "INV_FPROD_ITEM", "100.00", null, null, admin);
        itemAuth(sales, "00002", "ITM_SALES_TAX", "10.00", "00001", admin);
        ready(sales, admin);
        assertPostedWith(sales, null, null);

        // 3. A rate without taxGlAccountId (core e-invoice demo rate): tax authority account (generic output VAT)
        if ("DEU".equals(c[11]) && EntityQuery.use(delegator).from("TaxAuthorityRateProduct").where("taxAuthorityRateSeqId", "EINV_DE_19").queryOne() != null) {
            String einv = invoice("SALES_INVOICE", orgId, customer, now, admin);
            item(einv, "00001", "INV_FPROD_ITEM", "100.00", null, null, admin);
            item(einv, "00002", "ITM_SALES_TAX", "19.00", "00001", "EINV_DE_19", admin);
            ready(einv, admin);
            assertPostedWith(einv, c[0] + c[13], "19.00");
        }

        // 5. Two OSS rates of one country on one invoice: both VAT amounts on the OSS VAT account, counted once
        String oss = invoice("SALES_INVOICE", orgId, customer, now, admin);
        item(oss, "00001", "INV_FPROD_ITEM", "100.00", null, null, admin);
        itemRate(oss, "00002", "20.00", "00001", "VAT_FR_20", "FRA", "FRA_TA", admin);
        item(oss, "00003", "INV_FPROD_ITEM", "100.00", null, null, admin);
        itemRate(oss, "00004", "5.50", "00003", "VAT_FR_5_5", "FRA", "FRA_TA", admin);
        ready(oss, admin);
        String ossVat = c[0] + ("SKR04_".equals(c[0]) ? "3817" : "SKR03_".equals(c[0]) ? "1767" : "3500");
        assertPostedWith(oss, ossVat, "25.50");

        // 4. Customer return with VAT: must balance
        String rtn = invoice("CUST_RTN_INVOICE", customer, orgId, now, admin);
        item(rtn, "00001", "CRT_PROD_ITEM", "100.00", null, null, admin);
        itemAuth(rtn, "00002", "CRT_SALES_TAX_ADJ", "10.00", "00001", admin);
        ready(rtn, admin);
        assertPostedWith(rtn, null, null);
    }

    private String invoice(String type, String from, String to, java.sql.Timestamp date, GenericValue admin) throws Exception {
        return (String) dispatcher.runSync("createInvoice", map("invoiceTypeId", type, "partyIdFrom", from, "partyId", to, "statusId", "INVOICE_IN_PROCESS",
                "currencyUomId", "EUR", "invoiceDate", date, "referenceNumber", "EDGE-" + type.substring(0, 3), "userLogin", admin)).get("invoiceId");
    }

    private void ready(String invoiceId, GenericValue admin) throws Exception {
        assertService(dispatcher.runSync("setInvoiceStatus", map("invoiceId", invoiceId, "statusId", "INVOICE_READY", "userLogin", admin)));
    }

    private void itemRate(String invoiceId, String seq, String amount, String parentSeq, String rateSeqId, String geo, String auth, GenericValue admin) throws Exception {
        assertService(dispatcher.runSync("createInvoiceItem", map("invoiceId", invoiceId, "invoiceItemSeqId", seq, "invoiceItemTypeId", "ITM_SALES_TAX", "quantity", BigDecimal.ONE,
                "amount", new BigDecimal(amount), "parentInvoiceId", invoiceId, "parentInvoiceItemSeqId", parentSeq, "taxAuthPartyId", auth, "taxAuthGeoId", geo,
                "taxAuthorityRateSeqId", rateSeqId, "userLogin", admin)));
    }

    private void itemAuth(String invoiceId, String seq, String type, String amount, String parentSeq, GenericValue admin) throws Exception {
        assertService(dispatcher.runSync("createInvoiceItem", map("invoiceId", invoiceId, "invoiceItemSeqId", seq, "invoiceItemTypeId", type, "quantity", BigDecimal.ONE,
                "amount", new BigDecimal(amount), "parentInvoiceId", invoiceId, "parentInvoiceItemSeqId", parentSeq, "taxAuthPartyId", taxAuth, "taxAuthGeoId", taxGeo,
                "userLogin", admin)));
    }

    /** The transactions of the invoice are posted (not in the error journal); optional: an entry on the account with the amount. */
    private void assertPostedWith(String invoiceId, String glAccountId, String amount) throws Exception {
        List<GenericValue> trans = EntityQuery.use(delegator).from("AcctgTrans").where("invoiceId", invoiceId).queryList();
        assertFalse("no AcctgTrans for invoice " + invoiceId, trans.isEmpty());
        StringBuilder all = new StringBuilder();
        boolean found = glAccountId == null;
        for (GenericValue t : trans) {
            for (GenericValue e : EntityQuery.use(delegator).from("AcctgTransEntry").where("acctgTransId", t.getString("acctgTransId")).queryList()) {
                all.append(e.getString("debitCreditFlag")).append(' ').append(e.getString("glAccountId")).append(' ').append(e.get("amount")).append("; ");
                if (glAccountId != null && glAccountId.equals(e.getString("glAccountId")) && new BigDecimal(amount).compareTo(e.getBigDecimal("amount")) == 0) {
                    found = true;
                }
            }
            assertEquals("invoice " + invoiceId + " " + t.getString("acctgTransTypeId") + " posted (journal " + t.getString("glJournalId") + "): " + all,
                    "Y", t.getString("isPosted"));
        }
        assertTrue("invoice " + invoiceId + ": no entry " + amount + " on " + glAccountId + ": " + all, found);
    }

    private void item(String invoiceId, String seq, String type, String amount, String parentSeq, String rateSeqId, GenericValue admin) throws Exception {
        Map<String, Object> in = map("invoiceId", invoiceId, "invoiceItemSeqId", seq, "invoiceItemTypeId", type, "quantity", BigDecimal.ONE,
                "amount", new BigDecimal(amount), "userLogin", admin);
        if (parentSeq != null) {
            in.put("parentInvoiceId", invoiceId);
            in.put("parentInvoiceItemSeqId", parentSeq);
        }
        if (rateSeqId != null) {
            in.put("taxAuthorityRateSeqId", rateSeqId);
            in.put("taxAuthPartyId", taxAuth);
            in.put("taxAuthGeoId", taxGeo);
        }
        assertService(dispatcher.runSync("createInvoiceItem", in));
    }

    private static Map<String, Object> map(Object... kv) {
        Map<String, Object> m = new HashMap<>();
        for (int i = 0; i < kv.length; i += 2) {
            m.put((String) kv[i], kv[i + 1]);
        }
        return m;
    }

    private static void assertService(Map<String, Object> result) {
        assertFalse(String.valueOf(result.get("errorMessage")) + result.get("errorMessageList"), org.ofbiz.service.ServiceUtil.isError(result));
    }

    /** A row with the amount, the personal account on either side, the other account, and the BU key. */
    private static boolean contains(List<String[]> rows, String amount, String personal, String other, String key) {
        DatevFormat f = DatevFormat.BOOKINGS;
        for (String[] v : rows) {
            String k = v[f.indexOf("Konto")];
            String g = v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")];
            if (v[0].equals(amount) && ((k.equals(personal) && g.equals(other)) || (g.equals(personal) && k.equals(other))) && v[f.indexOf("BU-Schlüssel")].equals(key)) {
                return true;
            }
        }
        return false;
    }

    private static boolean containsDoc(List<String[]> rows, String amount, String personal, String doc) {
        DatevFormat f = DatevFormat.BOOKINGS;
        for (String[] v : rows) {
            if (v[0].equals(amount) && (v[f.indexOf("Konto")].equals(personal) || v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")].equals(personal))
                    && v[f.indexOf("Belegfeld 1")].equals("\"" + DatevWriter.documentField(doc, 36) + "\"")) {
                return true;
            }
        }
        return false;
    }

    private static Map<String, BigDecimal> totals(List<DatevBooking> rows) {
        Map<String, BigDecimal> m = new HashMap<>();
        for (DatevBooking r : rows) {
            m.merge(r.getContraAccount(), r.getAmount(), BigDecimal::add);
            m.merge(r.getAccount(), r.getAmount(), BigDecimal::add);
        }
        return m;
    }
}
