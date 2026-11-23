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

import java.math.BigDecimal;
import java.sql.Timestamp;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.transaction.GenericTransactionException;
import org.ofbiz.entity.transaction.TransactionUtil;
import org.ofbiz.entity.condition.EntityCondition;
import org.ofbiz.entity.condition.EntityOperator;
import org.ofbiz.entity.util.EntityListIterator;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.party.party.PartyHelper;
import org.ofbiz.party.party.PartyWorker;

/**
 * Exports the posted ledger of one organization in the DATEV-Format (EXTF): Buchungsstapel, Debitoren/Kreditoren and
 * Kontenbeschriftungen. Works with every chart of accounts: it reads GlAccount.accountCode, never the glAccountId.
 *
 * <p>Use one instance per export. {@link #exportBookings} assigns missing Debitor/Kreditor numbers and stores them
 * (DatevPartyAccount); the caller runs it in a transaction.</p>
 */
public class DatevExporter {

    public static final String ATTR_EXPORT_BATCH = "DATEV_EXPORT_BATCH";
    public static final String ROLE_DEBTOR = "CUSTOMER";
    public static final String ROLE_CREDITOR = "SUPPLIER";

    private static final Set<String> RECEIVABLE_TYPES = new HashSet<>(java.util.Arrays.asList("ACCOUNTS_RECEIVABLE", "ACCREC_UNAPPLIED"));
    private static final Set<String> PAYABLE_TYPES = new HashSet<>(java.util.Arrays.asList("ACCOUNTS_PAYABLE", "ACCPAYABLE_UNAPPLIED"));
    private static final DateTimeFormatter TTMM = DateTimeFormatter.ofPattern("ddMM");
    private static final DateTimeFormatter TTMMJJJJ = DateTimeFormatter.ofPattern("ddMMyyyy");
    private static final Set<String> EU_ISO2 = new HashSet<>(java.util.Arrays.asList("AT", "BE", "BG", "CY", "CZ", "DE", "DK", "EE", "EL", "GR", "ES",
            "FI", "FR", "HR", "HU", "IE", "IT", "LT", "LU", "LV", "MT", "NL", "PL", "PT", "RO", "SE", "SI", "SK", "XI"));

    private final Delegator delegator;
    private final String organizationPartyId;
    private final GenericValue setting;
    private final int accountLength;
    private final boolean personalAccounts;
    private final boolean foldTax;
    private final String baseCurrency;
    private final ZoneId zone;

    private final List<String> errors = new ArrayList<>();
    private final List<String> warnings = new ArrayList<>();
    private final Map<String, GenericValue> glAccounts = new HashMap<>();
    private final Map<String, GenericValue> datevAccounts = new HashMap<>();
    private final Map<String, String> personalNumbers = new HashMap<>();
    private final Set<String> receivableAccounts = new HashSet<>();
    private final Set<String> payableAccounts = new HashSet<>();
    private final Set<String> usedGlAccounts = new LinkedHashSet<>();
    private final Set<String> usedPartyAccounts = new LinkedHashSet<>();
    private final Map<String, BigDecimal[]> accountTotals = new TreeMap<>();
    private final List<String> exportedTransIds = new ArrayList<>();
    private BigDecimal debitTotal = BigDecimal.ZERO;
    /** Fiscal year of the last exportBookings; the master data files of the same export use it too. */
    private LocalDate bookingsFiscalYearStart;

    public DatevExporter(Delegator delegator, String organizationPartyId, ZoneId zone) throws GenericEntityException {
        this.delegator = delegator;
        this.organizationPartyId = organizationPartyId;
        this.zone = (zone != null) ? zone : ZoneId.systemDefault();
        this.setting = EntityQuery.use(delegator).from("DatevExportSetting").where("organizationPartyId", organizationPartyId).queryOne();
        Long length = (setting != null) ? setting.getLong("accountLength") : null;
        this.accountLength = (length != null && length >= 4 && length <= 8) ? length.intValue() : 4;
        this.personalAccounts = setting == null || !"N".equals(setting.getString("personalAccounts"));
        this.foldTax = setting == null || !"N".equals(setting.getString("foldTax"));
        GenericValue pref = EntityQuery.use(delegator).from("PartyAcctgPreference").where("partyId", organizationPartyId).cache().queryOne();
        this.baseCurrency = (pref != null && pref.getString("baseCurrencyUomId") != null) ? pref.getString("baseCurrencyUomId") : "EUR";
        for (GenericValue def : EntityQuery.use(delegator).from("GlAccountTypeDefault").where("organizationPartyId", organizationPartyId).queryList()) {
            if (RECEIVABLE_TYPES.contains(def.getString("glAccountTypeId"))) {
                receivableAccounts.add(def.getString("glAccountId"));
            } else if (PAYABLE_TYPES.contains(def.getString("glAccountTypeId"))) {
                payableAccounts.add(def.getString("glAccountId"));
            }
        }
    }

    public List<String> getErrors() { return errors; }
    public List<String> getWarnings() { return warnings; }
    public int getAccountLength() { return accountLength; }
    public List<String> getExportedTransIds() { return exportedTransIds; }
    public BigDecimal getDebitTotal() { return debitTotal; }
    /** Debit and credit sum per DATEV account of the exported rows (to compare with the trial balance). */
    public Map<String, BigDecimal[]> getAccountTotals() { return accountTotals; }
    public GenericValue getSetting() { return setting; }

    // ---------------------------------------------------------------------------------------------------------
    // Buchungsstapel
    // ---------------------------------------------------------------------------------------------------------

    /**
     * Builds the Buchungsstapel of the posted transactions with a transaction date in [fromDate, thruDate]. Both
     * dates must be in one fiscal year (DATEV Belegdatum has no year). Returns null if there are errors.
     */
    public DatevWriter exportBookings(LocalDate fromDate, LocalDate thruDate, boolean includeExported, String exportedBy) throws GenericEntityException {
        LocalDate fiscalYearStart = getFiscalYearStart(fromDate);
        this.bookingsFiscalYearStart = fiscalYearStart;
        if (thruDate.isBefore(fromDate)) {
            errors.add("The thru date is before the from date");
            return null;
        }
        if (!thruDate.isBefore(fiscalYearStart.plusYears(1))) {
            errors.add("The period " + fromDate + " - " + thruDate + " crosses the fiscal year that starts " + fiscalYearStart
                    + "; DATEV needs one file per fiscal year");
            return null;
        }
        // The Buchungsstapel header must carry the consultant and the client number; DATEV rejects the file without them
        if (setting == null || UtilValidate.isEmpty(setting.getString("consultantNumber")) || UtilValidate.isEmpty(setting.getString("clientNumber"))) {
            errors.add("The DATEV settings of " + organizationPartyId + " need the consultant number (Beraternummer) and the client number (Mandantennummer)");
            return null;
        }

        DatevWriter.Header header = newHeader(exportedBy);
        header.fiscalYearStart = fiscalYearStart;
        header.fromDate = fromDate;
        header.thruDate = thruDate;
        header.batchName = "Scipio " + fromDate.format(TTMMJJJJ) + "-" + thruDate.format(TTMMJJJJ);
        header.dictationCode = (setting != null) ? setting.getString("dictationCode") : null;
        header.lockBookings = setting != null && "Y".equals(setting.getString("lockBookings"));
        header.currency = baseCurrency;
        DatevWriter writer = new DatevWriter(DatevFormat.BOOKINGS, header);
        DatevFormat f = DatevFormat.BOOKINGS;

        Timestamp from = Timestamp.valueOf(fromDate.atStartOfDay(zone).toLocalDateTime());
        Timestamp thru = Timestamp.valueOf(thruDate.plusDays(1).atStartOfDay(zone).toLocalDateTime());
        // The year-end closing of Scipio is not exported: DATEV makes its own closing and carries the balances forward
        EntityCondition cond = EntityCondition.makeCondition(EntityOperator.AND,
                EntityCondition.makeCondition("isPosted", "Y"),
                EntityCondition.makeCondition("acctgTransTypeId", EntityOperator.NOT_EQUAL, "PERIOD_CLOSING"),
                EntityCondition.makeCondition("transactionDate", EntityOperator.GREATER_THAN_EQUAL_TO, from),
                EntityCondition.makeCondition("transactionDate", EntityOperator.LESS_THAN, thru));
        // An EntityListIterator needs a transaction; a service has one, a direct caller (test, script) may not
        boolean began = false;
        try {
            began = TransactionUtil.begin();
        } catch (GenericTransactionException e) {
            throw new GenericEntityException(e);
        }
        try (EntityListIterator it = EntityQuery.use(delegator).from("AcctgTrans").where(cond).orderBy("transactionDate", "acctgTransId").queryIterator()) {
            GenericValue trans;
            while ((trans = it.next()) != null) {
                String transId = trans.getString("acctgTransId");
                List<GenericValue> entries = EntityQuery.use(delegator).from("AcctgTransEntry")
                        .where("acctgTransId", transId, "organizationPartyId", organizationPartyId).orderBy("acctgTransEntrySeqId").queryList();
                if (entries.isEmpty()) {
                    continue;
                }
                if (!includeExported && EntityQuery.use(delegator).from("AcctgTransAttribute")
                        .where("acctgTransId", transId, "attrName", ATTR_EXPORT_BATCH).queryOne() != null) {
                    continue;
                }
                exportTransaction(trans, entries, writer, f);
            }
        } finally {
            try {
                TransactionUtil.commit(began);
            } catch (GenericTransactionException e) {
                throw new GenericEntityException(e);
            }
        }
        return errors.isEmpty() ? writer : null;
    }

    private void exportTransaction(GenericValue trans, List<GenericValue> entries, DatevWriter writer, DatevFormat f) throws GenericEntityException {
        String transId = trans.getString("acctgTransId");
        List<DatevEntry> datevEntries = new ArrayList<>();
        String personalParty = null;
        for (GenericValue entry : entries) {
            DatevEntry de = toDatevEntry(trans, entry);
            if (de == null) {
                return; // error recorded
            }
            if (de.isPersonal() && personalParty == null) {
                personalParty = partyOf(trans, entry);
            }
            datevEntries.add(de);
        }
        List<String> rowWarnings = new ArrayList<>();
        List<DatevBooking> rows = DatevBookingBuilder.build(datevEntries, foldTax, rowWarnings);
        for (String w : rowWarnings) {
            warnings.add("AcctgTrans " + transId + ": " + w);
        }
        if (rows.isEmpty()) {
            return;
        }
        LocalDate date = toLocalDate(trans.getTimestamp("transactionDate"));
        String document1 = documentNumber(trans);
        String text = bookingText(trans, personalParty);
        LocalDate dueDate = dueDate(trans);
        for (DatevBooking row : rows) {
            String[] v = writer.newRow();
            v[f.indexOf("Umsatz (ohne Soll/Haben-Kz)")] = DatevWriter.amount(row.getAmount());
            v[f.indexOf("Soll/Haben-Kennzeichen")] = row.isDebit() ? "S" : "H";
            v[f.indexOf("WKZ Umsatz")] = baseCurrency;
            v[f.indexOf("Konto")] = row.getAccount();
            v[f.indexOf("Gegenkonto (ohne BU-Schlüssel)")] = row.getContraAccount();
            v[f.indexOf("BU-Schlüssel")] = row.getBookingKey();
            v[f.indexOf("Belegdatum")] = date.format(TTMM);
            v[f.indexOf("Belegfeld 1")] = DatevWriter.documentField(document1, 36);
            v[f.indexOf("Buchungstext")] = DatevWriter.cut(text, 60);
            v[f.indexOf("Beleginfo - Art 1")] = "Scipio Buchung";
            v[f.indexOf("Beleginfo - Inhalt 1")] = transId;
            if (dueDate != null) {
                v[f.indexOf("Fälligkeit")] = dueDate.format(TTMMJJJJ);
            }
            writer.writeRow(v);
            addTotal(row.getAccount(), row.isDebit(), row.getAmount());
            addTotal(row.getContraAccount(), !row.isDebit(), row.getAmount());
            debitTotal = debitTotal.add(row.getAmount());
        }
        exportedTransIds.add(transId);
    }

    private void addTotal(String account, boolean debit, BigDecimal amount) {
        BigDecimal[] t = accountTotals.computeIfAbsent(account, k -> new BigDecimal[] {BigDecimal.ZERO, BigDecimal.ZERO});
        t[debit ? 0 : 1] = t[debit ? 0 : 1].add(amount);
    }

    private DatevEntry toDatevEntry(GenericValue trans, GenericValue entry) throws GenericEntityException {
        String glAccountId = entry.getString("glAccountId");
        GenericValue glAccount = getGlAccount(glAccountId);
        if (glAccount == null) {
            errors.add("AcctgTrans " + trans.getString("acctgTransId") + ": GL account " + glAccountId + " not found");
            return null;
        }
        String code = glAccount.getString("accountCode");
        if (code == null || !code.matches("\\d+") || code.length() > accountLength) {
            String msg = "GL account " + glAccountId + " has the code [" + code + "]; DATEV needs digits only and at most " + accountLength
                    + " digits (Sachkontenlänge). Change the code or the account length of the DATEV settings";
            if (!errors.contains(msg)) {
                errors.add(msg);
            }
            return null;
        }
        String account = String.valueOf(Long.parseLong(code));
        boolean personal = false;
        String role = personalRole(glAccount, entry);
        if (personalAccounts && role != null) {
            String partyId = partyOf(trans, entry);
            if (partyId != null) {
                account = getPersonalAccount(partyId, role);
                personal = account != null;
                if (account == null) {
                    return null;
                }
                usedPartyAccounts.add(partyId + "|" + role);
            } else {
                warnings.add("AcctgTrans " + trans.getString("acctgTransId") + ": entry on " + code + " has no party; it stays on the collective account");
                account = String.valueOf(Long.parseLong(code));
            }
        }
        if (!personal) {
            usedGlAccounts.add(glAccountId);
        }
        GenericValue datev = getDatevAccount(glAccountId);
        DatevEntry.Function function = DatevEntry.Function.NONE;
        String taxKey = null;
        BigDecimal taxRate = null;
        if (datev != null) {
            if ("AUTO".equals(datev.getString("accountFunction"))) {
                function = DatevEntry.Function.AUTO;
            } else if ("TAX".equals(datev.getString("accountFunction"))) {
                function = DatevEntry.Function.TAX;
            }
            taxKey = UtilValidate.nullIfEmpty(datev.getString("taxKey"));
            taxRate = datev.getBigDecimal("taxRate");
        }
        BigDecimal amount = entry.getBigDecimal("amount");
        if (amount == null) {
            amount = BigDecimal.ZERO;
        }
        return new DatevEntry(account, "D".equals(entry.getString("debitCreditFlag")), amount, function, taxKey, taxRate, personal, entry.getString("description"));
    }

    /**
     * CUSTOMER for a receivable entry, SUPPLIER for a payable entry, else null. A receivable entry is on the account
     * of the organization's ACCOUNTS_RECEIVABLE or ACCREC_UNAPPLIED default, or was posted with one of these types
     * (the same for payables). Other accounts of the same class (e.g. "ohne Kontokorrent") stay Sachkonten.
     */
    private String personalRole(GenericValue glAccount, GenericValue entry) {
        String glAccountId = glAccount.getString("glAccountId");
        String entryType = entry.getString("glAccountTypeId");
        if (receivableAccounts.contains(glAccountId) || RECEIVABLE_TYPES.contains(entryType)) {
            return ROLE_DEBTOR;
        }
        if (payableAccounts.contains(glAccountId) || PAYABLE_TYPES.contains(entryType)) {
            return ROLE_CREDITOR;
        }
        return null;
    }

    private String partyOf(GenericValue trans, GenericValue entry) {
        String partyId = entry.getString("partyId");
        if (UtilValidate.isEmpty(partyId) || "TAX_AUTHORITY".equals(entry.getString("roleTypeId"))) {
            partyId = trans.getString("partyId");
        }
        return UtilValidate.nullIfEmpty(partyId);
    }

    /** The Debitor/Kreditor number of a party; makes a new one if missing (stored in DatevPartyAccount). */
    public String getPersonalAccount(String partyId, String roleTypeId) throws GenericEntityException {
        String key = partyId + "|" + roleTypeId;
        if (personalNumbers.containsKey(key)) {
            return personalNumbers.get(key);
        }
        GenericValue pa = EntityQuery.use(delegator).from("DatevPartyAccount")
                .where("organizationPartyId", organizationPartyId, "partyId", partyId, "roleTypeId", roleTypeId).queryOne();
        String number;
        if (pa != null) {
            number = pa.getString("accountNumber");
            if (number.length() != accountLength + 1) {
                errors.add("Party " + partyId + " has the DATEV account " + number + "; with Sachkontenlänge " + accountLength + " a personal account has "
                        + (accountLength + 1) + " digits");
                return null;
            }
        } else {
            long[] range = personalRange(roleTypeId);
            long next = range[0];
            for (GenericValue other : EntityQuery.use(delegator).from("DatevPartyAccount")
                    .where("organizationPartyId", organizationPartyId, "roleTypeId", roleTypeId).queryList()) {
                try {
                    long n = Long.parseLong(other.getString("accountNumber"));
                    if (n >= next && n <= range[1]) {
                        next = n + 1;
                    }
                } catch (NumberFormatException e) {
                    // not ours
                }
            }
            if (next > range[1]) {
                errors.add("No free " + (ROLE_DEBTOR.equals(roleTypeId) ? "Debitor" : "Kreditor") + " number left in " + range[0] + "-" + range[1]);
                return null;
            }
            number = String.valueOf(next);
            delegator.create("DatevPartyAccount", "organizationPartyId", organizationPartyId, "partyId", partyId, "roleTypeId", roleTypeId,
                    "accountNumber", number);
        }
        personalNumbers.put(key, number);
        return number;
    }

    /** DATEV standard: Debitoren 10000-69999, Kreditoren 70000-99999 for Sachkontenlänge 4 (one digit more each step). */
    long[] personalRange(String roleTypeId) {
        long unit = (long) Math.pow(10, accountLength);
        boolean debtor = ROLE_DEBTOR.equals(roleTypeId);
        long start = debtor ? unit : 7 * unit;
        long end = debtor ? 7 * unit - 1 : 10 * unit - 1;
        Long from = (setting != null) ? setting.getLong(debtor ? "debtorFrom" : "creditorFrom") : null;
        if (from != null && from >= start && from <= end) {
            start = from;
        }
        return new long[] {start, end};
    }

    private String documentNumber(GenericValue trans) throws GenericEntityException {
        String invoiceId = trans.getString("invoiceId");
        if (UtilValidate.isNotEmpty(invoiceId)) {
            GenericValue invoice = EntityQuery.use(delegator).from("Invoice").where("invoiceId", invoiceId).cache().queryOne();
            // Purchase invoices: the number of the supplier is the OPOS key
            if (invoice != null && organizationPartyId.equals(invoice.getString("partyId")) && UtilValidate.isNotEmpty(invoice.getString("referenceNumber"))) {
                return invoice.getString("referenceNumber");
            }
            return invoiceId;
        }
        String paymentId = trans.getString("paymentId");
        if (UtilValidate.isNotEmpty(paymentId)) {
            // A payment for one invoice carries the invoice number, so DATEV OPOS can clear the item
            List<GenericValue> apps = EntityQuery.use(delegator).from("PaymentApplication").where("paymentId", paymentId).queryList();
            Set<String> invoiceIds = new LinkedHashSet<>();
            for (GenericValue app : apps) {
                if (UtilValidate.isNotEmpty(app.getString("invoiceId"))) {
                    invoiceIds.add(app.getString("invoiceId"));
                }
            }
            if (invoiceIds.size() == 1) {
                String id = invoiceIds.iterator().next();
                GenericValue invoice = EntityQuery.use(delegator).from("Invoice").where("invoiceId", id).cache().queryOne();
                if (invoice != null && organizationPartyId.equals(invoice.getString("partyId")) && UtilValidate.isNotEmpty(invoice.getString("referenceNumber"))) {
                    return invoice.getString("referenceNumber");
                }
                return id;
            }
            return paymentId;
        }
        if (UtilValidate.isNotEmpty(trans.getString("voucherRef"))) {
            return trans.getString("voucherRef");
        }
        return trans.getString("acctgTransId");
    }

    private LocalDate dueDate(GenericValue trans) throws GenericEntityException {
        String invoiceId = trans.getString("invoiceId");
        if (UtilValidate.isEmpty(invoiceId)) {
            return null;
        }
        GenericValue invoice = EntityQuery.use(delegator).from("Invoice").where("invoiceId", invoiceId).cache().queryOne();
        return (invoice != null && invoice.getTimestamp("dueDate") != null) ? toLocalDate(invoice.getTimestamp("dueDate")) : null;
    }

    private String bookingText(GenericValue trans, String partyId) throws GenericEntityException {
        String text = trans.getString("description");
        if (UtilValidate.isEmpty(text)) {
            GenericValue type = EntityQuery.use(delegator).from("AcctgTransType").where("acctgTransTypeId", trans.getString("acctgTransTypeId")).cache().queryOne();
            text = (type != null && type.getString("description") != null) ? type.getString("description") : trans.getString("acctgTransTypeId");
            String ref = UtilValidate.isNotEmpty(trans.getString("invoiceId")) ? trans.getString("invoiceId") : trans.getString("paymentId");
            if (UtilValidate.isNotEmpty(ref)) {
                text = text + " " + ref;
            }
        }
        if (partyId != null) {
            String name = PartyHelper.getPartyName(delegator, partyId, false);
            if (UtilValidate.isNotEmpty(name)) {
                text = text + " " + name;
            }
        }
        return text;
    }

    // ---------------------------------------------------------------------------------------------------------
    // Debitoren/Kreditoren
    // ---------------------------------------------------------------------------------------------------------

    /** Master data of the parties with a DATEV personal account; onlyUsed = only those of the last exportBookings. */
    public DatevWriter exportPersonalAccounts(boolean onlyUsed, String exportedBy) throws GenericEntityException {
        checkSetting();
        DatevWriter.Header header = newHeader(exportedBy);
        header.fiscalYearStart = (bookingsFiscalYearStart != null) ? bookingsFiscalYearStart : getFiscalYearStart(LocalDate.now(zone));
        DatevWriter writer = new DatevWriter(DatevFormat.DEBTORS_CREDITORS, header);
        DatevFormat f = DatevFormat.DEBTORS_CREDITORS;
        List<GenericValue> accounts = EntityQuery.use(delegator).from("DatevPartyAccount").where("organizationPartyId", organizationPartyId)
                .orderBy("accountNumber").queryList();
        for (GenericValue pa : accounts) {
            String partyId = pa.getString("partyId");
            if (onlyUsed && !usedPartyAccounts.contains(partyId + "|" + pa.getString("roleTypeId"))) {
                continue;
            }
            String[] v = writer.newRow();
            v[f.indexOf("Konto")] = pa.getString("accountNumber");
            GenericValue person = EntityQuery.use(delegator).from("Person").where("partyId", partyId).queryOne();
            if (person != null) {
                v[f.indexOf("Name (Adressattyp natürl. Person)")] = DatevWriter.cut(person.getString("lastName"), 30);
                v[f.indexOf("Vorname (Adressattyp natürl. Person)")] = DatevWriter.cut(person.getString("firstName"), 30);
                v[f.indexOf("Adressattyp")] = "1";
            } else {
                GenericValue group = EntityQuery.use(delegator).from("PartyGroup").where("partyId", partyId).queryOne();
                v[f.indexOf("Name (Adressattyp Unternehmen)")] = DatevWriter.cut(group != null ? group.getString("groupName") : partyId, 50);
                v[f.indexOf("Adressattyp")] = "2";
            }
            v[f.indexOf("Kurzbezeichnung")] = DatevWriter.cut(PartyHelper.getPartyName(delegator, partyId, true), 15);
            GenericValue address = PartyWorker.findPartyLatestPostalAddress(partyId, delegator);
            if (address != null) {
                v[f.indexOf("Adressart")] = "STR";
                v[f.indexOf("Straße")] = DatevWriter.cut(address.getString("address1"), 36);
                v[f.indexOf("Postleitzahl")] = DatevWriter.cut(address.getString("postalCode"), 10);
                v[f.indexOf("Ort")] = DatevWriter.cut(address.getString("city"), 30);
                String iso2 = iso2(address.getString("countryGeoId"));
                if (iso2 != null) {
                    v[f.indexOf("Land")] = iso2;
                }
            }
            String vatId = vatId(partyId);
            if (vatId != null) {
                v[f.indexOf("EU-Land")] = vatId.substring(0, 2);
                v[f.indexOf("EU-UStID")] = DatevWriter.cut(vatId.substring(2), 13);
            }
            GenericValue email = PartyWorker.findPartyLatestContactMech(partyId, "EMAIL_ADDRESS", delegator);
            if (email != null) {
                v[f.indexOf("E-Mail")] = DatevWriter.cut(email.getString("infoString"), 60);
            }
            GenericValue phone = PartyWorker.findPartyLatestTelecomNumber(partyId, delegator);
            if (phone != null) {
                String number = ((phone.getString("countryCode") != null ? "+" + phone.getString("countryCode") + " " : "")
                        + (phone.getString("areaCode") != null ? phone.getString("areaCode") + " " : "")
                        + (phone.getString("contactNumber") != null ? phone.getString("contactNumber") : "")).trim();
                v[f.indexOf("Telefon")] = DatevWriter.cut(number, 60);
            }
            String[] bank = bankAccount(partyId);
            if (bank != null) {
                v[f.indexOf("IBAN-Nr. 1")] = bank[0];
                v[f.indexOf("SWIFT-Code 1")] = bank[1];
                v[f.indexOf("Bankbezeichnung 1")] = DatevWriter.cut(bank[2], 30);
                v[f.indexOf("Kennz. Hauptbankverb. 1")] = "1";
            }
            v[f.indexOf("Kunden-/Lief.-Nr.")] = DatevWriter.cut(partyId, 15);
            writer.writeRow(v);
        }
        return writer;
    }

    private String vatId(String partyId) throws GenericEntityException {
        for (GenericValue info : EntityQuery.use(delegator).from("PartyTaxAuthInfo").where("partyId", partyId).filterByDate().queryList()) {
            String id = info.getString("partyTaxId");
            if (UtilValidate.isEmpty(id)) {
                continue;
            }
            id = id.replaceAll("[\\s.-]", "").toUpperCase(Locale.ROOT);
            if (!id.matches("^[A-Z]{2}.*")) {
                String iso2 = iso2(info.getString("taxAuthGeoId"));
                if (iso2 == null) {
                    continue;
                }
                id = ("GR".equals(iso2) ? "EL" : iso2) + id;
            }
            if (EU_ISO2.contains(id.substring(0, 2)) && id.length() > 2) {
                return id;
            }
        }
        return null;
    }

    private String iso2(String geoId) throws GenericEntityException {
        if (UtilValidate.isEmpty(geoId)) {
            return null;
        }
        GenericValue geo = EntityQuery.use(delegator).from("Geo").where("geoId", geoId).cache().queryOne();
        String code = (geo != null) ? geo.getString("geoCode") : null;
        return (code != null && code.matches("[A-Z]{2}")) ? code : null;
    }

    private String[] bankAccount(String partyId) throws GenericEntityException {
        for (GenericValue method : EntityQuery.use(delegator).from("PaymentMethod").where("partyId", partyId, "paymentMethodTypeId", "EFT_ACCOUNT")
                .filterByDate().orderBy("paymentMethodId").queryList()) {
            GenericValue eft = EntityQuery.use(delegator).from("EftAccount").where("paymentMethodId", method.getString("paymentMethodId")).queryOne();
            if (eft == null) {
                continue;
            }
            for (String field : new String[] {"ibanNumber", "accountNumber"}) {
                String value = eft.getModelEntity().isField(field) ? eft.getString(field) : null;
                if (value != null && value.replace(" ", "").toUpperCase(Locale.ROOT).matches("^[A-Z]{2}[0-9]{2}[A-Z0-9]{11,30}$")) {
                    String bic = eft.getModelEntity().isField("swiftCode") ? eft.getString("swiftCode") : null;
                    return new String[] {value.replace(" ", "").toUpperCase(Locale.ROOT), bic, eft.getString("bankName")};
                }
            }
        }
        return null;
    }

    // ---------------------------------------------------------------------------------------------------------
    // Kontenbeschriftungen
    // ---------------------------------------------------------------------------------------------------------

    /**
     * Labels of the GL accounts of the organization. onlyUsed = only the accounts of the last exportBookings (the
     * standard labels of a DATEV chart stay as they are for all other accounts).
     */
    public DatevWriter exportAccountLabels(boolean onlyUsed, String exportedBy) throws GenericEntityException {
        checkSetting();
        DatevWriter.Header header = newHeader(exportedBy);
        header.fiscalYearStart = (bookingsFiscalYearStart != null) ? bookingsFiscalYearStart : getFiscalYearStart(LocalDate.now(zone));
        DatevWriter writer = new DatevWriter(DatevFormat.ACCOUNT_LABELS, header);
        DatevFormat f = DatevFormat.ACCOUNT_LABELS;
        Map<String, GenericValue> byCode = new TreeMap<>();
        List<String> ids = new ArrayList<>();
        if (onlyUsed) {
            ids.addAll(usedGlAccounts);
        } else {
            for (GenericValue gao : EntityQuery.use(delegator).from("GlAccountOrganization").where("organizationPartyId", organizationPartyId).queryList()) {
                ids.add(gao.getString("glAccountId"));
            }
        }
        for (String id : ids) {
            GenericValue gl = getGlAccount(id);
            String code = (gl != null) ? gl.getString("accountCode") : null;
            if (code != null && code.matches("\\d+") && code.length() <= accountLength) {
                byCode.put(String.format("%0" + accountLength + "d", Long.parseLong(code)), gl);
            }
        }
        for (GenericValue gl : byCode.values()) {
            String name = gl.getString("accountName");
            String description = gl.getString("description");
            // Old chart data cut accountName at 30 characters; the description holds the full name
            String full = (description != null && name != null && description.startsWith(name) && description.length() > name.length()) ? description : name;
            if (UtilValidate.isEmpty(full)) {
                continue;
            }
            String[] v = writer.newRow();
            v[f.indexOf("Konto")] = String.valueOf(Long.parseLong(gl.getString("accountCode")));
            v[f.indexOf("Kontobeschriftung")] = DatevWriter.cut(full, 40);
            v[f.indexOf("SprachId")] = "de-DE";
            v[f.indexOf("Kontenbeschriftung lang")] = DatevWriter.cut(full, 300);
            writer.writeRow(v);
        }
        return writer;
    }

    // ---------------------------------------------------------------------------------------------------------
    // Helpers
    // ---------------------------------------------------------------------------------------------------------

    private void checkSetting() {
        if (setting == null) {
            warnings.add("No DATEV settings for " + organizationPartyId + "; consultant and client number are empty and the import in DATEV asks for them");
        } else if (UtilValidate.isEmpty(setting.getString("consultantNumber")) || UtilValidate.isEmpty(setting.getString("clientNumber"))) {
            warnings.add("The DATEV settings of " + organizationPartyId + " have no consultant or client number");
        }
    }

    private DatevWriter.Header newHeader(String exportedBy) {
        DatevWriter.Header header = new DatevWriter.Header();
        header.consultantNumber = (setting != null) ? setting.getString("consultantNumber") : null;
        header.clientNumber = (setting != null) ? setting.getString("clientNumber") : null;
        header.accountLength = accountLength;
        header.chartCode = (setting != null) ? setting.getString("chartCode") : null;
        header.exportedBy = exportedBy;
        header.created = LocalDateTime.now(zone);
        return header;
    }

    /** Start of the fiscal year that holds the date: the FISCAL_YEAR period of the organization, else the setting. */
    public LocalDate getFiscalYearStart(LocalDate date) throws GenericEntityException {
        // CustomTimePeriod.fromDate/thruDate are date-time fields in Scipio 4 (date in older OFBiz)
        Timestamp day = Timestamp.valueOf(date.atStartOfDay());
        List<GenericValue> periods = EntityQuery.use(delegator).from("CustomTimePeriod")
                .where(EntityCondition.makeCondition("organizationPartyId", organizationPartyId),
                        EntityCondition.makeCondition("periodTypeId", "FISCAL_YEAR"),
                        EntityCondition.makeCondition("fromDate", EntityOperator.LESS_THAN_EQUAL_TO, day),
                        EntityCondition.makeCondition("thruDate", EntityOperator.GREATER_THAN, day))
                .orderBy("-fromDate").queryList();
        if (!periods.isEmpty()) {
            Object from = periods.get(0).get("fromDate");
            return (from instanceof Timestamp) ? ((Timestamp) from).toLocalDateTime().toLocalDate() : new java.sql.Date(((java.util.Date) from).getTime()).toLocalDate();
        }
        String mmdd = (setting != null) ? setting.getString("fiscalYearStart") : null;
        int month = 1;
        int dayOfMonth = 1;
        if (mmdd != null && mmdd.matches("\\d{4}")) {
            month = Integer.parseInt(mmdd.substring(0, 2));
            dayOfMonth = Integer.parseInt(mmdd.substring(2));
        }
        LocalDate start = LocalDate.of(date.getYear(), month, dayOfMonth);
        return start.isAfter(date) ? start.minusYears(1) : start;
    }

    private LocalDate toLocalDate(Timestamp ts) {
        return ts.toInstant().atZone(zone).toLocalDate();
    }

    private GenericValue getGlAccount(String glAccountId) throws GenericEntityException {
        if (glAccountId == null) {
            return null;
        }
        if (!glAccounts.containsKey(glAccountId)) {
            glAccounts.put(glAccountId, EntityQuery.use(delegator).from("GlAccount").where("glAccountId", glAccountId).cache().queryOne());
        }
        return glAccounts.get(glAccountId);
    }

    private GenericValue getDatevAccount(String glAccountId) throws GenericEntityException {
        if (!datevAccounts.containsKey(glAccountId)) {
            datevAccounts.put(glAccountId, EntityQuery.use(delegator).from("DatevGlAccount").where("glAccountId", glAccountId).cache().queryOne());
        }
        return datevAccounts.get(glAccountId);
    }

    /** Summary for the user: rows, transactions and the totals per account. */
    public Map<String, Object> getSummary() {
        Map<String, Object> summary = new LinkedHashMap<>();
        summary.put("transCount", exportedTransIds.size());
        summary.put("debitTotal", debitTotal);
        summary.put("accountCount", accountTotals.size());
        return summary;
    }
}
