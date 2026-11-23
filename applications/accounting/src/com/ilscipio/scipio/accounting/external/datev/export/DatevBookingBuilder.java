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
import java.math.RoundingMode;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;

/**
 * Turns the entries of one balanced transaction into DATEV booking rows. No database access.
 *
 * <p>Rules:</p>
 * <ol>
 * <li>VAT folding (optional): a VAT entry (function TAX, rate r, key k) goes into the entries on the same side whose
 * net sum times r equals the VAT amount. Each of them gets its share, so it carries the gross amount. A normal account
 * gets the BU key k; an automatic account (AUTO) gets no key, because DATEV splits the VAT itself. A VAT entry that
 * cannot be matched stays a row of its own.</li>
 * <li>An automatic account that still holds a net amount gets BU key 40 (DATEV cancels the automatic), else DATEV
 * would take VAT out of a net amount.</li>
 * <li>Pairing: one row is one Konto/Gegenkonto pair. If one side has one entry, each entry of the other side makes a
 * row against it. Else debits and credits are matched in order and split; no amount is netted or dropped, so the sum
 * per account stays the same.</li>
 * <li>The entry with the BU key (or the folded automatic account) takes the Gegenkonto position, because the key acts
 * on the Gegenkonto. Else a personal account takes the Konto position.</li>
 * </ol>
 */
public final class DatevBookingBuilder {

    /** BU key that cancels the automatic of an automatic account. */
    public static final String KEY_CANCEL_AUTOMATIC = "40";

    private static final int MAX_SUBSET_CANDIDATES = 18;
    private static final BigDecimal HUNDRED = new BigDecimal(100);
    private static final BigDecimal CENT = new BigDecimal("0.01");

    private DatevBookingBuilder() {
    }

    /**
     * Builds the rows of one transaction. Adds a message to warnings for each VAT entry that could not be folded and
     * for an unbalanced transaction.
     */
    public static List<DatevBooking> build(List<DatevEntry> entries, boolean foldTax, List<String> warnings) {
        List<DatevEntry> work = new ArrayList<>();
        for (DatevEntry entry : entries) {
            if (entry.getAmount() != null && entry.getAmount().signum() != 0) {
                work.add(entry);
            }
        }
        if (foldTax) {
            fold(work, true, warnings);
            fold(work, false, warnings);
        }
        for (DatevEntry entry : work) {
            // A 0 % automatic account (tax-free sales) keeps its automatic: it carries the UStVA field, not a VAT amount
            if (entry.isAuto() && !entry.isFolded() && entry.getTaxRate() != null && entry.getTaxRate().signum() > 0) {
                entry.setBookingKey(KEY_CANCEL_AUTOMATIC);
            }
        }
        return dropSelfRows(pair(work, warnings));
    }

    private static void fold(List<DatevEntry> work, boolean debit, List<String> warnings) {
        List<DatevEntry> taxes = new ArrayList<>();
        List<DatevEntry> bases = new ArrayList<>();
        for (DatevEntry entry : work) {
            if (entry.isDebit() != debit) {
                continue;
            }
            if (entry.isTax()) {
                taxes.add(entry);
            } else if (!entry.isPersonal()) {
                bases.add(entry);
            }
        }
        if (taxes.isEmpty()) {
            return;
        }
        taxes.sort(Comparator.comparing(DatevEntry::getAmount).reversed());
        for (DatevEntry tax : taxes) {
            if (tax.getTaxRate() == null || tax.getTaxRate().signum() <= 0) {
                warnings.add("VAT account " + tax.getAccount() + " has no DATEV tax rate; the VAT stays a row of its own");
                continue;
            }
            List<DatevEntry> candidates = new ArrayList<>();
            for (DatevEntry base : bases) {
                if (base.isFolded()) {
                    continue;
                }
                if (base.isAuto()) {
                    if (!sameTax(base, tax)) {
                        continue; // an automatic account for another rate
                    }
                } else if (tax.getTaxKey() == null) {
                    continue; // without a BU key the VAT can only go to an automatic account
                }
                candidates.add(base);
            }
            List<DatevEntry> subset = findSubset(candidates, tax.getAmount(), tax.getTaxRate());
            if (subset == null) {
                warnings.add("VAT " + tax.getAmount() + " on account " + tax.getAccount() + " (" + tax.getTaxRate().stripTrailingZeros().toPlainString()
                        + " %) matches no net amount; the VAT stays a row of its own");
                continue;
            }
            distribute(tax, subset);
            work.remove(tax);
        }
    }

    /** An automatic account fits a VAT account: same BU key if both have one, else the same rate. */
    static boolean sameTax(DatevEntry auto, DatevEntry tax) {
        if (auto.getTaxKey() != null && tax.getTaxKey() != null) {
            return Objects.equals(auto.getTaxKey(), tax.getTaxKey());
        }
        return auto.getTaxRate() != null && tax.getTaxRate() != null && auto.getTaxRate().compareTo(tax.getTaxRate()) == 0;
    }

    /** Finds the entries whose net sum times the rate equals the VAT amount (all candidates first, then subsets). */
    static List<DatevEntry> findSubset(List<DatevEntry> candidates, BigDecimal taxAmount, BigDecimal rate) {
        if (candidates.isEmpty()) {
            return null;
        }
        if (matches(sum(candidates), candidates.size(), taxAmount, rate)) {
            return candidates;
        }
        if (candidates.size() > MAX_SUBSET_CANDIDATES) {
            return null;
        }
        List<DatevEntry> sorted = new ArrayList<>(candidates);
        sorted.sort(Comparator.comparing(DatevEntry::getAmount).reversed());
        List<DatevEntry> result = new ArrayList<>();
        return search(sorted, 0, BigDecimal.ZERO, result, taxAmount, rate) ? result : null;
    }

    private static boolean search(List<DatevEntry> sorted, int index, BigDecimal sum, List<DatevEntry> chosen, BigDecimal taxAmount, BigDecimal rate) {
        if (!chosen.isEmpty() && matches(sum, chosen.size(), taxAmount, rate)) {
            return true;
        }
        if (index >= sorted.size()) {
            return false;
        }
        // Prune: the VAT of the chosen sum is already too high
        BigDecimal tolerance = CENT.multiply(new BigDecimal(chosen.size() + 1));
        if (sum.multiply(rate).divide(HUNDRED, 4, RoundingMode.HALF_UP).subtract(taxAmount).compareTo(tolerance) > 0) {
            return false;
        }
        DatevEntry next = sorted.get(index);
        chosen.add(next);
        if (search(sorted, index + 1, sum.add(next.getAmount()), chosen, taxAmount, rate)) {
            return true;
        }
        chosen.remove(chosen.size() - 1);
        return search(sorted, index + 1, sum, chosen, taxAmount, rate);
    }

    /** VAT of each line is rounded on its own, so the tolerance is one cent per line. */
    private static boolean matches(BigDecimal netSum, int lines, BigDecimal taxAmount, BigDecimal rate) {
        BigDecimal expected = netSum.multiply(rate).divide(HUNDRED, 4, RoundingMode.HALF_UP);
        BigDecimal tolerance = CENT.multiply(new BigDecimal(Math.max(1, lines)));
        return expected.subtract(taxAmount).abs().compareTo(tolerance) <= 0;
    }

    private static void distribute(DatevEntry tax, List<DatevEntry> subset) {
        BigDecimal netSum = sum(subset);
        BigDecimal rest = tax.getAmount();
        DatevEntry largest = Collections.max(subset, Comparator.comparing(DatevEntry::getAmount));
        for (DatevEntry base : subset) {
            if (base == largest) {
                continue;
            }
            BigDecimal share = tax.getAmount().multiply(base.getAmount()).divide(netSum, 2, RoundingMode.HALF_UP);
            base.setAmount(base.getAmount().add(share));
            rest = rest.subtract(share);
        }
        largest.setAmount(largest.getAmount().add(rest));
        for (DatevEntry base : subset) {
            base.setFolded(true);
            base.setBookingKey(base.isAuto() ? null : tax.getTaxKey());
        }
    }

    private static BigDecimal sum(List<DatevEntry> entries) {
        BigDecimal sum = BigDecimal.ZERO;
        for (DatevEntry entry : entries) {
            sum = sum.add(entry.getAmount());
        }
        return sum;
    }

    private static List<DatevBooking> pair(List<DatevEntry> work, List<String> warnings) {
        List<DatevEntry> debits = new ArrayList<>();
        List<DatevEntry> credits = new ArrayList<>();
        for (DatevEntry entry : work) {
            (entry.isDebit() ? debits : credits).add(entry);
        }
        List<DatevBooking> rows = new ArrayList<>();
        BigDecimal debitSum = sum(debits);
        BigDecimal creditSum = sum(credits);
        if (debitSum.compareTo(creditSum) != 0) {
            warnings.add("Transaction is not balanced (debit " + debitSum + ", credit " + creditSum + ")");
        }
        if (debits.isEmpty() || credits.isEmpty()) {
            return rows;
        }
        if (debits.size() == 1 || credits.size() == 1) {
            boolean singleDebit = debits.size() == 1;
            DatevEntry single = singleDebit ? debits.get(0) : credits.get(0);
            for (DatevEntry other : singleDebit ? credits : debits) {
                rows.add(row(other.getAmount(), singleDebit ? single : other, singleDebit ? other : single, warnings));
            }
            return rows;
        }
        // Many to many: match in order and split
        int d = 0;
        int c = 0;
        BigDecimal debitRest = debits.get(0).getAmount();
        BigDecimal creditRest = credits.get(0).getAmount();
        while (d < debits.size() && c < credits.size()) {
            BigDecimal amount = debitRest.min(creditRest);
            if (amount.signum() > 0) {
                rows.add(row(amount, debits.get(d), credits.get(c), warnings));
            }
            debitRest = debitRest.subtract(amount);
            creditRest = creditRest.subtract(amount);
            if (debitRest.signum() <= 0 && ++d < debits.size()) {
                debitRest = debits.get(d).getAmount();
            }
            if (creditRest.signum() <= 0 && ++c < credits.size()) {
                creditRest = credits.get(c).getAmount();
            }
        }
        return rows;
    }

    /** Makes one row from a debit and a credit entry; chooses which one is the Konto. */
    private static DatevBooking row(BigDecimal amount, DatevEntry debit, DatevEntry credit, List<String> warnings) {
        DatevEntry konto;
        DatevEntry gegenkonto;
        if (debit.isKeyed() && credit.isKeyed()) {
            warnings.add("Accounts " + debit.getAccount() + " and " + credit.getAccount() + " both carry a BU key; the key of " + credit.getAccount() + " is used");
            konto = debit;
            gegenkonto = credit;
        } else if (debit.isKeyed()) {
            konto = credit;
            gegenkonto = debit;
        } else if (credit.isKeyed()) {
            konto = debit;
            gegenkonto = credit;
        } else if (credit.isPersonal() && !debit.isPersonal()) {
            konto = credit;
            gegenkonto = debit;
        } else {
            konto = debit;
            gegenkonto = credit;
        }
        return new DatevBooking(amount, konto.isDebit(), konto.getAccount(), gegenkonto.getAccount(), gegenkonto.getBookingKey());
    }

    /**
     * Drops rows whose Konto equals the Gegenkonto (e.g. a payment application that moves an amount from the unapplied
     * receivable to the receivable of the same Debitor): they carry no value and DATEV rejects them.
     */
    static List<DatevBooking> dropSelfRows(List<DatevBooking> rows) {
        rows.removeIf(r -> r.getAccount().equals(r.getContraAccount()) && r.getBookingKey() == null);
        return rows;
    }
}
