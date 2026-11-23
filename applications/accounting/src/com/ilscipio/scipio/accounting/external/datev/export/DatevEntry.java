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

/**
 * One ledger entry of a transaction, ready for DATEV: the account number is the DATEV number (Sachkonto or
 * Debitor/Kreditor), the amount is in the base currency.
 */
public class DatevEntry {

    /** DATEV function of the account. */
    public enum Function {
        /** Normal account. */
        NONE,
        /** DATEV automatic account (AM/AV): DATEV splits the VAT from the gross amount. */
        AUTO,
        /** VAT account: the entry goes into the gross amount of its base entries. */
        TAX
    }

    private final String account;
    private boolean debit;
    private BigDecimal amount;
    private final Function function;
    private final String taxKey;
    private final BigDecimal taxRate;
    private final boolean personal;
    private final String text;

    // Result of the VAT folding
    private String bookingKey;
    private boolean folded;

    public DatevEntry(String account, boolean debit, BigDecimal amount, Function function, String taxKey, BigDecimal taxRate,
            boolean personal, String text) {
        this.account = account;
        this.debit = debit;
        this.amount = amount;
        this.function = (function != null) ? function : Function.NONE;
        this.taxKey = taxKey;
        this.taxRate = taxRate;
        this.personal = personal;
        this.text = text;
        if (amount != null && amount.signum() < 0) {
            this.debit = !debit;
            this.amount = amount.negate();
        }
    }

    public static DatevEntry of(String account, boolean debit, String amount) {
        return new DatevEntry(account, debit, new BigDecimal(amount), Function.NONE, null, null, false, null);
    }

    public String getAccount() { return account; }
    public boolean isDebit() { return debit; }
    public BigDecimal getAmount() { return amount; }
    void setAmount(BigDecimal amount) { this.amount = amount; }
    public Function getFunction() { return function; }
    public boolean isTax() { return function == Function.TAX; }
    public boolean isAuto() { return function == Function.AUTO; }
    public String getTaxKey() { return taxKey; }
    public BigDecimal getTaxRate() { return taxRate; }
    public boolean isPersonal() { return personal; }
    public String getText() { return text; }

    /** The BU key that the booking row gets for this entry (after the folding). */
    public String getBookingKey() { return bookingKey; }
    void setBookingKey(String bookingKey) { this.bookingKey = bookingKey; }
    public boolean isFolded() { return folded; }
    void setFolded(boolean folded) { this.folded = folded; }

    /** True if the row of this entry needs the Gegenkonto position (the BU key and the automatic act on the Gegenkonto). */
    boolean isKeyed() {
        return bookingKey != null || (isAuto() && folded);
    }

    @Override
    public String toString() {
        return account + (debit ? " S " : " H ") + amount + (function != Function.NONE ? " " + function : "") + (bookingKey != null ? " BU " + bookingKey : "");
    }
}
