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
 * One row of a DATEV Buchungsstapel: amount, Soll/Haben of the Konto, Konto, Gegenkonto, BU key. The exporter adds
 * the document fields.
 */
public class DatevBooking {

    private final BigDecimal amount;
    private final boolean debit;
    private final String account;
    private final String contraAccount;
    private final String bookingKey;

    // Document fields
    private String documentDate; // TTMM
    private String documentField1;
    private String documentField2;
    private String text;
    private String transactionId;
    private String euVatId;
    private String serviceDate; // TTMMJJJJ
    private String currency;

    public DatevBooking(BigDecimal amount, boolean debit, String account, String contraAccount, String bookingKey) {
        this.amount = amount;
        this.debit = debit;
        this.account = account;
        this.contraAccount = contraAccount;
        this.bookingKey = bookingKey;
    }

    public BigDecimal getAmount() { return amount; }
    /** True = Soll ("S") for the Konto. */
    public boolean isDebit() { return debit; }
    public String getAccount() { return account; }
    public String getContraAccount() { return contraAccount; }
    public String getBookingKey() { return bookingKey; }

    public String getDocumentDate() { return documentDate; }
    public void setDocumentDate(String documentDate) { this.documentDate = documentDate; }
    public String getDocumentField1() { return documentField1; }
    public void setDocumentField1(String documentField1) { this.documentField1 = documentField1; }
    public String getDocumentField2() { return documentField2; }
    public void setDocumentField2(String documentField2) { this.documentField2 = documentField2; }
    public String getText() { return text; }
    public void setText(String text) { this.text = text; }
    public String getTransactionId() { return transactionId; }
    public void setTransactionId(String transactionId) { this.transactionId = transactionId; }
    public String getEuVatId() { return euVatId; }
    public void setEuVatId(String euVatId) { this.euVatId = euVatId; }
    public String getServiceDate() { return serviceDate; }
    public void setServiceDate(String serviceDate) { this.serviceDate = serviceDate; }
    public String getCurrency() { return currency; }
    public void setCurrency(String currency) { this.currency = currency; }

    @Override
    public String toString() {
        return amount + (debit ? " S " : " H ") + account + " / " + contraAccount + (bookingKey != null ? " BU " + bookingKey : "");
    }
}
