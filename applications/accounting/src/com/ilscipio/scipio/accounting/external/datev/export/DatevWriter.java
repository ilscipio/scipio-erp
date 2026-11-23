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
import java.math.BigDecimal;
import java.math.RoundingMode;
import java.nio.ByteBuffer;
import java.nio.CharBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.Charset;
import java.nio.charset.CharsetEncoder;
import java.nio.charset.CodingErrorAction;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.List;

/**
 * Writes one DATEV-Format file (EXTF, header version 700): the header line, the column line and the data rows.
 * Windows-1252, CR/LF, ";" between fields, text in quotes (quotes doubled), decimal comma.
 */
public class DatevWriter {

    /** DATEV reads ANSI (Windows-1252) files without a BOM in every product. */
    public static final Charset CHARSET = Charset.forName("windows-1252");
    public static final String LINE_END = "\r\n";

    private static final DateTimeFormatter CREATED = DateTimeFormatter.ofPattern("yyyyMMddHHmmssSSS");
    private static final DateTimeFormatter YMD = DateTimeFormatter.ofPattern("yyyyMMdd");

    /** Header values of a file. */
    public static class Header {
        public String consultantNumber;
        public String clientNumber;
        public LocalDate fiscalYearStart;
        public int accountLength = 4;
        public LocalDate fromDate;
        public LocalDate thruDate;
        public String batchName;
        public String dictationCode;
        public boolean lockBookings;
        public String currency = "EUR";
        public String chartCode;
        public String exportedBy;
        public LocalDateTime created = LocalDateTime.now();
    }

    private final DatevFormat format;
    private final StringBuilder out = new StringBuilder();
    private int rowCount;

    public DatevWriter(DatevFormat format, Header header) {
        this.format = format;
        writeHeader(header);
        List<String> names = new ArrayList<>();
        for (int i = 0; i < format.getColumnCount(); i++) {
            names.add(format.getColumn(i));
        }
        out.append(String.join(";", names)).append(LINE_END);
    }

    private void writeHeader(Header h) {
        boolean bookings = format == DatevFormat.BOOKINGS;
        List<String> f = new ArrayList<>(31);
        f.add(quote("EXTF"));                                            // 1 Kennzeichen
        f.add(String.valueOf(DatevFormat.HEADER_VERSION));                // 2 Versionsnummer
        f.add(String.valueOf(format.getCategory()));                      // 3 Formatkategorie
        f.add(quote(format.getFormatName()));                             // 4 Formatname
        f.add(String.valueOf(format.getFormatVersion()));                 // 5 Formatversion
        f.add(CREATED.format(h.created));                                 // 6 Erzeugt am
        f.add("");                                                        // 7 Importiert
        f.add(quote("SC"));                                               // 8 Herkunft
        f.add(quote(word(h.exportedBy, 25)));                             // 9 Exportiert von
        f.add(quote(""));                                                 // 10 Importiert von
        f.add(digits(h.consultantNumber));                                // 11 Beraternummer
        f.add(digits(h.clientNumber));                                    // 12 Mandantennummer
        f.add(h.fiscalYearStart != null ? YMD.format(h.fiscalYearStart) : ""); // 13 WJ-Beginn
        f.add(String.valueOf(h.accountLength));                           // 14 Sachkontenlänge
        f.add(bookings && h.fromDate != null ? YMD.format(h.fromDate) : ""); // 15 Datum von
        f.add(bookings && h.thruDate != null ? YMD.format(h.thruDate) : ""); // 16 Datum bis
        f.add(quote(bookings ? batchName(h.batchName) : ""));             // 17 Bezeichnung
        f.add(quote(bookings ? dictation(h.dictationCode) : ""));         // 18 Diktatkürzel
        f.add(bookings ? "1" : "");                                       // 19 Buchungstyp: Finanzbuchführung
        f.add(bookings ? "0" : "");                                       // 20 Rechnungslegungszweck: unabhängig
        f.add(bookings ? (h.lockBookings ? "1" : "0") : "");              // 21 Festschreibung
        f.add(quote(bookings ? h.currency : ""));                         // 22 WKZ
        f.add("");                                                        // 23 reserviert
        f.add(quote(""));                                                 // 24 Derivatskennzeichen
        f.add("");                                                        // 25 reserviert
        f.add("");                                                        // 26 reserviert
        f.add(quote(h.chartCode != null && h.chartCode.matches("(\\d{2}){1,2}") ? h.chartCode : "")); // 27 Sachkontenrahmen
        f.add("");                                                        // 28 ID der Branchenlösung
        f.add("");                                                        // 29 reserviert
        f.add(quote(""));                                                 // 30 reserviert
        f.add(quote(""));                                                 // 31 Anwendungsinformation
        out.append(String.join(";", f)).append(LINE_END);
    }

    /** Writes one data row; values by column index, null = empty. */
    public void writeRow(String[] values) {
        if (values.length != format.getColumnCount()) {
            throw new IllegalArgumentException("Row has " + values.length + " fields, " + format.getFormatName() + " needs " + format.getColumnCount());
        }
        List<String> f = new ArrayList<>(values.length);
        for (int i = 0; i < values.length; i++) {
            String v = values[i] != null ? values[i] : "";
            f.add(format.isText(i) ? quote(v) : v);
        }
        out.append(String.join(";", f)).append(LINE_END);
        rowCount++;
    }

    public String[] newRow() {
        return new String[format.getColumnCount()];
    }

    public DatevFormat getFormat() { return format; }
    public int getRowCount() { return rowCount; }

    public String getText() {
        return out.toString();
    }

    /** The file in Windows-1252; a character outside the code page becomes "_". */
    public byte[] toBytes() {
        CharsetEncoder encoder = CHARSET.newEncoder().onMalformedInput(CodingErrorAction.REPLACE)
                .onUnmappableCharacter(CodingErrorAction.REPLACE).replaceWith(new byte[] {'_'});
        try {
            ByteBuffer buffer = encoder.encode(CharBuffer.wrap(out));
            byte[] bytes = new byte[buffer.remaining()];
            buffer.get(bytes);
            return bytes;
        } catch (CharacterCodingException e) {
            throw new IllegalStateException(e);
        }
    }

    public String getFileName(String suffix) {
        return format.getFilePrefix() + (suffix != null && !suffix.isEmpty() ? "_" + suffix : "") + ".csv";
    }

    // Field helpers

    /** Text in quotes; quotes doubled; line breaks, tabs and other control characters become a space. */
    public static String quote(String value) {
        String v = value != null ? value : "";
        v = v.replaceAll("[\\p{Cntrl}]", " ");
        return "\"" + v.replace("\"", "\"\"") + "\"";
    }

    /** Amount with decimal comma, two decimals, no sign, no thousands separator. */
    public static String amount(BigDecimal value) {
        if (value == null) {
            return "";
        }
        return value.abs().setScale(2, RoundingMode.HALF_UP).toPlainString().replace('.', ',');
    }

    /** Text cut to a maximum length. */
    public static String cut(String value, int max) {
        if (value == null) {
            return "";
        }
        String v = value.replaceAll("[\\p{Cntrl}]", " ").trim();
        return v.length() > max ? v.substring(0, max) : v;
    }

    /** Belegfeld 1: digits, letters and $ & % * + - / only, max 36. */
    public static String documentField(String value, int max) {
        if (value == null) {
            return "";
        }
        String v = value.replaceAll("[^A-Za-z0-9$&%*+\\-/]", "");
        return v.length() > max ? v.substring(v.length() - max) : v;
    }

    private static String digits(String value) {
        return value != null ? value.replaceAll("\\D", "") : "";
    }

    private static String word(String value, int max) {
        if (value == null) {
            return "";
        }
        String v = value.replaceAll("[^A-Za-z0-9_]", "");
        return v.length() > max ? v.substring(0, max) : v;
    }

    private static String batchName(String value) {
        String v = value != null ? value.replaceAll("[^A-Za-z0-9_.\\-/ ]", "") : "";
        return v.length() > 30 ? v.substring(0, 30) : v;
    }

    private static String dictation(String value) {
        if (value == null) {
            return "";
        }
        String v = value.toUpperCase().replaceAll("[^A-Z]", "");
        return v.length() >= 4 ? v.substring(0, 4) : v.length() >= 2 ? v.substring(0, 2) : "";
    }
}
