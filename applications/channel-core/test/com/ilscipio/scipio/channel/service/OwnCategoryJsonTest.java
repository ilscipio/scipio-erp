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
package com.ilscipio.scipio.channel.service;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

/** R1C review: the category JSON of category_search stays valid JSON for any name. */
public class OwnCategoryJsonTest {

    @Test
    public void jsonTextEscapesQuotesBackslashesAndControlCharacters() {
        assertEquals("\"Home & Garden\"", ChannelServiceImpl.jsonText("Home & Garden"));
        assertEquals("\"a\\\"b\\\\c\"", ChannelServiceImpl.jsonText("a\"b\\c"));
        assertEquals("\"line\\nnext\\ttab\\u0001\"", ChannelServiceImpl.jsonText("line\nnext\ttab\u0001"));
    }
}
