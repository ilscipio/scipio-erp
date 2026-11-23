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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;

/** The JSON check of channelSaveProductData: a bad object is refused cleanly, a good one is stored normalized. */
public class SaveProductDataJsonTest {

    @Test
    void aTruncatedObjectIsRefusedWithAClearMessage() {
        IllegalArgumentException e = assertThrows(IllegalArgumentException.class,
                () -> ChannelServiceImpl.normalizedJson("attributesJson", "{\"color\":\"red\""));
        assertEquals(true, e.getMessage().startsWith("Bad JSON object in attributesJson"));
        assertThrows(IllegalArgumentException.class, () -> ChannelServiceImpl.normalizedJson("guessedJson", "not json"));
    }

    @Test
    void aGoodObjectIsStoredNormalizedAndEmptyClears() {
        assertEquals("{\"color\":\"red\"}", ChannelServiceImpl.normalizedJson("attributesJson", "  { \"color\" : \"red\" }  "));
        assertEquals("{\"a\":\"b\"}", ChannelServiceImpl.normalizedJson("attributesJson", "{\"a\":\"b\"} junk"));
        assertEquals("", ChannelServiceImpl.normalizedJson("attributesJson", ""));
        assertNull(ChannelServiceImpl.normalizedJson("attributesJson", null));
    }
}
