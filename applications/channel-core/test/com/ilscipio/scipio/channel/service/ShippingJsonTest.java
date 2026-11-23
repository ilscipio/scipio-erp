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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;

/** R1L: the shipping rates of channelProductData are a JSON list of the rows of facility/shipping_rate list. */
public class ShippingJsonTest {

    private static Map<String, Object> row(String country, String method, String amount, String freeFrom) {
        Map<String, Object> m = new LinkedHashMap<>();
        m.put("country", country);
        m.put("shipmentMethodTypeId", method);
        m.put("amount", new BigDecimal(amount));
        m.put("freeFrom", freeFrom == null ? null : new BigDecimal(freeFrom));
        return m;
    }

    @Test
    public void rowsBecomeJsonWithCurrencyAndFreeFrom() {
        Map<String, Object> rates = new LinkedHashMap<>();
        rates.put("currencyUomId", "EUR");
        rates.put("rates", List.of(row("DE", "STANDARD", "4.90", "50.00"), row("DE", "EXPRESS", "9.90", null)));
        assertEquals("[{\"country\":\"DE\",\"method\":\"STANDARD\",\"amount\":4.90,\"currency\":\"EUR\",\"freeFrom\":50.00},"
                + "{\"country\":\"DE\",\"method\":\"EXPRESS\",\"amount\":9.90,\"currency\":\"EUR\",\"freeFrom\":null}]",
                ChannelServiceImpl.shippingJson(rates));
    }

    @Test
    public void withShippingDefaultsToYAndOnlyNSkips() {
        assertTrue(ChannelServiceImpl.withShipping(new LinkedHashMap<>()));
        assertTrue(ChannelServiceImpl.withShipping(Map.of("withShipping", "Y")));
        assertTrue(ChannelServiceImpl.withShipping(Map.of("withShipping", "")));
        assertFalse(ChannelServiceImpl.withShipping(Map.of("withShipping", "N")));
        assertFalse(ChannelServiceImpl.withShipping(Map.of("withShipping", "n")));
    }

    @Test
    public void noRateGivesNoJson() {
        Map<String, Object> rates = new LinkedHashMap<>();
        rates.put("rates", List.of());
        assertNull(ChannelServiceImpl.shippingJson(rates));
        assertNull(ChannelServiceImpl.shippingJson(null));
    }
}
