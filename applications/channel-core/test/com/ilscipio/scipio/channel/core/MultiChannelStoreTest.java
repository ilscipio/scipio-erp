/*
 * Scipio Commerce
 * Copyright (C) Ilscipio GmbH
 *
 * This file is part of Scipio Commerce. Scipio Commerce is free software: you
 * can redistribute it and modify it under the terms of the GNU Affero General
 * Public License, version 3, as published by the Free Software Foundation.
 * A commercial license is available from Ilscipio GmbH.
 *
 * SPDX-License-Identifier: AGPL-3.0-only
 */
package com.ilscipio.scipio.channel.core;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Arrays;
import java.util.List;

import org.junit.jupiter.api.Test;

/** MCH: many channels share one product store; one account belongs to one channel. */
public class MultiChannelStoreTest {

    private static ChannelSetting setting(String connector, String market, String account) {
        return new ChannelSetting(connector, market, "STORE", account, "USD", false, "X_CHANNEL", null,
                ChannelSetting.RetentionFrom.PLACED, true);
    }

    @Test
    void twoMarketplacesShareOneProductStore() {
        ChannelSetting ebay = setting("ebay", "us", "ACC_EBAY");
        List<ChannelSetting> existing = Arrays.asList(ebay);
        assertNull(ChannelSetting.conflict(setting("etsy", "us", "ACC_ETSY"), existing));
        assertNull(ChannelSetting.conflict(setting("pinterest", "us", "ACC_PIN"), existing));
    }

    @Test
    void sameChannelCanBeSavedAgain() {
        assertNull(ChannelSetting.conflict(setting("ebay", "us", "ACC_EBAY"), Arrays.asList(setting("ebay", "us", "ACC_EBAY"))));
    }

    @Test
    void secondChannelWithTheSameAccountIsRefused() {
        String err = ChannelSetting.conflict(setting("ebay", "de", "ACC_EBAY"), Arrays.asList(setting("ebay", "us", "ACC_EBAY")));
        assertNotNull(err);
        assertTrue(err.contains("ebay-us"));
    }
}
