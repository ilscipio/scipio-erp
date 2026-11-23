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
package com.ilscipio.scipio.channel.core;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.time.Instant;
import java.util.List;

import org.junit.jupiter.api.Test;

/** R1M: SHIPPING_CHANGED has the store in its payload and a unique key for each write. */
public class ShippingChangedEventTest {
    @Test
    public void eachWriteGivesOneEventWithTheStore() {
        EventOutbox outbox = new EventOutbox(new MemoryOutboxStore(), new MutableClock(Instant.parse("2026-11-09T10:00:00Z")));
        assertEquals(1, OutboxEvents.shippingChanged(outbox, "STORE1"));
        assertEquals(1, OutboxEvents.shippingChanged(outbox, "STORE1"));
        List<OutboxEvent> events = outbox.claim("t", 10, EventOutbox.DEFAULT_LEASE, null);
        assertEquals(2, events.size());
        for (OutboxEvent e : events) {
            assertEquals(OutboxEvents.SHIPPING_CHANGED, e.eventType);
            assertTrue(e.payloadJson.contains("\"productStoreId\":\"STORE1\""), e.payloadJson);
        }
    }

    @Test
    public void noStoreWritesNothing() {
        EventOutbox outbox = new EventOutbox(new MemoryOutboxStore(), new MutableClock(Instant.parse("2026-11-09T10:00:00Z")));
        assertEquals(0, OutboxEvents.shippingChanged(outbox, null));
        assertEquals(0, OutboxEvents.shippingChanged(outbox, ""));
    }
}
