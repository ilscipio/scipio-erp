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
package com.ilscipio.scipio.shop.misc;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

/** BE-4 (R-13): the URL name of a page of the desk is the last word of the content name. */
public class ShopPageNameTest {

    @Test
    public void theUrlNameIsTheLastWordOfTheContentName() {
        assertEquals("about", ShopPageEvents.nameOf("st-page menu=Y sort=3 about"));
        assertEquals("about", ShopPageEvents.nameOf("about"));
        assertEquals("", ShopPageEvents.nameOf(null));
    }
}
