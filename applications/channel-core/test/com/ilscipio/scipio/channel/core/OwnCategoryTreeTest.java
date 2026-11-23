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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Test;

/** The search of the own category tree (CATTREE). */
public class OwnCategoryTreeTest {

    private static OwnCategoryTree tree() {
        return new OwnCategoryTree()
                .add("CAT-6", "Home & Garden", null)
                .add("CAT-60", "Garden", "CAT-6")
                .add("CAT-61", "Garden Tools", "CAT-60")
                .add("CAT-62", "Shovels", "CAT-61")
                .add("CAT-63", "Other", "CAT-61")
                .add("CAT-12", "Sports", null)
                .add("CAT-120", "Shoes", "CAT-12")
                .add("CAT-121", "Other", "CAT-12");
    }

    @Test
    public void qualityIsOneWhenTheNameHasEveryWord() {
        OwnCategoryTree t = tree();
        assertEquals(1.0, t.search("garden tools", 5).get(0).quality, 0.001);
        OwnCategoryTree.Match weak = null;
        for (OwnCategoryTree.Match m : t.search("garden shovels", 5)) {
            if (m.id.equals("CAT-62")) {
                weak = m;
            }
        }
        assertEquals(0.67, weak.quality, 0.001, "shovels in the name, garden only in a parent");
    }

    @Test
    public void getByIdGivesNamePathAndLeaf() {
        OwnCategoryTree t = tree();
        assertEquals("Shovels", t.name("CAT-62"));
        assertEquals("Home & Garden > Garden > Garden Tools > Shovels", t.path("CAT-62"));
        assertTrue(t.isLeaf("CAT-62"));
        assertFalse(t.isLeaf("CAT-61"));
        assertEquals(null, t.name("CAT-999"));
    }

    @Test
    void aWordOfTheNameBeatsAWordOfAParent() {
        List<OwnCategoryTree.Match> m = tree().search("garden shovel", 5);
        assertEquals("CAT-62", m.get(0).id);
        assertEquals("Home & Garden > Garden > Garden Tools > Shovels", m.get(0).path);
        assertTrue(m.get(0).leaf);
        assertEquals(4, m.get(0).level);
    }

    @Test
    void aPluralMatchesTheSingularAndEveryWordMustMatch() {
        assertEquals("CAT-62", tree().search("shovels", 3).get(0).id);
        assertEquals("CAT-120", tree().search("shoe", 3).get(0).id);
        assertTrue(tree().search("shovel shoes", 3).isEmpty());
        assertTrue(tree().search("  ", 3).isEmpty());
    }

    @Test
    void theNameOtherNeedsTheParentWordAndTheLimitHolds() {
        List<OwnCategoryTree.Match> m = tree().search("sports other", 5);
        assertEquals(1, m.size());
        assertEquals("CAT-121", m.get(0).id);
        assertEquals(2, tree().search("garden", 2).size());
    }

    @Test
    void leafAndKnownIds() {
        OwnCategoryTree t = tree();
        assertTrue(t.contains("CAT-61"));
        assertFalse(t.contains("CAT-999"));
        assertFalse(t.isLeaf("CAT-61"));
        assertEquals(8, t.size());
    }
}
