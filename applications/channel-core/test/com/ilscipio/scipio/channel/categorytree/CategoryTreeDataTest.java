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
package com.ilscipio.scipio.channel.categorytree;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Set;

import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;

/** The seed file of the default category tree: whole, one parent for each category, four levels, no empty or German-only names. */
public class CategoryTreeDataTest {

    private static final Map<String, String> NAME = new HashMap<>();
    private static final Map<String, String> PARENT = new HashMap<>();
    private static final Set<String> ROOTS = new HashSet<>();
    private static int categoryRows;

    @BeforeAll
    static void load() throws Exception {
        Path file = null;
        for (String p : new String[] {"../category-tree/data/CategoryTreeSeedData.xml", "data/CategoryTreeSeedData.xml", "applications/category-tree/data/CategoryTreeSeedData.xml"}) {
            if (Files.exists(Path.of(p))) {
                file = Path.of(p);
            }
        }
        assertTrue(file != null, "seed file not found");
        Document doc = DocumentBuilderFactory.newInstance().newDocumentBuilder().parse(file.toFile());
        NodeList cats = doc.getElementsByTagName("ProductCategory");
        categoryRows = cats.getLength();
        for (int i = 0; i < cats.getLength(); i++) {
            Element e = (Element) cats.item(i);
            NAME.put(e.getAttribute("productCategoryId"), e.getAttribute("description"));
        }
        NodeList rolls = doc.getElementsByTagName("ProductCategoryRollup");
        for (int i = 0; i < rolls.getLength(); i++) {
            Element e = (Element) rolls.item(i);
            assertEquals(null, PARENT.put(e.getAttribute("productCategoryId"), e.getAttribute("parentProductCategoryId")), "two parents");
        }
        NodeList roots = doc.getElementsByTagName("ProdCatalogCategory");
        for (int i = 0; i < roots.getLength(); i++) {
            Element e = (Element) roots.item(i);
            assertEquals("CAT_TREE", e.getAttribute("prodCatalogId"));
            ROOTS.add(e.getAttribute("productCategoryId"));
        }
    }

    @Test
    void theTreeIsWholeAndTheIdsAreUnique() {
        assertEquals(categoryRows, NAME.size(), "a category id twice");
        assertEquals(3269, NAME.size());
        assertEquals(17, ROOTS.size());
        assertEquals(NAME.size() - ROOTS.size(), PARENT.size());
        for (String id : NAME.keySet()) {
            assertTrue(id.matches("CAT-\\d+"), id);
        }
    }

    @Test
    void everyCategoryReachesARootInAtMostFourLevels() {
        for (String id : NAME.keySet()) {
            int depth = 1;
            String at = id;
            while (PARENT.containsKey(at)) {
                at = PARENT.get(at);
                assertTrue(NAME.containsKey(at), "unknown parent " + at);
                depth++;
                assertTrue(depth <= 4, "more than four levels at " + id);
            }
            assertTrue(ROOTS.contains(at), id + " ends at " + at + ", not a root");
        }
    }

    @Test
    void everyNameIsFilledAndNotGermanOrDoubleEscaped() {
        for (Map.Entry<String, String> e : NAME.entrySet()) {
            assertFalse(e.getValue().trim().isEmpty(), "empty name " + e.getKey());
            assertFalse(e.getValue().matches(".*[\u00e4\u00f6\u00fc\u00df].*"), "German word " + e.getKey() + " " + e.getValue());
            assertFalse(e.getValue().contains("&amp;"), "double escape " + e.getKey());
            assertTrue(e.getValue().length() <= 100, "name too long " + e.getKey());
        }
    }

    @Test
    void siblingsHaveDifferentNames() {
        Set<String> seen = new HashSet<>();
        for (Map.Entry<String, String> e : PARENT.entrySet()) {
            assertTrue(seen.add(e.getValue() + "|" + NAME.get(e.getKey())), "two children of " + e.getValue() + " named " + NAME.get(e.getKey()));
        }
    }

    @Test
    void theGermanFileNamesEveryCategory() throws Exception {
        Path file = null;
        for (String p : new String[] {"../category-tree/data/CategoryTreeDeSeedData.xml", "data/CategoryTreeDeSeedData.xml", "applications/category-tree/data/CategoryTreeDeSeedData.xml"}) {
            if (Files.exists(Path.of(p))) {
                file = Path.of(p);
            }
        }
        assertTrue(file != null, "German seed file not found");
        Document doc = DocumentBuilderFactory.newInstance().newDocumentBuilder().parse(file.toFile());
        Set<String> named = new HashSet<>();
        NodeList rows = doc.getElementsByTagName("ProductCategoryContent");
        for (int i = 0; i < rows.getLength(); i++) {
            Element e = (Element) rows.item(i);
            assertEquals("CATEGORY_NAME", e.getAttribute("prodCatContentTypeId"));
            named.add(e.getAttribute("productCategoryId"));
        }
        assertEquals(NAME.keySet(), named);
        Map<String, String> text = new HashMap<>();
        NodeList texts = doc.getElementsByTagName("ElectronicText");
        for (int i = 0; i < texts.getLength(); i++) {
            Element e = (Element) texts.item(i);
            text.put(e.getAttribute("dataResourceId"), e.getAttribute("textData"));
        }
        for (String id : NAME.keySet()) {
            String n = id.substring(4);
            assertEquals(NAME.get(id), text.get("CATN-" + n + "-EN"), "English text of " + id);
            assertFalse(String.valueOf(text.get("CATN-" + n + "-DE")).trim().isEmpty(), "German text of " + id);
        }
    }
}
