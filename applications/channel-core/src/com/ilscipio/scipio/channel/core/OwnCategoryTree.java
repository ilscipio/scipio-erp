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

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

/**
 * The own category tree (IDs CAT-xxxx, component category-tree) in memory: finds a category by words and gives its path.
 * A match counts words of the name of the category (3 points each) and words of its parents (1 point each). A category
 * must match every word, in its name or its path. A leaf wins over a node with the same score.
 */
public final class OwnCategoryTree {

    /** One category of a search: the ID, the path from the root and the level (1 is a root). */
    public static final class Match {
        public final String id;
        public final String name;
        public final String path;
        public final int level;
        public final boolean leaf;
        /**
         * How well the words fit, 0 to 1: 1 when each word is in the name of the category, less for each word that only a parent
         * category has (R1C: the desk takes a match of the draft AI words only above a threshold).
         */
        public final double quality;
        final int score;

        Match(String id, String name, String path, int level, boolean leaf, int score, double quality) {
            this.id = id;
            this.name = name;
            this.path = path;
            this.level = level;
            this.leaf = leaf;
            this.score = score;
            this.quality = quality;
        }

        public Map<String, Object> toMap() {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("id", id);
            m.put("path", path);
            m.put("leaf", leaf);
            m.put("quality", quality);
            return m;
        }
    }

    private final Map<String, String> name = new HashMap<>();
    private final Map<String, String> parent = new HashMap<>();
    private final Set<String> hasChild = new HashSet<>();
    private final List<String> ids = new ArrayList<>();
    private final Map<String, Set<String>> nameWords = new HashMap<>();

    /** Adds one category; parentId is null for a root. */
    public OwnCategoryTree add(String id, String categoryName, String parentId) {
        if (name.put(id, categoryName == null ? "" : categoryName) == null) {
            ids.add(id);
        }
        if (parentId != null) {
            parent.put(id, parentId);
            hasChild.add(parentId);
        }
        nameWords.put(id, words(categoryName));
        return this;
    }

    public boolean contains(String id) {
        return name.containsKey(id);
    }

    /** The name of the category, or null when the tree does not have it. */
    public String name(String id) {
        return name.get(id);
    }

    public boolean isLeaf(String id) {
        return !hasChild.contains(id);
    }

    public int size() {
        return name.size();
    }

    /** The path "Root > Child > Leaf"; stops after 8 steps (a loop in bad data). */
    public String path(String id) {
        StringBuilder b = new StringBuilder();
        String at = id;
        for (int i = 0; at != null && name.containsKey(at) && i < 8; i++) {
            b.insert(0, name.get(at) + (b.length() == 0 ? "" : " > "));
            at = parent.get(at);
        }
        return b.toString();
    }

    private int level(String id) {
        int n = 1;
        for (String at = parent.get(id); at != null && n < 8; at = parent.get(at)) {
            n++;
        }
        return n;
    }

    /** The best matches for the words, best first; empty when no category matches every word. */
    public List<Match> search(String text, int limit) {
        Set<String> query = words(text);
        List<Match> found = new ArrayList<>();
        if (query.isEmpty()) {
            return found;
        }
        for (String id : ids) {
            int score = 0;
            boolean all = true;
            for (String w : query) {
                if (nameWords.get(id).contains(w)) {
                    score += 3;
                } else if (inParents(id, w)) {
                    score += 1;
                } else {
                    all = false;
                    break;
                }
            }
            if (all && score > 0) {
                boolean leaf = isLeaf(id);
                double quality = Math.round(100.0 * score / (3.0 * query.size())) / 100.0;
                found.add(new Match(id, name.get(id), path(id), level(id), leaf, score * 2 + (leaf ? 1 : 0), quality));
            }
        }
        found.sort((a, b) -> a.score != b.score ? Integer.compare(b.score, a.score) : a.path.compareTo(b.path));
        return found.size() > limit ? new ArrayList<>(found.subList(0, limit)) : found;
    }

    private boolean inParents(String id, String word) {
        String at = parent.get(id);
        for (int i = 0; at != null && i < 8; i++, at = parent.get(at)) {
            if (nameWords.get(at) != null && nameWords.get(at).contains(word)) {
                return true;
            }
        }
        return false;
    }

    /** Lower-case words of a text, a plural "s" cut off (shoes and shoe match), words of one letter left out. */
    static Set<String> words(String text) {
        Set<String> out = new HashSet<>();
        if (text == null) {
            return out;
        }
        for (String w : text.toLowerCase(Locale.ROOT).split("[^\\p{L}\\p{N}]+")) {
            if (w.length() > 3 && w.endsWith("s") && !w.endsWith("ss")) {
                w = w.substring(0, w.length() - 1);
            }
            if (w.length() > 1) {
                out.add(w);
            }
        }
        return out;
    }
}
