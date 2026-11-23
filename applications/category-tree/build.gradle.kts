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
/*
 * Scipio Commerce - Category Tree Component (CATTREE)
 *
 * The default product category tree of every store (3269 categories, 4 levels, IDs CAT-xxxx) as seed data.
 * Data only. Open core: this component never depends on scipio-ai code.
 */

plugins {
    id("scipio-component")
}

scipioComponent {
    componentName.set("category-tree")
    globalName.set("category-tree")
}

dependencies {
    api(project(":framework:base"))
    api(project(":framework:entity"))
    api(project(":applications:product"))

    // Testing
    testImplementation(libs.bundles.testing)
}
