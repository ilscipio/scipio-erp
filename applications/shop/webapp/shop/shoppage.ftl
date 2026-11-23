<#--
Scipio Commerce
Copyright (C) Ilscipio GmbH

This file is part of Scipio Commerce. Scipio Commerce is free software: you
can redistribute it and modify it under the terms of the GNU Affero General
Public License, version 3, as published by the Free Software Foundation.
Scipio Commerce is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License
for more details. You should have received a copy of the license with this
work (file LICENSE). If not, see <https://www.gnu.org/licenses/agpl-3.0.html>.
A commercial license is available from Ilscipio GmbH.

SPDX-License-Identifier: AGPL-3.0-only
-->
<#--
SCIPIO: CORE: one content page of the store (request shopPage). The body is sanitized in ShopPageEvents with the core HTML policy.
-->
<#if (requestAttributes.shopPageBody)??>
  <article class="shop-page" data-content-id="${escapeVal(requestAttributes.shopPageContentId!"", "html")}">
    <#if (requestAttributes.shopPageTitle)?has_content><h1 class="shop-page-title">${escapeVal(requestAttributes.shopPageTitle, "html")}</h1></#if>
    <div class="shop-page-body">${wrapAsRaw(requestAttributes.shopPageBody, 'htmlmarkup')}</div>
  </article>
</#if>
