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

import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import javax.servlet.http.HttpServletRequest;
import javax.servlet.http.HttpServletResponse;

import org.ofbiz.base.util.Debug;
import org.ofbiz.base.util.UtilCodec;
import org.ofbiz.base.util.UtilHttp;
import org.ofbiz.base.util.UtilValidate;
import org.ofbiz.content.content.ContentWorker;
import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.util.EntityQuery;
import org.ofbiz.service.LocalDispatcher;
import org.ofbiz.webapp.website.WebSiteWorker;

/**
 * SCIPIO: CORE: the storefront request {@code shopPage}: shows one content page of the web site by {@code contentId} or by {@code name} (the URL name, the
 * {@code Content.contentName}). The page is a {@code WebSiteContent} of the type {@code SHOP_PAGE} of the web site of the request. The text of the page is
 * the text for the locale of the buyer (the alternate locale content) and always goes through the core HTML sanitizer.
 */
public final class ShopPageEvents {

    private static final String MODULE = ShopPageEvents.class.getName();
    public static final String PAGE_TYPE = "SHOP_PAGE";

    private ShopPageEvents() {}

    /** Sets the request attributes {@code shopPageTitle} and {@code shopPageBody}; returns "error" with {@code shopPageNotFound} when there is no such page. */
    public static String showShopPage(HttpServletRequest request, HttpServletResponse response) {
        Delegator delegator = (Delegator) request.getAttribute("delegator");
        LocalDispatcher dispatcher = (LocalDispatcher) request.getAttribute("dispatcher");
        Locale locale = UtilHttp.getLocale(request);
        String webSiteId = WebSiteWorker.getWebSiteId(request);
        String contentId = param(request, "contentId");
        String name = param(request, "name");
        try {
            GenericValue content = findPage(delegator, webSiteId, contentId, name);
            if (content == null) {
                request.setAttribute("shopPageNotFound", Boolean.TRUE);
                return "error";
            }
            Map<String, Object> ctx = new HashMap<>();
            ctx.put("locale", locale);
            ctx.put("request", request);
            String body = ContentWorker.renderContentAsText(dispatcher, delegator, content.getString("contentId"), ctx, locale, "text/html", true);
            request.setAttribute("shopPageContentId", content.getString("contentId"));
            request.setAttribute("shopPageTitle", title(delegator, content, locale));
            request.setAttribute("shopPageBody", sanitize(body));
            return "success";
        } catch (Exception e) {
            Debug.logError(e, "Could not show the shop page " + (contentId != null ? contentId : name), MODULE);
            request.setAttribute("shopPageNotFound", Boolean.TRUE);
            return "error";
        }
    }

    /** The core safe HTML path: the page body is sanitized with the "html" policy of the core, even when the caller has done it. */
    static String sanitize(String html) {
        return html == null ? "" : UtilCodec.sanitize(html, "html");
    }

    private static String param(HttpServletRequest request, String key) {
        String v = request.getParameter(key);
        return v == null || v.trim().isEmpty() ? null : v.trim();
    }

    /** The content of the page: a current WebSiteContent of the type SHOP_PAGE of the web site, by contentId, else by the Content.contentName. */
    static GenericValue findPage(Delegator delegator, String webSiteId, String contentId, String name) throws GenericEntityException {
        if (UtilValidate.isEmpty(webSiteId) || (contentId == null && name == null)) return null;
        List<GenericValue> links = EntityQuery.use(delegator).from("WebSiteContent")
                .where("webSiteId", webSiteId, "webSiteContentTypeId", PAGE_TYPE).filterByDate().cache().queryList();
        for (GenericValue link : links) {
            GenericValue content = EntityQuery.use(delegator).from("Content").where("contentId", link.getString("contentId")).cache().queryOne();
            if (content == null) continue;
            String contentName = content.getString("contentName");
            if (contentName != null && contentName.startsWith(DELETED_PREFIX)) continue; // a deleted page of the desk has no page
            if (contentId != null ? contentId.equals(content.getString("contentId")) : name.equalsIgnoreCase(nameOf(contentName))) {
                return content;
            }
        }
        return null;
    }

    /** The desk marks a page name as "st-page menu=Y sort=N <name>": the URL name is the last word of the content name. */
    static String nameOf(String contentName) {
        if (contentName == null) return "";
        String t = contentName.trim();
        int i = t.lastIndexOf(' ');
        return i < 0 ? t : t.substring(i + 1);
    }

    private static final String DELETED_PREFIX = "st-page-deleted";

    private static String title(Delegator delegator, GenericValue content, Locale locale) throws GenericEntityException {
        String t = content.getString("description");
        return t == null || t.isEmpty() ? content.getString("contentName") : t;
    }
}
