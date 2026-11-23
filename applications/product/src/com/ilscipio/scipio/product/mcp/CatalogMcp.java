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
package com.ilscipio.scipio.product.mcp;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.ofbiz.entity.Delegator;
import org.ofbiz.entity.GenericEntityException;
import org.ofbiz.entity.GenericValue;
import org.ofbiz.entity.condition.EntityCondition;
import org.ofbiz.entity.condition.EntityFunction;
import org.ofbiz.entity.condition.EntityOperator;
import org.ofbiz.entity.util.EntityQuery;

import com.ilscipio.scipio.mcp.catalog.ResultConverter;
import com.ilscipio.scipio.mcp.def.McpParam;
import com.ilscipio.scipio.mcp.def.McpResource;
import com.ilscipio.scipio.mcp.def.McpServer;
import com.ilscipio.scipio.mcp.def.McpServiceTool;
import com.ilscipio.scipio.mcp.def.McpTool;
import com.ilscipio.scipio.mcp.def.McpTopic;
import com.ilscipio.scipio.mcp.protocol.JsonRpc;
import com.ilscipio.scipio.mcp.registry.McpCallContext;
import com.ilscipio.scipio.mcp.registry.McpToolException;
import com.ilscipio.scipio.mcp.tool.ImportDiff;

/**
 * SCIPIO: 4.0.0: MCP server profile for the product catalog webapp: products, categories, prices and inventory checks.
 */
@McpServer(name = "catalog", title = "Scipio Catalog", component = "product", webapps = {"catalog"},
        description = "Product catalog: products, categories, prices, catalogs, store setup and promotions.",
        featuredServices = {"createProduct", "updateProduct", "createProductPrice", "addProductToCategory",
                "calculateProductPrice", "getInventoryAvailableByFacility", "createProductCategory", "createProductAssoc"},
        entities = {"Product", "ProductCategory", "ProductCategoryMember", "ProductPrice", "ProductAssoc",
                "ProductFeature", "ProductStore", "InventoryItem"},
        serviceTools = {
            @McpServiceTool(service = "createProduct", topic = "product", name = "create",
                    description = "Create a product with type, name and description.", readOnly = false, destructive = "false", order = 40),
            @McpServiceTool(service = "updateProduct", topic = "product", name = "update",
                    description = "Update a product by id.", readOnly = false, destructive = "false", order = 41),
            @McpServiceTool(service = "markProductReviewed", topic = "product", name = "review_mark",
                    description = "The seller confirms (reviewed true) or withdraws (false) the AI values of a product; stored as attribute scipio.reviewed.",
                    readOnly = false, destructive = "false", order = 45),
            @McpServiceTool(service = "archiveProduct", topic = "product", name = "archive",
                    description = "End the sales of a product (the sales end date is now). The product and its orders stay; "
                            + "the desk then takes it off each sales channel.",
                    readOnly = false, destructive = "false", order = 46),
            @McpServiceTool(service = "deleteProductIfUnordered", topic = "product", name = "delete",
                    description = "Delete a product, and its variants, that no order names. A product with an order is refused: archive it.",
                    readOnly = false, destructive = "true", order = 47),
            @McpServiceTool(service = "createProductCategory", topic = "product", name = "category_create",
                    description = "Create a product category.", readOnly = false, destructive = "false", order = 42),
            @McpServiceTool(service = "safeAddProductToCategory", topic = "product", name = "category_assign",
                    description = "Add a product to a category.",
                    readOnly = false, destructive = "false", order = 43),
            @McpServiceTool(service = "addProductCategoryToCategory", topic = "product", name = "category_child_add",
                    description = "Add a category as a child of a parent category.",
                    readOnly = false, destructive = "false", order = 44),
            @McpServiceTool(service = "createProductAssoc", topic = "product", name = "assoc_set",
                    description = "Associate two products, e.g. cross-sell, upgrade, variant.",
                    readOnly = false, destructive = "false", order = 45),
            @McpServiceTool(service = "createProductFeature", topic = "product", name = "feature_create",
                    description = "Create a product feature.",
                    readOnly = false, destructive = "false", order = 46),
            @McpServiceTool(service = "applyFeatureToProduct", topic = "product", name = "feature_apply",
                    description = "Apply a product feature to a product.",
                    readOnly = false, destructive = "false", order = 47),
            @McpServiceTool(service = "quickAddVariant", topic = "product", name = "variant_add",
                    description = "Create a product variant from selected feature ids.",
                    readOnly = false, destructive = "false", order = 48),
            @McpServiceTool(service = "createGoodIdentification", topic = "product", name = "identification_set",
                    description = "Record a product identifier, e.g. SKU, UPC.",
                    readOnly = false, destructive = "false", order = 49),
            @McpServiceTool(service = "createSimpleTextContentForProduct", topic = "product", name = "content_set",
                    description = "Attach simple text content to a product.",
                    readOnly = false, destructive = "false", order = 50),
            @McpServiceTool(service = "createProdCatalog", topic = "product", name = "catalog_create",
                    description = "Create a product catalog.",
                    readOnly = false, destructive = "false", order = 51),
            @McpServiceTool(service = "addProductCategoryToProdCatalog", topic = "product", name = "catalog_category_add",
                    description = "Add a category to a catalog.",
                    readOnly = false, destructive = "false", order = 52),
            @McpServiceTool(service = "createProductStoreCatalog", topic = "store", name = "catalog_add",
                    description = "Link a catalog to a store.",
                    readOnly = false, destructive = "false", order = 53),
            @McpServiceTool(service = "createProductStoreShipMeth", topic = "store", name = "shipment_method_add",
                    description = "Add a shipment method to a store.",
                    readOnly = false, destructive = "false", order = 54),
            @McpServiceTool(service = "createProductStorePaymentSetting", topic = "store", name = "payment_setting_add",
                    description = "Add a payment method setting to a store.",
                    readOnly = false, destructive = "false", order = 55),
            @McpServiceTool(service = "createShipmentEstimate", topic = "store", name = "shipment_estimate_create",
                    description = "Create a shipping cost estimate rule for a store method.",
                    readOnly = false, destructive = "false", order = 56),
            @McpServiceTool(service = "createProductPromo", topic = "store", name = "promo_create",
                    description = "Create a store promotion.",
                    readOnly = false, destructive = "false", order = 57),
            @McpServiceTool(service = "createProductStorePromoAppl", topic = "store", name = "promo_apply",
                    description = "Apply a promotion to a store.",
                    readOnly = false, destructive = "false", order = 58),
            @McpServiceTool(service = "createProductPromoCode", topic = "store", name = "promo_code_create",
                    description = "Create a promo code for a promotion.",
                    readOnly = false, destructive = "false", order = 59),
            // SCIPIO: 4.0.0: R4-15 (J5-01): the store pause; the row ProductStorePause is the only state of the pause
            @McpServiceTool(service = "pauseProductStore", topic = "store", name = "pause",
                    description = "Pause the store: the storefront shows the note and takes no order, each sales channel gets quantity 0; open orders stay. outcome PAUSED or ALREADY_PAUSED.",
                    readOnly = false, destructive = "false", order = 59),
            @McpServiceTool(service = "resumeProductStore", topic = "store", name = "resume",
                    description = "End the pause of the store: the storefront and the sales channels open again. outcome RESUMED or NOT_PAUSED.",
                    readOnly = false, destructive = "false", order = 59),
            @McpServiceTool(service = "getProductStorePause", topic = "store", name = "pause_state",
                    description = "The pause of the store: paused (Y or N), since, back-on day and note.",
                    readOnly = true, order = 59),
            @McpServiceTool(service = "createProductFacility", topic = "product", name = "facility_set",
                    description = "Set facility inventory settings for a product.",
                    readOnly = false, destructive = "false", order = 60)
        },
        topics = {
            @McpTopic(name = "product", title = "Products", order = 10, featured = true,
                    description = "Products, categories and catalogs: find, create, update, price, assign."),
            @McpTopic(name = "store", title = "Store setup", order = 20,
                    description = "Store catalogs, shipping, payment settings and promotions.")
        })
public final class CatalogMcp {

    private CatalogMcp() {}

    @McpTool(topic = "product", name = "find", description = "Find products by id, type, name or category.", readOnly = true)
    public static Object findProducts(McpCallContext ctx,
            @McpParam(name = "productId", description = "Exact product id", required = false) String productId,
            @McpParam(name = "productTypeId", description = "e.g. FINISHED_GOOD", required = false) String productTypeId,
            @McpParam(name = "productName", description = "Product or internal name (partial match)", required = false) String productName,
            @McpParam(name = "categoryId", description = "Only products in this category", required = false) String categoryId,
            @McpParam(name = "limit", description = "Max rows to return", required = false) Integer limit,
            @McpParam(name = "excludeVariants", description = "true: leave out the variants of other products (isVariant Y)", required = false) Boolean excludeVariants) throws McpToolException {
        Delegator delegator = ctx.getDelegator();
        int max = ctx.limit(limit);
        try {
            Set<String> categoryProductIds = null;
            if (categoryId != null) {
                categoryProductIds = new LinkedHashSet<>();
                for (GenericValue member : EntityQuery.use(delegator).from("ProductCategoryMember")
                        .where("productCategoryId", categoryId).queryList()) {
                    categoryProductIds.add(member.getString("productId"));
                }
            }
            List<EntityCondition> conditions = new ArrayList<>();
            if (productId != null) conditions.add(EntityCondition.makeCondition("productId", productId));
            if (productTypeId != null) conditions.add(EntityCondition.makeCondition("productTypeId", productTypeId));
            if (Boolean.TRUE.equals(excludeVariants)) {
                conditions.add(EntityCondition.makeCondition(EntityOperator.OR,
                        EntityCondition.makeCondition("isVariant", EntityOperator.EQUALS, null),
                        EntityCondition.makeCondition("isVariant", EntityOperator.NOT_EQUAL, "Y")));
            }
            if (productName != null) {
                // case-insensitive: "candle" finds "Scented Jar Candle" (PostgreSQL LIKE is case-sensitive)
                String pattern = "%" + productName.toUpperCase(java.util.Locale.ROOT) + "%";
                conditions.add(EntityCondition.makeCondition(EntityOperator.OR,
                        EntityCondition.makeCondition(EntityFunction.UPPER_FIELD("productName"), EntityOperator.LIKE, pattern),
                        EntityCondition.makeCondition(EntityFunction.UPPER_FIELD("internalName"), EntityOperator.LIKE, pattern)));
            }
            List<Map<String, Object>> result = new ArrayList<>();
            for (GenericValue product : EntityQuery.use(delegator).from("Product").where(conditions).maxRows(max).queryList()) {
                if (categoryProductIds != null && !categoryProductIds.contains(product.getString("productId"))) continue;
                Map<String, Object> row = new LinkedHashMap<>();
                row.put("productId", product.getString("productId"));
                row.put("productTypeId", product.getString("productTypeId"));
                row.put("productName", product.getString("productName"));
                row.put("internalName", product.getString("internalName"));
                // short fields for lists (the app catalog, the assistant): the subtitle, the list image, whether a long text exists
                row.put("description", product.getString("description"));
                row.put("smallImageUrl", product.getString("smallImageUrl"));
                row.put("hasLongDescription", product.get("longDescription") != null);
                result.add(row);
                if (result.size() >= max) break;
            }
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Product search failed: " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "get", description = "Get product detail with price and inventory availability.", readOnly = true)
    public static Object getProduct(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "productStoreId", description = "Store id for pricing; defaults to the session store", required = false) String productStoreId,
            @McpParam(name = "facilityId", description = "Facility id to check available-to-promise", required = false) String facilityId) throws McpToolException {
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("product", ResultConverter.toJson(product));
            String storeId = productStoreId != null ? productStoreId : ctx.getProductStoreId();
            String currencyUomId = ctx.getCurrencyUomId();
            if (storeId == null) {
                // A token call has no web store: a database with one product store (a hosted store) prices with that store
                List<GenericValue> stores = EntityQuery.use(delegator).from("ProductStore")
                        .select("productStoreId", "defaultCurrencyUomId").maxRows(2).queryList();
                if (stores.size() == 1) {
                    storeId = stores.get(0).getString("productStoreId");
                    if (stores.get(0).getString("defaultCurrencyUomId") != null) {
                        currencyUomId = stores.get(0).getString("defaultCurrencyUomId");
                    }
                }
            }
            if (storeId != null) {
                Map<String, Object> priceParams = new LinkedHashMap<>();
                priceParams.put("product", product);
                priceParams.put("productStoreId", storeId);
                priceParams.put("currencyUomId", currencyUomId);
                result.put("price", ResultConverter.toJsonMap(ctx.runService("calculateProductPrice", priceParams)));
            }
            // The active price rows also without a store (the price of each currency, type and purpose)
            result.put("prices", ResultConverter.toJson(EntityQuery.use(delegator).from("ProductPrice")
                    .where("productId", productId).filterByDate().queryList()));
            if (facilityId != null) {
                Map<String, Object> invParams = new LinkedHashMap<>();
                invParams.put("productId", productId);
                invParams.put("facilityId", facilityId);
                result.put("inventory", ResultConverter.toJsonMap(ctx.runService("getInventoryAvailableByFacility", invParams)));
            }
            result.put("categories", ResultConverter.toJson(
                    EntityQuery.use(delegator).from("ProductCategoryMember").where("productId", productId).queryList()));
            // SCIPIO: 4.0.0: the more photos of the product (ADDITIONAL_IMAGE_1 to 4, see image_add) as URLs
            List<Map<String, Object>> images = new ArrayList<>();
            for (GenericValue pc : EntityQuery.use(delegator).from("ProductContent").where(EntityCondition.makeCondition("productId", productId),
                    EntityCondition.makeCondition("productContentTypeId", EntityOperator.LIKE, ADDITIONAL_IMAGE + "%"))
                    .filterByDate().orderBy("productContentTypeId").queryList()) {
                String url = imageUrlOf(delegator, pc.getString("contentId"));
                if (url != null) {
                    Map<String, Object> image = new LinkedHashMap<>();
                    image.put("slot", pc.getString("productContentTypeId"));
                    image.put("contentId", pc.getString("contentId"));
                    image.put("url", url);
                    images.add(image);
                }
            }
            result.put("images", images);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Failed to load product " + productId + ": " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "category_list", description = "List child categories under a parent, or top-level categories.",
            readOnly = true)
    public static Object listCategories(McpCallContext ctx,
            @McpParam(name = "parentCategoryId", description = "Parent category id; omit for top-level categories", required = false) String parentCategoryId,
            @McpParam(name = "limit", description = "Max rows to return", required = false) Integer limit) throws McpToolException {
        Delegator delegator = ctx.getDelegator();
        try {
            List<EntityCondition> conditions = new ArrayList<>();
            if (parentCategoryId != null) conditions.add(EntityCondition.makeCondition("parentProductCategoryId", parentCategoryId));
            List<GenericValue> rollups = EntityQuery.use(delegator).from("ProductCategoryRollup")
                    .where(conditions).maxRows(ctx.limit(limit)).queryList();
            return ResultConverter.toJson(rollups);
        } catch (GenericEntityException e) {
            throw new McpToolException("Category listing failed: " + e.getMessage());
        }
    }

    /** The prefix of the product content types of the more photos (ADDITIONAL_IMAGE_1 to ADDITIONAL_IMAGE_4). */
    static final String ADDITIONAL_IMAGE = "ADDITIONAL_IMAGE_";
    static final int ADDITIONAL_IMAGES = 4;

    /** The URL of an image content (a SHORT_TEXT data resource that holds the URL, as addAdditionalViewForProduct makes it). */
    private static String imageUrlOf(Delegator delegator, String contentId) throws GenericEntityException {
        GenericValue content = EntityQuery.use(delegator).from("Content").where("contentId", contentId).queryOne();
        if (content == null || content.getString("dataResourceId") == null) {
            return null;
        }
        GenericValue dr = EntityQuery.use(delegator).from("DataResource").where("dataResourceId", content.getString("dataResourceId")).queryOne();
        return dr == null ? null : dr.getString("objectInfo");
    }

    @McpTool(topic = "product", name = "category_unassign", description = "Take a product out of a category: the active category rows end now. "
            + "A product out of the browse category of the web store is off the store.", readOnly = false, destructive = "false", order = 43)
    public static Object unassignCategory(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "productCategoryId", description = "Category id", required = true) String productCategoryId) throws McpToolException {
        Delegator delegator = ctx.getDelegator();
        try {
            int ended = 0;
            java.sql.Timestamp now = org.ofbiz.base.util.UtilDateTime.nowTimestamp();
            for (GenericValue m : EntityQuery.use(delegator).from("ProductCategoryMember")
                    .where("productId", productId, "productCategoryId", productCategoryId).filterByDate().queryList()) {
                Map<String, Object> params = new LinkedHashMap<>();
                params.put("productId", productId);
                params.put("productCategoryId", productCategoryId);
                params.put("fromDate", m.getTimestamp("fromDate"));
                params.put("thruDate", now);
                ctx.runService("updateProductToCategory", params);
                ended++;
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("productId", productId);
            result.put("productCategoryId", productCategoryId);
            result.put("ended", ended);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Category change failed: " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "image_add", description = "Add a photo (an image URL) to a product: the main image when the product has none, "
            + "else the next free more photo (ADDITIONAL_IMAGE_1 to 4).", readOnly = false, destructive = "false", order = 44)
    public static Object addImage(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "url", description = "Image URL (absolute, or a path of the store)", required = true) String url) throws McpToolException {
        Delegator delegator = ctx.getDelegator();
        if (url == null || url.trim().isEmpty() || url.length() > 2000) {
            throw new McpToolException("url is required (at most 2000 characters)");
        }
        url = url.trim();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("productId", productId);
            result.put("url", url);
            if (product.getString("originalImageUrl") == null && product.getString("mediumImageUrl") == null) {
                Map<String, Object> params = new LinkedHashMap<>();
                params.put("productId", productId);
                for (String f : new String[] {"originalImageUrl", "largeImageUrl", "detailImageUrl", "mediumImageUrl", "smallImageUrl"}) {
                    params.put(f, url);
                }
                ctx.runService("updateProduct", params);
                result.put("slot", "MAIN");
                return result;
            }
            Set<String> used = new LinkedHashSet<>();
            for (GenericValue pc : EntityQuery.use(delegator).from("ProductContent").where(EntityCondition.makeCondition("productId", productId),
                    EntityCondition.makeCondition("productContentTypeId", EntityOperator.LIKE, ADDITIONAL_IMAGE + "%")).filterByDate().queryList()) {
                used.add(pc.getString("productContentTypeId"));
            }
            String slot = null;
            for (int i = 1; i <= ADDITIONAL_IMAGES && slot == null; i++) {
                if (!used.contains(ADDITIONAL_IMAGE + i)) {
                    slot = ADDITIONAL_IMAGE + i;
                }
            }
            if (slot == null) {
                throw new McpToolException("The product has " + (ADDITIONAL_IMAGES + 1) + " photos, the most it can have");
            }
            Map<String, Object> dr = new LinkedHashMap<>();
            dr.put("dataResourceTypeId", "SHORT_TEXT");
            dr.put("objectInfo", url);
            dr.put("dataResourceName", slot);
            String dataResourceId = (String) ctx.runService("createDataResource", dr).get("dataResourceId");
            Map<String, Object> content = new LinkedHashMap<>();
            content.put("dataResourceId", dataResourceId);
            content.put("contentTypeId", "DOCUMENT");
            content.put("contentName", productId + " " + slot);
            String contentId = (String) ctx.runService("createContent", content).get("contentId");
            Map<String, Object> pc = new LinkedHashMap<>();
            pc.put("productId", productId);
            pc.put("contentId", contentId);
            pc.put("productContentTypeId", slot);
            pc.put("fromDate", org.ofbiz.base.util.UtilDateTime.nowTimestamp());
            ctx.runService("createProductContent", pc);
            result.put("slot", slot);
            result.put("contentId", contentId);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Image add failed: " + e.getMessage());
        }
    }

    /** The product content type of a document for buyers (document_attach): a data sheet, a manual, a size chart, a certificate. */
    static final String DOCUMENT_CONTENT_TYPE = "SPECIFICATION";
    /** The content types of a document that document_attach takes (as the desk upload: PDF, Word, Excel, CSV). */
    static final Set<String> DOCUMENT_TYPES = Set.of("application/pdf",
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document",
            "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet", "text/csv");

    @McpTool(topic = "product", name = "document_attach", description = "Attach a document (an http or https URL, for example a data sheet "
            + "or a manual) to a product as a download for buyers: a DataResource (URL), a Content and a ProductContent of type "
            + "SPECIFICATION. The same URL on the same product is attached once.", readOnly = false, destructive = "false", order = 48)
    public static Object attachDocument(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "url", description = "The download URL (http or https, at most 2000 characters)", required = true) String url,
            @McpParam(name = "fileName", description = "The file name that buyers see, at most 200 characters", required = true) String fileName,
            @McpParam(name = "contentType", description = "application/pdf, Word (.docx), Excel (.xlsx) or text/csv", required = true) String contentType)
            throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        String link = url == null ? "" : url.trim();
        if (link.isEmpty() || link.length() > 2000 || !(link.startsWith("https://") || link.startsWith("http://"))) {
            throw new McpToolException("url is required: an http or https URL of at most 2000 characters");
        }
        String name = documentName(fileName);
        if (name == null) {
            throw new McpToolException("fileName is required (at most 200 characters, no control characters)");
        }
        if (contentType == null || !DOCUMENT_TYPES.contains(contentType)) {
            throw new McpToolException("contentType is one of " + DOCUMENT_TYPES);
        }
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("productId", productId);
            result.put("url", link);
            result.put("productContentTypeId", DOCUMENT_CONTENT_TYPE);
            for (GenericValue pc : EntityQuery.use(delegator).from("ProductContent").where("productId", productId,
                    "productContentTypeId", DOCUMENT_CONTENT_TYPE).filterByDate().queryList()) {
                GenericValue content = EntityQuery.use(delegator).from("Content").where("contentId", pc.getString("contentId")).queryOne();
                GenericValue dr = content == null || content.getString("dataResourceId") == null ? null
                        : EntityQuery.use(delegator).from("DataResource").where("dataResourceId", content.getString("dataResourceId")).queryOne();
                if (dr != null && link.equals(dr.getString("objectInfo"))) {
                    result.put("contentId", pc.getString("contentId"));
                    result.put("created", false);
                    return result;
                }
            }
            String mimeTypeId = EntityQuery.use(delegator).from("MimeType").where("mimeTypeId", contentType).queryOne() != null ? contentType : null;
            Map<String, Object> dr = new LinkedHashMap<>();
            dr.put("dataResourceTypeId", "URL_RESOURCE");
            dr.put("objectInfo", link);
            dr.put("dataResourceName", name);
            if (mimeTypeId != null) {
                dr.put("mimeTypeId", mimeTypeId);
            }
            String dataResourceId = (String) ctx.runService("createDataResource", dr).get("dataResourceId");
            Map<String, Object> content = new LinkedHashMap<>();
            content.put("dataResourceId", dataResourceId);
            content.put("contentTypeId", "DOCUMENT");
            content.put("contentName", name);
            if (mimeTypeId != null) {
                content.put("mimeTypeId", mimeTypeId);
            }
            String contentId = (String) ctx.runService("createContent", content).get("contentId");
            Map<String, Object> pc = new LinkedHashMap<>();
            pc.put("productId", productId);
            pc.put("contentId", contentId);
            pc.put("productContentTypeId", DOCUMENT_CONTENT_TYPE);
            pc.put("fromDate", org.ofbiz.base.util.UtilDateTime.nowTimestamp());
            ctx.runService("createProductContent", pc);
            result.put("contentId", contentId);
            result.put("created", true);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Document attach failed: " + e.getMessage());
        }
    }

    /** A file name without a path part and control or format characters, at most 200 characters; null when nothing is left. */
    static String documentName(String fileName) {
        if (fileName == null) {
            return null;
        }
        String s = fileName.substring(Math.max(fileName.lastIndexOf('/'), fileName.lastIndexOf('\\')) + 1)
                .replaceAll("[\\p{Cc}\\p{Cf}]", "").trim();
        return s.isEmpty() || s.length() > 200 ? null : s;
    }

    /** The slot of the main image in the ordered photo list (image_remove, image_order). */
    static final String MAIN = "MAIN";

    /** The photos of a product in order: the main image first (slot MAIN), then ADDITIONAL_IMAGE_1 to 4 as the product get lists them. */
    private static List<Map<String, Object>> orderedImages(Delegator delegator, GenericValue product) throws GenericEntityException {
        List<Map<String, Object>> images = new ArrayList<>();
        String main = null;
        for (String f : new String[] {"originalImageUrl", "largeImageUrl", "detailImageUrl", "mediumImageUrl", "smallImageUrl"}) {
            if (product.getString(f) != null && !product.getString(f).isEmpty()) {
                main = product.getString(f);
                break;
            }
        }
        if (main != null) {
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("slot", MAIN);
            m.put("url", main);
            images.add(m);
        }
        for (GenericValue pc : EntityQuery.use(delegator).from("ProductContent").where(EntityCondition.makeCondition("productId", product.getString("productId")),
                EntityCondition.makeCondition("productContentTypeId", EntityOperator.LIKE, ADDITIONAL_IMAGE + "%"))
                .filterByDate().orderBy("productContentTypeId").queryList()) {
            GenericValue content = EntityQuery.use(delegator).from("Content").where("contentId", pc.getString("contentId")).queryOne();
            String dataResourceId = content == null ? null : content.getString("dataResourceId");
            String url = dataResourceId == null ? null : imageUrlOf(delegator, pc.getString("contentId"));
            if (url == null) {
                continue;
            }
            Map<String, Object> m = new LinkedHashMap<>();
            m.put("slot", pc.getString("productContentTypeId"));
            m.put("url", url);
            m.put("contentId", pc.getString("contentId"));
            m.put("dataResourceId", dataResourceId);
            m.put("fromDate", pc.getTimestamp("fromDate"));
            images.add(m);
        }
        return images;
    }

    /** The slots in the wanted order. The wanted list must hold each current slot once. */
    static List<String> reorderSlots(List<String> current, List<String> wanted) throws McpToolException {
        if (wanted == null || wanted.size() != current.size() || !new LinkedHashSet<>(wanted).equals(new LinkedHashSet<>(current))
                || new LinkedHashSet<>(wanted).size() != wanted.size()) {
            throw new McpToolException("slots must list each photo of the product once: " + current);
        }
        return new ArrayList<>(wanted);
    }

    /**
     * Writes the photo urls in the given order: the first is the main image, the others take the more-photo slots of the
     * product in order. A slot that stays empty ends. Only a changed url is written.
     */
    static void writeImages(McpCallContext ctx, GenericValue product, List<Map<String, Object>> current, List<String> urls)
            throws McpToolException {
        for (Object[] write : planImageWrites(product.getString("productId"), current, urls)) {
            @SuppressWarnings("unchecked")
            Map<String, Object> params = (Map<String, Object>) write[1];
            ctx.runService((String) write[0], params);
        }
    }

    /**
     * The service calls (name, parameters) that write the photo urls in the given order. A product with only more photos has no
     * main image: the first photo moves to MAIN and the others shift down one slot, so that no photo is dropped.
     */
    static List<Object[]> planImageWrites(String productId, List<Map<String, Object>> current, List<String> urls) {
        List<Object[]> writes = new ArrayList<>();
        List<Map<String, Object>> slots = new ArrayList<>();
        Map<String, Object> main = null;
        for (Map<String, Object> im : current) {
            if (MAIN.equals(im.get("slot"))) main = im; else slots.add(im);
        }
        if (main == null || !urls.get(0).equals(main.get("url"))) {
            Map<String, Object> params = new LinkedHashMap<>();
            params.put("productId", productId);
            for (String f : new String[] {"originalImageUrl", "largeImageUrl", "detailImageUrl", "mediumImageUrl", "smallImageUrl"}) {
                params.put(f, urls.get(0));
            }
            writes.add(new Object[] {"updateProduct", params});
        }
        for (int i = 0; i < slots.size(); i++) {
            Map<String, Object> slot = slots.get(i);
            if (i + 1 < urls.size()) {
                if (!urls.get(i + 1).equals(slot.get("url"))) {
                    Map<String, Object> params = new LinkedHashMap<>();
                    params.put("dataResourceId", slot.get("dataResourceId"));
                    params.put("objectInfo", urls.get(i + 1));
                    writes.add(new Object[] {"updateDataResource", params});
                }
            } else {
                Map<String, Object> params = new LinkedHashMap<>();
                params.put("productId", productId);
                params.put("contentId", slot.get("contentId"));
                params.put("productContentTypeId", slot.get("slot"));
                params.put("fromDate", slot.get("fromDate"));
                params.put("thruDate", org.ofbiz.base.util.UtilDateTime.nowTimestamp());
                writes.add(new Object[] {"updateProductContent", params});
            }
        }
        return writes;
    }

    @McpTool(topic = "product", name = "image_remove", description = "Remove a photo of a product by its slot (MAIN or ADDITIONAL_IMAGE_1 to 4, as image_order lists them). "
            + "The next photos move up; a product keeps its last photo.", readOnly = false, destructive = "false", order = 44)
    public static Object removeImage(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "slot", description = "The slot of the photo: MAIN or ADDITIONAL_IMAGE_1 to 4", required = true) String slot) throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            List<Map<String, Object>> current = orderedImages(delegator, product);
            int at = -1;
            for (int i = 0; i < current.size(); i++) {
                if (current.get(i).get("slot").equals(slot)) at = i;
            }
            if (at < 0) {
                throw new McpToolException("The product has no photo in the slot " + slot);
            }
            if (current.size() <= 1) {
                throw new McpToolException("The product has one photo and keeps it. Add another photo first.");
            }
            List<String> urls = new ArrayList<>();
            for (int i = 0; i < current.size(); i++) {
                if (i != at) urls.add(String.valueOf(current.get(i).get("url")));
            }
            writeImages(ctx, product, current, urls);
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("productId", productId);
            result.put("removed", slot);
            result.put("photos", urls.size());
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Image remove failed: " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "image_order", description = "Set the order of the photos of a product: slots lists each current slot once "
            + "(MAIN and ADDITIONAL_IMAGE_1 to 4); the first becomes the main image.", readOnly = false, destructive = "false", order = 44)
    public static Object orderImages(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "slots", description = "The slots in the new order, each once", required = true, type = "array") List<Object> slots) throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            List<Map<String, Object>> current = orderedImages(delegator, product);
            List<String> currentSlots = new ArrayList<>();
            Map<String, String> urlOf = new LinkedHashMap<>();
            for (Map<String, Object> im : current) {
                currentSlots.add(String.valueOf(im.get("slot")));
                urlOf.put(String.valueOf(im.get("slot")), String.valueOf(im.get("url")));
            }
            List<String> wanted = new ArrayList<>();
            if (slots != null) {
                for (Object o : slots) wanted.add(String.valueOf(o));
            }
            List<String> order = reorderSlots(currentSlots, wanted);
            List<String> urls = new ArrayList<>();
            for (String s : order) urls.add(urlOf.get(s));
            writeImages(ctx, product, current, urls);
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("productId", productId);
            result.put("slots", order);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Image order failed: " + e.getMessage());
        }
    }

    /**
     * SCIPIO: CORE: updates one variant in one call. Each field is optional and runs the core service of its own (updateProduct, updateProductPrice or
     * createProductPrice, create or updateGoodIdentification, the inventory count, archiveProduct), so permissions and audit rows are those of the services.
     */
    @McpTool(topic = "product", name = "variant_update", description = "Update one variant of a product: name, price, SKU, stock (the counted quantity on hand in the inventory facility) "
            + "and archive (true ends the sales of the variant). Send only the fields to change.",
            readOnly = false, destructive = "false", order = 48)
    public static Object updateVariant(McpCallContext ctx,
            @McpParam(name = "productId", description = "Id of the variant", required = true) String productId,
            @McpParam(name = "name", description = "New product name", required = false) String name,
            @McpParam(name = "price", description = "New default price in the currency of the session or store", required = false) BigDecimal price,
            @McpParam(name = "currencyUomId", description = "Currency of the price; default the session currency", required = false) String currencyUomId,
            @McpParam(name = "sku", description = "New SKU (good identification type SKU)", required = false) String sku,
            @McpParam(name = "stock", description = "Counted quantity on hand, 0 or more", required = false) BigDecimal stock,
            @McpParam(name = "facilityId", description = "Facility of the stock; default the inventory facility of the store", required = false) String facilityId,
            @McpParam(name = "archive", description = "true ends the sales of the variant", required = false) Boolean archive) throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        if (productId == null || productId.isBlank()) throw new McpToolException("productId is required");
        if (stock != null && stock.signum() < 0) throw new McpToolException("invalid_stock: the stock is 0 or more");
        if (price != null && price.signum() < 0) throw new McpToolException("invalid_price: the price is 0 or more");
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId.trim()).queryOne();
            if (product == null) throw new McpToolException("Unknown product " + productId);
            if (!"Y".equals(product.getString("isVariant"))) throw new McpToolException("not_a_variant: " + productId + " is not a variant");
            String id = product.getString("productId");
            // all permission and facility checks come before the first write
            String facility = null;
            if (stock != null) {
                // A stock change needs the permission of the inventory tools too, and only the inventory facility of the store (no free facility id).
                ctx.requirePermission("FACILITY_UPDATE");
                facility = storeInventoryFacility(ctx);
                if (facilityId != null && !facilityId.isBlank() && !facility.equals(facilityId.trim())) {
                    throw new McpToolException("invalid_facility: variant_update changes the stock of the inventory facility of the store only");
                }
            }
            List<String> changed = new ArrayList<>();
            if (name != null && !name.isBlank()) {
                Map<String, Object> p = new LinkedHashMap<>();
                p.put("productId", id);
                p.put("productName", name.trim());
                ctx.runService("updateProduct", p);
                changed.add("name");
            }
            if (price != null) {
                upsertProductPrice(ctx, id, price, currencyUomId, null, null, null, null);
                changed.add("price");
            }
            if (sku != null && !sku.isBlank()) {
                GenericValue gi = EntityQuery.use(delegator).from("GoodIdentification")
                        .where("productId", id, "goodIdentificationTypeId", "SKU").queryOne();
                Map<String, Object> g = new LinkedHashMap<>();
                g.put("productId", id);
                g.put("goodIdentificationTypeId", "SKU");
                g.put("idValue", sku.trim());
                ctx.runService(gi == null ? "createGoodIdentification" : "updateGoodIdentification", g);
                changed.add("sku");
            }
            if (stock != null) {
                Map<String, Object> row = new LinkedHashMap<>();
                row.put("productId", id);
                row.put("quantityOnHand", stock);
                row.put("comments", "Stock set with variant_update");
                FacilityMcp.applyInventoryCount(ctx, facility, new ArrayList<Object>(List.of(row)), Boolean.TRUE);
                changed.add("stock");
            }
            if (Boolean.TRUE.equals(archive)) {
                Map<String, Object> a = new LinkedHashMap<>();
                a.put("productId", id);
                ctx.runService("archiveProduct", a);
                changed.add("archive");
            }
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("productId", id);
            out.put("changed", changed);
            return ResultConverter.toJson(out);
        } catch (GenericEntityException e) {
            throw new McpToolException("Variant update failed for " + productId + ": " + e.getMessage());
        }
    }

    private static String storeInventoryFacility(McpCallContext ctx) throws McpToolException, GenericEntityException {
        String storeId = ctx.getProductStoreId();
        GenericValue store = storeId == null ? null : EntityQuery.use(ctx.getDelegator()).from("ProductStore").where("productStoreId", storeId).cache().queryOne();
        String f = store == null ? null : store.getString("inventoryFacilityId");
        if (f == null || f.isBlank()) throw new McpToolException("facilityId is required (the store has no inventory facility)");
        return f;
    }

    /** SCIPIO: CORE: a new option value (a selectable product feature, for example a size) for a virtual product; an existing value of the same type and name is reused. */
    @McpTool(topic = "product", name = "option_value_add", description = "Add an option value (for example the size XL) to a virtual product: a product feature of the given type "
            + "that the buyer can select. An existing feature with the same type and name is reused. Returns productFeatureId; variant_add then uses it.",
            readOnly = false, destructive = "false", order = 47)
    public static Object addOptionValue(McpCallContext ctx,
            @McpParam(name = "productId", description = "Id of the virtual product", required = true) String productId,
            @McpParam(name = "productFeatureTypeId", description = "Feature type, for example SIZE or COLOR", required = true) String productFeatureTypeId,
            @McpParam(name = "description", description = "Name of the value, for example XL", required = true) String description) throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        if (productId == null || productId.isBlank() || productFeatureTypeId == null || productFeatureTypeId.isBlank() || description == null || description.isBlank()) {
            throw new McpToolException("productId, productFeatureTypeId and description are required");
        }
        Delegator delegator = ctx.getDelegator();
        try {
            if (EntityQuery.use(delegator).from("Product").where("productId", productId.trim()).queryOne() == null) throw new McpToolException("Unknown product " + productId);
            if (EntityQuery.use(delegator).from("ProductFeatureType").where("productFeatureTypeId", productFeatureTypeId.trim()).queryOne() == null) {
                throw new McpToolException("Unknown productFeatureTypeId " + productFeatureTypeId);
            }
            String type = productFeatureTypeId.trim();
            String text = description.trim();
            GenericValue feature = EntityQuery.use(delegator).from("ProductFeature")
                    .where(EntityCondition.makeCondition(
                            EntityCondition.makeCondition("productFeatureTypeId", type),
                            EntityOperator.AND,
                            EntityCondition.makeCondition(EntityFunction.UPPER_FIELD("description"), EntityOperator.EQUALS, text.toUpperCase(java.util.Locale.ROOT)))).queryFirst();
            String featureId;
            boolean created = false;
            if (feature != null) {
                featureId = feature.getString("productFeatureId");
            } else {
                Map<String, Object> f = new LinkedHashMap<>();
                f.put("productFeatureTypeId", type);
                f.put("description", text);
                Map<String, Object> res = ctx.runService("createProductFeature", f);
                featureId = res == null ? null : (String) res.get("productFeatureId");
                if (featureId == null) throw new McpToolException("The product feature was not created");
                created = true;
            }
            GenericValue appl = EntityQuery.use(delegator).from("ProductFeatureAppl")
                    .where("productId", productId.trim(), "productFeatureId", featureId).filterByDate().queryFirst();
            if (appl == null) {
                Map<String, Object> a = new LinkedHashMap<>();
                a.put("productId", productId.trim());
                a.put("productFeatureId", featureId);
                a.put("productFeatureApplTypeId", "SELECTABLE_FEATURE");
                a.put("fromDate", new java.sql.Timestamp(System.currentTimeMillis()));
                ctx.runService("applyFeatureToProduct", a);
            }
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("productId", productId.trim());
            out.put("productFeatureId", featureId);
            out.put("productFeatureTypeId", type);
            out.put("description", text);
            out.put("created", created);
            return ResultConverter.toJson(out);
        } catch (GenericEntityException e) {
            throw new McpToolException("Adding the option value failed: " + e.getMessage());
        }
    }

    /** SCIPIO: CORE: the minimum stock of a product in a facility (ProductFacility.minimumStock); the reorder analysis and the low-stock check read it. */
    @McpTool(topic = "product", name = "stock_min_set", description = "Set the minimum stock of a product in a facility. Stock at or below it counts as low stock "
            + "(inventory/reorder_point reports lowStock). A value of 0 or more; creates the product facility row when it is missing.",
            readOnly = false, destructive = "false", order = 49)
    public static Object setMinimumStock(McpCallContext ctx,
            @McpParam(name = "productId", required = true) String productId,
            @McpParam(name = "minimumStock", description = "0 or more", required = true) BigDecimal minimumStock,
            @McpParam(name = "facilityId", description = "Default: the inventory facility of the store", required = false) String facilityId) throws McpToolException {
        ctx.requirePermission("CATALOG_UPDATE");
        if (productId == null || productId.isBlank()) throw new McpToolException("productId is required");
        if (minimumStock == null || minimumStock.signum() < 0) throw new McpToolException("invalid_minimum_stock: the minimum stock is 0 or more");
        Delegator delegator = ctx.getDelegator();
        try {
            if (EntityQuery.use(delegator).from("Product").where("productId", productId.trim()).queryOne() == null) throw new McpToolException("Unknown product " + productId);
            String facility = facilityId != null && !facilityId.isBlank() ? facilityId.trim() : storeInventoryFacility(ctx);
            GenericValue pf = EntityQuery.use(delegator).from("ProductFacility").where("productId", productId.trim(), "facilityId", facility).queryOne();
            Map<String, Object> p = new LinkedHashMap<>();
            p.put("productId", productId.trim());
            p.put("facilityId", facility);
            p.put("minimumStock", minimumStock);
            ctx.runService(pf == null ? "createProductFacility" : "updateProductFacility", p);
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("productId", productId.trim());
            out.put("facilityId", facility);
            out.put("minimumStock", minimumStock);
            out.put("created", pf == null);
            return ResultConverter.toJson(out);
        } catch (GenericEntityException e) {
            throw new McpToolException("Setting the minimum stock failed: " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "price_set", description = "Set or create a product price for a currency and purpose. "
            + "With channelId the price is the price for that channel: store group, currency and tax rule come from the channel; give the price with tax for a tax-inclusive channel and without tax for a tax-exclusive one.",
            readOnly = false, destructive = "true", requiresConfirmation = true, order = 75)
    public static Object setProductPrice(McpCallContext ctx,
            @McpParam(name = "productId", description = "Product id", required = true) String productId,
            @McpParam(name = "price", description = "Price amount", required = true) BigDecimal price,
            @McpParam(name = "currencyUomId", description = "Currency; default the session currency or USD (with channelId: the channel currency, a different value is refused)", required = false) String currencyUomId,
            @McpParam(name = "productPriceTypeId", description = "Price type; default DEFAULT_PRICE", required = false) String productPriceTypeId,
            @McpParam(name = "productPricePurposeId", description = "Price purpose; default PURCHASE", required = false) String productPricePurposeId,
            @McpParam(name = "productStoreGroupId", description = "Store group; default _NA_ (with channelId: a group of the channel store, default the first one)", required = false) String productStoreGroupId,
            @McpParam(name = "taxInPrice", description = "Y if the price includes tax, N if not; with channelId it must equal the tax rule of the channel and it defaults to it", required = false) String taxInPrice,
            @McpParam(name = "channelId", description = "Channel id, for example ebay-de: write the price the channel publishes", required = false) String channelId) throws McpToolException {
        String tax = cleanTaxInPrice(taxInPrice);
        if (channelId == null || channelId.isBlank()) {
            return upsertProductPrice(ctx, productId, price, currencyUomId, productPriceTypeId, productPricePurposeId, productStoreGroupId, tax);
        }
        Delegator delegator = ctx.getDelegator();
        try {
            String id = channelId.trim().toLowerCase(java.util.Locale.ROOT);
            GenericValue setting = EntityQuery.use(delegator).from("ChannelSetting").where("channelId", id).queryOne();
            if (setting == null) {
                throw new McpToolException("Unknown channel " + id + ". Connect the channel first.");
            }
            List<String> groups = new ArrayList<>();
            for (GenericValue m : EntityQuery.use(delegator).from("ProductStoreGroupMember")
                    .where("productStoreId", setting.getString("productStoreId")).orderBy("productStoreGroupId").filterByDate().queryList()) {
                groups.add(m.getString("productStoreGroupId"));
            }
            requireDefaultPurchase(productPriceTypeId, productPricePurposeId);
            List<String[]> others = new ArrayList<>();
            for (GenericValue o : EntityQuery.use(delegator).from("ChannelSetting")
                    .where("productStoreId", setting.getString("productStoreId")).queryList()) {
                if (!id.equals(o.getString("channelId")) && !"N".equals(o.getString("active"))) {
                    others.add(new String[] {o.getString("channelId"), o.getString("currencyUomId"), o.getString("pricesIncludeTax")});
                }
            }
            checkTaxConflict(id, setting.getString("currencyUomId"), "Y".equals(setting.getString("pricesIncludeTax")), others);
            ChannelPriceTarget t = channelPriceTarget(id, setting.getString("currencyUomId"),
                    "Y".equals(setting.getString("pricesIncludeTax")), productStoreGroupId, groups, currencyUomId, tax);
            Map<String, Object> result = upsertProductPrice(ctx, productId, price, t.currencyUomId, "DEFAULT_PRICE", "PURCHASE",
                    t.productStoreGroupId, t.taxInPrice);
            result.put("channelId", id);
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Price update failed for " + productId + ": " + e.getMessage());
        }
    }

    /** Y, N or null (not given); anything else is refused. */
    static String cleanTaxInPrice(String v) throws McpToolException {
        if (v == null || v.isBlank()) {
            return null;
        }
        String t = v.trim().toUpperCase(java.util.Locale.ROOT);
        if (!"Y".equals(t) && !"N".equals(t)) {
            throw new McpToolException("taxInPrice is Y or N");
        }
        return t;
    }

    /** The row a channel price needs: currency, store group and taxInPrice. */
    static final class ChannelPriceTarget {
        final String currencyUomId;
        final String productStoreGroupId;
        final String taxInPrice;

        ChannelPriceTarget(String currencyUomId, String productStoreGroupId, String taxInPrice) {
            this.currencyUomId = currencyUomId;
            this.productStoreGroupId = productStoreGroupId;
            this.taxInPrice = taxInPrice;
        }
    }

    /**
     * R1N: checks a channel price against the channel and returns the row to write. Never converts a currency and never adds or removes tax:
     * a currency or a taxInPrice that differs from the channel is refused.
     */
    static ChannelPriceTarget channelPriceTarget(String channelId, String channelCurrency, boolean channelIncludesTax,
            String requestedGroup, List<String> channelGroups, String requestedCurrency, String requestedTaxInPrice) throws McpToolException {
        if (channelCurrency == null || channelCurrency.isBlank()) {
            throw new McpToolException("The channel " + channelId + " has no currency");
        }
        if (requestedCurrency != null && !requestedCurrency.isBlank() && !requestedCurrency.trim().equalsIgnoreCase(channelCurrency)) {
            throw new McpToolException("The channel " + channelId + " sells in " + channelCurrency + ". Give the price in " + channelCurrency
                    + "; Scipio does not convert a currency.");
        }
        String rule = channelIncludesTax ? "Y" : "N";
        if (requestedTaxInPrice != null && !requestedTaxInPrice.equals(rule)) {
            throw new McpToolException("The channel " + channelId + " needs a price " + (channelIncludesTax ? "with" : "without")
                    + " tax. Give the price " + (channelIncludesTax ? "with" : "without") + " tax (taxInPrice " + rule + "); Scipio does not add or remove tax.");
        }
        String group;
        if (requestedGroup != null && !requestedGroup.isBlank()) {
            group = requestedGroup.trim();
            if (!"_NA_".equals(group) && !channelGroups.contains(group)) {
                throw new McpToolException("The store group " + group + " does not belong to the store of the channel " + channelId);
            }
        } else if (!channelGroups.isEmpty()) {
            group = channelGroups.get(0);
        } else {
            // no store group: the row of "_NA_" is the fallback that channelListingPrice accepts
            group = "_NA_";
        }
        return new ChannelPriceTarget(channelCurrency.trim().toUpperCase(java.util.Locale.ROOT), group, rule);
    }

    /** With channelId the row is the DEFAULT_PRICE / PURCHASE row that the channel price rule reads. */
    static void requireDefaultPurchase(String type, String purpose) throws McpToolException {
        if ((type != null && !type.isBlank() && !"DEFAULT_PRICE".equals(type.trim()))
                || (purpose != null && !purpose.isBlank() && !"PURCHASE".equals(purpose.trim()))) {
            throw new McpToolException("A channel price is always the DEFAULT_PRICE row with the purpose PURCHASE. "
                    + "Leave productPriceTypeId and productPricePurposeId out, or set them to these values.");
        }
    }

    /**
     * One ProductPrice row serves one store group and currency. Two channels of one store with the same currency and a different tax
     * rule would overwrite each other, so the call is refused (open point of R1N: it needs a store group for each channel).
     *
     * @param others active channels of the same product store: channelId, currencyUomId, pricesIncludeTax (Y/N)
     */
    static void checkTaxConflict(String channelId, String currency, boolean includesTax, List<String[]> others) throws McpToolException {
        for (String[] o : others) {
            if (currency != null && currency.equalsIgnoreCase(o[1]) && includesTax != "Y".equals(o[2])) {
                throw new McpToolException("The channel " + channelId + " and the channel " + o[0] + " use the store and the currency " + currency
                        + " with different tax rules. One price row cannot serve both. Give each channel its own store group first.");
            }
        }
    }

    private static Map<String, Object> upsertProductPrice(McpCallContext ctx, String productId, BigDecimal price,
            String currencyUomId, String productPriceTypeId, String productPricePurposeId, String productStoreGroupId) throws McpToolException {
        return upsertProductPrice(ctx, productId, price, currencyUomId, productPriceTypeId, productPricePurposeId, productStoreGroupId, null);
    }

    /** Upsert of one ProductPrice row: finds the active row by the five keys and updates it, else creates it. */
    private static Map<String, Object> upsertProductPrice(McpCallContext ctx, String productId, BigDecimal price,
            String currencyUomId, String productPriceTypeId, String productPricePurposeId, String productStoreGroupId, String taxInPrice) throws McpToolException {
        if (price == null) {
            throw new McpToolException("price is required");
        }
        String currency = currencyUomId != null ? currencyUomId : (ctx.getCurrencyUomId() != null ? ctx.getCurrencyUomId() : "USD");
        String priceTypeId = productPriceTypeId != null ? productPriceTypeId : "DEFAULT_PRICE";
        String pricePurposeId = productPricePurposeId != null ? productPricePurposeId : "PURCHASE";
        String storeGroupId = productStoreGroupId != null ? productStoreGroupId : "_NA_";
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue existing = EntityQuery.use(delegator).from("ProductPrice")
                    .where("productId", productId, "productPriceTypeId", priceTypeId, "productPricePurposeId", pricePurposeId,
                            "currencyUomId", currency, "productStoreGroupId", storeGroupId)
                    .filterByDate().queryFirst();
            Map<String, Object> params = new LinkedHashMap<>();
            params.put("productId", productId);
            params.put("productPriceTypeId", priceTypeId);
            params.put("productPricePurposeId", pricePurposeId);
            params.put("currencyUomId", currency);
            params.put("productStoreGroupId", storeGroupId);
            params.put("price", price);
            if (taxInPrice != null) {
                params.put("taxInPrice", taxInPrice);
            }
            Map<String, Object> result = new LinkedHashMap<>();
            if (existing != null) {
                params.put("fromDate", existing.getTimestamp("fromDate"));
                ctx.runService("updateProductPrice", params);
                result.put("action", "updated");
            } else {
                ctx.runService("createProductPrice", params);
                result.put("action", "created");
            }
            result.put("productId", productId);
            result.put("price", price.toPlainString());
            result.put("currencyUomId", currency);
            result.put("productPriceTypeId", priceTypeId);
            result.put("productPricePurposeId", pricePurposeId);
            result.put("productStoreGroupId", storeGroupId);
            if (taxInPrice != null) {
                result.put("taxInPrice", taxInPrice);
            }
            return result;
        } catch (GenericEntityException e) {
            throw new McpToolException("Price update failed for " + productId + ": " + e.getMessage());
        }
    }

    @McpTool(topic = "product", name = "import", description = "Bulk create or update products from rows; dry run unless apply is true.",
            readOnly = false, destructive = "false", order = 65)
    public static Object importProducts(McpCallContext ctx,
            @McpParam(name = "rows", description = "Array of product row objects", required = true, type = "array") List<Object> rowsArg,
            @McpParam(name = "apply", description = "Write the changes; default false (dry run)", required = false) Boolean apply,
            @McpParam(name = "force", description = "Write rows without doubts even when other rows have doubts", required = false) Boolean force) throws McpToolException {
        ImportDiff diff = new ImportDiff(apply, force);
        List<Map<String, Object>> rows = ImportDiff.rows(rowsArg);
        Delegator delegator = ctx.getDelegator();
        List<Map<String, Object>> rowPlans = new ArrayList<>();
        for (int i = 0; i < rows.size(); i++) {
            Map<String, Object> row = rows.get(i);
            boolean rowDoubt = false;
            String sku = ImportDiff.str(row, "sku", "productId", "partNumber");
            String name = ImportDiff.str(row, "name", "productName");
            if (sku == null && name == null) {
                diff.doubt(i, "row has no sku and no name");
                continue;
            }
            if (sku == null) {
                sku = ImportDiff.slug(name, 20);
                diff.doubt(i, "id derived from name: " + sku);
                rowDoubt = true;
            }
            String typeId = ImportDiff.str(row, "type", "productTypeId");
            if (typeId == null) typeId = "FINISHED_GOOD";
            BigDecimal price = ImportDiff.decimal(row, "price");
            String currency = ImportDiff.str(row, "currency", "currencyUomId");
            String categoryId = ImportDiff.str(row, "category", "productCategoryId");
            String description = ImportDiff.str(row, "description");
            String upc = ImportDiff.str(row, "upc");

            if (categoryId != null) {
                try {
                    if (EntityQuery.use(delegator).from("ProductCategory").where("productCategoryId", categoryId).queryOne() == null) {
                        diff.doubt(i, "category not found: " + categoryId);
                        rowDoubt = true;
                    }
                } catch (GenericEntityException e) {
                    throw new McpToolException("Category lookup failed: " + e.getMessage());
                }
            }

            GenericValue existing;
            try {
                existing = EntityQuery.use(delegator).from("Product").where("productId", sku).queryOne();
            } catch (GenericEntityException e) {
                throw new McpToolException("Product lookup failed: " + e.getMessage());
            }

            Map<String, Object> data = new LinkedHashMap<>();
            data.put("productId", sku);
            data.put("productTypeId", typeId);
            if (name != null) data.put("productName", name);
            if (description != null) data.put("description", description);
            if (price != null) data.put("price", price.toPlainString());
            if (currency != null) data.put("currencyUomId", currency);
            if (categoryId != null) data.put("productCategoryId", categoryId);
            if (upc != null) data.put("upc", upc);

            boolean create = (existing == null);
            boolean changed = create;
            if (!create) {
                Map<String, Object> before = new LinkedHashMap<>();
                before.put("productName", existing.getString("productName"));
                before.put("description", existing.getString("description"));
                changed = (name != null && !Objects.equals(existing.getString("productName"), name))
                        || (description != null && !Objects.equals(existing.getString("description"), description));
                if (changed) {
                    diff.update("product", sku, before, data);
                } else {
                    diff.unchanged("product", sku);
                }
            } else {
                diff.create("product", sku, data);
            }

            Map<String, Object> plan = new LinkedHashMap<>();
            plan.put("sku", sku);
            plan.put("create", create);
            plan.put("changed", changed);
            plan.put("doubt", rowDoubt);
            plan.put("productName", name);
            plan.put("description", description);
            plan.put("price", price);
            plan.put("currencyUomId", currency);
            plan.put("categoryId", categoryId);
            plan.put("upc", upc);
            rowPlans.add(plan);
        }

        if (diff.canWrite()) {
            for (Map<String, Object> plan : rowPlans) {
                if (Boolean.TRUE.equals(plan.get("doubt"))) continue;
                String sku = (String) plan.get("sku");
                boolean create = Boolean.TRUE.equals(plan.get("create"));
                boolean changed = Boolean.TRUE.equals(plan.get("changed"));
                String productName = (String) plan.get("productName");
                String description = (String) plan.get("description");
                if (create) {
                    Map<String, Object> params = new LinkedHashMap<>();
                    params.put("productId", sku);
                    params.put("productTypeId", "FINISHED_GOOD");
                    params.put("internalName", productName != null ? productName : sku);
                    if (productName != null) params.put("productName", productName);
                    if (description != null) params.put("description", description);
                    ctx.runService("createProduct", params);
                } else if (changed) {
                    Map<String, Object> params = new LinkedHashMap<>();
                    params.put("productId", sku);
                    if (productName != null) params.put("productName", productName);
                    if (description != null) params.put("description", description);
                    ctx.runService("updateProduct", params);
                }
                BigDecimal price = (BigDecimal) plan.get("price");
                if (price != null) {
                    upsertProductPrice(ctx, sku, price, (String) plan.get("currencyUomId"), null, null, null);
                }
                String categoryId = (String) plan.get("categoryId");
                if (categoryId != null) {
                    Map<String, Object> catParams = new LinkedHashMap<>();
                    catParams.put("productId", sku);
                    catParams.put("productCategoryId", categoryId);
                    // SCIPIO: 4.0.0: fromDate belongs to the ProductCategoryMember key and the service requires it
                    catParams.put("fromDate", org.ofbiz.base.util.UtilDateTime.nowTimestamp());
                    ctx.runService("safeAddProductToCategory", catParams);
                }
                String upc = (String) plan.get("upc");
                if (upc != null) {
                    Map<String, Object> upcParams = new LinkedHashMap<>();
                    upcParams.put("productId", sku);
                    upcParams.put("goodIdentificationTypeId", "UPCA");
                    upcParams.put("idValue", upc);
                    ctx.runService("createGoodIdentification", upcParams);
                }
                Map<String, Object> ids = new LinkedHashMap<>();
                ids.put("productId", sku);
                diff.written("product", sku, ids);
            }
        }
        return diff.result();
    }

    @McpResource(uri = "scipio://product/{productId}", name = "Product",
            description = "One product as JSON: product row, prices, categories and features.",
            mimeType = "application/json")
    public static String productResource(McpCallContext ctx, Map<String, String> uriParams) throws McpToolException {
        String productId = uriParams.get("productId");
        Delegator delegator = ctx.getDelegator();
        try {
            GenericValue product = EntityQuery.use(delegator).from("Product").where("productId", productId).queryOne();
            if (product == null) {
                throw new McpToolException("Product not found: " + productId);
            }
            Map<String, Object> result = new LinkedHashMap<>();
            result.put("product", ResultConverter.toJson(product));
            result.put("prices", ResultConverter.toJson(
                    EntityQuery.use(delegator).from("ProductPrice").where("productId", productId).filterByDate().queryList()));
            result.put("categories", ResultConverter.toJson(
                    EntityQuery.use(delegator).from("ProductCategoryMember").where("productId", productId).queryList()));
            result.put("features", ResultConverter.toJson(
                    EntityQuery.use(delegator).from("ProductFeatureAndAppl").where("productId", productId).queryList()));
            return JsonRpc.writePretty(result);
        } catch (GenericEntityException e) {
            throw new McpToolException("Failed to load product " + productId + ": " + e.getMessage());
        }
    }
}
