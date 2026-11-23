package com.ilscipio.scipio.product.mcp;

import static org.junit.jupiter.api.Assertions.*;

import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.Test;

import com.ilscipio.scipio.mcp.def.McpParam;
import com.ilscipio.scipio.mcp.def.McpTool;
import com.ilscipio.scipio.mcp.registry.McpToolException;

/** R1N: product/price_set with channelId and taxInPrice (the rules of the channel price). */
public class ChannelPriceSetTest {

    private static final List<String> GROUPS = List.of("EBAY_A", "EBAY_B");

    @Test
    void priceSetKeepsItsArgumentsAndAddsTaxInPriceAndChannelId() {
        Set<String> names = new java.util.HashSet<>();
        Set<String> required = new java.util.HashSet<>();
        McpTool tool = null;
        for (java.lang.reflect.Method m : CatalogMcp.class.getDeclaredMethods()) {
            McpTool a = m.getAnnotation(McpTool.class);
            if (a != null && "product".equals(a.topic()) && "price_set".equals(a.name())) {
                tool = a;
                for (java.lang.reflect.Parameter p : m.getParameters()) {
                    McpParam mp = p.getAnnotation(McpParam.class);
                    if (mp != null) {
                        names.add(mp.name());
                        if (mp.required()) required.add(mp.name());
                    }
                }
            }
        }
        assertNotNull(tool);
        assertFalse(tool.readOnly());
        assertTrue(names.containsAll(Set.of("productId", "price", "currencyUomId", "productStoreGroupId", "taxInPrice", "channelId")));
        assertEquals(Set.of("productId", "price"), required);
    }

    @Test
    void taxInPriceIsYNOrEmpty() throws Exception {
        assertNull(CatalogMcp.cleanTaxInPrice(null));
        assertNull(CatalogMcp.cleanTaxInPrice(" "));
        assertEquals("Y", CatalogMcp.cleanTaxInPrice("y"));
        assertEquals("N", CatalogMcp.cleanTaxInPrice("N"));
        assertThrows(McpToolException.class, () -> CatalogMcp.cleanTaxInPrice("yes"));
    }

    @Test
    void taxInclusiveChannelGetsAPriceWithTax() throws Exception {
        CatalogMcp.ChannelPriceTarget t = CatalogMcp.channelPriceTarget("ebay-de", "EUR", true, null, GROUPS, null, null);
        assertEquals("EUR", t.currencyUomId);
        assertEquals("EBAY_A", t.productStoreGroupId);
        assertEquals("Y", t.taxInPrice);
    }

    @Test
    void taxExclusiveChannelGetsAPriceWithoutTax() throws Exception {
        CatalogMcp.ChannelPriceTarget t = CatalogMcp.channelPriceTarget("ebay-us", "USD", false, "EBAY_B", GROUPS, "usd", "N");
        assertEquals("USD", t.currencyUomId);
        assertEquals("EBAY_B", t.productStoreGroupId);
        assertEquals("N", t.taxInPrice);
    }

    @Test
    void aWrongTaxFlagIsRefusedAndNeverConverted() {
        McpToolException e = assertThrows(McpToolException.class,
                () -> CatalogMcp.channelPriceTarget("ebay-de", "EUR", true, null, GROUPS, null, "N"));
        assertTrue(e.getMessage().contains("with tax"));
        assertThrows(McpToolException.class, () -> CatalogMcp.channelPriceTarget("ebay-us", "USD", false, null, GROUPS, null, "Y"));
    }

    @Test
    void aWrongCurrencyIsRefused() {
        McpToolException e = assertThrows(McpToolException.class,
                () -> CatalogMcp.channelPriceTarget("ebay-de", "EUR", true, null, GROUPS, "USD", null));
        assertTrue(e.getMessage().contains("EUR"));
    }

    @Test
    void theStoreGroupMustBelongToTheChannelStore() throws Exception {
        assertThrows(McpToolException.class, () -> CatalogMcp.channelPriceTarget("ebay-de", "EUR", true, "OTHER", GROUPS, null, null));
        assertEquals("_NA_", CatalogMcp.channelPriceTarget("ebay-de", "EUR", true, null, List.of(), null, null).productStoreGroupId);
    }

    @Test
    void aChannelPriceIsAlwaysDefaultPricePurchase() throws Exception {
        CatalogMcp.requireDefaultPurchase(null, null);
        CatalogMcp.requireDefaultPurchase("DEFAULT_PRICE", "PURCHASE");
        assertThrows(McpToolException.class, () -> CatalogMcp.requireDefaultPurchase("LIST_PRICE", null));
        assertThrows(McpToolException.class, () -> CatalogMcp.requireDefaultPurchase(null, "RECURRING_CHARGE"));
    }

    @Test
    void channelsWithTheSameCurrencyAndAnotherTaxRuleAreRefused() throws Exception {
        CatalogMcp.checkTaxConflict("ebay-de", "EUR", true, List.<String[]>of(new String[] {"ebay-fr", "EUR", "Y"}, new String[] {"ebay-gb", "GBP", "N"}));
        McpToolException e = assertThrows(McpToolException.class,
                () -> CatalogMcp.checkTaxConflict("ebay-de", "EUR", true, List.<String[]>of(new String[] {"x-eu", "EUR", "N"})));
        assertTrue(e.getMessage().contains("x-eu"));
    }
}
