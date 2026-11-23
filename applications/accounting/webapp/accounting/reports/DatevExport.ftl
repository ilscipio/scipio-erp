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
<#-- DATEV export (EXTF): download of Buchungsstapel, Debitoren/Kreditoren and Kontenbeschriftungen; DATEV settings of the organization. -->
<#assign s = datevSetting!{}>
<@section title=uiLabelMap.DatevExport>
    <p>${uiLabelMap.DatevExportHelp}</p>
    <@form method="post" action=makePageUrl("exportDatevFile") name="DatevExportForm" id="DatevExportForm">
        <@field type="hidden" name="organizationPartyId" value=(organizationPartyId!"")/>
        <@field type="datetime" dateType="date" name="fromDate" label=uiLabelMap.CommonFromDate value=defaultFromDate required=true/>
        <@field type="datetime" dateType="date" name="thruDate" label=uiLabelMap.CommonThruDate value=defaultThruDate required=true/>
        <@field type="select" name="dataCategory" label=uiLabelMap.DatevDataCategory>
            <option value="ALL">${uiLabelMap.DatevDataCategoryAll}</option>
            <option value="BOOKINGS">${uiLabelMap.DatevDataCategoryBookings}</option>
            <option value="DEBTORS_CREDITORS">${uiLabelMap.DatevDataCategoryParties}</option>
            <option value="ACCOUNT_LABELS">${uiLabelMap.DatevDataCategoryAccounts}</option>
        </@field>
        <@field type="checkbox" name="includeExported" value="Y" label=uiLabelMap.DatevIncludeExported/>
        <@field type="checkbox" name="markExported" value="Y" label=uiLabelMap.DatevMarkExported tooltip=uiLabelMap.DatevMarkExportedHelp/>
        <@field type="submit" text=uiLabelMap.DatevDownload class="+${styles.link_run_sys!} ${styles.action_export!}"/>
    </@form>
</@section>

<@section title=uiLabelMap.DatevSettings>
    <@form method="post" action=makePageUrl("updateDatevExportSetting") name="DatevSettingForm" id="DatevSettingForm">
        <@field type="hidden" name="organizationPartyId" value=(organizationPartyId!"")/>
        <@field type="text" name="consultantNumber" label=uiLabelMap.DatevConsultantNumber value=(s.consultantNumber!"") maxlength=7/>
        <@field type="text" name="clientNumber" label=uiLabelMap.DatevClientNumber value=(s.clientNumber!"") maxlength=5/>
        <@field type="select" name="accountLength" label=uiLabelMap.DatevAccountLength>
            <#list 4..8 as n><option value="${n}"<#if (s.accountLength!4)?string == n?string> selected="selected"</#if>>${n}</option></#list>
        </@field>
        <@field type="select" name="chartCode" label=uiLabelMap.DatevChart>
            <#list ["", "03", "04", "07"] as c><option value="${c}"<#if (s.chartCode!"") == c> selected="selected"</#if>>${(c?has_content)?then("SKR " + c, uiLabelMap.DatevChartOwn)}</option></#list>
        </@field>
        <@field type="text" name="dictationCode" label=uiLabelMap.DatevDictationCode value=(s.dictationCode!"") maxlength=4/>
        <@field type="select" name="personalAccounts" label=uiLabelMap.DatevPersonalAccounts tooltip=uiLabelMap.DatevPersonalAccountsHelp>
            <option value="Y"<#if (s.personalAccounts!"Y") == "Y"> selected="selected"</#if>>${uiLabelMap.CommonYes}</option>
            <option value="N"<#if (s.personalAccounts!"Y") == "N"> selected="selected"</#if>>${uiLabelMap.CommonNo}</option>
        </@field>
        <@field type="text" name="debtorFrom" label=uiLabelMap.DatevDebtorFrom value=(s.debtorFrom!"")/>
        <@field type="text" name="creditorFrom" label=uiLabelMap.DatevCreditorFrom value=(s.creditorFrom!"")/>
        <@field type="select" name="foldTax" label=uiLabelMap.DatevFoldTax tooltip=uiLabelMap.DatevFoldTaxHelp>
            <option value="Y"<#if (s.foldTax!"Y") == "Y"> selected="selected"</#if>>${uiLabelMap.CommonYes}</option>
            <option value="N"<#if (s.foldTax!"Y") == "N"> selected="selected"</#if>>${uiLabelMap.CommonNo}</option>
        </@field>
        <@field type="select" name="lockBookings" label=uiLabelMap.DatevLockBookings>
            <option value="N"<#if (s.lockBookings!"N") == "N"> selected="selected"</#if>>${uiLabelMap.CommonNo}</option>
            <option value="Y"<#if (s.lockBookings!"N") == "Y"> selected="selected"</#if>>${uiLabelMap.CommonYes}</option>
        </@field>
        <@field type="text" name="fiscalYearStart" label=uiLabelMap.DatevFiscalYearStart value=(s.fiscalYearStart!"") maxlength=4 tooltip=uiLabelMap.DatevFiscalYearStartHelp/>
        <@field type="submit" text=uiLabelMap.CommonSave class="+${styles.link_run_sys!} ${styles.action_update!}"/>
    </@form>
    <p>${uiLabelMap.DatevPartyAccounts}: ${datevPartyAccountCount!0}</p>
</@section>

<#if datevBatches?has_content>
<@section title=uiLabelMap.DatevBatches>
    <@table type="data-list">
        <@thead><@tr><@th>${uiLabelMap.CommonId}</@th><@th>${uiLabelMap.CommonFromDate}</@th><@th>${uiLabelMap.CommonThruDate}</@th><@th>${uiLabelMap.DatevTransactions}</@th><@th>${uiLabelMap.DatevRows}</@th><@th>${uiLabelMap.CommonCreatedDate}</@th><@th>${uiLabelMap.CommonCreatedBy}</@th></@tr></@thead>
        <#list datevBatches as b>
            <@tr><@td>${b.datevExportBatchId}</@td><@td>${b.fromDate?string("yyyy-MM-dd")}</@td><@td>${b.thruDate?string("yyyy-MM-dd")}</@td><@td>${b.transCount!}</@td><@td>${b.rowCount!}</@td><@td>${b.createdDate!}</@td><@td>${b.createdByUserLogin!}</@td></@tr>
        </#list>
    </@table>
</@section>
</#if>
