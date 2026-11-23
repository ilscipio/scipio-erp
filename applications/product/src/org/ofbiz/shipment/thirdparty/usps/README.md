# USPS integration (USPS APIs v3)

USPS turned off Web Tools (XML, `ShippingAPI.dll`) on 25 January 2026.
This package now uses the USPS APIs v3. The APIs v3 use REST, JSON and OAuth 2.0.
The service names and the service attributes are the same as with Web Tools.
Only the transport and the mapping changed.

## What a seller needs from USPS

1. A USPS Customer Onboarding Portal account (https://developers.usps.com).
2. A developer app in the portal. The app gives a client ID (consumer key) and a client secret (consumer secret).
3. The APIs `Addresses`, `Domestic Prices`, `International Prices`, `Tracking`, `Labels` and `Payments` on the app.
4. For labels: a CRID (Customer Registration ID), a MID (Mailer ID) and a payment account.
   The payment account is an EPS account, a permit or a meter. USPS bills each label to this account.
5. Optional, for contract prices: the same payment account number. Without an account, the rates are retail rates.

USPS has two hosts:

| Mode | Host |
|---|---|
| Production | `https://apis.usps.com` |
| Test | `https://apis-tem.usps.com` |

The test host needs its own app credentials from the USPS test environment.

## Config fields

The config is in the entity `ShipmentGatewayUsps`.
The service reads the entity field first.
When the entity field is empty, the service reads the key of `shipment.properties`.
The repository holds no credential. All credential values are empty.

| Entity field | `shipment.properties` key | Meaning |
|---|---|---|
| `accessUserId` | `shipment.usps.access.userid` | OAuth client ID. The entity stores it encrypted. |
| `accessPassword` | `shipment.usps.access.password` | OAuth client secret. The entity stores it encrypted. |
| `test` | `shipment.usps.test` | `Y` uses the test host. `N` uses the production host. |
| `connectUrl` | `shipment.usps.connect.url` | API base URL. Leave it empty to use the host of the mode. A Web Tools URL (`shippingapis.com`) is ignored. |
| `connectTimeout` | `shipment.usps.connect.timeout` | Timeout in seconds. Default is 60. |
| `crid` | `shipment.usps.crid` | Customer Registration ID. |
| `mid` | `shipment.usps.mid` | Mailer ID of the label owner. |
| `manifestMid` | `shipment.usps.manifestmid` | Manifest MID. Default is the MID. |
| `paymentAccountNumber` | `shipment.usps.payment.account.number` | Payment account number. The entity stores it encrypted. |
| `paymentAccountType` | `shipment.usps.payment.account.type` | `EPS`, `PERMIT` or `METER`. Default is `EPS`. |
| `labelFormat` | `shipment.usps.label.format` | Label image type: `PDF` (default), `ZPL203DPI`, `ZPL300DPI`, `PNG`, `JPG` or `TIFF`. `ZPL` means `ZPL203DPI`. |
| `maxEstimateWeight` | `shipment.usps.max.estimate.weight` | Estimate splits into packages of this weight in pounds. Default is 70. |
| (none) | `shipment.usps.default.length`, `.width`, `.height` | Package size in inches. The services use it when the package has no box type. Defaults are 12, 9 and 6. |

`connectUrlLabels` has no function now. Labels use the base URL.


Length limit: the columns `accessUserId` and `accessPassword` have the type `value` (VARCHAR 255). Cipher text is longer than the plain text. A secret of more than about 150 characters does not fit. The column `paymentAccountNumber` has the type `very-long` (TEXT) and has no limit.

## How the services call USPS

- `UspsConfig` reads the config.
- `UspsApiClient` sends the calls with the Java `HttpClient` and reads the JSON with Jackson.
- The client gets an OAuth token with the client credentials grant (`POST /oauth2/v3/token`).
  It keeps the token in a cache. It gets a new token 120 seconds before the token expires.
  It gets a new token one time when a call returns HTTP 401.
- For labels, the client first sets the payment account (`POST /payments/v3/payment-authorization`).
  It keeps the payment token for 7 hours. USPS payment tokens last 8 hours.
- `UspsV3` has the mapping code. It makes no call.

## Services

| Service | v3 API | Note |
|---|---|---|
| `uspsRateInquire` | Domestic Prices, `POST /prices/v3/total-rates/search` | Rate estimate for a cart. It adds the price of each package. |
| `uspsInternationalRateInquire` | International Prices, `POST /international-prices/v3/total-rates/search` | The destination country is the ISO alpha-2 code of the Geo. Global Express Guaranteed ended on 29 September 2024. The service returns an error for it. |
| `uspsDomesticRate` | Domestic Prices, total-rates | `restrictionCodes` and `restrictionDesc` stay empty. |
| `uspsUpdateShipmentRateInfo` | Domestic Prices, total-rates | Writes `packageTransportCost`, `actualTransportCost` and `carrierDeliveryZone`. It clears the restriction fields. |
| `uspsTrackConfirm` | Tracking, `GET /tracking/v3/tracking/{number}?expand=DETAIL` | |
| `uspsAddressValidation` | Addresses, `GET /addresses/v3/address` | `address1` is the street. `address2` is the unit (the secondary address). |
| `uspsCityStateLookup` | Addresses, `GET /addresses/v3/city-state` | |
| `uspsDeliveryConfirmation` | Labels, `POST /labels/v3/label` | New function. It creates one domestic label for each package of the route segment. It stores the tracking number and the label image in `ShipmentPackageRouteSeg`. |
| `uspsLabelCreate` | Labels, `POST /labels/v3/label` | New service. It creates one domestic label from address and package attributes. |
| `uspsLabelCancel` | Labels, `DELETE /labels/v3/label/{trackingNumber}` | New service. It cancels a label. A label that USPS manifested gets a refund request (`status` is `DISPUTED` and `disputeId` is set). |
| `uspsDumpShipmentLabelImages` | none | Local helper. It writes the label images to files. |

### Deprecated services

These services have no function in the USPS APIs v3 as used here. They return an error:

- `uspsPriorityMailStandard` and `uspsPackageServicesStandard`. The USPS Service Standards API is not connected.
- `uspsPriorityMailInternationalLabel`. The USPS International Labels API needs customs data and is not connected.

### Service codes

The rate services read `CarrierShipmentMethod.carrierServiceCode`.
The code is a Web Tools name or a v3 mail class.

| Code | Mail class |
|---|---|
| `PRIORITY` | `PRIORITY_MAIL` |
| `EXPRESS` | `PRIORITY_MAIL_EXPRESS` |
| `PARCEL`, `FIRST CLASS`, `ONLINE`, `GROUND` | `USPS_GROUND_ADVANTAGE` |
| `MEDIA` | `MEDIA_MAIL` |
| `LIBRARY` | `LIBRARY_MAIL` |
| `BPM` | `BOUND_PRINTED_MATTER` |
| a v3 name such as `USPS_GROUND_ADVANTAGE` | no change |

International codes `1` and `10` map to `PRIORITY_MAIL_EXPRESS_INTERNATIONAL`.
Codes `2`, `8`, `9`, `11` and `16` map to `PRIORITY_MAIL_INTERNATIONAL`.
Codes `13`, `14` and `15` map to `FIRST-CLASS_PACKAGE_INTERNATIONAL_SERVICE`.

## Tests

The tests are in `applications/product/test/org/ofbiz/shipment/thirdparty/usps`.
They use JSON fixtures in the folder `fixtures`. The fixtures follow the USPS OpenAPI examples.
No test calls a live USPS host.

Run the tests with JDK 17:

    ./gradlew :applications:product:test --tests "org.ofbiz.shipment.thirdparty.usps.*"
