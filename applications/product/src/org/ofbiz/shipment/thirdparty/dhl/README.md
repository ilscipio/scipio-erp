# DHL Express integration (MyDHL API, REST)

The DHL Express integration uses the MyDHL API. The old Airborne XML gateway (ShipIT) is dead.
The code does not read the old fields `accessUserId`, `accessPassword`, `accessAccountNbr`, `accessShippingKey`, `headVersion`, `headAction`, `rateEstimateTemplate`, and `connectUrl`.
The data file `ApiSchemaDhl.xml` holds the old XML templates. No code uses it.

## What the seller needs from DHL

1. A DHL Express customer account number (9 digits).
2. MyDHL API access. Ask for it in the DHL developer portal (developer.dhl.com, "DHL Express - MyDHL API"). DHL approves it.
3. The API key and the API secret of the MyDHL API. They are the user name and the password of the HTTP Basic auth.
4. For the test: the test host `https://express.api.dhl.com/mydhlapi/test`. The mock host is `https://api-mock.dhl.com/mydhlapi`.

## Config fields

The entity `ShipmentGatewayDhl` holds the fields. Each field has a `shipment.properties` key as a fallback.
The fallback applies when the entity field is empty. The repository holds no credential.

| Entity field | Property key | Meaning |
|---|---|---|
| `baseUrl` | `shipment.dhl.base.url` | `https://express.api.dhl.com/mydhlapi` for production. `https://express.api.dhl.com/mydhlapi/test` for test. The default is the test host. |
| `apiKey` | `shipment.dhl.api.key` | MyDHL API key. The field is encrypted. The column type is `very-long` (TEXT), so the cipher text fits. |
| `apiSecret` | `shipment.dhl.api.secret` | MyDHL API secret. The field is encrypted. The column type is `very-long`. |
| `accountNumber` | `shipment.dhl.account.number` | DHL Express account number. |
| `connectTimeout` | `shipment.dhl.connect.timeout` | Timeout in seconds. |
| `labelImageFormat` | `shipment.dhl.label.image.format` | `pdf` (default), `png`, `zpl` or `lp2`. |
| none | `shipment.dhl.estimate.length`, `.width`, `.height` | Package size in cm for the rate estimate and for a package without a size. The default is 20 x 15 x 10. |

## How the code works

- `DhlRestClient` sends HTTP Basic auth with the API key and the API secret. The API has no token, so the client has no token cache and no lock.
- `DhlRestMapper` changes Scipio values to MyDHL JSON and MyDHL JSON to Scipio values. It has no network access. It uses metric units only.
- `DhlServices` has the service methods. The service names `dhlRateEstimate`, `dhlShipmentConfirm` and `dhlRegisterAccount` did not change.
- The carrier service code of `CarrierShipmentMethod` is the MyDHL product code (for example `P`, `D`, `N`).
- The weight and size convert to kg and cm from the Scipio units (`WT_g`, `WT_lb`, `WT_oz`, `LEN_mm`, `LEN_m`, `LEN_in`, `LEN_ft`).
- A shipment needs customs data when the countries differ and not both countries are in the EU. Then the service sends the customs lines from the shipment items.

## Service list

| Service | MyDHL API | Note |
|---|---|---|
| `dhlRateEstimate` | `GET /rates` | One piece with the whole shippable weight. The result has `dhlRateCodeMap` (product code to price). The price is in the billing currency of the account. |
| `dhlShipmentConfirm` | `POST /shipments` | One call makes the shipment and the label. The service stores the tracking numbers and the label PDF. The first package holds the label file of all packages. The dispatch confirmation number goes to `trackingDigest`. The status becomes `SHRSCS_CONFIRMED`. |
| `dhlCancelPickup` | `DELETE /pickups/{number}` | NEW. The API has no call to delete a shipment or a label. It only cancels a pickup booking. The service does not change the status. |
| `dhlTrackShipment` | `GET /shipments/{number}/tracking` | NEW. The result has the list `trackingActivities`. |
| `dhlRegisterAccount` | none | DEPRECATED. The service returns an error. The MyDHL API has no account registration. |

The services `dhlShipmentConfirm`, `dhlCancelPickup` and `dhlTrackShipment` have `auth="true"` and a `facilityGenericPermission` check.

## Test

The tests use recorded JSON files from the MyDHL OpenAPI examples. No test makes a live call.
Run `gradlew.bat :applications:product:test --tests "*DhlRestTest*"`.
The fixtures come from the MyDHL OpenAPI file v2.7.0. The current version is newer (v2.13). Compare the paths and the field names with the new file before a release.

## Live test

1. Set `apiKey`, `apiSecret`, `accountNumber` and `baseUrl` (test host) in `ShipmentGatewayDhl`.
2. Make a `CarrierShipmentMethod` for carrier `DHL` with the carrier service code `P` (or another product of the account).
3. Call `dhlRateEstimate`, then `dhlShipmentConfirm` for a test shipment, then `dhlTrackShipment`.
4. The test host accepts only the test account of DHL. Ask DHL for it.
