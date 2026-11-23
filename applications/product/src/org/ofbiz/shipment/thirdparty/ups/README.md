# UPS integration (REST)

The UPS integration uses the UPS REST APIs. UPS ended the XML API with an access key in 2024.
The code does not read the access key, the user ID, or the password any more.

## What the seller needs from UPS

1. A UPS developer account at developer.ups.com.
2. A developer app with the OAuth client credentials flow. The app gives a client ID and a client secret.
3. The UPS shipper account number (6 characters). The app must link to this account.
4. For the test: the same steps in the test environment. The test host is `wwwcie.ups.com`.

## Config fields

The entity `ShipmentGatewayUps` holds the fields. Each new field has a `shipment.properties` key as a fallback.
The fallback applies when the entity field is empty. The repository holds no credential.

| Entity field | Property key | Meaning |
|---|---|---|
| `clientId` | `shipment.ups.client.id` | OAuth client ID of the UPS app. The field is encrypted. |
| `clientSecret` | `shipment.ups.client.secret` | OAuth client secret of the UPS app. The field is encrypted. |
| `baseUrl` | `shipment.ups.base.url` | `https://onlinetools.ups.com` for production. `https://wwwcie.ups.com` for test. |
| `apiVersion` | `shipment.ups.api.version` | Version path of the APIs. The default is `v2409`. |
| `shipperNumber` | `shipment.ups.shipper.number` | UPS shipper account number. |
| `billShipperAccountNumber` | `shipment.ups.bill.shipper.account.number` | Account that pays the shipment. The default is the shipper number. |
| `connectTimeout` | `shipment.ups.connect.timeout` | Timeout in seconds. |

The other fields did not change: pickup type, customer classification, estimate weights, COD, and certification files.
The field `connectUrl` is retired. The fields `accessLicenseNumber`, `accessUserId`, and `accessPassword` are removed.

## How the code works

- `UpsRestClient` gets an OAuth token with `POST /security/v1/oauth/token` and keeps it in a cache.
  The client gets a new token 60 seconds before the expiry. After a 401 answer, the client gets a new token and tries once more.
- `UpsRestMapper` changes Scipio values to UPS JSON and UPS JSON to Scipio values. It has no network access.
- `UpsServices` has the service methods. The service names and their IN and OUT attributes did not change.

## Service list

| Service | UPS API | Note |
|---|---|---|
| `upsRateEstimate` | Rating | Calls `upsRateEstimateByPostalCode`. |
| `upsRateEstimateByPostalCode` | Rating `Rate` or `Shop` | Mode `Shop` gives all service codes in `upsRateCodeMap`. |
| `upsShipmentAlternateRatesEstimate` | Rating `Shop` | Uses the negotiated rate when UPS returns it. |
| `upsShipmentConfirm` | Shipping `ship` | One call makes the shipment and the labels. The service stores the costs, the tracking numbers, and the labels. The status becomes `SHRSCS_CONFIRMED`. |
| `upsShipmentAccept` | none | The REST API has no accept step. The service checks the stored labels and sets `SHRSCS_ACCEPTED`. It makes no UPS call. |
| `upsVoidShipment` | Shipping `void/cancel` | The status becomes `SHRSCS_VOIDED`. |
| `upsTrackShipment` | Tracking | The result also has the list `trackingActivities`. |
| `upsAddressValidation` | Address Validation | A regional request with city, state, and postal code. The result list `matches` keeps the old keys. |
| `upsEmailReturnLabel` | none | DEPRECATED. The service returns an error. The REST integration has no return label e-mail. |

## Test

The tests use recorded JSON files from the UPS OpenAPI examples. No test makes a live call.
Run `./gradlew :applications:product:test --tests '*UpsRestTest*'`.

## Live test

1. Set `clientId`, `clientSecret`, `shipperNumber`, and `baseUrl` (`https://wwwcie.ups.com`) in `ShipmentGatewayUps`.
2. Call `upsRateEstimateByPostalCode` with mode `Shop`.
3. Call `upsShipmentConfirm`, then `upsShipmentAccept`, then `upsVoidShipment` for a test shipment.
4. The test environment accepts only some addresses. Address Validation in the test environment works for the states NY and CA.
