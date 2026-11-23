# DHL Germany integration (Parcel DE Shipping API v2, REST)

This integration replaces the DHL business customer SOAP interface (GVAPI 2.0, add-on `dhl_de`). DHL turned the SOAP interface off in 2026.
The code does not use the old `dhl_de.properties` values.

## What the seller needs from DHL

1. A DHL business customer account (Geschaeftskundenportal) with a user and a password (GKP user).
2. A billing number (Abrechnungsnummer) with 14 characters: EKP (10 digits), procedure (2 digits, for example `01`), participation (2 digits).
3. An app in the DHL developer portal (developer.dhl.com) for "Parcel DE Shipping (Post & Parcel Germany)". The app gives an API key and an API secret.
4. For the test: the sandbox host `https://api-sandbox.dhl.com`. The sandbox has its own test credentials in the developer portal.

## Config fields

The entity `ShipmentGatewayDhlDe` holds the fields. The config type is `DHL_DE`. Each field has a `shipment.properties` key as a fallback.
The fallback applies when the entity field is empty. The repository holds no credential.

| Entity field | Property key | Meaning |
|---|---|---|
| `baseUrl` | `shipment.dhlde.base.url` | `https://api-eu.dhl.com` for production. `https://api-sandbox.dhl.com` for the sandbox. The default is the sandbox. |
| `apiKey` | `shipment.dhlde.api.key` | API key. It goes in the header `dhl-api-key` and is the OAuth client ID. The field is encrypted. |
| `apiSecret` | `shipment.dhlde.api.secret` | API secret (OAuth client secret). The field is encrypted. |
| `userName` | `shipment.dhlde.user.name` | Business customer portal user. The field is encrypted. |
| `password` | `shipment.dhlde.password` | Business customer portal password. The field is encrypted. |
| `billingNumber` | `shipment.dhlde.billing.number` | Billing number (14 characters). |
| `product` | `shipment.dhlde.product` | Default product, for example `V01PAK`. |
| `profile` | `shipment.dhlde.profile` | User group profile. The default is `STANDARD_GRUPPENPROFIL`. |
| `connectTimeout` | `shipment.dhlde.connect.timeout` | Timeout in seconds. |

The four encrypted fields have the column type `very-long` (TEXT), so the cipher text fits.

## How the code works

- `DhlDeRestClient` gets an OAuth token with the password grant (`POST /parcel/de/account/auth/ropc/v1/token`).
  The client keeps the token in a cache and gets a new one 60 seconds before the expiry. There is one lock for each credential set.
  After a 401 answer, the client gets a new token and tries once more. Each call also sends the header `dhl-api-key`.
- `DhlDeMapper` changes Scipio values to the Parcel DE JSON and back. It has no network access.
  The API wants ISO alpha-3 country codes, millimetre and gram. The mapper converts them.
- `DhlDeServices` has the service methods.
- The carrier service code of `CarrierShipmentMethod` is the DHL product (for example `V01PAK`, `V53WPAK`).
  Without a carrier service code, the config field `product` applies.
- The billing number belongs to one procedure. For another product, the mapper replaces the procedure (characters 11 and 12) and keeps the EKP and the participation.
  Check this rule with the billing numbers of the seller.
- The route segment carrier is `DHL` or `DHL_DE`. The gateway config of the product store decides which API a shipment uses.

## Service list

| Service | API | Note |
|---|---|---|
| `dhlDeShipmentCreate` | `POST /orders` | One call makes the shipment and the label (PDF). The route segment must have one package. The service stores the shipment number in `trackingIdNumber`, the routing code in `trackingDigest` and the label in `labelImage`. The status becomes `SHRSCS_CONFIRMED`. A shipment to a country outside the EU gets customs data from the shipment items. |
| `dhlDeShipmentDelete` | `DELETE /orders` | Works only before the manifest (end of day). The status becomes `SHRSCS_VOIDED`. |
| `dhlDeLabelGet` | `GET /orders` | Gets the label of an existing shipment again and stores it. |
| `dhlDeTrack` | DHL Shipment Tracking API (`GET /track/shipments`, service `parcel-de`) | The API key is enough. The result has `trackingSummary` and the list `trackingActivities`. This API is not in the Parcel DE Shipping OpenAPI file. The fixture follows the public description by hand. Check it in the live test. |

All four services have `auth="true"` and a `facilityGenericPermission` check.
The return label (Parcel DE Returns, `services.dhlRetoure`) is not connected yet.
The end-of-day manifest (`/manifests`) is not connected yet.

## Test

The tests use recorded JSON files from the Parcel DE Shipping OpenAPI examples (v2.2.0). No test makes a live call.
Run `gradlew.bat :applications:product:test --tests "*DhlDeRestTest*"`.

## Live test

1. Set `apiKey`, `apiSecret`, `userName`, `password`, `billingNumber` and `baseUrl` (sandbox) in `ShipmentGatewayDhlDe`.
2. Make a `CarrierShipmentMethod` for carrier `DHL` with the carrier service code `V01PAK`.
3. Call `dhlDeShipmentCreate`, then `dhlDeLabelGet`, then `dhlDeTrack`, then `dhlDeShipmentDelete` for a test shipment.
4. The sandbox accepts only some billing numbers and addresses. Use the test data of the developer portal.
