# Paymos-labs/elm-paymos

Official pure-Elm 0.19.1 package for the [Paymos](https://paymos.io) Merchant API v1 — canonical HMAC-SHA256 request signing, fail-closed constant-time webhook verification, domain types, checkout URL and path ID validators, route builders, and RFC 9457 `ProblemDetails` decoders.

Paymos is a custodial cryptocurrency payment processor supporting **4 stablecoins** (`USDT`, `USDC`, `USD1`, `DAI`) and **1 gold-backed asset** (`XAUT`) across **13 mainnet networks** for deposits (**11 networks for withdrawals** — `NEAR` and `SUI` are deposit-only), settling into a unified double-entry merchant balance per asset (kept separately in the Paymos ledger) with no forced conversion, no native gas coins, no card processing, no bank off-ramps, and no rolling reserves. Standard incoming processing fee is **1.0%** per settled transfer (floored/rounded down; configurable 0–100% payer pass-through; reduced down to **0.3%** on request for high-volume merchants), with **0% Paymos withdrawal commission** and disclosed subsidised network fees.

- Website: [paymos.io](https://paymos.io)
- Pricing: [paymos.io/pricing](https://paymos.io/pricing)
- API Overview: [paymos.io/docs/overview](https://paymos.io/docs/overview)
- Server SDKs: [paymos.io/docs/server-sdks](https://paymos.io/docs/server-sdks)
- Webhooks: [paymos.io/docs/webhooks](https://paymos.io/docs/webhooks)
- Webhook Verification Guide: [paymos.io/docs/webhooks/verify](https://paymos.io/docs/webhooks/verify)
- Supported Currencies & Networks: [paymos.io/docs/supported-currencies](https://paymos.io/docs/supported-currencies)
- Sandbox Testing: [paymos.io/docs/testing](https://paymos.io/docs/testing)
- Error Codes: [paymos.io/docs/errors/codes](https://paymos.io/docs/errors/codes)
- Terms & Privacy: [paymos.io/terms](https://paymos.io/terms) · [paymos.io/privacy](https://paymos.io/privacy)

## Security Notice: Keep Merchant Secrets Off the Browser

Elm applications commonly compile to client-side JavaScript running in public browsers. **Never embed Paymos API secrets (`sk_*`) or webhook signing secrets (`whsec_*`) in browser-delivered Elm bundles.**

- Use **`Paymos`** (`Asset`, `Network`, `validateCheckoutUrl`, `validatePathId`, `ErrorKind`) and **`Paymos.Routes`** response decoders safely in any browser or server Elm application.
- Run **`Paymos.Canonical.signRequest`** and **`Paymos.Webhook.verifySignature` / `verifyAndDecode`** strictly in server-side, Node.js, or headless worker runtimes (`Platform.worker`) where merchant credentials remain private.

## Installation

```bash
elm install Paymos-labs/elm-paymos
```

Requires **Elm 0.19.1**. Depends exclusively on official `elm/*` packages (`elm/core`, `elm/http`, `elm/json`, `elm/url`) with zero ports and zero JavaScript kernel code.

## Modules

| Module | Purpose |
|---|---|
| `Paymos` | Canonical hosts (`https://api.paymos.io`, `https://checkout.paymos.io`, `https://app.paymos.io`), header constants, `Asset` (4 stablecoins + gold-backed `XAUT`), `Network` (13 deposit / 11 withdrawal), `validateCheckoutUrl`, `validatePathId`, and `ErrorKind` status classification. |
| `Paymos.Canonical` | Pure-Elm FIPS 180-4 SHA-256, RFC 2104 HMAC-SHA256 (hex & RFC 4648 Base64), strict UTF-8 RFC 3986 percent-encoding, sorted `canonicalQuery`, constant-time equality, and `signRequest`. |
| `Paymos.Webhook` | Fail-closed, constant-time `X-Webhook-Signature` (`t=...,v1=...`) verifier (`verifySignature`) and envelope decoder (`verifyAndDecode`) supporting secret rotation, dual-`v1=` headers, strict header grammar (no trimming), and replay/future-skew enforcement. |
| `Paymos.Routes` | Canonical `/v1/...` and `/v1/sandbox/...` route builders, `elm/http` header builder (`signedHttpHeaders`), JSON encoders/decoders for invoices, server-calculated refunds (enforcing forbidden fields), withdrawals, payment channels, balances, server time, and RFC 9457 `ProblemDetails`. |

## Quick Start

Both Production (`pk_live_*` / `rk_live_*`) and Sandbox (`pk_test_*` / `rk_test_*`) credentials target the single canonical API host `https://api.paymos.io`.

### 1. Sign a Merchant API Request (Server / Worker Runtime)

```elm
import Json.Encode as Encode
import Paymos.Canonical as Canonical
import Paymos.Routes as Routes


signCreateInvoice : String -> String -> String -> Result String Canonical.SignedHeaders
signCreateInvoice apiKey apiSecret unixTimestamp =
    Routes.encodeCreateInvoice
        { projectId = "prj_example123"
        , amount = "49.50"
        , currency = "USD"
        , externalOrderId = "order-2026-0001"
        , products =
            Just
                [ { title = "Studio Pro"
                  , description = Just "One-month access"
                  , quantity = 1
                  , unitAmount = "49.50"
                  }
                ]
        }
        |> Result.andThen
            (\bodyValue ->
                Canonical.signRequest
                    { apiKey = apiKey
                    , apiSecret = apiSecret
                    , timestamp = unixTimestamp
                    , method = "POST"
                    , path = Routes.invoicesPath
                    , query = []
                    , body = Encode.encode 0 bodyValue
                    }
            )
```

Convert `SignedHeaders` to `elm/http` headers with `Routes.signedHttpHeaders` (`Authorization: HMAC-SHA256 {api_key}:{signature}` and `X-Request-Timestamp: {unix_seconds}`) and build a validated target URL (`Result String String`) with `Routes.endpointUrl Routes.invoicesPath []`.

For body-less requests (such as `GET /v1/time` or `POST /v1/invoices/{id}/cancel`), pass `body = ""` — `signRequest` uses the empty string `""` as `bodyHash` (never `sha256("")`) per the Paymos wire contract.

### 2. Verify and Decode an Incoming Webhook (`X-Webhook-Signature`)

Always pass the **exact raw UTF-8 HTTP request body** and the untrimmed `X-Webhook-Signature` header value to `Paymos.Webhook.verifyAndDecode`. Deduplicate deliveries using `event.eventId` from the verified payload (use `X-Webhook-Id` only for logging).

```elm
import Paymos
import Paymos.Webhook as Webhook


handleWebhook : List String -> String -> String -> Int -> Result Webhook.WebhookError Webhook.WebhookEvent
handleWebhook activeSecrets signatureHeader rawBody nowEpochSeconds =
    Webhook.verifyAndDecode
        { secrets = activeSecrets
        , header = signatureHeader
        , rawBody = rawBody
        , toleranceSeconds = Paymos.defaultWebhookToleranceSeconds
        , nowEpochSeconds = nowEpochSeconds
        }
```

### 3. Validate Hosted Checkout URLs in Browser Apps

Before redirecting a payer to `invoice.paymentUrl`, validate that the URL targets `https://` on `checkout.paymos.io`, `pay.paymos.io`, `paymos.io`, or a valid `*.paymos.io` subdomain with no userinfo, explicit port, whitespace, control characters, or path traversal:

```elm
import Paymos


safeCheckoutRedirect : String -> Result String String
safeCheckoutRedirect paymentUrl =
    Paymos.validateCheckoutUrl paymentUrl
```

### 4. Server-Calculated Refunds & RFC 9457 Problem Details

Refund amount, asset, network, and recipient (`first_sender`) are calculated server-side by Paymos:

```elm
import Json.Encode as Encode
import Paymos.Routes as Routes


createFullRefundBody : Result String String
createFullRefundBody =
    Routes.encodeCreateRefund
        { invoiceId = "inv_74BPZFhr9qy9Uz2fbRkdJX"
        , mode = Routes.FullRefund
        , externalOrderId = "refund-order-1"
        }
        |> Result.map (Encode.encode 0)
```

Decode API errors into typed `ProblemDetails` (covering both flat conflict errors and multi-error validation payloads) with `Routes.problemDetailsDecoder`.

## Supported Assets & Networks

- **4 Stablecoins (2 invoice decimals):** `USDT`, `USDC`, `USD1`, `DAI`
- **1 Gold-backed Asset (6 invoice decimals):** `XAUT`
- **13 Mainnet Deposit Networks:** `TRC20`, `ERC20`, `BEP20`, `POLYGON`, `ARBITRUM`, `OPTIMISM`, `BASE`, `TON`, `AVAX`, `SOL`, `NEAR`, `SUI`, `PLASMA`
- **11 Mainnet Withdrawal Networks:** all deposit networks except `NEAR` and `SUI` (deposit-only)

See [Supported Currencies](https://paymos.io/docs/supported-currencies) for the complete asset-network matrix and all 45 supported ISO 4217 fiat invoicing currencies.

## Testing & Verification

The self-contained `elm-test` suite verifies all **20/20** official Paymos SDK conformance vectors (3 canonical request-signing vectors, 16 TON webhook vectors across raw/friendly/v1/v2 formats, and 1 general dual-`v1=` webhook vector), NIST/RFC 4231 SHA-256 & HMAC-SHA256 boundary vectors, adversarial webhook and URL/path hardening, refund contract enforcement, and RFC 9457 `ProblemDetails` decoding.

```bash
elm make --docs=docs.json
elm-test
```

## Support & License

- Documentation: [paymos.io/docs/overview](https://paymos.io/docs/overview)
- Support: `support@paymos.io`
- Security disclosures: `security@paymos.io` (see [SECURITY.md](SECURITY.md))
- Maintainer: Alex Volkov (`alex@paymos.io`) — Paymos Labs
- License: [MIT](LICENSE) — Copyright (c) 2026 Paymos Labs
