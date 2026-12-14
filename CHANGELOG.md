# Changelog

All notable changes to `Paymos-labs/elm-paymos` are documented in this file.

## 1.0.0

- Initial Elm 0.19.1 package release targeting `package.elm-lang.org` with official `elm/*` dependencies only (pure Elm, zero ports, zero JS kernel code).
- `Paymos`: Canonical hosts (`https://api.paymos.io`, `https://checkout.paymos.io`, `https://app.paymos.io`), header constants (`X-Request-Timestamp`, `X-Webhook-Signature`, `X-Webhook-Id`), 5 supported assets (4 stablecoins `USDT`, `USDC`, `USD1`, `DAI` at 2 invoice decimals + gold-backed `XAUT` at 6 invoice decimals), 13 mainnet deposit networks (11 withdrawal networks; `NEAR` and `SUI` deposit-only), strict `validateCheckoutUrl` and `validatePathId`, and canonical `ErrorKind` HTTP status mapping.
- `Paymos.Canonical`: Pure-Elm FIPS 180-4 SHA-256, RFC 2104 HMAC-SHA256 (lowercase hex & RFC 4648 Base64), strict UTF-8 RFC 3986 percent-encoding, sorted `canonicalQuery`, constant-time UTF-16 code-unit comparison, and hardened `signRequest` passing all 3 request-signing conformance vectors (including empty `bodyHash` `""` for body-less requests).
- `Paymos.Webhook`: Fail-closed, constant-time `X-Webhook-Signature` verification (`verifySignature`) and envelope decoding (`verifyAndDecode`) passing all 17 webhook conformance vectors (16 TON raw/friendly/v1/v2 + 1 general dual-`v1=`), supporting multi-secret rotation, strict no-trim header parsing, malformed `v1=` rejection, duplicate `t=` rejection, and replay/future-skew enforcement.
- `Paymos.Routes`: Complete `/v1/...` and `/v1/sandbox/...` route builders with path ID validation, `elm/http` header conversion, JSON encoders/decoders for invoices (including 1–50 product line items), server-calculated refunds (enforcing rejected fields), withdrawals (rejecting deposit-only `NEAR` and `SUI`), payment channels, balances, server time, and RFC 9457 `ProblemDetails`.
