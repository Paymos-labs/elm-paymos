# Security Policy

## Reporting a Vulnerability

If you discover a security vulnerability in `Paymos-labs/elm-paymos`, please report it privately to **`security@paymos.io`** rather than opening a public GitHub issue.

Please include:

- Package version (`1.0.0`, etc.) and Elm version (`0.19.1`)
- Steps to reproduce or a minimal proof of concept
- Any relevant headers, payloads, or sanitized error outputs (never include live production keys)

Paymos Labs acknowledges security reports promptly and coordinates disclosure once a fix is verified.

## Credential Handling in Elm Applications

- **Never embed Paymos API secrets (`sk_*`) or webhook signing secrets (`whsec_*`) in client-side browser Elm bundles.** Compiled Elm JavaScript is public to every visitor in the browser.
- Run `Paymos.Canonical.signRequest`, `Paymos.Webhook.verifySignature`, and `Paymos.Webhook.verifyAndDecode` exclusively in server-side, Node.js, or headless worker environments (`Platform.worker`).
- Use Payment keys (`pk_live_*` / `pk_test_*`) strictly for invoices, payment channels, refunds, and system time; use Payout keys (`rk_live_*` / `rk_test_*`) strictly for withdrawals and balances, protected by an IP allowlist and optional destination address whitelist.
- Always pass the **exact raw UTF-8 request body** and untrimmed `X-Webhook-Signature` header to `Paymos.Webhook.verifyAndDecode`, and deduplicate events by `event.eventId`.
- Always validate hosted checkout redirect targets with `Paymos.validateCheckoutUrl` before navigating a user.

## References

- [Paymos Webhook Verification Guide](https://paymos.io/docs/webhooks/verify)
- [Paymos Error Codes](https://paymos.io/docs/errors/codes)
- [Paymos Privacy Policy](https://paymos.io/privacy)
- [Paymos Terms of Service](https://paymos.io/terms)
