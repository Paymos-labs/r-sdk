# paymos

Official R SDK for the [Paymos](https://paymos.io) crypto payment gateway API — accept 4 stablecoins (USDT, USDC, USD1, DAI) and gold-backed XAUT across 13 mainnet networks for deposits (11 networks for withdrawals; NEAR and Sui are deposit-only).

## Features

- Create hosted Paymos checkout invoices (`paymos_create_invoice()`) and inspect invoice status (`paymos_get_invoice()`) via `/v1/invoices`
- Canonical `HMAC-SHA256` request signing (`X-Request-Timestamp` + `Authorization: HMAC-SHA256 {api_key}:{base64}`) verified against `plugins/sdk-conformance/contract.json`
- Single canonical base URL (`https://api.paymos.io`) shared by Sandbox (`pk_test_*`) and Production (`pk_live_*`) credentials
- Constant-time HMAC-SHA256 `X-Webhook-Signature` verification (`paymos_verify_webhook()`) with dual-secret (`v1`) rotation and replay timestamp protection

## Quick Start

```r
library(paymos)

client <- paymos_client(
  api_key = Sys.getenv("PAYMOS_API_KEY"),       # pk_test_... or pk_live_...
  api_secret = Sys.getenv("PAYMOS_API_SECRET"),
  project_id = Sys.getenv("PAYMOS_PROJECT_ID")  # prj_...
)
inv <- paymos_create_invoice(
  client,
  amount = "49.00",
  currency = "USD",
  external_order_id = "ORDER-1042",
  network = "TRC20"
)

# Verify an incoming webhook
is_valid <- paymos_verify_webhook(raw_body, sig_header, Sys.getenv("PAYMOS_WEBHOOK_SECRET"))
```

## Documentation & Links

- [Paymos Website](https://paymos.io)
- [Server SDKs Documentation](https://paymos.io/docs/server-sdks)
- [API Overview](https://paymos.io/docs/overview)

## License

MIT — see [LICENSE](LICENSE).
