# paymos

Official R SDK for the [Paymos](https://paymos.io) non-custodial stablecoin payment API (USDT, USDC, USD1, DAI, and gold-backed XAUT across 13 blockchain networks).

## Features

- Create hosted Paymos checkout invoices (`paymos_create_invoice()`) and inspect invoice status (`paymos_get_invoice()`)
- Production (`https://api.paymos.io`) and Sandbox (`https://sandbox-api.paymos.io`) environments
- Constant-time HMAC-SHA256 `X-Webhook-Signature` verification (`paymos_verify_webhook()`) with dual-secret (`v1`) rotation and replay timestamp protection

## Quick Start

```r
library(paymos)

client <- paymos_client(Sys.getenv("PAYMOS_API_KEY"), environment = "sandbox")
inv <- paymos_create_invoice(
  client,
  amount = "49.00",
  currency = "USD",
  external_order_id = "ORDER-1042",
  description = "Annual Plan"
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
