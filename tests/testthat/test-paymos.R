test_that("paymos_client resolves production and sandbox URLs", {
  prod <- paymos_client("pm_live_123", environment = "production")
  sb <- paymos_client("pm_test_123", environment = "sandbox")
  expect_s3_class(prod, "paymos_client")
  expect_equal(prod$base_url, "https://api.paymos.io")
  expect_equal(sb$base_url, "https://sandbox-api.paymos.io")
})

test_that("paymos_create_invoice sends expected payload and headers", {
  captured <- list()
  mock_transport <- function(method, url, headers, body) {
    captured <<- list(method = method, url = url, headers = headers, body = body)
    list(
      status = 200L,
      body = '{"id":"inv_100","checkoutUrl":"https://pay.paymos.io/inv_100"}'
    )
  }
  client <- paymos_client("pm_live_abc", environment = "production", transport = mock_transport)
  inv <- paymos_create_invoice(
    client,
    amount = "49.50",
    currency = "usd",
    external_order_id = "ORD-42",
    description = "Pro Plan",
    success_url = "https://merchant.example/ok",
    cancel_url = "https://merchant.example/cancel"
  )
  expect_equal(inv$id, "inv_100")
  expect_equal(captured$method, "POST")
  expect_equal(captured$url, "https://api.paymos.io/api/v1/invoices")
  expect_equal(unname(captured$headers["X-Api-Key"]), "pm_live_abc")
  sent <- jsonlite::fromJSON(captured$body)
  expect_equal(sent$amount, "49.50")
  expect_equal(sent$currency, "USD")
  expect_equal(sent$externalOrderId, "ORD-42")
})

test_that("paymos_create_invoice and paymos_get_invoice validate inputs and HTTP errors", {
  err_client <- paymos_client(
    "pm_live_abc",
    transport = function(method, url, headers, body) {
      list(status = 422L, body = '{"detail":"Unsupported currency"}')
    }
  )
  expect_error(paymos_create_invoice(err_client, amount = "-5"), "positive decimal")
  expect_error(paymos_create_invoice(err_client, amount = "10", success_url = "javascript:alert(1)"), "http\\(s\\)")
  expect_error(paymos_create_invoice(err_client, amount = "10", currency = "ZZZ"), "HTTP 422: Unsupported currency")
  expect_error(paymos_get_invoice(err_client, "../etc/passwd"), "invalid format")
})

test_that("paymos_verify_webhook supports valid, dual-v1 rotation, tampered, expired, malformed", {
  secret <- "whsec_r_test_001"
  body <- '{"eventId":"evt_1","eventType":"invoice.paid"}'
  ts <- 1796590000
  sig <- paymos_sign_webhook(body, secret, ts)

  expect_true(paymos_verify_webhook(body, sig, secret, now = ts + 15))
  old_sig <- sub("^t=[0-9]+,v1=", "", paymos_sign_webhook(body, "whsec_rotated_old", ts))
  cur_sig <- sub("^t=[0-9]+,v1=", "", sig)
  dual <- paste0("t=", sprintf("%.0f", ts), ",v1=", old_sig, ",v1=", cur_sig)
  expect_true(paymos_verify_webhook(body, dual, secret, now = ts + 15))

  expect_false(paymos_verify_webhook(paste0(body, " "), sig, secret, now = ts + 15))
  expect_false(paymos_verify_webhook(body, sig, secret, now = ts + 400))
  expect_false(paymos_verify_webhook(body, "invalid-header", secret, now = ts))
})
