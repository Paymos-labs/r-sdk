test_that("paymos_client uses single canonical https://api.paymos.io host", {
  client <- paymos_client("pk_test_123", "sk_test_123", "prj_1")
  expect_s3_class(client, "paymos_client")
  expect_equal(client$base_url, "https://api.paymos.io")
})

test_that("paymos_authorization_header matches canonical contract.json vectors", {
  expect_equal(
    paymos_authorization_header(
      "pk_test_key", "sk_test_secret", "1700000000",
      "POST", "/v1/invoices", "", '{"amount":"10.00"}'
    ),
    "HMAC-SHA256 pk_test_key:AS+pbf8GlSGee9Oh5XhpasBpXB488AGEoqjDMx+dwak="
  )
  expect_equal(
    paymos_authorization_header(
      "pk_test_key", "sk_test_secret", "1700000000",
      "POST", "/v1/invoices/inv_74BPZFhr9qy9Uz2fbRkdJX/cancel", "", ""
    ),
    "HMAC-SHA256 pk_test_key:3vOr/bIyVDPQWapX33E1H5tdzAseP+orHIX0q/HNuR8="
  )
  expect_equal(
    paymos_authorization_header(
      "pk_test_key", "sk_test_secret", "1700000000",
      "GET", "/v1/invoices", "?limit=50&project_id=prj%2Fa&status=paid&status=paid_over", ""
    ),
    "HMAC-SHA256 pk_test_key:O8M5GGSzzJAgj5w1jDViIWS4njJvohvnZi7+twuG+e0="
  )
})

test_that("paymos_create_invoice sends canonical endpoint, payload, and HMAC headers", {
  captured <- list()
  mock_transport <- function(method, url, headers, body) {
    captured <<- list(method = method, url = url, headers = headers, body = body)
    list(
      status = 201L,
      body = '{"invoice_id":"inv_100","payment_url":"https://pay.paymos.io/i/inv_100","status":"awaiting_client"}'
    )
  }
  client <- paymos_client("pk_live_abc", "sk_live_abc", "prj_r_1", transport = mock_transport)
  inv <- paymos_create_invoice(
    client,
    amount = "49.50",
    currency = "usd",
    external_order_id = "ORD-42",
    network = "polygon",
    client_id = "buyer-1"
  )
  expect_equal(inv$invoice_id, "inv_100")
  expect_equal(captured$method, "POST")
  expect_equal(captured$url, "https://api.paymos.io/v1/invoices")
  expect_true(grepl("^HMAC-SHA256 pk_live_abc:", unname(captured$headers["Authorization"])))
  expect_true(grepl("^[0-9]+$", unname(captured$headers["X-Request-Timestamp"])))
  sent <- jsonlite::fromJSON(captured$body)
  expect_equal(sent$project_id, "prj_r_1")
  expect_equal(sent$amount, "49.50")
  expect_equal(sent$currency, "USD")
  expect_equal(sent$external_order_id, "ORD-42")
  expect_equal(sent$network, "POLYGON")
  expect_equal(sent$client_id, "buyer-1")
})

test_that("paymos_create_invoice and paymos_get_invoice validate inputs and HTTP errors", {
  err_client <- paymos_client(
    "pk_live_abc",
    "sk_live_abc",
    "prj_r_1",
    transport = function(method, url, headers, body) {
      list(status = 400L, body = '{"detail":"Unsupported currency"}')
    }
  )
  expect_error(paymos_create_invoice(err_client, amount = "-5", external_order_id = "o1"), "positive decimal")
  expect_error(paymos_create_invoice(err_client, amount = "10", external_order_id = ""), "external_order_id")
  expect_error(paymos_create_invoice(err_client, amount = "10", currency = "ZZZ", external_order_id = "o2"), "HTTP 400: Unsupported currency")
  expect_error(paymos_get_invoice(err_client, "../etc/passwd"), "invalid format")
})

test_that("paymos_verify_webhook matches canonical dual-v1 contract.json vector", {
  secret <- "whsec_test_secret"
  body <- '{"event_id":"evt_123","event_type":"invoice.paid","version":1,"occurred_at":1700000000,"data":{"invoice_id":"inv_123"}}'
  dual <- "t=1700000000,v1=ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff,v1=8f62822925c2d12af1b822edcc1e9392ce064c20d003cbbc11f131485348005b"

  expect_true(paymos_verify_webhook(body, dual, secret, now = 1700000000))
  expect_false(paymos_verify_webhook(paste0(body, " "), dual, secret, now = 1700000000))
  expect_false(paymos_verify_webhook(body, dual, secret, now = 1700000400))
  expect_false(paymos_verify_webhook(body, "invalid-header", secret, now = 1700000000))
})
