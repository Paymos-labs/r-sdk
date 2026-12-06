#' Create a Paymos Merchant API Client
#'
#' Initializes configuration for calling the Paymos non-custodial stablecoin
#' payment API in either production or sandbox mode.
#'
#' @param api_key Character scalar containing the Paymos project API key.
#' @param environment Character scalar: either `"production"` or `"sandbox"`.
#' @param base_url Optional character scalar overriding the API base URL.
#' @param timeout Numeric scalar request timeout in seconds (5 to 60).
#' @param transport Optional custom transport function used for testing.
#'
#' @return An object of class `"paymos_client"` containing API configuration.
#' @export
#' @examples
#' client <- paymos_client("pm_test_example", environment = "sandbox")
#' client$base_url
paymos_client <- function(api_key,
                          environment = c("production", "sandbox"),
                          base_url = NULL,
                          timeout = 15,
                          transport = NULL) {
  if (!is.character(api_key) || length(api_key) != 1L || is.na(api_key)) {
    stop("`api_key` must be a single character string.", call. = FALSE)
  }
  environment <- match.arg(environment)
  if (!is.numeric(timeout) || length(timeout) != 1L || is.na(timeout)) {
    stop("`timeout` must be a single numeric value.", call. = FALSE)
  }
  timeout <- max(5, min(60, as.numeric(timeout)))

  resolved_url <- if (!is.null(base_url) && nzchar(trimws(base_url))) {
    sub("/+$", "", trimws(as.character(base_url)[1L]))
  } else if (environment == "production") {
    "https://api.paymos.io"
  } else {
    "https://sandbox-api.paymos.io"
  }

  structure(
    list(
      api_key = trimws(api_key),
      environment = environment,
      base_url = resolved_url,
      timeout = timeout,
      transport = transport
    ),
    class = "paymos_client"
  )
}

paymos_is_http_url <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && grepl("^https?://[^\\s/$.?#].[^\\s]*$", trimws(x), ignore.case = TRUE)
}

paymos_request <- function(client, method, path, payload = NULL) {
  if (!inherits(client, "paymos_client")) {
    stop("`client` must be created with `paymos_client()`.", call. = FALSE)
  }
  if (!nzchar(client$api_key)) {
    stop("Paymos API key must not be empty.", call. = FALSE)
  }

  url <- paste0(client$base_url, path)
  body_json <- if (is.null(payload)) {
    NULL
  } else {
    as.character(jsonlite::toJSON(payload, auto_unbox = TRUE))
  }

  headers <- c(
    "X-Api-Key" = client$api_key,
    "Accept" = "application/json",
    "User-Agent" = "paymos-r/1.0.0"
  )
  if (!is.null(body_json)) {
    headers <- c(headers, "Content-Type" = "application/json")
  }

  if (is.function(client$transport)) {
    res <- client$transport(method = method, url = url, headers = headers, body = body_json)
    status <- as.integer(res$status)
    raw_body <- as.character(res$body)
  } else {
    h <- curl::new_handle()
    curl::handle_setheaders(h, .list = as.list(headers))
    if (identical(method, "POST") && !is.null(body_json)) {
      curl::handle_setopt(
        h,
        customrequest = "POST",
        postfields = body_json,
        timeout = as.integer(client$timeout),
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2L
      )
    } else {
      curl::handle_setopt(
        h,
        customrequest = method,
        timeout = as.integer(client$timeout),
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2L
      )
    }
    resp <- curl::curl_fetch_memory(url, handle = h)
    status <- as.integer(resp$status_code)
    raw_body <- rawToChar(resp$content)
  }

  parsed <- if (nzchar(raw_body)) {
    tryCatch(jsonlite::fromJSON(raw_body, simplifyVector = FALSE), error = function(e) NULL)
  } else {
    NULL
  }

  if (status < 200L || status >= 300L) {
    detail <- if (is.list(parsed)) {
      parsed$detail %||% parsed$message %||% parsed$title %||% "API request failed"
    } else {
      "API request failed"
    }
    stop(sprintf("Paymos API HTTP %d: %s", status, as.character(detail)), call. = FALSE)
  }

  if (!is.list(parsed)) {
    stop("Paymos API returned invalid JSON.", call. = FALSE)
  }
  parsed
}

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0L) a else b

#' Create a Hosted Paymos Invoice
#'
#' Creates a Paymos stablecoin checkout invoice via `POST /api/v1/invoices`.
#'
#' @param client A `"paymos_client"` object from [paymos_client()].
#' @param amount Positive decimal amount as character or numeric scalar.
#' @param currency Fiat currency code (default `"USD"`).
#' @param external_order_id Optional merchant order identifier.
#' @param description Optional human-readable order description.
#' @param success_url Optional redirect URL after completed payment.
#' @param cancel_url Optional redirect URL if checkout is cancelled.
#' @param customer_email Optional customer email address.
#'
#' @return A named list representing the created Paymos invoice.
#' @export
#' @examples
#' mock <- function(method, url, headers, body) {
#'   list(status = 200L, body = '{"id":"inv_1","checkoutUrl":"https://pay.paymos.io/inv_1"}')
#' }
#' client <- paymos_client("pm_test_123", environment = "sandbox", transport = mock)
#' inv <- paymos_create_invoice(client, amount = "49.50", currency = "USD")
#' inv$id
paymos_create_invoice <- function(client,
                                  amount,
                                  currency = "USD",
                                  external_order_id = NULL,
                                  description = NULL,
                                  success_url = NULL,
                                  cancel_url = NULL,
                                  customer_email = NULL) {
  amt_str <- trimws(as.character(amount)[1L])
  if (!grepl("^[0-9]+(\\.[0-9]{1,8})?$", amt_str) || suppressWarnings(as.numeric(amt_str)) <= 0) {
    stop("`amount` must be a positive decimal string or number.", call. = FALSE)
  }
  cur <- toupper(trimws(as.character(currency)[1L]))
  if (!grepl("^[A-Z0-9]{2,10}$", cur)) {
    stop("`currency` must be a valid currency code.", call. = FALSE)
  }

  payload <- list(amount = amt_str, currency = cur)
  if (!is.null(external_order_id) && nzchar(trimws(external_order_id))) {
    payload$externalOrderId <- trimws(as.character(external_order_id)[1L])
  }
  if (!is.null(description) && nzchar(trimws(description))) {
    payload$description <- trimws(as.character(description)[1L])
  }
  if (!is.null(success_url) && nzchar(trimws(success_url))) {
    if (!paymos_is_http_url(success_url)) {
      stop("`success_url` must be a valid http(s) URL.", call. = FALSE)
    }
    payload$successUrl <- trimws(as.character(success_url)[1L])
  }
  if (!is.null(cancel_url) && nzchar(trimws(cancel_url))) {
    if (!paymos_is_http_url(cancel_url)) {
      stop("`cancel_url` must be a valid http(s) URL.", call. = FALSE)
    }
    payload$cancelUrl <- trimws(as.character(cancel_url)[1L])
  }
  if (!is.null(customer_email) && nzchar(trimws(customer_email))) {
    payload$customerEmail <- trimws(as.character(customer_email)[1L])
  }

  paymos_request(client, "POST", "/api/v1/invoices", payload = payload)
}

#' Retrieve a Paymos Invoice by ID
#'
#' Fetches invoice details via `GET /api/v1/invoices/{invoice_id}`.
#'
#' @param client A `"paymos_client"` object from [paymos_client()].
#' @param invoice_id Character scalar invoice identifier.
#'
#' @return A named list representing the Paymos invoice.
#' @export
#' @examples
#' mock <- function(method, url, headers, body) {
#'   list(status = 200L, body = '{"id":"inv_1","status":"paid"}')
#' }
#' client <- paymos_client("pm_test_123", environment = "sandbox", transport = mock)
#' paymos_get_invoice(client, "inv_1")$status
paymos_get_invoice <- function(client, invoice_id) {
  clean_id <- trimws(as.character(invoice_id)[1L])
  if (!grepl("^[A-Za-z0-9_-]{4,128}$", clean_id)) {
    stop("`invoice_id` has an invalid format.", call. = FALSE)
  }
  paymos_request(client, "GET", paste0("/api/v1/invoices/", clean_id), payload = NULL)
}

paymos_constant_time_equal <- function(a, b) {
  ra <- charToRaw(a)
  rb <- charToRaw(b)
  if (length(ra) != length(rb)) {
    return(FALSE)
  }
  diff_byte <- as.raw(0L)
  for (i in seq_along(ra)) {
    diff_byte <- rawOr(diff_byte, xor(ra[i], rb[i]))
  }
  identical(diff_byte, as.raw(0L))
}

rawOr <- function(x, y) {
  x | y
}

#' Generate a Paymos X-Webhook-Signature Header
#'
#' Computes an `X-Webhook-Signature` header (`t=<unix>,v1=<hmac_sha256_hex>`)
#' suitable for testing webhook handlers locally.
#'
#' @param raw_body Character scalar containing the raw webhook JSON body.
#' @param secret Character scalar webhook signing secret.
#' @param timestamp Numeric or integer Unix timestamp in seconds.
#'
#' @return Character scalar formatted as `t=<timestamp>,v1=<hex>`.
#' @export
#' @examples
#' sig <- paymos_sign_webhook('{"eventType":"invoice.paid"}', "whsec_test", 1796590000)
#' sig
paymos_sign_webhook <- function(raw_body, secret, timestamp = as.integer(Sys.time())) {
  ts_str <- sprintf("%.0f", as.numeric(timestamp)[1L])
  digest <- as.character(openssl::sha256(paste0(ts_str, ".", raw_body), key = secret))
  paste0("t=", ts_str, ",v1=", tolower(digest))
}

#' Verify a Paymos Webhook Signature Header
#'
#' Validates an incoming `X-Webhook-Signature` header using constant-time
#' HMAC-SHA256 comparison with dual-secret (`v1`) rotation and replay timestamp
#' tolerance.
#'
#' @param raw_body Character scalar containing the exact raw HTTP request body.
#' @param signature_header Character scalar value of `X-Webhook-Signature`.
#' @param secret Character scalar merchant webhook signing secret.
#' @param tolerance_seconds Maximum allowed clock skew in seconds (default `300`).
#' @param now Optional numeric Unix timestamp override for deterministic testing.
#'
#' @return Logical scalar: `TRUE` if valid, `FALSE` otherwise.
#' @export
#' @examples
#' body <- '{"eventId":"evt_1","eventType":"invoice.paid"}'
#' sig <- paymos_sign_webhook(body, "whsec_demo", 1796590000)
#' paymos_verify_webhook(body, sig, "whsec_demo", now = 1796590010)
paymos_verify_webhook <- function(raw_body,
                                  signature_header,
                                  secret,
                                  tolerance_seconds = 300,
                                  now = as.numeric(Sys.time())) {
  if (!is.character(raw_body) || length(raw_body) != 1L || is.na(raw_body)) {
    return(FALSE)
  }
  if (!is.character(signature_header) || length(signature_header) != 1L || is.na(signature_header)) {
    return(FALSE)
  }
  if (!is.character(secret) || length(secret) != 1L || is.na(secret)) {
    return(FALSE)
  }
  clean_secret <- trimws(secret)
  clean_header <- trimws(signature_header)
  if (!nzchar(clean_secret) || !nzchar(clean_header)) {
    return(FALSE)
  }

  parts <- strsplit(clean_header, ",", fixed = TRUE)[[1L]]
  ts <- NA_real_
  sigs <- character(0)

  for (part in parts) {
    kv <- strsplit(trimws(part), "=", fixed = TRUE)[[1L]]
    if (length(kv) != 2L) next
    k <- trimws(kv[1L])
    v <- trimws(kv[2L])
    if (identical(k, "t") && grepl("^[0-9]+$", v)) {
      ts <- suppressWarnings(as.numeric(v))
    } else if (identical(k, "v1") && grepl("^[0-9a-fA-F]{64}$", v)) {
      sigs <- c(sigs, tolower(v))
    }
  }

  if (is.na(ts) || length(sigs) == 0L) {
    return(FALSE)
  }

  if (tolerance_seconds > 0 && abs(as.numeric(now)[1L] - ts) > tolerance_seconds) {
    return(FALSE)
  }

  ts_str <- sprintf("%.0f", ts)
  expected <- tolower(as.character(openssl::sha256(paste0(ts_str, ".", raw_body), key = clean_secret)))
  for (cand in sigs) {
    if (paymos_constant_time_equal(expected, cand)) {
      return(TRUE)
    }
  }
  FALSE
}
