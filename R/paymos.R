#' Create a Paymos Merchant API Client
#'
#' Initializes configuration for calling the Paymos crypto payment gateway API
#' (`https://api.paymos.io`). Sandbox (`pk_test_*`) and Production (`pk_live_*`)
#' credentials use the same base URL and HMAC-SHA256 request signing contract.
#'
#' @param api_key Character scalar containing the Paymos Payment API key
#'   (`pk_test_*` or `pk_live_*`).
#' @param api_secret Character scalar containing the Paymos API secret paired
#'   with `api_key`.
#' @param project_id Character scalar containing the Paymos Project ID (`prj_*`).
#' @param base_url Optional character scalar overriding `https://api.paymos.io`.
#' @param timeout Numeric scalar request timeout in seconds (5 to 60).
#' @param transport Optional custom transport function used for testing.
#'
#' @return An object of class `"paymos_client"` containing API configuration.
#' @export
#' @examples
#' client <- paymos_client("pk_test_example", "sk_test_example", "prj_example")
#' client$base_url
paymos_client <- function(api_key,
                          api_secret,
                          project_id,
                          base_url = NULL,
                          timeout = 15,
                          transport = NULL) {
  if (!is.character(api_key) || length(api_key) != 1L || is.na(api_key)) {
    stop("`api_key` must be a single character string.", call. = FALSE)
  }
  if (!is.character(api_secret) || length(api_secret) != 1L || is.na(api_secret)) {
    stop("`api_secret` must be a single character string.", call. = FALSE)
  }
  if (!is.character(project_id) || length(project_id) != 1L || is.na(project_id)) {
    stop("`project_id` must be a single character string.", call. = FALSE)
  }
  if (!is.numeric(timeout) || length(timeout) != 1L || is.na(timeout)) {
    stop("`timeout` must be a single numeric value.", call. = FALSE)
  }
  timeout <- max(5, min(60, as.numeric(timeout)))

  if (grepl("[\\r\\n]", api_key, perl = TRUE) || grepl("[\\r\\n]", api_secret, perl = TRUE)) {
    stop("`api_key` and `api_secret` must not contain CR or LF characters.", call. = FALSE)
  }
  if (!is.null(base_url)) {
    if (!is.character(base_url) || length(base_url) != 1L || is.na(base_url)) {
      stop("`base_url` must be a single character string.", call. = FALSE)
    }
    if (grepl("[\\r\\n]", base_url, perl = TRUE)) {
      stop("`base_url` must not contain CR or LF characters.", call. = FALSE)
    }
  }
  resolved_url <- if (!is.null(base_url) && nzchar(trimws(base_url))) {
    candidate <- sub("/+$", "", trimws(base_url))
    if (grepl("[\\x01-\\x20\\x7F?#@\\\\]", candidate, perl = TRUE)) {
      stop("`base_url` must not contain whitespace, control characters, userinfo, query, fragment, or backslashes.", call. = FALSE)
    }
    lower_candidate <- tolower(candidate)
    if (!grepl("\\Ahttps://([^/:\\[\\]]+|\\[[0-9a-f:]+\\])(:[0-9]{1,5})?(/|\\z)", lower_candidate, perl = TRUE)) {
      stop("`base_url` must be a valid https:// URL with a non-empty host.", call. = FALSE)
    }
    rest <- substring(lower_candidate, 9L)
    authority <- sub("/.*$", "", rest)
    if (startsWith(authority, "[")) {
      close_idx <- regexpr("]", authority, fixed = TRUE)[1L]
      ipv6_host <- substr(authority, 2L, close_idx - 1L)
      tail_part <- substring(authority, close_idx + 1L)
      if (nzchar(tail_part)) {
        port_num <- suppressWarnings(as.integer(substring(tail_part, 2L)))
        if (is.na(port_num) || port_num < 1L || port_num > 65535L) {
          stop("`base_url` port must be in range 1..65535.", call. = FALSE)
        }
      }
      if (!paymos_is_public_ipv6_(ipv6_host)) {
        stop("`base_url` must not target malformed, loopback, link-local, unique-local, multicast, or reserved IPv6 addresses.", call. = FALSE)
      }
    } else {
      colon_idx <- regexpr(":", authority, fixed = TRUE)[1L]
      raw_host <- if (colon_idx > 0L) {
        port_num <- suppressWarnings(as.integer(substring(authority, colon_idx + 1L)))
        if (is.na(port_num) || port_num < 1L || port_num > 65535L) {
          stop("`base_url` port must be in range 1..65535.", call. = FALSE)
        }
        substr(authority, 1L, colon_idx - 1L)
      } else {
        authority
      }
      host <- sub("\\.+$", "", raw_host)
      if (!nzchar(host)) {
        stop("`base_url` must specify a non-empty host.", call. = FALSE)
      }
      if (host %in% c("localhost", "metadata", "metadata.google.internal") ||
          grepl("\\.(localhost|local|localdomain|internal)$", host, perl = TRUE)) {
        stop("`base_url` must not target localhost or internal host names.", call. = FALSE)
      }
      if (paymos_is_non_public_or_noncanonical_ipv4_(host)) {
        stop("`base_url` must not target loopback, private, link-local, non-canonical, or reserved IPv4 addresses.", call. = FALSE)
      }
    }
    candidate
  } else {
    "https://api.paymos.io"
  }

  structure(
    list(
      api_key = trimws(api_key),
      api_secret = trimws(api_secret),
      project_id = trimws(project_id),
      base_url = resolved_url,
      timeout = timeout,
      transport = transport
    ),
    class = "paymos_client"
  )
}

#' Compute a Canonical Paymos HMAC-SHA256 Authorization Header
#'
#' Computes the canonical `Authorization` header value
#' (`HMAC-SHA256 {api_key}:{base64}`) using the string-to-sign format
#' `{timestamp}\n{METHOD}\n{path}\n{query}\n{body_sha256_hex_or_empty}`.
#'
#' @param api_key Character scalar Paymos API key.
#' @param api_secret Character scalar Paymos API secret.
#' @param timestamp Numeric or character Unix timestamp in seconds.
#' @param method Character scalar HTTP method (e.g. `"POST"`, `"GET"`).
#' @param path Character scalar request path (e.g. `"/v1/invoices"`).
#' @param query Character scalar canonical query string with leading `"?"`, or `""`.
#' @param body Character scalar raw UTF-8 request body, or `""` when body is absent.
#'
#' @return Character scalar `HMAC-SHA256 {api_key}:{base64}` header value.
#' @export
#' @examples
#' paymos_authorization_header(
#'   "pk_test_key", "sk_test_secret", "1700000000",
#'   "POST", "/v1/invoices", "", '{"amount":"10.00"}'
#' )
paymos_authorization_header <- function(api_key,
                                        api_secret,
                                        timestamp,
                                        method,
                                        path,
                                        query = "",
                                        body = "") {
  ts_str <- if (is.character(timestamp)) trimws(timestamp[1L]) else sprintf("%.0f", as.numeric(timestamp)[1L])
  method_up <- toupper(trimws(as.character(method)[1L]))
  body_str <- if (is.null(body) || !nzchar(body)) "" else as.character(body)[1L]
  body_hash <- if (nzchar(body_str)) {
    tolower(as.character(openssl::sha256(body_str)))
  } else {
    ""
  }
  string_to_sign <- paste(ts_str, method_up, path, query, body_hash, sep = "\n")
  raw_sig <- as.raw(openssl::sha256(charToRaw(string_to_sign), key = charToRaw(api_secret)))
  sig_b64 <- openssl::base64_encode(raw_sig)
  paste0("HMAC-SHA256 ", api_key, ":", sig_b64)
}

paymos_request <- function(client, method, path, payload = NULL, query = "") {
  if (!inherits(client, "paymos_client")) {
    stop("`client` must be created with `paymos_client()`.", call. = FALSE)
  }
  if (!nzchar(client$api_key) || !nzchar(client$api_secret)) {
    stop("Paymos `api_key` and `api_secret` must not be empty.", call. = FALSE)
  }

  url <- paste0(client$base_url, path, query)
  body_json <- if (is.null(payload)) {
    ""
  } else {
    as.character(jsonlite::toJSON(payload, auto_unbox = TRUE))
  }
  ts_str <- sprintf("%.0f", as.numeric(Sys.time()))
  auth_hdr <- paymos_authorization_header(
    api_key = client$api_key,
    api_secret = client$api_secret,
    timestamp = ts_str,
    method = method,
    path = path,
    query = query,
    body = body_json
  )

  headers <- c(
    "Authorization" = auth_hdr,
    "X-Request-Timestamp" = ts_str,
    "Accept" = "application/json",
    "User-Agent" = "paymos-r/1.0.2"
  )
  if (nzchar(body_json)) {
    headers <- c(headers, "Content-Type" = "application/json")
  }

  if (is.function(client$transport)) {
    res <- client$transport(
      method = method,
      url = url,
      headers = headers,
      body = if (nzchar(body_json)) body_json else NULL
    )
    status <- as.integer(res$status)
    raw_body <- as.character(res$body)
  } else {
    h <- curl::new_handle()
    curl::handle_setheaders(h, .list = as.list(headers))
    if (identical(method, "POST") && nzchar(body_json)) {
      curl::handle_setopt(
        h,
        customrequest = "POST",
        postfields = body_json,
        timeout = as.integer(client$timeout),
        followlocation = FALSE,
        ssl_verifypeer = TRUE,
        ssl_verifyhost = 2L
      )
    } else {
      curl::handle_setopt(
        h,
        customrequest = method,
        timeout = as.integer(client$timeout),
        followlocation = FALSE,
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

paymos_supported_networks <- c(
  "TRC20", "ERC20", "BEP20", "POLYGON", "ARBITRUM",
  "OPTIMISM", "BASE", "TON", "AVAX", "SOL", "NEAR", "SUI", "PLASMA"
)

#' Create a Hosted Paymos Invoice
#'
#' Creates a Paymos checkout invoice via `POST /v1/invoices`.
#'
#' @param client A `"paymos_client"` object from [paymos_client()].
#' @param amount Positive decimal amount as character or numeric scalar.
#' @param currency Fiat currency code (default `"USD"`) or accepted asset symbol.
#' @param external_order_id Required unique merchant order identifier (max 128 chars).
#' @param network Optional blockchain network code (e.g. `"TRC20"`, `"POLYGON"`, `"BASE"`).
#' @param client_id Optional merchant customer identifier (max 200 chars).
#' @param customer_fee_percent Optional integer `0` to `100` overriding project fee split.
#'
#' @return A named list representing the created Paymos invoice.
#' @export
#' @examples
#' mock <- function(method, url, headers, body) {
#'   list(
#'     status = 201L,
#'     body = '{"invoice_id":"inv_1","payment_url":"https://pay.paymos.io/i/inv_1"}'
#'   )
#' }
#' client <- paymos_client("pk_test_123", "sk_test_123", "prj_1", transport = mock)
#' inv <- paymos_create_invoice(
#'   client,
#'   amount = "49.50",
#'   currency = "USD",
#'   external_order_id = "ord-1"
#' )
#' inv$invoice_id
paymos_create_invoice <- function(client,
                                  amount,
                                  currency = "USD",
                                  external_order_id,
                                  network = NULL,
                                  client_id = NULL,
                                  customer_fee_percent = NULL) {
  if (!nzchar(client$project_id)) {
    stop("`project_id` must be set on the client.", call. = FALSE)
  }
  amt_str <- trimws(as.character(amount)[1L])
  if (!grepl("^[0-9]+(\\.[0-9]{1,18})?$", amt_str) || suppressWarnings(as.numeric(amt_str)) <= 0) {
    stop("`amount` must be a positive decimal string or number.", call. = FALSE)
  }
  cur <- toupper(trimws(as.character(currency)[1L]))
  if (!grepl("^[A-Z0-9]{2,10}$", cur)) {
    stop("`currency` must be a valid currency code.", call. = FALSE)
  }
  if (missing(external_order_id) || is.null(external_order_id) || !nzchar(trimws(external_order_id))) {
    stop("`external_order_id` is required.", call. = FALSE)
  }
  ext_id <- trimws(as.character(external_order_id)[1L])
  if (nchar(ext_id) > 128L) {
    stop("`external_order_id` must be at most 128 characters.", call. = FALSE)
  }

  payload <- list(
    project_id = client$project_id,
    amount = amt_str,
    currency = cur,
    external_order_id = ext_id
  )
  if (!is.null(network) && nzchar(trimws(network))) {
    net <- toupper(trimws(as.character(network)[1L]))
    if (!(net %in% paymos_supported_networks)) {
      stop(sprintf("Unsupported Paymos `network`: %s", net), call. = FALSE)
    }
    payload$network <- net
  }
  if (!is.null(client_id) && nzchar(trimws(client_id))) {
    payload$client_id <- substr(trimws(as.character(client_id)[1L]), 1L, 200L)
  }
  if (!is.null(customer_fee_percent)) {
    pct <- as.integer(customer_fee_percent)[1L]
    if (is.na(pct) || pct < 0L || pct > 100L) {
      stop("`customer_fee_percent` must be between 0 and 100.", call. = FALSE)
    }
    payload$customer_fee_percent <- pct
  }

  paymos_request(client, "POST", "/v1/invoices", payload = payload)
}

#' Retrieve a Paymos Invoice by ID
#'
#' Fetches invoice details via `GET /v1/invoices/{invoice_id}`.
#'
#' @param client A `"paymos_client"` object from [paymos_client()].
#' @param invoice_id Character scalar invoice identifier.
#'
#' @return A named list representing the Paymos invoice.
#' @export
#' @examples
#' mock <- function(method, url, headers, body) {
#'   list(status = 200L, body = '{"invoice_id":"inv_1","status":"paid"}')
#' }
#' client <- paymos_client("pk_test_123", "sk_test_123", "prj_1", transport = mock)
#' paymos_get_invoice(client, "inv_1")$status
paymos_get_invoice <- function(client, invoice_id) {
  clean_id <- trimws(as.character(invoice_id)[1L])
  if (!grepl("^[A-Za-z0-9_-]{4,128}$", clean_id)) {
    stop("`invoice_id` has an invalid format.", call. = FALSE)
  }
  paymos_request(client, "GET", paste0("/v1/invoices/", clean_id), payload = NULL)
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
#' sig <- paymos_sign_webhook('{"event_type":"invoice.paid"}', "whsec_test", 1700000000)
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
#' body <- '{"event_id":"evt_123","event_type":"invoice.paid"}'
#' sig <- paymos_sign_webhook(body, "whsec_demo", 1700000000)
#' paymos_verify_webhook(body, sig, "whsec_demo", now = 1700000010)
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
  if (!is.numeric(tolerance_seconds) || length(tolerance_seconds) != 1L ||
      is.na(tolerance_seconds) || !is.finite(tolerance_seconds) || tolerance_seconds <= 0) {
    return(FALSE)
  }
  if (!is.numeric(now) || length(now) != 1L || is.na(now) || !is.finite(now)) {
    return(FALSE)
  }
  clean_secret <- trimws(secret)
  clean_header <- trimws(signature_header)
  if (!nzchar(clean_secret) || !nzchar(clean_header)) {
    return(FALSE)
  }

  parts <- strsplit(clean_header, ",", fixed = TRUE)[[1L]]
  ts_raw <- NULL
  ts <- NA_real_
  sigs <- character(0)

  for (part in parts) {
    kv <- strsplit(trimws(part), "=", fixed = TRUE)[[1L]]
    if (length(kv) != 2L) next
    k <- trimws(kv[1L])
    v <- trimws(kv[2L])
    if (identical(k, "t")) {
      if (!is.null(ts_raw) || !grepl("\\A(0|[1-9][0-9]{0,11})\\z", v, perl = TRUE)) {
        return(FALSE)
      }
      ts_raw <- v
      ts <- as.numeric(v)
    } else if (identical(k, "v1") && grepl("\\A[0-9a-fA-F]{64}\\z", v, perl = TRUE)) {
      if (length(sigs) >= 16L) {
        return(FALSE)
      }
      sigs <- c(sigs, tolower(v))
    }
  }

  if (is.null(ts_raw) || is.na(ts) || !is.finite(ts) || length(sigs) == 0L) {
    return(FALSE)
  }

  age <- abs(as.numeric(now)[1L] - ts)
  if (is.na(age) || !is.finite(age) || age > as.numeric(tolerance_seconds)[1L]) {
    return(FALSE)
  }

  expected <- tolower(as.character(openssl::sha256(paste0(ts_raw, ".", raw_body), key = clean_secret)))
  for (cand in sigs) {
    if (paymos_constant_time_equal(expected, cand)) {
      return(TRUE)
    }
  }
  FALSE
}

paymos_is_numeric_or_hex_label_ <- function(label) {
  if (!nzchar(label)) {
    return(FALSE)
  }
  if (grepl("\\A0[xX][0-9a-fA-F]+\\z", label, perl = TRUE)) {
    return(TRUE)
  }
  grepl("\\A[0-9]+\\z", label, perl = TRUE)
}

paymos_is_non_public_or_noncanonical_ipv4_ <- function(host) {
  labels <- strsplit(host, ".", fixed = TRUE)[[1L]]
  if (length(labels) == 0L) {
    return(TRUE)
  }
  if (!all(vapply(labels, paymos_is_numeric_or_hex_label_, logical(1L)))) {
    return(FALSE)
  }
  if (length(labels) != 4L) {
    return(TRUE)
  }
  octets <- integer(4L)
  for (i in seq_len(4L)) {
    part <- labels[i]
    if (!grepl("\\A(0|[1-9][0-9]{0,2})\\z", part, perl = TRUE)) {
      return(TRUE)
    }
    val <- suppressWarnings(as.integer(part))
    if (is.na(val) || val < 0L || val > 255L) {
      return(TRUE)
    }
    octets[i] <- val
  }
  b0 <- octets[1L]
  b1 <- octets[2L]
  b0 == 0L ||
    b0 == 10L ||
    (b0 == 100L && bitwAnd(b1, 0xC0L) == 64L) ||
    b0 == 127L ||
    (b0 == 169L && b1 == 254L) ||
    (b0 == 172L && b1 >= 16L && b1 <= 31L) ||
    (b0 == 192L && b1 == 168L) ||
    (b0 == 198L && (b1 == 18L || b1 == 19L)) ||
    b0 >= 224L
}

paymos_is_public_ipv6_ <- function(host) {
  if (!nzchar(host) || grepl("[.%]", host, perl = TRUE)) {
    return(FALSE)
  }
  parse_part <- function(part) {
    if (!nzchar(part)) {
      return(integer(0L))
    }
    if (grepl("^:|:$", part, perl = TRUE)) {
      return(NULL)
    }
    segs <- strsplit(part, ":", fixed = TRUE)[[1L]]
    out <- integer(length(segs))
    for (i in seq_along(segs)) {
      seg <- segs[i]
      if (!grepl("\\A[0-9a-f]{1,4}\\z", seg, perl = TRUE)) {
        return(NULL)
      }
      val <- strtoi(seg, 16L)
      if (is.na(val)) {
        return(NULL)
      }
      out[i] <- val
    }
    out
  }

  dbl <- regexpr("::", host, fixed = TRUE)[1L]
  groups <- NULL
  if (dbl < 0L) {
    parsed <- parse_part(host)
    if (is.null(parsed) || length(parsed) != 8L) {
      return(FALSE)
    }
    groups <- parsed
  } else {
    right_raw <- substring(host, dbl + 2L)
    if (regexpr("::", right_raw, fixed = TRUE)[1L] > 0L) {
      return(FALSE)
    }
    left_raw <- if (dbl > 1L) substr(host, 1L, dbl - 1L) else ""
    left <- parse_part(left_raw)
    right <- parse_part(right_raw)
    if (is.null(left) || is.null(right) || (length(left) + length(right)) >= 8L) {
      return(FALSE)
    }
    groups <- c(left, rep.int(0L, 8L - length(left) - length(right)), right)
  }

  first4_zero <- groups[1L] == 0L && groups[2L] == 0L && groups[3L] == 0L && groups[4L] == 0L
  if (first4_zero && groups[5L] == 0L && (groups[6L] == 0L || groups[6L] == 0xFFFFL)) {
    return(FALSE)
  }
  if (first4_zero && groups[5L] == 0xFFFFL && groups[6L] == 0L) {
    return(FALSE)
  }
  if (groups[1L] == 0x0064L && groups[2L] == 0xFF9BL) {
    return(FALSE)
  }
  if (bitwAnd(groups[1L], 0xFFC0L) == 0xFE80L || bitwAnd(groups[1L], 0xFFC0L) == 0xFEC0L) {
    return(FALSE)
  }
  if (bitwAnd(groups[1L], 0xFE00L) == 0xFC00L || bitwAnd(groups[1L], 0xFF00L) == 0xFF00L) {
    return(FALSE)
  }
  if (groups[1L] == 0x2001L && groups[2L] == 0x0DB8L) {
    return(FALSE)
  }
  if (groups[1L] == 0x0100L && groups[2L] == 0L && groups[3L] == 0L && groups[4L] == 0L) {
    return(FALSE)
  }
  TRUE
}
