\name{paymos_authorization_header}
\alias{paymos_authorization_header}
\title{Compute a Canonical Paymos HMAC-SHA256 Authorization Header}
\usage{
paymos_authorization_header(
  api_key,
  api_secret,
  timestamp,
  method,
  path,
  query = "",
  body = ""
)
}
\arguments{
\item{api_key}{Character scalar Paymos API key.}

\item{api_secret}{Character scalar Paymos API secret.}

\item{timestamp}{Numeric or character Unix timestamp in seconds.}

\item{method}{Character scalar HTTP method (e.g. \code{"POST"}, \code{"GET"}).}

\item{path}{Character scalar request path (e.g. \code{"/v1/invoices"}).}

\item{query}{Character scalar canonical query string with leading \code{"?"},
or \code{""}.}

\item{body}{Character scalar raw UTF-8 request body, or \code{""} when absent.}
}
\value{
Character scalar \code{HMAC-SHA256 \{api_key\}:\{base64\}} header value.
}
\description{
Computes the canonical Paymos Merchant API \code{Authorization} header value
using \code{HMAC-SHA256} and Base64 encoding.
}
\examples{
paymos_authorization_header(
  "pk_test_key", "sk_test_secret", "1700000000",
  "POST", "/v1/invoices", "", '{"amount":"10.00"}'
)
}
