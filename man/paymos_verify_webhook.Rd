\name{paymos_verify_webhook}
\alias{paymos_verify_webhook}
\title{Verify a Paymos Webhook Signature Header}
\usage{
paymos_verify_webhook(
  raw_body,
  signature_header,
  secret,
  tolerance_seconds = 300,
  now = as.numeric(Sys.time())
)
}
\arguments{
\item{raw_body}{Character scalar containing the exact raw HTTP request body.}

\item{signature_header}{Character scalar value of \code{X-Webhook-Signature}.}

\item{secret}{Character scalar merchant webhook signing secret.}

\item{tolerance_seconds}{Maximum allowed clock skew in seconds (default \code{300}).}

\item{now}{Optional numeric Unix timestamp override for deterministic testing.}
}
\value{
Logical scalar: \code{TRUE} if valid, \code{FALSE} otherwise.
}
\description{
Validates an incoming \code{X-Webhook-Signature} header using constant-time
HMAC-SHA256 comparison with dual-secret (\code{v1}) rotation and replay timestamp
tolerance.
}
\examples{
body <- '{"eventId":"evt_1","eventType":"invoice.paid"}'
sig <- paymos_sign_webhook(body, "whsec_demo", 1796590000)
paymos_verify_webhook(body, sig, "whsec_demo", now = 1796590010)
}
