\name{paymos_sign_webhook}
\alias{paymos_sign_webhook}
\title{Generate a Paymos X-Webhook-Signature Header}
\usage{
paymos_sign_webhook(raw_body, secret, timestamp = as.integer(Sys.time()))
}
\arguments{
\item{raw_body}{Character scalar containing the raw webhook JSON body.}

\item{secret}{Character scalar webhook signing secret.}

\item{timestamp}{Numeric or integer Unix timestamp in seconds.}
}
\value{
Character scalar formatted as \code{t=<timestamp>,v1=<hex>}.
}
\description{
Computes an \code{X-Webhook-Signature} header
(\code{t=<unix>,v1=<hmac_sha256_hex>}) suitable for testing webhook handlers
locally.
}
\examples{
sig <- paymos_sign_webhook('{"event_type":"invoice.paid"}', "whsec_test", 1700000000)
sig
}
