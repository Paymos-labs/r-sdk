\name{paymos_create_invoice}
\alias{paymos_create_invoice}
\title{Create a Hosted Paymos Invoice}
\usage{
paymos_create_invoice(
  client,
  amount,
  currency = "USD",
  external_order_id,
  network = NULL,
  client_id = NULL,
  customer_fee_percent = NULL
)
}
\arguments{
\item{client}{A \code{"paymos_client"} object from \code{\link{paymos_client}}.}

\item{amount}{Positive decimal amount as character or numeric scalar.}

\item{currency}{Fiat currency code (default \code{"USD"}) or accepted asset symbol.}

\item{external_order_id}{Required unique merchant order identifier (max 128 chars).}

\item{network}{Optional blockchain network code (e.g. \code{"TRC20"},
\code{"POLYGON"}, \code{"BASE"}).}

\item{client_id}{Optional merchant customer identifier (max 200 chars).}

\item{customer_fee_percent}{Optional integer from 0 to 100 overriding the
project fee split.}
}
\value{
A named list representing the created Paymos invoice.
}
\description{
Creates a Paymos checkout invoice via \code{POST /v1/invoices}.
}
\examples{
mock <- function(method, url, headers, body) {
  list(
    status = 201L,
    body = '{"invoice_id":"inv_1","payment_url":"https://pay.paymos.io/i/inv_1"}'
  )
}
client <- paymos_client("pk_test_123", "sk_test_123", "prj_1", transport = mock)
inv <- paymos_create_invoice(
  client,
  amount = "49.50",
  currency = "USD",
  external_order_id = "ord-1"
)
inv$invoice_id
}
