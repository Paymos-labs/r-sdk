\name{paymos_create_invoice}
\alias{paymos_create_invoice}
\title{Create a Hosted Paymos Invoice}
\usage{
paymos_create_invoice(
  client,
  amount,
  currency = "USD",
  external_order_id = NULL,
  description = NULL,
  success_url = NULL,
  cancel_url = NULL,
  customer_email = NULL
)
}
\arguments{
\item{client}{A \code{"paymos_client"} object from \code{\link{paymos_client}}.}

\item{amount}{Positive decimal amount as character or numeric scalar.}

\item{currency}{Fiat currency code (default \code{"USD"}).}

\item{external_order_id}{Optional merchant order identifier.}

\item{description}{Optional human-readable order description.}

\item{success_url}{Optional redirect URL after completed payment.}

\item{cancel_url}{Optional redirect URL if checkout is cancelled.}

\item{customer_email}{Optional customer email address.}
}
\value{
A named list representing the created Paymos invoice.
}
\description{
Creates a Paymos stablecoin checkout invoice via \code{POST /api/v1/invoices}.
}
\examples{
mock <- function(method, url, headers, body) {
  list(status = 200L, body = '{"id":"inv_1","checkoutUrl":"https://pay.paymos.io/inv_1"}')
}
client <- paymos_client("pm_test_123", environment = "sandbox", transport = mock)
inv <- paymos_create_invoice(client, amount = "49.50", currency = "USD")
inv$id
}
