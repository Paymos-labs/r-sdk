\name{paymos_get_invoice}
\alias{paymos_get_invoice}
\title{Retrieve a Paymos Invoice by ID}
\usage{
paymos_get_invoice(client, invoice_id)
}
\arguments{
\item{client}{A \code{"paymos_client"} object from \code{\link{paymos_client}}.}

\item{invoice_id}{Character scalar invoice identifier.}
}
\value{
A named list representing the Paymos invoice.
}
\description{
Fetches invoice details via \code{GET /v1/invoices/\{invoice_id\}}.
}
\examples{
mock <- function(method, url, headers, body) {
  list(status = 200L, body = '{"invoice_id":"inv_1","status":"paid"}')
}
client <- paymos_client("pk_test_123", "sk_test_123", "prj_1", transport = mock)
paymos_get_invoice(client, "inv_1")$status
}
