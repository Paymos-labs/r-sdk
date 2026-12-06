\name{paymos_client}
\alias{paymos_client}
\title{Create a Paymos Merchant API Client}
\usage{
paymos_client(
  api_key,
  environment = c("production", "sandbox"),
  base_url = NULL,
  timeout = 15,
  transport = NULL
)
}
\arguments{
\item{api_key}{Character scalar containing the Paymos project API key.}

\item{environment}{Character scalar: either \code{"production"} or \code{"sandbox"}.}

\item{base_url}{Optional character scalar overriding the API base URL.}

\item{timeout}{Numeric scalar request timeout in seconds (5 to 60).}

\item{transport}{Optional custom transport function used for testing.}
}
\value{
An object of class \code{"paymos_client"} containing API configuration.
}
\description{
Initializes configuration for calling the Paymos non-custodial stablecoin
payment API in either production or sandbox mode.
}
\examples{
client <- paymos_client("pm_test_example", environment = "sandbox")
client$base_url
}
