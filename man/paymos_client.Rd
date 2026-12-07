\name{paymos_client}
\alias{paymos_client}
\title{Create a Paymos Merchant API Client}
\usage{
paymos_client(
  api_key,
  api_secret,
  project_id,
  base_url = NULL,
  timeout = 15,
  transport = NULL
)
}
\arguments{
\item{api_key}{Character scalar containing the Paymos Payment API key
(\code{pk_test_*} or \code{pk_live_*}).}

\item{api_secret}{Character scalar containing the Paymos API secret paired
with \code{api_key}.}

\item{project_id}{Character scalar containing the Paymos Project ID
(\code{prj_*}).}

\item{base_url}{Optional character scalar overriding
\code{https://api.paymos.io}.}

\item{timeout}{Numeric scalar request timeout in seconds (5 to 60).}

\item{transport}{Optional custom transport function used for testing.}
}
\value{
An object of class \code{"paymos_client"} containing API configuration.
}
\description{
Initializes configuration for calling the Paymos crypto payment gateway API
(\code{https://api.paymos.io}). Sandbox (\code{pk_test_*}) and Production
(\code{pk_live_*}) credentials use the same base URL and HMAC-SHA256 signing
contract.
}
\examples{
client <- paymos_client("pk_test_example", "sk_test_example", "prj_example")
client$base_url
}
