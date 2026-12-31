% tariff_welfare documentation
\name{tariff_welfare}
\alias{tariff_welfare}
\title{Tariff welfare accounting}
\description{
Summarize physical producer surplus, importing-government revenue, and the
consumer compensation for a \code{TariffGameFit} or \code{\link{armington}} result.
}
\usage{
tariff_welfare(object)
}
\arguments{
\item{object}{A \code{TariffGameFit} or simulated \code{Armington} object.}
}
\value{
A named list containing \code{physical_producer_surplus_delta},
\code{importing_government_revenue_delta}, their sum
\code{physical_plus_government_delta}, \code{consumer_variation},
its negative \code{monetary_consumer_change}, and the interpretation fields
\code{consumer_variation_sign}, \code{consumer_variation_scope},
\code{producer_scope} and \code{government_scope}.}
\details{
The function reports producer surplus, government receipts and consumer
variation separately. Positive consumer variation means buyers require
compensation. No nationality is inferred.

For \code{\link{armington}}, the supply schedules suffice to clear the
market given demand. Calculating producer surplus additionally assumes
that sellers take prices as given and inverse supply measures marginal
cost. Sellers keep scarcity rents from free licenses. Consumer compensation
integrates aggregate demand under quasilinear preferences. Government
receipts follow from buyer spending and the tariff fractions. Other models
retain their original welfare measures.
}
\examples{
b <- antitrust::beer
imports <- b$product \%in\% c("OTHER-LITE", "OTHER-REG")
fit <- with(b, antitrust::calibrate("logit", "bertrand", prices = prices,
  shares = shares, margins = margins, ownerPre = ownerPre,
  labels = product, insideSize = 100))
duty <- as_trade_fit(fit)
tau <- tariff_rate(.25)
taxed <- simulate(duty, tariffPost = tau * imports)
# Positive variation is compensation owed. A negative monetary change is a loss.
w <- tariff_welfare(taxed)
unlist(w[c("physical_producer_surplus_delta", "importing_government_revenue_delta",
           "monetary_consumer_change")])
}
\seealso{\code{\link{as_trade_fit}}, \code{\link{TariffGameFit}}, \code{\link{tariff_accounts}}}
