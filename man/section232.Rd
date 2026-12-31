\name{section232}
\alias{section232}
\docType{data}
\title{U.S. steel and aluminum tariffs in 2018}
\description{
On March 23, 2018, the United States imposed Section 232 tariffs of
25 percent on covered steel imports and 10 percent on covered aluminum
imports. Why might buyers switch away from aluminum imports more sharply
despite the lower tariff? The example compares US International Trade
Commission (USITC) estimates with a constant elasticity of substitution
(CES) model.
}
\usage{section232}
\format{A data frame with two rows, one for each \code{metal}.
\code{domestic} and \code{imports} are domestic production and import values
in millions of dollars. \code{covered} is the fraction of import value
subject to the Section 232 duty. \code{duty} is the statutory ad valorem
rate as a fraction (0.25 means 25 percent). \code{substitution} is the elasticity of substitution across sources.
\code{domesticSupply} and \code{importSupply} are the Commission's supply
elasticities. \code{domesticPriceEffect} and \code{coveredQuantityEffect}
are the Commission's estimated percentage changes from imposing each
metal's tariff separately.
}
\source{\insertCite{USITC2023section232;textual}{trade}, chapter 2 and
Appendix F, Tables F.2 (values and coverage), F.3 (supply), F.4
(substitution), and F.9 and F.10. In the 2018 column of each
\href{https://www.usitc.gov/publications/332/pub5405.pdf#page=300}{results table},
compare the price of domestic production and the quantity of covered
imports for that metal.}
\details{
Domestic, covered import, and uncovered import are sources of supply.
Each represents many small producers. The example treats the reported import
values as producer receipts, omits freight and other duties, and chooses
quantity units so the observed producer price is one in each group.
Buyers pay one plus the duty on covered imports. Removing the duty and solving
for new quantities gives the duty-free comparison market.

The example holds spending on each metal fixed and uses the CES
monopolistic-competition markup, with a producer margin of one divided by
the substitution elasticity. The USITC uses finite supply elasticities
and allows downstream industries to adjust input purchases.

\strong{Reading the comparison.} The example prices each variety at a
constant markup over constant marginal cost. Domestic producers face no
duty, so their price change is zero by construction. The tariff passes
through fully to buyers of covered imports.

Covered imports fall by 38.28 percent for aluminum and 27.12 percent
for steel in the example. Buyers can switch suppliers more easily in
the aluminum calibration (elasticity 6.05 versus 1.49). Initial spending
shares also affect the response. Both declines exceed the USITC's
model estimates of 29.80 and 23.68 percent, respectively.

The \code{\link{armington}} example keeps CES demand and fixed spending.
It uses the USITC supply elasticities to specify how the price received
by each source varies with its sales. This calculation requires no
estimate of producers' marginal costs.
There, the 25 percent steel duty raises domestic prices by 0.40 percent
relative to no duty, compared with the USITC estimate of 0.86 percent.
Using the Commission's industry purchases and allowing metal spending
to adjust reproduces its domestic steel price and output estimates.
}
\section{Lowering the steel duty from 25 to 10 percent}{
Start with the fitted 2018 market, including its 25 percent duty on
covered steel imports. With constant marginal costs and markups, the
domestic buyer price stays at 1 and the covered import price drops from
1.25 to 1.10. Fixed spending on steel shifts toward covered imports.
In the model, covered import quantity rises 19.90 percent and domestic
quantity falls 0.90 percent. The normalization makes one model unit the
amount sold for one million dollars at each group's fitted producer price.
Read the results as percentage changes in those quantities.

For steel, \code{tariffPre = tariff_rate(c(0, .25, 0))} encodes
the fitted duty as 20 percent of the covered import buyer price.
Use \code{counterfactual(duty = c(0, .10, 0))} to supply the new
statutory rates directly. Use \code{tariff} in place of \code{duty}
if you already have buyer-price fractions, as in the removal comparison.
Use one of these arguments per counterfactual.

For this step, \code{pre = TRUE} reads the fitted market at 25 percent
and \code{pre = FALSE} reads the simulated market at 10 percent.
Resimulating from the fitted market at 25 percent gives zero change.
}
\seealso{
\code{\link{section232Industries}} gives the annual purchases and output of
the 33 downstream industries for 2018 through 2021.


\code{\link{calcPrices}}, \code{\link{calcQuantities}}, and
\href{https://oligopod.github.io/trade/articles/Reference.html#lower-an-existing-steel-tariff}{Who pays a tariff?}
(\code{vignette("Reference", package = "trade")}).

\href{https://oligopod.github.io/trade/articles/section232-supply.html}{Why do domestic metal prices respond to import tariffs?}
(\code{vignette("section232-supply", package = "trade")}).

\href{https://oligopod.github.io/vertical/articles/section232-industries.html}{How the 33 downstream industries adjust purchases}.
}
\references{\insertAllCited{}}
\examples{
data(section232)
fit_metal <- function(x) {
  duty <- c(0, x$duty, 0)
  q <- c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered))
  calibrate("ces", "moncom", prices = 1 + duty,
    quantities = q, margins = rep(1 / x$substitution, 3),
    tariffPre = tariff_rate(duty),
    labels = c("Domestic", "Covered", "Uncovered"))
}

# Compare each fitted market with removal of its duty.
for (i in seq_len(nrow(section232))) {
  x <- section232[i, ]
  fit <- simulate(fit_metal(x), counterfactual(tariff = numeric(3)))
  # The fitted state includes the tariff. Express its effect relative to removal.
  p <- calcPrices(fit, pre = TRUE) / calcPrices(fit, pre = FALSE)
  quantity <- calcQuantities(fit, pre = TRUE) / calcQuantities(fit, pre = FALSE)
  print(data.frame(metal = x$metal, outcome = c("Domestic price", "Covered quantity"),
    model_pct = round(100 * (c(p["Domestic"], quantity["Covered"]) - 1), 2),
    USITC_pct = c(x$domesticPriceEffect, x$coveredQuantityEffect),
    row.names = NULL))
}

# Both policies start from steel's fitted 25 percent duty.
steel <- fit_metal(subset(section232, metal == "Steel"))
reduced <- simulate(steel, counterfactual(duty = c(0, .10, 0)))
unchanged <- simulate(steel, counterfactual(duty = c(0, .25, 0)))
quantity_pct <- function(result) {
  100 * (calcQuantities(result, pre = FALSE) /
    calcQuantities(result, pre = TRUE) - 1)
}
round(rbind("Cut to 10 percent" = quantity_pct(reduced),
            "Keep 25 percent" = quantity_pct(unchanged)), 2)
}
\keyword{datasets}
