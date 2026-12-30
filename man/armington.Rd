\name{armington}
\alias{armington}
\alias{Armington-class}
\alias{calcPrices,Armington-method}
\alias{calcQuantities,Armington-method}
\alias{calcMC,Armington-method}
\alias{calcMargins,Armington-method}
\alias{calcPriceDelta,Armington-method}
\alias{calcRevenues,Armington-method}
\alias{calcProducerSurplus,Armington-method}
\alias{calcShares,Armington-method}
\alias{elast,Armington-method}
\alias{diversion,Armington-method}
\alias{CV,Armington-method}
\alias{comparison_data,Armington-method}
\alias{summary,Armington-method}
\alias{show,Armington-method}
\alias{checkEquilibrium,Armington-method}
\alias{checkEquilibrium,TradeFit-method}
\title{Who absorbs an import duty? Competitive supply with Armington demand}
\description{
Buyers choose among sources of a good using constant elasticity of
substitution (CES) demand. Each source supplies competitively along its
own constant-elasticity supply curve. A tariff can affect both the price
paid by buyers and the amount sellers keep.
}
\usage{
armington(prices, quantities, substitution, supplyElasticity,
          demandElasticity = -1, tariffPre = NULL, labels = NULL,
          owner = NULL)
}
\arguments{
\item{prices}{Positive observed buyer prices, including any duty.}
\item{quantities}{Positive observed quantities, one per source.}
\item{substitution}{Positive elasticity of substitution across sources.
One gives Cobb-Douglas demand.}
\item{supplyElasticity}{Positive supply elasticities, one per source.
Use \code{Inf} for a fixed producer price in an unconstrained market.}
\item{demandElasticity}{Nonpositive price elasticity of aggregate quantity.
The default of -1 fixes total spending. Zero fixes aggregate quantity.}
\item{tariffPre}{Tariff fractions of buyer prices, initially zero.
Convert statutory rates once using \code{\link{tariff_rate}}.}
\item{labels}{Unique source names. Defaults to the names of \code{prices}
or \code{Source1}, \code{Source2}, etc. Named vectors align by source.}
\item{owner}{Firm identifiers. Each source starts with its own owner by default.}
}
\value{
A \code{TradeFit} as returned by \code{calibrate("ces", "armington", ...)}.
\code{simulate()} returns an \code{Armington} equilibrium for one step or
a \code{CounterfactualPath} for successive changes. Use \code{update()}
to recalibrate. The elasticities must be supplied independently of any
observed margins.
}
\details{
With fitted spending shares \eqn{w_i}, substitution elasticity \eqn{s}
and buyer price ratios \eqn{b_i}, the CES index relative to baseline is
\eqn{P=(\sum_i w_i b_i^{1-s})^{1/(1-s)}}. At \eqn{s=1} use the geometric mean.
With aggregate demand elasticity \eqn{d}, quantity ratios are
\eqn{P^{s+d} b_i^{-s}}. The model equates each to the corresponding
producer price ratio raised to the supply elasticity. It solves for the
log index and checks demand and supply at each source.

Use \code{calcPrices(result, pre = FALSE)} for buyer prices and add
\code{producer = TRUE} for net receipts per unit. \code{calcMC()} evaluates
inverse supply. \code{calcMargins()} gives the gap between receipts and
marginal cost as a fraction of receipts, or in levels with \code{level = TRUE}.
\code{elast()} reports demand elasticities, with quantities in rows and
buyer prices in columns. \code{elast(result, market = TRUE)} returns
\code{demandElasticity}.
}
\section{Changing the market}{
Use \code{\link{counterfactual}} and \code{\link{add_step}}. Each step
starts from the preceding equilibrium. Supply full tariff vectors as
\code{duty} (statutory rates) or \code{tariff} (buyer-price fractions).
A scalar applies to every source.
\describe{
\item{Mergers}{\code{ownership} changes who earns the surplus. A change
of owner alone leaves competitive prices and quantities unchanged.
\code{costs} shifts inverse supply proportionally at every quantity.
Use a named vector to assign efficiencies to selected sources.}
\item{Entry, exit and quality}{These changes require substitution above
one. In \code{antitrust::entrant()}, \code{cost} is the duty-free
producer price at the entrant's reference quantity. \code{meanval} is
its reference spending divided by original market spending, so its
reference quantity is \code{meanval * original spending / cost}.
Supply \code{supplyElasticity} and optionally \code{tariff} as extra
arguments. A simultaneous tariff vector overrides the entrant tariff.
Assign a common owner through \code{ownership}. Use \code{exit} for
source names to remove or a logical mask with TRUE for retained sources.
Named \code{quality} changes multiply spending weights by one plus
the change. Weights are not renormalized after variety changes.}
\item{Quotas and capacity}{\code{quota} gives positive multiples of
reference quantities. \code{capacity} gives limits in physical units.
Use full vectors and \code{Inf} for no limit. Use exit for withdrawal.
The tighter ceiling applies. Free licenses leave scarcity rents with
sellers. Limits must permit a unique clearing price index.}
}
}
\section{Welfare}{
Producer surplus integrates inverse supply. Without binding limits it
equals net revenue divided by one plus the supply elasticity.
\code{CV()} integrates aggregate demand between the two CES indices,
assuming quasilinear preferences for the outside good. Positive values
mean buyers require compensation. \code{tariff_welfare()} reports
consumer gains with the opposite sign. It counts all producers. Use
\code{tariff_accounts()} for a particular country or owner.
}
\examples{
x <- subset(section232, metal == "Steel")
fit <- armington(c(1, 1.25, 1),
  c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered)),
  x$substitution, c(x$domesticSupply, rep(x$importSupply, 2)),
  tariffPre = tariff_rate(c(0, .25, 0)),
  labels = c("Domestic", "Covered", "Uncovered"))
cut <- simulate(fit, counterfactual(duty = c(0, .10, 0)))
round(100 * (calcQuantities(cut, FALSE) / calcQuantities(cut) - 1), 2)
round(100 * calcPriceDelta(cut), 2)
checkEquilibrium(cut)

merger <- counterfactual(ownership = c(Uncovered = "Covered"))
proposal <- add_step(merger, costs = c(Uncovered = -.05))
path <- simulate(fit, add_step(proposal,
  entry = antitrust::entrant("New", .04, 1, supplyElasticity = 8)))
compare(path, outcomes = c("quantity", "profit"), reference = "previous")
}
\seealso{\code{\link{section232}}, \code{\link{tariff_accounts}},
\code{\link{tariff_welfare}}, \code{\link{supportedModels}}}
