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
\alias{getParms,Armington-method}
\alias{calcSlopes,Armington-method}
\alias{calcDiagnostics,Armington-method}
\alias{hhi,Armington-method}
\alias{ownerToVec,Armington-method}
\alias{ownerToMatrix,Armington-method}
\alias{getParms,TradeFit-method}
\alias{calcSlopes,TradeFit-method}
\alias{calcDiagnostics,TradeFit-method}
\alias{hhi,TradeFit-method}
\alias{ownerToVec,TradeFit-method}
\alias{ownerToMatrix,TradeFit-method}
\alias{elast,TradeFit-method}
\alias{diversion,TradeFit-method}
\alias{plot,Armington,missing-method}
\alias{plot,TradeFit,missing-method}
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
\section{Changing the pricing assumption}{
Use \code{respecify(fit, conduct = "moncom")} or
\code{respecify(fit, conduct = "bertrand")} to hold fitted purchases
fixed and recover costs under another pricing rule. For the reverse
direction supply one supply elasticity per source. See
\code{\link{respecify}} for the conditions and a worked example.
}
\details{
The result has its own class within the common \code{TradeFit} workflow.
Both \code{CES} and \code{MonComCES} use firm pricing conditions. Here
buyer prices instead clear source supply or a binding quantity limit.
Inheriting either class would give inappropriate markup and profit methods.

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
\section{Inspecting the model}{
The following methods work on the calibrated Armington fit and on a
single simulated step. The fit represents the baseline. On a step,
\code{pre = TRUE} selects the preceding market and \code{pre = FALSE}
selects the outcome.

\describe{
\item{Parameters}{\code{getParms(object, digits = 10, pre = TRUE)} reports
the supplied elasticities, active CES weights including quality changes,
and physical marginal costs. Weights use the original expenditure scale.
\code{calcSlopes(object)} returns a copy with reference spending weights
recomputed from reference prices and quantities. It keeps the supplied
elasticities and does not change a policy or solve a new equilibrium.}
\item{Fit}{\code{calcDiagnostics(object)} reports 100 times one minus
observed divided by fitted prices, spending shares and quantities for
the original calibration. Exact fit follows by construction. Margins
and market elasticity have no independent targets and entrants have no
original observations, so these comparisons are missing. Use
\code{checkEquilibrium()} to check clearing and scarcity rents after a
policy change. Recalibrate saved models from before 0.9.1.9015 to use
\code{calcDiagnostics()}.}
\item{Ownership}{\code{ownerToVec()} numbers owners in order of first
appearance. \code{ownerToMatrix()} marks sources under common ownership.
Both retain inactive rows. \code{hhi(object, pre = TRUE, revenue = FALSE)}
aggregates quantity shares by owner, then sums squared percentage shares.
Use \code{revenue = TRUE} for buyer spending. All demand is allocated to
modeled sources, so \code{insideonly} has no effect. If sources are country
groups the index describes concentration across those groups. A change in
this index alone has no competitive price effect.}
\item{Demand}{\code{diversion()} reports the units gained by each column
per unit lost by each row after a small price increase. With
\code{revenue = TRUE}, it values those units at prevailing prices.
\code{calcQuantities()} and \code{calcRevenues()} accept
\code{market = TRUE} for totals. Sum quantities only in common units.}
\item{Plots}{\code{plot(x, scale = 0.1)} returns a \pkg{ggplot2} graph
by source. Demand holds other prices fixed. Supply includes duties and
turns vertical at a binding limit. Points mark equilibria. The fit shows
the baseline and a simulated step shows both states where active.
\code{scale} controls the range around each point and must lie strictly
between zero and one.}
}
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
getParms(fit, digits = 3)
if (requireNamespace("ggplot2", quietly = TRUE)) plot(cut)

merger <- counterfactual(ownership = c(Uncovered = "Covered"))
pooled <- simulate(fit, merger)
round(c(before = hhi(pooled), after = hhi(pooled, FALSE)))
proposal <- add_step(merger, costs = c(Uncovered = -.05))
path <- simulate(fit, add_step(proposal,
  entry = antitrust::entrant("New", .04, 1, supplyElasticity = 8)))
compare(path, outcomes = c("quantity", "profit"), reference = "previous")
}
\seealso{\code{\link{section232}}, \code{\link{tariff_accounts}},
\code{\link{tariff_welfare}}, \code{\link{supportedModels}}}
