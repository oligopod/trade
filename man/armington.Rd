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
\title{Armington model with CES demand and constant-elasticity supply}
\description{
Following Armington (1969), buyers distinguish goods by place of production.
The model combines constant elasticity of substitution (CES) demand across
sources with a separate constant-elasticity supply schedule for each source.
Each reduced-form schedule relates the price sellers receive to the
quantity they sell. The model uses these schedules to predict prices and
quantities. It additionally assumes price-taking sellers when interpreting
inverse supply as marginal cost.
}
\usage{
armington(prices, quantities = NULL, substitution = NULL,
          supplyElasticity = NULL, demandElasticity = -1,
          tariffPre = NULL, labels = NULL, owner = NULL,
          shares = NULL, insideSize = NULL, grossMargins = NULL,
          margins = NULL, calibration = NULL, gamma = NULL,
          ownerPre = NULL)
}
\arguments{
\item{prices}{Positive observed buyer prices, including any duty.}
\item{quantities}{Positive quantities by source. Alternatively supply
\code{shares} and \code{insideSize}.}
\item{shares}{Positive shares of buyer expenditure summing to one.
All expenditure goes to the modeled sources.}
\item{insideSize}{Total buyer expenditure including duties. Together
with shares and buyer prices this determines quantities.}
\item{substitution, gamma}{Positive CES elasticity of substitution.
Use either name. One gives Cobb-Douglas demand. Omit when recovering
the elasticity from \code{margins} under an explicit pricing assumption.}
\item{supplyElasticity}{A positive value per source or one unnamed
value for all sources. Use \code{Inf} for a fixed producer price with
no binding limit. Use \code{NA} where \code{grossMargins} determines supply.}
\item{grossMargins}{Producer revenue less variable cost, divided by
producer revenue net of duty. Exclude fixed costs. Supply one fraction
in \eqn{[0,1)} per source or \code{NA} where supply elasticity is known.}
\item{margins}{Margins over marginal cost as a fraction of the producer
price net of duty. Used only for auxiliary CES demand calibration.
Supply a vector of fractions strictly between zero and one, with
\code{NA} for missing values.}
\item{calibration}{Either \code{"moncom"} or \code{"bertrand"} when
using \code{margins}. Omit when supplying the substitution elasticity.}
\item{demandElasticity}{Nonpositive price elasticity of aggregate quantity.
The default of -1 fixes total spending. Zero fixes aggregate quantity.}
\item{tariffPre}{Tariff fractions of buyer prices, initially zero.
Convert statutory rates once using \code{\link{tariff_rate}}.}
\item{labels}{Unique source names. Defaults to names on prices, then
on purchases, then \code{Source1}, \code{Source2}, etc. Named vectors
align by source.}
\item{owner, ownerPre}{Firm identifiers. Use either name. Each source
starts with its own owner by default. Bertrand calibration requires
an explicit owner for every source and at least two owners.}
}
\value{
A \code{TradeFit} as returned by \code{calibrate("ces", "armington", ...)}.
\code{simulate()} returns an \code{Armington} equilibrium for one step or
a \code{CounterfactualPath} for successive changes. Use \code{update()}
to repeat a calibration with revised inputs.
}
\section{What can the data identify?}{
Buyer prices and expenditure shares identify relative CES weights for
a given substitution elasticity. If total spending is \eqn{E_0}, then
\eqn{q_{i0}=E_0 w_i/p_{i0}}. These purchases alone identify neither
demand nor supply elasticities.

\strong{Recovering supply.} Supply \code{gamma} and either an elasticity
or a gross margin for each source. Assume price-taking sellers, no
binding baseline limits and constant-elasticity marginal cost down to
zero output. Integrating inverse supply then gives average variable
cost \eqn{AVC_i = r_i \epsilon_i/(1+\epsilon_i)}, where \eqn{r_i}
is the producer price. Thus a producer gross margin
\eqn{g_i = (r_i-AVC_i)/r_i} implies
\deqn{\epsilon_i = (1-g_i)/g_i.}{epsilon_i = (1-g_i)/g_i.}
A zero gross margin gives perfectly elastic supply. Use external
elasticities when costs include fixed overhead or the supply response
reflects reallocating shipments across destinations.

\strong{Recovering demand.} Supply \code{supplyElasticity} independently.
With fixed spending, \code{calibration} selects the CES pricing model
that \code{\link[antitrust]{calibrate}} uses to infer \code{gamma}
from \code{margins}. With one product per firm the marginal-cost margin
equals \eqn{1/\gamma} under monopolistic competition and
\eqn{1/[\gamma-(\gamma-1)w_i]} under Bertrand. The Bertrand calibration
also handles multiproduct ownership and duties. Armington keeps the
fitted demand and anchors supply at observed net prices. It does not
carry over strategic markups. These margins cannot simultaneously
identify competitive supply elasticities.

\strong{Supplied parameters.} Use \code{\link{specify}} with
\code{parameters = list(gamma = ..., meanval = ..., supplyElasticity = ...)}.
The positive CES weights imply expenditure shares proportional to
\eqn{v_i p_{i0}^{1-\gamma}}, where \eqn{v_i} is \code{meanval}.
With these weights \code{insideSize} defaults to one unit of spending.
Alternatively omit \code{meanval} and provide observed quantities or
shares and expenditure. Omit \code{alpha} or set it to zero.
Supply \code{supplyElasticity} and optional \code{demandElasticity}
in the parameter list or as named arguments. The baseline always uses
the supplied prices. A specification uses no margin estimates.
}
\section{Changing the pricing assumption}{
Use \code{respecify(fit, conduct = "moncom")} or
\code{respecify(fit, conduct = "bertrand")} to hold fitted purchases
fixed and recover costs under another pricing rule. To switch back,
provide a common supply elasticity or one for each source. See
\code{\link{respecify}} for the conditions and a worked example.
}
\details{
A tariff changes the price buyers pay relative to the price sellers
receive. To predict prices and quantities, \code{armington()} clears
each market using the fitted elasticities. A single price and quantity per
source fixes a point on each schedule but cannot identify its slope.
The model has its own class within the \code{TradeFit} workflow because
\code{CES} and \code{MonComCES} use firm pricing conditions to infer markups.
}
\section{CES demand}{
Let \eqn{p_{i0}} and \eqn{q_{i0}} denote the reference buyer price and
quantity of source \eqn{i}. Reference spending is
\eqn{E_0 = \sum_i p_{i0} q_{i0}} and the spending weights are
\eqn{w_i = p_{i0} q_{i0}/E_0}. Write \eqn{b_i = p_i/p_{i0}} for the
buyer price ratio and \eqn{a_i} for the quality multiplier (initially one).
For substitution elasticity \eqn{\sigma} (\code{substitution}), the
price index relative to the initial market is
\deqn{P = \left(\sum_i w_i a_i b_i^{1-\sigma}\right)^{1/(1-\sigma)}.}{
P = (sum_i w_i a_i b_i^(1-sigma))^(1/(1-sigma)).}
Sum over active sources. At \eqn{\sigma = 1}, weights and quality stay
fixed and \eqn{P = \prod_i b_i^{w_i}} is the weighted geometric mean. With aggregate quantity elasticity
\eqn{d} (\code{demandElasticity}), source demand is
\deqn{q_i/q_{i0} = a_i P^{\sigma+d} b_i^{-\sigma}.}{
q_i/q_i0 = a_i P^(sigma+d) b_i^(-sigma).}
Total spending is \eqn{E_0 P^{1+d}}, so the default \eqn{d=-1} holds
spending fixed. \code{elast()} gives demand elasticities with quantities
in rows and buyer prices in columns. \code{elast(result, market = TRUE)}
returns \code{demandElasticity}.
}
\section{Supply and market clearing}{
With a statutory duty \eqn{t_i}, the producer receives
\eqn{r_i = p_i/(1+t_i) = (1-\tau_i)p_i}, where
\eqn{\tau_i = t_i/(1+t_i)} is the buyer-price fraction.
Use \code{calcPrices(result, pre = FALSE)} for buyer prices and add
\code{producer = TRUE} for producer prices.

Let \eqn{c_i} be the supply price at reference output, initially
\eqn{r_{i0}}. A change in \code{costs} scales \eqn{c_i} by one
plus the specified change. For supply elasticity \eqn{\epsilon_i}
(\code{supplyElasticity}), inverse supply is
\deqn{S_i(q) = c_i (q/q_{i0})^{1/\epsilon_i}.}{
S_i(q) = c_i (q/q_i0)^(1/epsilon_i).}
With \code{Inf}, the schedule is horizontal at \eqn{c_i}.
Without a binding limit, \eqn{r_i = S_i(q_i)}. A quota or capacity
limit \eqn{L_i} can leave a gap between the two prices. For a finite limit,
\deqn{q_i \le L_i, \quad r_i \ge S_i(q_i), \quad
(L_i-q_i)(r_i-S_i(q_i)) = 0.}{
q_i <= L_i, r_i >= S_i(q_i), (L_i-q_i)(r_i-S_i(q_i)) = 0.}
For each trial value of \eqn{P}, the solver clears each source, raising
its buyer price if necessary to keep demand within the limit. It then
finds the index consistent with those prices. Ownership does not enter
these equations.
}
\section{Inspecting the model}{
The following methods work on the calibrated Armington fit and on a
single simulated step. The fit represents the baseline. On a step,
\code{pre = TRUE} selects the preceding market and \code{pre = FALSE}
selects the outcome.

\describe{
\item{Parameters}{\code{getParms(object, digits = 10, pre = TRUE)} reports
the elasticities, active CES weights including quality changes,
and inverse supply values (\code{mc}). Weights use the original expenditure scale.
\code{calcSlopes(object)} returns a copy with reference spending weights
recomputed from reference prices and quantities. It keeps the supplied
elasticities and does not change a policy or solve a new equilibrium.}
\item{Fit}{\code{calcDiagnostics(object)} reports 100 times one minus
observed divided by fitted prices, spending shares and quantities for
the original calibration. These match by construction. Where applicable,
\code{Gross margin (pp)} or \code{Auxiliary margin (pp)} gives fitted
minus observed margins in percentage points. The ordinary \code{Margins}
column remains missing because Armington has no observed marginal-cost
markup target. Entrants have no original observations. Use
\code{checkEquilibrium()} to check clearing and scarcity rents after a
policy change. Recalibrate saved models from before 0.9.1.9015 to use
\code{calcDiagnostics()}.}
\item{Ownership}{\code{ownerToVec()} numbers owners in order of first
appearance. \code{ownerToMatrix()} marks sources under common ownership.
Both retain inactive rows. \code{hhi(object, pre = TRUE, revenue = FALSE)}
aggregates quantity shares by owner, then sums squared percentage shares.
Use \code{revenue = TRUE} for buyer spending. All demand is allocated to
modeled sources, so \code{insideonly} has no effect. If sources are country
groups the index describes concentration across those groups. The index does
not enter the market-clearing equations.}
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
\item{Mergers}{\code{ownership} changes how the model groups sources
and allocates surplus. Ownership alone leaves prices and quantities unchanged.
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
\section{Costs, margins and welfare}{
\strong{Producers.} A reduced-form supply response alone does not identify
production costs. For producer accounting, the package assumes price-taking
sellers and interprets \code{calcMC()}, the value of inverse supply, as
marginal cost. \code{calcMargins()} returns the gap
\eqn{r_i-S_i(q_i)} divided by \eqn{r_i}, or the gap itself with
\code{level = TRUE}. Without a binding limit, the producer price
equals marginal cost. The seller can still earn surplus on units
that cost less to produce. With free licenses, sellers also retain any
scarcity rents. \code{calcProducerSurplus()} reports
\deqn{PS_i = r_i q_i - \int_0^{q_i} S_i(x)\,dx
= r_i q_i - \frac{q_i S_i(q_i)}{1+1/\epsilon_i}.}{
PS_i = r_i q_i - integral from 0 to q_i of S_i(x) dx
= r_i q_i - q_i S_i(q_i)/(1+1/epsilon_i).}
Without a binding limit this reduces to \eqn{r_i q_i/(1+\epsilon_i)}.

\strong{Buyers.} Consumer compensation depends on demand and the change
in the price index. Under quasilinear preferences, \code{CV()} reports
\deqn{CV = E_0 \int_{P_{\rm pre}}^{P_{\rm post}} u^d\,du.}{
CV = E_0 times the integral of u^d from P_pre to P_post.}
For fixed spending this is \eqn{E_0 \log(P_{\rm post}/P_{\rm pre})}{E_0 log(P_post/P_pre)}.
Positive values mean buyers require compensation.

\strong{Government.} Duty receipts are \eqn{\sum_i \tau_i p_i q_i}.
\code{\link{tariff_welfare}} reports changes in receipts, producer
surplus across all sources and consumer gains (negative compensation).
Use \code{\link{tariff_accounts}} to select particular sources or owners.
}
\references{
\insertRef{Armington1969}{trade}
}
\examples{
# The same expenditure shares and two distinct sources of information.
spec <- model_spec("ces", "armington")
cost_fit <- calibrate_model(spec, prices = c(1, 2), shares = c(.5, .5),
  insideSize = 100, gamma = 4, grossMargins = c(.25, .20))
getParms(cost_fit)$supplyElasticity
demand_fit <- calibrate_model(spec, prices = c(1, 2), shares = c(.5, .5),
  insideSize = 100, margins = c(.25, .25), calibration = "moncom",
  supplyElasticity = c(3, 4))
getParms(demand_fit)$substitution
given <- specify_model(spec, prices = c(1, 2), insideSize = 100,
  parameters = list(gamma = 4, meanval = c(1, 8), supplyElasticity = c(3, 4)))
calcQuantities(given)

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
