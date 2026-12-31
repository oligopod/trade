\name{trade-architecture}
\alias{trade-architecture}
\alias{TradeFit-class}
\alias{model_capabilities,TradeFit-method}
\alias{model_capabilities,TariffGameFit-method}
\alias{calcPrices,TradeFit-method}
\alias{calcMargins,TradeFit-method}
\alias{calcMC,TradeFit-method}
\alias{calcShares,TradeFit-method}
\alias{calcQuantities,TradeFit-method}
\alias{calcRevenues,TradeFit-method}
\alias{calcProducerSurplus,TradeFit-method}
\alias{calibrate}
\alias{specify}
\alias{simulate,TradeFit-method}
\alias{simulate_steps,TradeFit-method}
\alias{validate_counterfactual,TradeFit-method}
\title{Calibrate, specify, and simulate trade models}
\description{
A calibrated or specified TradeFit exposes baseline prices, shares,
quantities, revenues, costs, margins and producer surplus through the
corresponding antitrust methods supported by its economic model. Use
simulate() for the post-policy state. Promoted TariffGameFit results
retain their own pre- and post-policy accounts.
Use \code{calibrate("ces", "armington", ...)} or \code{\link{armington}()}
for CES demand with constant-elasticity supply schedules. Market clearing
determines prices and quantities. Producer surplus additionally assumes
that inverse supply measures marginal cost. Each Armington step uses the
preceding equilibrium as its baseline. On other standard tariff and
quota paths, the baseline remains the fitted market. To compare successive outcomes, use \code{pre = FALSE} on
both results selected with \code{result_at()}.

  Use \code{antitrust::model_capabilities(fit)} to inspect the fitted
  route. For example, a tariff accounting fit allows ownership changes
  while a standard Bertrand tariff fit fixes ownership. Call
  \code{antitrust::validate_counterfactual(fit, proposal)} before simulation
  to check product IDs, dimensions and policy restrictions across steps.
  Validation does not establish equilibrium existence or convergence.
  Named logical exit masks, tariffs and quotas must cover each fitted
  label once, including previous exits and new entrants. Unnamed masks
  and vectors use model order. For plant schedules and tariffs, row
  names identify plants and column names identify products.

  The trade architecture separates construction of a baseline structural
  model from policy counterfactual simulation.  Existing trade S4 objects
  remain the economic implementation and are returned by \code{simulate}.
  \code{simulate()} and \code{respecify()} are S4 generics owned by
  \pkg{antitrust}; trade supplies methods for its own \code{TradeFit} class.
  Trade also supplies the corresponding \code{validate_counterfactual()}
  method so shared path resumption uses trade's model capabilities.
  Resuming a multi-step \code{CounterfactualPath} produced by a
  \code{TradeFit} is handled by antitrust's own shared \code{CounterfactualPath}
  method, which dispatches the new steps back to trade through
  \code{simulate_steps()}.
}
\usage{
calibrate(demand, conduct = NULL, variant = "standard",
  policy = "tariff", ...)

specify(demand, conduct = NULL, prices, parameters,
  variant = "standard", policy = "tariff", ...)

\S4method{simulate}{TradeFit}(object, tariffPost = NULL, quotaPost = NULL,
  subset = NULL, priceStart = NULL, bargpowerPost = NULL, isMax = FALSE, ...)

\S4method{simulate_steps}{TradeFit}(object, last_result, steps, ...)

\S4method{validate_counterfactual}{TradeFit}(object, counterfactual)
}
\arguments{
  \item{demand}{A demand-system name or a normalized model specification.}
  \item{conduct}{A conduct name when \code{demand} is not a specification.}
  \item{variant}{An implemented model variant, such as \code{"standard"} or
    \code{"alm"}.}
  \item{policy}{The baseline policy family, currently \code{"tariff"} or
    \code{"quota"}.}
  \item{prices}{A vector of observed product prices.}
  \item{parameters}{A named list of supplied structural parameters.}
  \item{object}{A \code{TradeFit} returned by \code{calibrate} or
    \code{specify}.}
  \item{tariffPost}{A post-policy tariff vector (or plant-by-product matrix
    for Linear and LogLin Cournot) or a \code{\link{counterfactual}()} object.
    Supply fractions of the buyer price and use zero for a duty-free entry.
    To specify statutory rates, pass a \code{\link{counterfactual}()}
    constructed with \code{duty}.}
  \item{quotaPost}{A post-policy quota vector.}
  \item{subset}{A logical vector selecting products in the post-policy market.}
  \item{priceStart}{Optional post-policy price starting values.}
  \item{bargpowerPost}{Optional post-policy bargaining-power vector for
    bargaining models.}
  \item{isMax}{Whether to request the legacy local-maximum check where
    supported. The initial setting applies to every step, including resumed steps.}
  \item{last_result}{The legacy trade S4 result the path last landed on.}
  \item{steps}{The ordered \code{CounterfactualStep} objects to solve next.}
  \item{counterfactual}{A \code{Counterfactual} to validate against the
    fitted trade model's registered capabilities.}
  \item{...}{Baseline inputs, scenario inputs, or solver options accepted by
    the selected legacy implementation. For numerical solvers on a standard
    \code{TradeFit}, \code{control.equ} overrides the fitted controls for the
    simulation and its path steps. \code{method} selects the BBsolve fallback
    for supported price solvers. Plant Cournot also accepts
    \code{capacitiesPost}, \code{productsPost}, and \code{quantityStart} for
    direct simulation.}
}
\details{
  \code{calibrate} delegates observed-data calibration to a complete
  registered trade constructor. \code{specify} loads supplied structural
  parameters through the legacy parameterized path where available.
  For \code{\link{armington}}, \code{calibrate} accepts quantities or
  expenditure shares with \code{insideSize}. Gross margins can identify
  supply elasticities. Margins over marginal cost require a separate CES
  pricing assumption to identify demand. Use \code{specify} with
  \code{gamma}, \code{meanval} and \code{supplyElasticity} for a market
  with supplied parameters.
  \code{simulate} clones the fitted object, applies one policy scenario, and
  invokes the existing model-specific equilibrium methods. A fitted object
  can be simulated repeatedly.
}
\value{
  \code{calibrate} and \code{specify} return a \code{TradeFit}. \code{simulate}
  returns the existing trade S4 result class selected by the fitted model, or
  a \code{CounterfactualPath} for a multi-step \code{Counterfactual}.
  \code{simulate_steps} returns a list containing \code{results}, the legacy
  trade S4 results in step order, and \code{isMax} when requested.
  \code{validate_counterfactual} returns the validated counterfactual
  invisibly or raises an error for unsupported fields.
}
\section{TradeFit class}{
  A \code{TradeFit} contains the normalized model specification, the existing
  calibrated S4 model object, structural parameters, observed inputs, and
  calibration diagnostics.
}
\seealso{\code{\link{trade-package}}, \code{\link{as_trade_fit}}, \code{\link{model_spec}}, \code{\link{supportedModels}}}
\examples{
fit <- calibrate("logit", "bertrand", prices = c(2, 2.2, 2.4),
  quantities = c(30, 25, 20), margins = c(.30, .26, .23), owner = c("A", "B", "C"))
# A statutory 25 percent duty on the first product.
result <- simulate(fit, counterfactual(duty = c(.25, 0, 0)))
# Only Prod1 faces the duty. Its price rises by about 15 percent.
data.frame(product = names(calcPrices(fit)), before = calcPrices(fit),
  after = round(calcPrices(result, pre = FALSE), 3),
  priceChangePct = round(100 * calcPriceDelta(result), 2), row.names = NULL)
}
