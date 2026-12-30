#'Tariff Simulation With A Nash Bargaining Game
#'
#' Simulate the effect of tariffs when firms play a Nash Bargaining game and consumer demand is Logit or CES.
#'
#' @param demand A character vector indicating which demand system to use. Currently allows logit (default) or ces.
#' @param prices  A length k vector product prices.
#' @param shares A length-k vector of quantity shares. For Logit, shares
#'   totaling 0.75 leave 25 percent of buyers outside the market. For CES
#'   with observed prices, use shares that sum to one only if the modeled
#'   products account for the entire market. See Details.
#' @param margins A length-k vector of margins as fractions of product prices.
#'   A margin of 0.20 means 20 percent. Use NA for a missing margin.
#' @param owner Required. EITHER a vector of length k whose values indicate which firm produced a product before the tariff OR a k x k matrix of pre-tariff ownership shares.
#' @param diversions  A k x k matrix of diversion ratios with diagonal elements equal to -1. Default is missing, in which case diversion according to revenue share is assumed.
#' @param mktElast A negative number equal to the industry baseline price elasticity. Default is NA .
#' @param insideSize Total baseline units sold for Logit or total baseline
#' spending on the modeled products at buyer prices for CES.
#' @param tariffPre  A vector of length k where each element equals the \strong{current} \emph{ad valorem} tariff
#' (expressed as a proportion of the consumer price) imposed on each product. Default is 0, which assumes no tariff.
#' @param tariffPost  A vector of length k where each element equals the \strong{new}  \emph{ad valorem} tariff
#' (expressed as a proportion of the consumer price) imposed on each product. Default is 0, which assumes no tariff.
#' @param bargpowerPre A length k vector of pre-tariff bargaining power parameters. Values
#' must be between 0 (sellers have the power) and 1 (buyers the power). NA values are allowed,
#' though must be calibrated from additional margin and share data. Default is 0.5.
#' @param bargpowerPost A length k vector of post-tariff bargaining power parameters. Values
#' must be between 0 (sellers have the power) and 1 (buyers the power). NA values are allowed,
#' though must be calibrated from additional margin and share data. Default is \sQuote{bargpowerPre}.
#' @param normIndex Position of the product whose mean valuation is set to one. The default is 1
#'   when shares sum to one and NA for an outside good otherwise.
#' @param priceStart Initial price guesses for the policy equilibrium. Defaults to the supplied prices.
#' @param priceOutside Price of the outside good. Defaults to 0 for Logit and 1 for CES.
#' @param control.slopes A list of  \code{\link[stats]{optim}}  control parameters passed to the calibration routine optimizer (typically the \code{calcSlopes} method).
#' @param control.equ A list of  \code{\link[BB]{BBsolve}} control parameters passed to the non-linear equation solver (typically the \code{calcPrices} method).
#' @param labels A k-length vector of labels.
#' @param ... Additional options to feed to the \code{\link[BB]{BBsolve}} optimizer used to solve for equilibrium prices.
#'
#' @details
#'
#' The model uses prices and shares for every product and a margin for at
#' least one product to fit Logit or CES demand. It then solves for the
#' prices buyers and sellers negotiate under the new tariff. Sellers retain
#' a fraction \eqn{1-\tau} of the buyer price. Ownership stays fixed.
#'
#' With observed prices, the CES calculation converts quantity shares to
#' revenue shares that sum to one across the listed products. This leaves
#' no revenue share for an outside good. If the input shares sum to less
#' than one, the default outside-good normalization is unavailable
#' and calibration stops. Rescaling the inputs to sum to one would discard
#' the outside option and change the economic question.
#'
#' @seealso \code{\link{bertrand_tariff}} to simulate the effects of a tariff under a Bertrand pricing game and \code{\link{monopolistic_competition_tariff}} to simulate the effects of a tariff under monopolistic competition.
#'
#' @return \code{bargaining_tariff} returns an instance of class \code{\linkS4class{TariffBargainingLogit}} or \code{\linkS4class{TariffBargainingCES}}
#' @references \insertRef{Anderson2001}{trade}
#' @examples
#' # The duty on A is 10 percent of the price the buyer pays.
#' products <- c("A", "B", "C")
#' result <- bargaining_tariff("logit", prices = c(2, 2.2, 2.4),
#'   shares = c(.30, .25, .20), margins = c(.22, .20, .18),
#'   owner = products, labels = products, insideSize = 75, tariffPost = c(.10, 0, 0))
#' # A's buyer pays 7.65 percent more. The seller keeps only 90 percent
#' # of that new price, so its receipts per unit fall.
#' data.frame(product = products, priceChangePct = round(100 * calcPriceDelta(result), 2),
#'   row.names = NULL)
#' @export

bargaining_tariff <- function(
  demand = c("logit", "ces"),
  prices, shares, margins,
  owner = NULL,
  mktElast = NA_real_,
  insideSize = NA_real_,
  diversions,
  tariffPre = rep(0, length(shares)),
  tariffPost = rep(0, length(shares)),
  bargpowerPre = rep(0.5, length(prices)),
  bargpowerPost = bargpowerPre,
  normIndex = ifelse(isTRUE(all.equal(sum(shares), 1, check.names = FALSE)), 1, NA),
  priceOutside = ifelse(demand == "logit", 0, 1),
  priceStart,
  control.slopes,
  control.equ,
  labels = paste("Prod", 1:length(shares), sep = ""),
  ...
) {
  demand <- match.arg(demand)
  nprods <- length(shares)

  if (missing(prices)) {
    prices <- rep(NA_real_, nprods)
  }
  .trade_check_price_length(prices, nprods)

  subset <- rep(TRUE, nprods)

  tariffPre <- .normalize_tariff(tariffPre, nprods, "tariffPre")
  tariffPost <- .normalize_tariff(tariffPost, nprods, "tariffPost")

  owner <- .owner_to_matrix(owner, nprods,
                            "'owner' must be supplied as a length-k vector or k x k ownership matrix")

  ownerPre <- ownerPost <- owner

  ## Tariff retention is handled separately by the bargaining cost method.
  ## mcDelta is reserved for an additional physical cost shock.
  mcDelta <- rep(0, nprods)

  shares_revenue <- shares_quantity <- shares

  if (all(!is.na(prices))) {
    shares_revenue <- prices * shares_quantity / sum(prices * shares_quantity)
    if (demand == "ces" && is.na(normIndex)) {
      stop("CES bargaining with observed prices cannot normalize to an outside good. ",
           "Use quantity shares summing to one only for a market without an outside good.")
    }
  }

  if (missing(priceStart)) priceStart <- prices

  if (demand == "logit" && missing(diversions)) {
    diversions <- tcrossprod(1 / (1 - shares_quantity), shares_quantity)
    diag(diversions) <- -1
  } else if (demand == "ces" && missing(diversions)) {
    diversions <- tcrossprod(1 / (1 - shares_revenue), shares_revenue)
    diag(diversions) <- -1
  }

  result <- switch(demand,
    logit = new("TariffBargainingLogit",
      prices = prices,
      shares = shares_quantity,
      margins = margins,
      weights = rep(1, nprods),
      ownerPre = ownerPre,
      ownerPost = ownerPost,
      mktElast = mktElast,
      mcDelta = mcDelta,
      subset = subset,
      priceOutside = priceOutside,
      priceStart = priceStart,
      diversion = diversions,
      shareInside = sum(shares_quantity),
      bargpowerPre = bargpowerPre,
      bargpowerPost = bargpowerPost,
      normIndex = normIndex,
      tariffPre = tariffPre,
      tariffPost = tariffPost,
      insideSize = insideSize,
      labels = labels
    ),
    ces = new("TariffBargainingCES",
      prices = prices,
      shares = shares_revenue,
      margins = margins,
      weights = rep(1, nprods),
      ownerPre = ownerPre,
      ownerPost = ownerPost,
      mktElast = mktElast,
      mcDelta = mcDelta,
      subset = subset,
      priceOutside = priceOutside,
      priceStart = priceStart,
      diversion = diversions,
      shareInside = if (all(!is.na(prices))) 1 else sum(shares_revenue),
      bargpowerPre = bargpowerPre,
      bargpowerPost = bargpowerPost,
      normIndex = normIndex,
      tariffPre = tariffPre,
      tariffPost = tariffPost,
      insideSize = insideSize,
      labels = labels
    )
  )

  result <- .trade_calibrate_model(result, control.slopes, control.equ)
  .trade_solve_prices(result)
}
