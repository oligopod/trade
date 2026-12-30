#' Re-exported antitrust diagnostics and accessors
#'
#' @description
#' These functions are implemented in \pkg{antitrust} and re-exported by
#' \pkg{trade} because they are useful for inspecting calibrated tariff and
#' quota simulations.
#'
#' @param object An instance of a supported simulation class.
#' @param level Use \code{"basic"} for equilibrium checks or \code{"full"} to
#'   include numerical profit derivatives where supported.
#' @param tolerance Positive residual tolerance for equilibrium checks.
#' @param levels If TRUE, report changes in levels. If FALSE, report
#'   proportional changes.
#' @param market If TRUE, report a market-level result when supported.
#' @param party If TRUE, report a party-level result when supported.
#' @param isMax If TRUE, run the underlying local maximum check when supported.
#' @param index Price index to use for aggregate price changes.
#' @param path A \code{CounterfactualPath} object.
#' @param i A single step index, for \code{result_at()}.
#' @param ... Additional arguments passed to the underlying \pkg{antitrust}
#'   method.
#'
#' @details Convert a statutory duty to a buyer-price fraction with
#' \code{\link[antitrust]{tariff_rate}}. For example, \code{tariff_rate(.25)}
#' gives .20. In \code{\link{counterfactual}}, you can supply the statutory
#' rate as \code{duty} or the converted fraction as \code{tariff}. For
#' example, \code{duty = .25} and \code{tariff = .20} describe the same
#' policy. Use zero for duty-free entries.
#' Use \code{\link[antitrust]{checkEquilibrium}} to check stored tariff
#' and quota outcomes. The basic checks include tariff retention or capacity
#' and complementarity as applicable. The full check also differentiates
#' retained portfolio profits for supported Bertrand models.
#' A newly promoted \code{\link{TariffGameFit}} checks the baseline only.
#' After simulation, \code{checkEquilibrium(taxed, level = "full")} checks
#' both the baseline and the policy outcome. For a \code{TariffGameFit} path step the baseline
#' is the preceding market. Examine the stage and status columns.
#' For price effects use \code{calcPriceDelta(taxed)} on the wrapper so
#' that any step-specific baseline is respected.
#'
#' @section Prices and quantities:
#' On a simulation result, \code{calcPrices(object, pre = TRUE)} and
#' \code{calcQuantities(object, pre = TRUE)} read the baseline buyer prices
#' and quantities. This is the default. Use \code{pre = FALSE} for the
#' simulated outcome. Buyer prices include duty. Quantities use the
#' fitted market's units.
#'
#' For a multi-step tariff change, select each step with \code{result_at()}.
#' On the standard route, \code{pre = TRUE} still refers to the fitted
#' market. On the accounting route (\code{TariffGameFit}), it refers to
#' the market just before that step. To compare successive outcomes on
#' either route, use \code{pre = FALSE} for both steps.
#'
#' See \code{\link{section232}} for a before-and-after comparison and
#' \code{\link{tariff_accounts}} for buyer prices and sellers' net receipts
#' in the same report.
#' @name antitrust-reexports
#' @aliases tariff_rate
#' @importFrom antitrust tariff_rate
#' @export tariff_rate
NULL

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust calcPriceDelta
antitrust::calcPriceDelta

#' @rdname antitrust-reexports
antitrust::calcPrices

#' @rdname antitrust-reexports
antitrust::calcQuantities

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust calcShares
antitrust::calcShares

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust calcRevenues
antitrust::calcRevenues

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust calcMC
antitrust::calcMC

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust CV
antitrust::CV

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust elast
antitrust::elast

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust diversion
antitrust::diversion

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust calcDiagnostics
antitrust::calcDiagnostics

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust ownerToMatrix
antitrust::ownerToMatrix

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust ownerToVec
antitrust::ownerToVec

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust final_result
antitrust::final_result

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust result_at
antitrust::result_at

#' @rdname antitrust-reexports
#' @export
#' @importFrom antitrust add_step
antitrust::add_step

#' @rdname antitrust-reexports
#' @importFrom antitrust checkEquilibrium
#' @export
antitrust::checkEquilibrium
