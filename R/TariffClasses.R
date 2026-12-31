#'@title S4 classes to model tariffs
#'@import antitrust
#'@import methods
#' @description Extend classes from \pkg{antitrust} to include tariffs.
#' @slot tariffPre Baseline tariff fractions of buyer prices. For TariffCournot,
#'   rows identify plants and columns identify products. Other classes use
#'   a product vector. The default is zero for every entry.
#' @slot tariffPost New tariff fractions in the same units and shape as
#'   \code{tariffPre}. The default is zero for every entry.
#' @details
#' The standard \code{TariffLogit} and \code{TariffCES} classes add tariff
#' vectors to \code{Logit} and \code{CES}. Specifications and standard
#' promotions of Bertrand models use these classes. The quantity-based
#' \code{\link{bertrand_tariff}} constructor and its \code{calibrate} route
#' use the subclasses \code{TariffLogitALM} and \code{TariffCESALM}.
#' They estimate the outside share with the corresponding \pkg{antitrust}
#' ALM estimator. Use \code{is()} to include subclasses in class checks.
#'
#' \code{TariffMonComLogit} and \code{TariffMonComCES} inherit the tariff
#' slots and use their own pricing equations. \code{\link{armington}}
#' uses the shared model construction generics and a separate equilibrium
#' class because its supply schedules and aggregate demand elasticity
#' do not satisfy the restrictions of the Bertrand classes.
#'@name Tariff-classes
NULL

.validTariffVector <- function(object) {
  if (anyNA(object@tariffPre) || anyNA(object@tariffPost)) {
    stop("'tariffPre' and 'tariffPost' elements should be 0 rather than NA")
  }
  .normalize_tariff(object@tariffPre, length(object@shares), "tariffPre")
  .normalize_tariff(object@tariffPost, length(object@shares), "tariffPost")
  TRUE
}

#'@rdname Tariff-classes
#' @export
setClass("TariffCournot", contains = "Cournot",
         representation=representation(
                        tariffPre       = "matrix",
                        tariffPost       = "matrix"),
         validity = function(object){


           if(!isTRUE(all.equal(dim(object@tariffPre), dim(object@quantities))) ||
              !isTRUE(all.equal(dim(object@tariffPost), dim(object@quantities)))
           ){
           stop("'tariffPre' and 'tariffPost' must have the same dimensions as 'quantities'")
           }
           if(any(is.na(object@tariffPre)) ||
              any(is.na(object@tariffPost)) ){
             stop("'tariffPre' and 'tariffPost' elements should be 0 rather than NA")
           }
           .normalize_tariff_matrix(object@tariffPre, dim(object@quantities), "tariffPre")
           .normalize_tariff_matrix(object@tariffPost, dim(object@quantities), "tariffPost")
           TRUE
         })


#'@rdname Tariff-classes
#' @export
setClass("Tariff2ndLogit", contains = "Auction2ndLogitALM",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = function(object) {
           .validTariffVector(object)
           if (anyNA(object@prices) || any(object@prices < 0)) {
             stop("'prices' values must be non-missing and positive")
           }
           TRUE
         })

#'@rdname Tariff-classes
#' @export
setClass("TariffBargainingLogit", contains = "BargainingLogit",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = .validTariffVector)

#'@rdname Tariff-classes
#' @export
setClass("TariffLogit", contains = "Logit",
         slots = c(tariffPre = "numeric", tariffPost = "numeric"),
         validity = .validTariffVector)

# Put the ALM parent first so that its slope estimator and optimizer
# defaults apply only when the outside share has to be estimated.
#' @rdname Tariff-classes
#' @export
setClass("TariffLogitALM", contains = c("LogitALM", "TariffLogit"))

#' @rdname Tariff-classes
#' @export
setClass("TariffCES", contains = "CES",
         slots = c(tariffPre = "numeric", tariffPost = "numeric"),
         validity = .validTariffVector)

#' @rdname Tariff-classes
#' @export
setClass("TariffCESALM", contains = c("CESALM", "TariffCES"))

#' @rdname Tariff-classes
#' @export
setClass("TariffLogitCournot", contains = "LogitCournot",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = function(object){

           .validTariffVector(object)
         })

#'@rdname Tariff-classes
#' @export
setClass("TariffLogitCournotALM", contains = "LogitCournotALM",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = function(object){

           .validTariffVector(object)
         })

# BLP demand uses the complete antitrust BLP conduct classes.  These light
# tariff wrappers add only the pre/post tariff state; the demand, conduct,
# cost-recovery, and equilibrium methods remain those supplied by antitrust.
# In particular, trade does not create a second BLP implementation.
#' @rdname Tariff-classes
#' @export
setClass("TariffLogitBLP", contains = "LogitBLP",
         representation = representation(
           tariffPre = "numeric",
           tariffPost = "numeric"),
         validity = function(object) .validTariffVector(object))

#' @rdname Tariff-classes
#' @export
setClass("TariffCournotBLP", contains = "CournotBLP",
         representation = representation(
           tariffPre = "numeric",
           tariffPost = "numeric"),
         validity = function(object) .validTariffVector(object))

#' @rdname Tariff-classes
#' @export
setClass("TariffAuction2ndBLP", contains = "Auction2ndBLP",
         representation = representation(
           tariffPre = "numeric",
           tariffPost = "numeric"),
         validity = function(object) .validTariffVector(object))

#' @rdname Tariff-classes
#' @export
setClass("TariffBargainingBLP", contains = "BargainingBLP",
         representation = representation(
           tariffPre = "numeric",
           tariffPost = "numeric"),
         validity = function(object) .validTariffVector(object))

#'@rdname Tariff-classes
#' @export
setClass("TariffMonComLogit", contains = "TariffLogit",
         prototype = list(control.slopes = list(reltol = .Machine$double.eps^0.25)))

#' @rdname Tariff-classes
#' @export
setClass("TariffMonComCES", contains = "TariffCES",
         prototype = list(control.slopes = list(reltol = .Machine$double.eps^0.25)))

#' @rdname Tariff-classes
#' @export
setClass("TariffAIDS", contains = "AIDS",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = .validTariffVector)

#'@rdname Tariff-classes
#' @export
setClass("TariffBargainingCES", contains = "BargainingCES",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = .validTariffVector)

#'@rdname Tariff-classes
#' @export
setClassUnion("TariffBertrand", c(
  "TariffLogit", "TariffCES", "TariffLogitALM", "TariffCESALM",
  "TariffMonComLogit", "TariffMonComCES", "TariffAIDS", "Tariff2ndLogit",
  "TariffBargainingLogit", "TariffBargainingCES", "TariffLogitBLP",
  "TariffCournotBLP", "TariffAuction2ndBLP", "TariffBargainingBLP"))

#'@rdname Tariff-classes
#' @export
setClassUnion("TariffLogitCournotModels", c("TariffLogitCournot", "TariffLogitCournotALM", "TariffCournotBLP"))

# Serialized pre-split Bertrand fits carry the ALM start vector as an
# extra attribute. Restore the original estimator before recalibration.
.tariff_slopes <- function(object, ...) {
  start <- attr(object, "parmsStart", exact = TRUE)
  if (is.null(start)) return(callNextMethod())
  leaf <- paste0(class(object)[1L], "ALM")
  restored <- new(leaf, object, parmsStart = start)
  calcSlopes(.trade_promotion_copy_attributes(object, restored), ...)
}

#' @rdname Tariff-classes
#' @export
setMethod("calcSlopes", "TariffLogit", .tariff_slopes)
#' @rdname Tariff-classes
#' @export
setMethod("calcSlopes", "TariffCES", .tariff_slopes)

# Resolve the two direct parents explicitly for the ALM estimator.
#' @rdname Tariff-classes
#' @export
setMethod("calcSlopes", "TariffLogitALM", function(object, ...)
  selectMethod("calcSlopes", "LogitALM")(object, ...))
#' @rdname Tariff-classes
#' @export
setMethod("calcSlopes", "TariffCESALM", function(object, ...)
  selectMethod("calcSlopes", "CESALM")(object, ...))

# The antitrust equilibrium checker recognizes exact model names. After
# calibration, the ALM equilibrium conditions are those of the parent.
# Preserve original (possibly inconsistent) retention and baseline data:
# reconstructing them here would mask errors the checker needs to detect.
.alm_check_model <- function(x) {
  parent <- if (is(x, "TariffCESALM")) "TariffCES" else "TariffLogit"
  .trade_promotion_copy_attributes(x, as(x, parent))
}
# The solver also uses exact class names for the optional own-profit
# curvature check. Use the same parent view for both equilibrium checks.
.alm_prices <- function(object, ...) {
  antitrust::calcPrices(.alm_check_model(object), ...)
}
#' @rdname Tariff-classes
#' @export
setMethod("calcPrices", "TariffCESALM", .alm_prices)
#' @rdname Tariff-classes
#' @export
setMethod("calcPrices", "TariffLogitALM", .alm_prices)

.alm_check <- function(object, level = c("basic", "full"), tolerance = 1e-6) {
  model <- .alm_check_model(object)
  baseline <- attr(model, "equilibrium_baseline", exact = TRUE)
  if (is(baseline, "TariffCESALM") || is(baseline, "TariffLogitALM"))
    attr(model, "equilibrium_baseline") <- .alm_check_model(baseline)
  checkEquilibrium(model, level, tolerance)
}
#' @rdname Tariff-classes
#' @export
setMethod("checkEquilibrium", "TariffCESALM", .alm_check)
#' @rdname Tariff-classes
#' @export
setMethod("checkEquilibrium", "TariffLogitALM", .alm_check)
