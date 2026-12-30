#'@title S4 classes to model tariffs
#'@import antitrust
#'@import methods
#' @description Extend classes from \pkg{antitrust} to include tariffs.
#' @slot tariffPre Baseline tariff fractions of buyer prices. For TariffCournot,
#'   rows identify plants and columns identify products. Other classes use
#'   a product vector. The default is zero for every entry.
#' @slot tariffPost New tariff fractions in the same units and shape as
#'   \code{tariffPre}. The default is zero for every entry.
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
setClass("TariffLogit", contains = "LogitALM",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = function(object){

           .validTariffVector(object)
         })

#'@rdname Tariff-classes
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
setClass("TariffMonComLogit", contains = "Logit",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         prototype=list(
         control.slopes=list(reltol=.Machine$double.eps^0.25)
           ),
         validity = .validTariffVector)

#'@rdname Tariff-classes
#' @export
setClass("TariffMonComCES", contains = "CES",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         prototype=list(
           control.slopes=list(reltol=.Machine$double.eps^0.25)
         ),
         validity = .validTariffVector)

#'@rdname Tariff-classes
#' @export
setClass("TariffCES", contains = "CESALM",
         representation=representation(
           tariffPre       = "numeric",
           tariffPost       = "numeric"),
         validity = .validTariffVector)

#'@rdname Tariff-classes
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
setClassUnion("TariffBertrand", c("TariffLogit", "TariffCES", "TariffAIDS","TariffMonComLogit","TariffMonComCES","Tariff2ndLogit","TariffBargainingLogit","TariffBargainingCES", "TariffLogitBLP", "TariffCournotBLP", "TariffAuction2ndBLP", "TariffBargainingBLP"))

#'@rdname Tariff-classes
#' @export
setClassUnion("TariffLogitCournotModels", c("TariffLogitCournot", "TariffLogitCournotALM", "TariffCournotBLP"))
