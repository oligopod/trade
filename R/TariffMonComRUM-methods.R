#'@title Additional methods for TariffMonComLogit, TariffMonComCES Classes
#'@description \code{calcSlopes}, \code{calcPrices}, \code{calcMargins} methods for the \code{TariffMonComLogit} and \code{TariffMonComCES} classes
#' @name TariffMonComRUM-methods
#' @param object an instance of class \code{TariffMonComLogit} or class  \code{TariffMonComCES}
#' @param pre Use \code{TRUE} for the state immediately before the current step
#'   and \code{FALSE} for its outcome.
#' @param level when TRUE, computes margins in dollars. When FALSE, calculates
#' margins as a proportion of prices. Default is FALSE.
#' @param ... harmlessly pass the arguments used in other calcPrices methods to
#' methods for \code{TariffMonComLogit} and \code{TariffMonComCES}.
#' @details Calibration minimizes squared margin errors. For logit, the
#' fitted margin is \eqn{\beta/p} with \eqn{\beta=-1/\alpha}, so the slope
#' follows from regressing margins on reciprocal prices through the origin.
#' For CES, the elasticity equals the reciprocal of the mean observed margin.
#' Bounded optimization handles solutions outside the admissible range and
#' CES fits with a joint outside-share residual.
#'
#' When market elasticity identifies the outside share, calibration preserves
#' the observed quantities of the inside products. Total market size divides
#' inside sales by the fitted inside share. Logit measures sales in units
#' and CES measures them in buyer expenditure. If a CES fit also uses an
#' observed outside share, that share enters the objective as a moment and
#' can differ from the fitted share.
#' @return \code{calcSlopes} returns a \code{TariffMonComLogit} or  \code{TariffMonComCES} object containing estimated slopes. \code{calcPrices} and \code{calcMargins} return
#' vectors of equilibrium prices and margins, respectively, under the selected tariff regime.
#'@include TariffClasses.R
NULL
#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcSlopes",
  signature= "TariffMonComLogit",
  definition=function(object){

    shares <- object@shares
    margins <- object@margins
    prices <- object@prices
    idx <- object@normIndex
    mktElast <- object@mktElast
    shareInside <- object@shareInside

    if(is.na(idx)){
      idxShare <- 1 - shareInside
      idxPrice <- object@priceOutside
    }
    else{
      idxShare <- shares[idx]
      idxPrice <- prices[idx]
    }

    # The fitted margin is beta / price, beta = -1 / alpha. With a
    # market elasticity the outside share is implied by alpha and bounded.
    avgPrice <- sum(shares * prices, na.rm = TRUE) / sum(shares)
    known <- is.finite(margins) & is.finite(prices) & prices > 0
    x <- 1 / prices[known]
    minAlpha <- -sum(x^2) / sum(x * margins[known])
    bounds <- if (is.na(mktElast)) c(-1e6, 0) else mktElast / avgPrice * c(1e4, 1)
    if (!is.finite(minAlpha) || minAlpha <= bounds[1] || minAlpha >= bounds[2]) {
      distance <- function(alpha) sum((margins + 1 / (alpha * prices))^2, na.rm = TRUE)
      minAlpha <- stats::optimize(distance, bounds, tol = object@control.slopes$reltol)$minimum
    }

    if (!is.na(mktElast)) {
      object@shareInside <- 1 - mktElast / (minAlpha * avgPrice)
      # Preserve the observed mix within the inside market. The fitted
      # outside share changes total market size, not observed sales.
      shares <- shares / sum(shares) * object@shareInside
      idxShare <- 1 - object@shareInside
      idxPrice <- object@priceOutside
      object@normIndex <- NA_integer_
    }
    meanval <- log(shares) - log(idxShare) - minAlpha * (prices - idxPrice)
    names(meanval) <- object@labels
    object@slopes <- list(alpha = minAlpha, meanval = meanval)
    object@priceOutside <- idxPrice
    object@mktSize <- object@insideSize / object@shareInside
    object
  })

#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcSlopes",
  signature= "TariffMonComCES",
  definition=function(object){

    shares <- object@shares
    margins <- object@margins
    prices <- object@prices
    idx <- object@normIndex
    shareInside <- object@shareInside
    mktElast <- object@mktElast
    insideSize <- object@insideSize

    ## if sum of shares is less than 1, add numeraire
    if(is.na(idx)){
      idxShare <- 1 - shareInside
      idxPrice <- object@priceOutside
    }
    else{
      idxShare <- shares[idx]
      idxPrice <- prices[idx]
    }


    # Trade minimizes squared errors in margins, including the outside-share
    # residual when the supplied market elasticity identifies one.
    minGamma <- 1 / mean(margins, na.rm = TRUE)
    bounds <- c(1, 1e6)
    if (!is.na(mktElast) && mktElast < -1) {
      bounds <- c(-mktElast, 1 - (mktElast + 1) / 1e-4)
    }
    # Keep the observed share moment distinct from the fitted share
    # when calcSlopes is called again on a calibrated object.
    observedInside <- sum(shares)
    joint <- !is.na(mktElast) && observedInside < 1 - 32 * .Machine$double.eps
    if (joint || !is.finite(minGamma) || minGamma <= bounds[1] || minGamma >= bounds[2]) {
      distance <- function(gamma) {
        outside <- if (joint) (1 - observedInside) - (mktElast + 1) / (1 - gamma)
        sum(c(margins - 1 / gamma, outside)^2, na.rm = TRUE)
      }
      minGamma <- stats::optimize(distance, bounds, tol = object@control.slopes$reltol)$minimum
    }

    if (!is.na(mktElast) && mktElast < -1) {
      object@shareInside <- 1 - (mktElast + 1) / (1 - minGamma)
      # Preserve the observed mix within the inside market. The fitted
      # outside share changes total market size, not observed sales.
      shares <- shares / sum(shares) * object@shareInside
      idxShare <- 1 - object@shareInside
      idxPrice <- object@priceOutside
      object@normIndex <- NA_integer_
    }
    meanval <- log(shares) - log(idxShare) + (minGamma - 1) * (log(prices) - log(idxPrice))
    names(meanval) <- object@labels
    alpha <- 1 / object@shareInside - 1
    object@slopes <- list(alpha = alpha, gamma = minGamma, meanval = exp(meanval))
    object@priceOutside <- idxPrice
    object@mktSize <- insideSize * (1 + alpha)
    object
  })

#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcMargins",
  signature= "TariffMonComLogit",
  definition=function(object,pre=TRUE,level=FALSE){

    if(pre){prices <- object@pricePre}
    else{ prices <- object@pricePost}

    result <- -1/(object@slopes$alpha * prices)

    if(level)result <- result*prices
    names(result) <- object@labels
    return(result)
  })

#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcMargins",
  signature= "TariffMonComCES",
  definition=function(object,pre=TRUE,level=FALSE){

    labels <- object@labels
    result <- rep(1/(object@slopes$gamma), length(labels))



    if(level){
      if(pre){prices <- object@pricePre}
      else{ prices <- object@pricePost}

      result <- result*prices
    }
    names(result) <- labels

    return(result)
  })

#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcPrices",
  signature= "TariffMonComLogit",
  definition=function(object,pre=TRUE,...){

    if(pre){mc <- object@mcPre}
    else{         mc <- object@mcPost}

    result <- mc - 1/object@slopes$alpha
    names(result) <- object@labels
    return(result)
  })

#' @rdname TariffMonComRUM-methods
#' @export
setMethod(
  f= "calcPrices",
  signature= "TariffMonComCES",
  definition=function(object,pre=TRUE,...){

    if(pre){mc <- object@mcPre}
    else{         mc <- object@mcPost}

    result <- mc/(1 - 1/object@slopes$gamma)
    names(result) <- object@labels
    return(result)
  })

