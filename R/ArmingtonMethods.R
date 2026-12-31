#' @include Armington.R
NULL

# Keep entry weights on the original expenditure scale. A supply
# elasticity or substitution parameter cannot be inferred from zero margins.
#' @export
setMethod("calcSlopes", "Armington", function(object) {
  ref <- object@reference
  object@reference$weight <- ref$price * ref$quantity / object@expenditure
  object
})

#' @export
setMethod("getParms", "Armington", function(object, digits = 10, pre = TRUE) {
  state <- .arm_state(object, pre)
  weight <- object@reference$weight * state$quality
  weight[!state$active] <- 0
  lapply(list(substitution = object@substitution,
              demandElasticity = object@demandElasticity,
              supplyElasticity = object@supplyElasticity,
              weight = weight, mc = calcMC(object, pre)), round, digits = digits)
})

#' @export
setMethod("calcDiagnostics", "Armington", function(object, labels = object@labels) {
  # Only original sources have observations. Recover buyer prices from
  # the fitted supply anchors and quantities from fitted spending weights.
  ref <- object@reference
  original <- ref$calibration
  if (is.null(original))
    stop("Recalibrate this saved Armington model to retain its original supply anchors")
  i <- seq_along(original$cost)
  p <- original$cost / (1 - original$tariff)
  w <- ref$weight[i]
  obs <- ref$price[i] * ref$quantity[i]
  if (!is.character(labels) || length(labels) != length(object@labels) ||
      anyNA(labels) || any(!nzchar(trimws(labels))) || anyDuplicated(labels))
    stop("Supply one unique label per source")
  out <- data.frame(Prices = 1 - ref$price[i] / p,
                    Shares = 1 - (obs / sum(obs)) / w,
                    Margins = NA_real_, "Market Elasticity" = NA_real_,
                    Quantities = 1 - ref$quantity[i] / (w * object@expenditure / p),
                    row.names = labels[i], check.names = FALSE) * 100
  # Margins in an auxiliary pricing model and average-cost margins have
  # different denominators from the usual calibrator's relative errors.
  # Report fitted minus observed in percentage points, including zero targets.
  if (!is.null(original$auxiliary)) {
    aux <- original$auxiliary
    out[["Auxiliary margin (pp)"]] <- 100 * (aux$fitted - aux$observed)
  }
  if (!is.null(original$grossMargins)) {
    out[["Gross margin (pp)"]] <-
      100 * (1 / (1 + object@supplyElasticity[i]) - original$grossMargins)
  }
  result <- out[seq_along(labels), , drop = FALSE]
  rownames(result) <- labels
  result
})

#' @export
setMethod("ownerToVec", "Armington", function(object, pre = TRUE) {
  owner <- .arm_state(object, pre)$owner
  stats::setNames(match(owner, unique(owner)), object@labels)
})

#' @export
setMethod("ownerToMatrix", "Armington", function(object, pre = TRUE) {
  id <- ownerToVec(object, pre)
  1 * outer(id, id, "==")
})

#' @export
setMethod("hhi", "Armington", function(object, pre = TRUE, revenue = FALSE,
                                       insideonly = TRUE) {
  # All spending is allocated among modeled sources, regardless of insideonly.
  shares <- calcShares(object, pre, revenue)
  sum((100 * rowsum(shares, ownerToVec(object, pre)))^2)
})

# A promoted TariffGameFit also inherits TradeFit. Its stored model
# can have tariff-adjusted costs and a different pre-step product set.
.arm_fit_model <- function(object) {
  if (!is(object@model, "Armington"))
    stop("This TradeFit method requires an Armington baseline", call. = FALSE)
  object@model
}

.arm_baseline_reader <- function(reader) {
  force(reader)
  function(object, pre = TRUE, ...) {
    model <- .arm_fit_model(object)
    if (!identical(pre, TRUE)) stop("TradeFit represents a baseline. Use simulate() first.")
    reader(model, pre = TRUE, ...)
  }
}

#' @export
setMethod("elast", "TradeFit", .arm_baseline_reader(elast))
#' @export
setMethod("diversion", "TradeFit", .arm_baseline_reader(diversion))
#' @export
setMethod("hhi", "TradeFit", .arm_baseline_reader(hhi))
#' @export
setMethod("ownerToMatrix", "TradeFit", .arm_baseline_reader(ownerToMatrix))
#' @export
setMethod("ownerToVec", "TradeFit", .arm_baseline_reader(ownerToVec))
#' @export
setMethod("getParms", "TradeFit", function(object, digits = 10, pre = TRUE) {
  if (!identical(pre, TRUE)) stop("TradeFit represents a baseline. Use simulate() first.")
  getParms(.arm_fit_model(object), digits = digits)
})
#' @export
setMethod("calcDiagnostics", "TradeFit", function(object, ...) {
  calcDiagnostics(.arm_fit_model(object), ...)
})
#' @export
setMethod("calcSlopes", "TradeFit", function(object, ...) {
  object@model <- calcSlopes(.arm_fit_model(object), ...)
  object
})

# Vary a single buyer price with rival prices fixed. Inverse supply is
# expressed on the same duty-inclusive basis. A vertical segment at a
# quantity ceiling includes any scarcity rent.
.arm_curves <- function(x, pre, scale, stage) {
  z <- .arm_state(x, pre)
  ref <- x@reference
  limit <- .arm_limit(x, z)
  s <- x@substitution
  active <- which(z$active)
  b <- log(z$price[active] / ref$price[active])
  w <- ref$weight[active] * z$quality[active]
  h <- .arm_index(w, b, s)
  lapply(seq_along(active), function(j) {
    i <- active[j]
    p <- z$price[i]
    q <- z$quantity[i]
    e <- x@supplyElasticity[i]
    mc <- z$cost[i] * (q/ref$quantity[i])^(1/e) / (1-z$tariff[i])
    # Sample on both sides of the equilibrium, including the point itself.
    rel <- seq(-1, 1, length.out = 101)
    price <- p * (1 + scale*rel)
    demand <- vapply(log(price/p), function(change) {
      trial <- b
      trial[j] <- b[j] + change
      q * exp((s+x@demandElasticity)*(.arm_index(w, trial, s)-h) - s*change)
    }, numeric(1))
    # For steep supply, vary price directly to avoid raising a
    # near-unit quantity ratio to an arbitrarily high power.
    span <- 1 + scale*rel
    supply <- pmin(q * span^min(e, 1), limit[i])
    cost <- if (e <= 1) mc * pmin(span, (limit[i]/q)^(1/e)) else mc * (supply/q)^(1/e)
    if (limit[i] <= max(supply)) {
      supply <- c(supply, limit[i])
      cost <- c(cost, max(cost, price))
    }
    data.frame(source = x@labels[i], stage = stage,
      curve = rep(c("Demand", "Supply", "Equilibrium"), c(length(price), length(cost), 1L)),
      quantity = c(demand, supply, q), price = c(price, cost, p))
  })
}

utils::globalVariables(".data")
.arm_plot <- function(x, scale, baseline) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Install ggplot2 to plot an Armington market")
  if (!.arm_scalar(scale) || scale <= 0 || scale >= 1)
    stop("scale must be a fraction strictly between zero and one")
  series <- .arm_curves(x, TRUE, scale, if (baseline) "Baseline" else "Before")
  if (!baseline) series <- c(series, .arm_curves(x, FALSE, scale, "After"))
  df <- do.call(rbind, series)
  df$source <- factor(df$source, levels = x@labels)
  df$stage <- factor(df$stage, levels = unique(df$stage))
  point <- df$curve == "Equilibrium"
  ggplot2::ggplot(df[!point, ], ggplot2::aes(x = .data$quantity, y = .data$price,
                                             colour = .data$stage)) +
    ggplot2::geom_path(ggplot2::aes(linetype = .data$curve)) +
    ggplot2::geom_point(data = df[point, ], size = 2) +
    ggplot2::facet_wrap(~source, scales = "free") +
    ggplot2::labs(x = "Quantity", y = "Buyer price", colour = NULL, linetype = NULL) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}

#' @export
setMethod("plot", signature(x = "Armington", y = "missing"), function(x, scale = .1) {
  .arm_plot(x, scale, FALSE)
})

#' @export
setMethod("plot", signature(x = "TradeFit", y = "missing"), function(x, scale = .1) {
  .arm_plot(.arm_fit_model(x), scale, TRUE)
})
