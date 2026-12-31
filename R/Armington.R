# A reference schedule anchors each source, including later entrants.
# Pre and post states describe adjacent equilibria along a policy path.
#' @export
#' @rdname armington
setClass("Armington", slots = c(
  labels = "character", substitution = "numeric", supplyElasticity = "numeric",
  demandElasticity = "numeric", expenditure = "numeric",
  reference = "list", pre = "list", post = "list"
))

#' @export
#' @rdname armington
armington <- function(prices, quantities = NULL, substitution = NULL,
                      supplyElasticity = NULL, demandElasticity = -1,
                      tariffPre = NULL, labels = NULL, owner = NULL,
                      shares = NULL, insideSize = NULL, grossMargins = NULL,
                      margins = NULL, calibration = NULL, gamma = NULL,
                      ownerPre = NULL) {
  calibrate("ces", "armington", prices = prices, quantities = quantities,
            substitution = substitution, supplyElasticity = supplyElasticity,
            demandElasticity = demandElasticity, tariffPre = tariffPre,
            labels = labels, owner = owner, shares = shares, insideSize = insideSize,
            grossMargins = grossMargins, margins = margins, calibration = calibration,
            gamma = gamma, ownerPre = ownerPre)
}

.arm_vector <- function(x, labels, field, infinite = FALSE, missing_ok = FALSE) {
  if (!is.numeric(x) || !is.null(dim(x)) || length(x) != length(labels) ||
      any(is.nan(x)) || (!missing_ok && anyNA(x)) || (!infinite && any(is.infinite(x))))
    stop(field, " must be a numeric vector with one value per source")
  if (!is.null(names(x))) {
    if (!setequal(names(x), labels)) stop(field, " names must match source labels")
    x <- x[labels]
  }
  stats::setNames(as.numeric(x), labels)
}

.arm_scalar <- function(x) {
  is.numeric(x) && is.null(dim(x)) && length(x) == 1L && is.finite(x)
}

.arm_labels <- function(prices, labels, purchases) {
  n <- length(prices)
  if (is.null(labels)) labels <- names(prices) %||% names(purchases) %||% paste0("Source", seq_len(n))
  if (!is.character(labels) || !is.null(dim(labels)) || n < 2L ||
      length(labels) != n || anyNA(labels) || any(!nzchar(trimws(labels))) ||
      anyDuplicated(labels)) stop("Supply at least two sources with unique, nonempty labels (check vector names)")
  unname(labels)
}

.arm_calibrate <- function(prices, quantities = NULL, substitution = NULL,
                           supplyElasticity = NULL, demandElasticity = -1,
                           tariffPre = NULL, labels = NULL, owner = NULL,
                           shares = NULL, insideSize = NULL, grossMargins = NULL,
                           margins = NULL, calibration = NULL, gamma = NULL,
                           ownerPre = NULL) {
  if (!is.null(owner) && !is.null(ownerPre)) stop("Use either owner or ownerPre")
  owner <- owner %||% ownerPre
  if (!is.null(substitution) && !is.null(gamma)) stop("Use either substitution or gamma")
  substitution <- substitution %||% gamma
  n <- length(prices)
  labels <- .arm_labels(prices, labels, quantities %||% shares)
  p <- .arm_vector(prices, labels, "prices")
  if (any(p <= 0)) stop("prices must be positive")
  if (is.null(quantities) == is.null(shares))
    stop("Supply either quantities or expenditure shares with insideSize")
  if (!is.null(shares)) {
    w <- .arm_vector(shares, labels, "shares")
    if (any(w <= 0) || abs(sum(w) - 1) > 1e-10)
      stop("Armington expenditure shares must be positive and sum to one")
    if (!.arm_scalar(insideSize) || insideSize <= 0)
      stop("Supply positive insideSize (total buyer expenditure) with shares")
    quantities <- insideSize * (w / sum(w)) / p
  } else if (!is.null(insideSize)) {
    stop("Use insideSize with shares, not quantities")
  }
  q <- .arm_vector(quantities, labels, "quantities")
  if (any(q <= 0 | p * q <= 0) || !is.finite(sum(p * q)))
    stop("prices and quantities must be positive with finite, positive expenditures")
  if (!.arm_scalar(demandElasticity) || demandElasticity > 0)
    stop("demandElasticity must be a finite, nonpositive number")
  tau <- .trade_game_normalize_tariff(tariffPre, n, labels)
  cost <- p * (1 - tau)
  if (any(!is.finite(cost) | cost <= 0)) stop("Invalid producer prices")
  firms <- .trade_game_normalize_owner(owner, labels, labels, rep(TRUE, n))
  calibration_data <- list(cost = cost, tariff = tau)
  if (!is.null(margins) || !is.null(calibration)) {
    if (!is.null(substitution) || demandElasticity != -1)
      stop("Auxiliary CES calibration requires fixed spending and no supplied gamma")
    if (!is.null(grossMargins))
      stop("Auxiliary pricing requires independent supplyElasticity, not competitive grossMargins")
    aux <- .arm_auxiliary(calibration, p, q, margins, owner, firms, tau)
    substitution <- aux$gamma
    calibration_data$auxiliary <- aux
  }
  if (!.arm_scalar(substitution) || substitution <= 0)
    stop("Supply a positive finite substitution (gamma) or an explicit auxiliary calibration")
  e <- .arm_supply(supplyElasticity, grossMargins, labels)
  if (!is.null(grossMargins))
    calibration_data$grossMargins <- .arm_vector(grossMargins, labels, "grossMargins", missing_ok = TRUE)
  ref <- list(price = p, quantity = q, weight = p * q / sum(p * q),
              calibration = calibration_data)
  state <- list(price = p, quantity = q, tariff = tau, cost = cost,
                owner = firms, quality = rep(1, n), active = rep(TRUE, n),
                quota = rep(Inf, n), capacity = rep(Inf, n))
  new("Armington", labels = labels, substitution = unname(substitution),
      supplyElasticity = e, demandElasticity = unname(demandElasticity),
      expenditure = sum(p * q), reference = ref, pre = state, post = state)
}

# Relative CES index. Do not renormalize weights after entry or exit:
# that would erase the change in the set of varieties.
.arm_index <- function(w, b, s) {
  a <- 1 - s
  if (a == 0) return(sum(w * b))
  if (abs(a) < 1e-5 && max(abs(a * b)) < .5) {
    # Avoid magnifying roundoff in calibrated weights by 1/(1-s).
    mass <- sum(w)
    log_mass <- if (abs(mass - 1) < 4 * .Machine$double.eps) 0 else log(mass)
    return((log_mass + log1p(sum(w * expm1(a * b)) / mass)) / a)
  }
  z <- log(w) + a * b
  (max(z) + log(sum(exp(z - max(z))))) / a
}

.arm_state_index <- function(x, state) {
  i <- state$active
  .arm_index(x@reference$weight[i] * state$quality[i],
             log(state$price[i] / x@reference$price[i]), x@substitution)
}

.arm_limit <- function(x, state) pmin(state$quota * x@reference$quantity, state$capacity)

.arm_solve <- function(x) {
  state <- x@post
  i <- state$active
  r <- x@reference
  s <- x@substitution
  d <- x@demandElasticity
  e <- x@supplyElasticity[i]
  g <- log(state$cost[i] / r$price[i]) - log1p(-state$tariff[i])
  quality <- log(state$quality[i])
  w <- r$weight[i] * state$quality[i]
  limit <- log(.arm_limit(x, state)[i] / r$quantity[i])
  # At fixed aggregate demand a tight system of caps can make the
  # target infeasible or leave the price level unidentified.
  if (d == 0 && (all(is.finite(limit)) || (s < 1 && any(is.finite(limit)))) &&
      .arm_index(w, (quality - limit) / s, s) >= -1e-13)
    stop("Source limits cannot uniquely clear fixed aggregate demand")
  # At a trial log index h, clear each source. A binding quota raises
  # the buyer price enough to ration demand to the licensed quantity.
  buyer <- function(h) {
    a <- quality + (s + d) * h
    free <- g + (a - s * g) / (e + s)
    pmax(free, (a - limit) / s)
  }
  gap <- function(h) .arm_index(w, buyer(h), s) - h
  # Each log buyer price has slope <= 1. The CES index is increasing
  # in each price and homogeneous of degree one, so gap is decreasing.
  h <- if (abs(gap(0)) < 1e-14) 0 else
    stats::uniroot(gap, c(-1, 1), extendInt = "downX", tol = 1e-13,
                   check.conv = TRUE)$root
  b <- buyer(h)
  state$price[i] <- r$price[i] * exp(b)
  state$quantity[i] <- r$quantity[i] * exp(quality + (s + d) * h - s * b)
  state$price[!i] <- NA_real_
  state$quantity[!i] <- 0
  levels <- c(state$price[i], state$quantity[i],
              state$price[i] * (1 - state$tariff[i]), sum(state$price[i] * state$quantity[i]))
  if (any(!is.finite(levels) | levels <= 0) || abs(gap(h)) > 1e-9)
    stop("Armington equilibrium is outside the supported numerical range")
  x@post <- state
  x
}

.arm_enter <- function(x, entrant) {
  label <- entrant@label
  extra <- entrant@extras
  if (label %in% x@labels || !nzchar(trimws(label))) stop("Duplicate or empty entrant label")
  if (length(extra) && (is.null(names(extra)) || anyDuplicated(names(extra)) ||
      !all(names(extra) %in% c("supplyElasticity", "tariff"))))
    stop("Armington entrants accept supplyElasticity and tariff extras only")
  e <- extra[["supplyElasticity"]]
  if (!is.numeric(e) || length(e) != 1L || is.na(e) || e <= 0)
    stop("Entry requires positive supplyElasticity or Inf")
  tau <- .trade_game_entrant_tariff(extra[["tariff"]] %||% 0)
  # meanval is the entrant's spending weight relative to the original
  # market at the reference buyer price. It need not be a market share.
  w <- entrant@meanval
  cost <- entrant@cost
  if (!.arm_scalar(w) || !.arm_scalar(cost) || w <= 0 || cost <= 0)
    stop("Entry requires positive meanval and cost")
  # Anchor the schedule at zero duty, regardless of how a duty is assigned.
  p <- cost
  q <- x@expenditure * w / p
  if (!is.finite(p) || !is.finite(q) || p <= 0 || q <= 0) stop("Invalid entrant scale")
  x@labels <- c(x@labels, label)
  append_value <- function(old, value) stats::setNames(c(old, value), x@labels)
  x@supplyElasticity <- append_value(x@supplyElasticity, e)
  r <- x@reference
  x@reference$price <- append_value(r$price, p)
  x@reference$quantity <- append_value(r$quantity, q)
  x@reference$weight <- append_value(r$weight, w)
  for (stage in c("pre", "post")) {
    z <- slot(x, stage)
    z$price <- append_value(z$price, NA_real_)
    z$quantity <- append_value(z$quantity, 0)
    z$tariff <- append_value(z$tariff, if (stage == "pre") 0 else tau)
    z$cost <- append_value(z$cost, cost)
    z$owner <- .trade_game_entry_owners(z$owner, list(entrant))
    z$quality <- c(z$quality, 1)
    z$active <- c(z$active, stage == "post")
    z$quota <- c(z$quota, Inf)
    z$capacity <- c(z$capacity, Inf)
    slot(x, stage) <- z
  }
  x
}

.arm_step <- function(x, changes) {
  fields <- names(changes)
  if (x@substitution <= 1 && any(fields %in% c("quality", "exit", "entry")))
    stop("Variety and quality changes require substitution above one")
  x@pre <- x@post
  for (entrant in changes$entry) x <- .arm_enter(x, entrant)
  z <- x@post
  ids <- x@labels
  n <- length(ids)
  z$owner <- .trade_game_normalize_owner(changes$ownership, z$owner, ids, z$active)
  if (!is.null(changes$tariff))
    z$tariff <- .trade_game_normalize_tariff(changes$tariff, n, ids, "tariffPost")
  if (!is.null(changes$quota))
    z$quota <- .arm_vector(.normalize_quota(changes$quota, n, "quota"), ids, "quota", TRUE)
  if (!is.null(changes$capacity))
    z$capacity <- .arm_vector(changes$capacity, ids, "capacity", TRUE)
  if (any(z$quota <= 0 | z$capacity <= 0)) stop("Use exit to remove a source with a zero limit")
  if (any(c(names(changes$costs), names(changes$quality)) %in% ids[!z$active]))
    stop("Cannot change an inactive source")
  z$cost <- z$cost * (1 + .trade_game_normalize_delta(changes$costs, n, ids))
  z$quality <- z$quality * (1 + .trade_game_normalize_delta(changes$quality, n, ids))
  if (any(!is.finite(z$cost) | z$cost <= 0 | !is.finite(z$quality) | z$quality <= 0))
    stop("Invalid cost or quality change")
  exit <- changes$exit
  if (!is.null(dim(exit))) stop("exit must be a vector")
  if (is.logical(exit) && !is.null(names(exit))) {
    if (length(exit) != n || !setequal(names(exit), ids))
      stop("A named exit mask must cover all source labels")
    exit <- exit[ids]
  }
  keep <- .counterfactual_subset(exit, n, ids)
  if (anyNA(keep)) stop("exit must identify active sources")
  z$active <- z$active & keep
  if (!any(z$active)) stop("At least one source must remain active")
  x@post <- z
  if (!length(setdiff(fields, "ownership"))) return(x)
  .arm_solve(x)
}

.arm_state <- function(x, pre) if (pre) x@pre else x@post

#' @export
setMethod("calcPrices", "Armington", function(object, pre = TRUE, producer = FALSE) {
  z <- .arm_state(object, pre)
  if (producer) z$price * (1 - z$tariff) else z$price
})
#' @export
setMethod("calcQuantities", "Armington", function(object, pre = TRUE, market = FALSE) {
  q <- .arm_state(object, pre)$quantity
  if (market) sum(q) else q
})
#' @export
setMethod("calcRevenues", "Armington", function(object, pre = TRUE, market = FALSE) {
  values <- stats::setNames(.arm_accounts(object, pre)$gross_revenue, object@labels)
  if (market) sum(values) else values
})
#' @export
setMethod("calcShares", "Armington", function(object, pre = TRUE, revenue = TRUE) {
  values <- if (revenue) calcRevenues(object, pre) else calcQuantities(object, pre)
  values / sum(values)
})
#' @export
setMethod("calcMC", "Armington", function(object, pre = TRUE) {
  z <- .arm_state(object, pre)
  mc <- z$cost * (z$quantity / object@reference$quantity)^(1 / object@supplyElasticity)
  mc[!z$active] <- NA_real_
  mc
})
#' @export
setMethod("calcMargins", "Armington", function(object, pre = TRUE, level = FALSE) {
  p <- calcPrices(object, pre, producer = TRUE)
  gap <- p - calcMC(object, pre)
  if (level) gap else gap / p
})
#' @export
setMethod("elast", "Armington", function(object, pre = TRUE, market = FALSE) {
  if (market) return(object@demandElasticity)
  w <- calcShares(object, pre)
  s <- object@substitution
  a <- matrix((s + object@demandElasticity) * w, length(w), length(w), byrow = TRUE,
              dimnames = list(names(w), names(w)))
  diag(a) <- diag(a) - s
  a[w == 0, ] <- a[, w == 0] <- NA_real_
  a
})
#' @export
setMethod("diversion", "Armington", function(object, pre = TRUE, revenue = FALSE) {
  a <- elast(object, pre)
  # Value diverted units at prevailing prices, as in antitrust CES.
  shares <- calcShares(object, pre, revenue)
  result <- -t(a) * tcrossprod(1 / shares, shares) / diag(a)
  result[!is.finite(result)] <- NA_real_
  result
})
#' @export
setMethod("calcProducerSurplus", "Armington", function(object, pre = TRUE) {
  # Integral of inverse supply. Free licenses leave quota rents with sellers.
  z <- .arm_state(object, pre)
  unit <- calcPrices(object, pre, producer = TRUE) -
    calcMC(object, pre) / (1 + 1 / object@supplyElasticity)
  unit[!z$active] <- 0
  unit * z$quantity
})
#' @export
setMethod("calcPriceDelta", "Armington",
  function(object, levels = FALSE, market = FALSE, party = FALSE,
           isMax = FALSE, index = c("paasche", "laspeyres"), ...) {
    if (isMax || ...length()) stop("Unsupported Armington price option")
    p <- object@pre$price
    change <- object@post$price - p
    if (!market && !party) return(if (levels) change else change / p)
    q <- calcQuantities(object, pre = match.arg(index) == "laspeyres")
    active <- object@pre$active & object@post$active
    if (party) {
      before <- object@pre$owner
      after <- object@post$owner
      active <- active & rowSums(outer(before, before, "==") != outer(after, after, "==")) > 0
    }
    if (!any(active)) return(NA_real_)
    sum(q[active] * change[active]) /
      (if (levels) sum(q[active]) else sum(q[active] * p[active]))
  })

.arm_compensation <- function(x, from, to) {
  a <- 1 + x@demandElasticity
  x@expenditure * exp(a * from) * (if (a == 0) to - from else expm1(a * (to - from)) / a)
}

#' @export
setMethod("CV", "Armington", function(object) {
  .arm_compensation(object, .arm_state_index(object, object@pre),
                    .arm_state_index(object, object@post))
})

.arm_accounts <- function(x, pre) {
  z <- .arm_state(x, pre)
  receipts <- .tariff_receipts(z$price, z$quantity, z$tariff)
  data.frame(product = x@labels, firm = z$owner, active = z$active, price = z$price,
             producer_price = calcPrices(x, pre, TRUE), q = z$quantity, tau = z$tariff,
             gross_revenue = receipts$gross_revenue, net_revenue = receipts$net_revenue,
             physical_cost = calcMC(x, pre), effective_cost = calcMC(x, pre) / (1 - z$tariff),
             physical_unit_profit = calcMargins(x, pre, level = TRUE),
             effective_unit_markup = calcMargins(x, pre, level = TRUE) / (1 - z$tariff),
             net_margin = calcMargins(x, pre),
             producer_profit = calcProducerSurplus(x, pre),
             government_revenue = receipts$government_revenue, row.names = x@labels)
}

#' @export
setMethod("comparison_data", "Armington", function(object, request) {
  state <- function(pre) {
    a <- .arm_accounts(object, pre)
    antitrust::comparison_state(a$product, a$price, a$q, a$producer_profit,
                               a$government_revenue, active = a$active, margin = a$net_margin)
  }
  list(pre = state(TRUE), post = state(FALSE), welfare = -CV(object),
       initial_welfare = -.arm_compensation(object, 0, .arm_state_index(object, object@post)))
})

#' @export
setMethod("summary", "Armington", function(object, ...) {
  data.frame(source = object@labels, ownerPre = object@pre$owner, ownerPost = object@post$owner,
             buyerPre = object@pre$price, buyerPost = object@post$price,
             sellerPre = calcPrices(object, TRUE, TRUE), sellerPost = calcPrices(object, FALSE, TRUE),
             quantityPre = object@pre$quantity, quantityPost = object@post$quantity,
             row.names = NULL)
})
#' @export
setMethod("show", "Armington", function(object) print(summary(object), row.names = FALSE))

#' @export
setMethod("checkEquilibrium", "Armington",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    match.arg(level)
    if (!.arm_scalar(tolerance) || tolerance <= 0) stop("Invalid tolerance")
    check <- function(pre) {
      z <- .arm_state(object, pre)
      i <- z$active
      b <- log(z$price[i] / object@reference$price[i])
      q <- log(z$quantity[i] / object@reference$quantity[i])
      h <- .arm_state_index(object, z)
      s <- object@substitution
      demand <- log(z$quality[i]) + (s + object@demandElasticity) * h - s * b
      # Either supply clears at marginal cost or the source is constrained
      # and the seller receives a nonnegative scarcity rent.
      rent <- log(calcPrices(object, pre, TRUE)[i] / calcMC(object, pre)[i])
      slack <- log(.arm_limit(object, z)[i] / z$quantity[i])
      value <- abs(z$quantity)
      value[i] <- pmax(abs(q - demand), abs(pmin(rent, slack)))
      data.frame(stage = if (pre) "pre" else "post", check = "market_clearing",
                 product = object@labels, value = value, tolerance = tolerance,
                 status = ifelse(is.finite(value) & value <= tolerance, "pass", "fail"),
                 message = "", row.names = NULL)
    }
    rbind(check(TRUE), check(FALSE))
  })

#' @export
setMethod("checkEquilibrium", "TradeFit",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    if (is(object@model, "TariffAIDS"))
      return(.tariff_aids_check(object@model, TRUE, level, tolerance))
    if (!is(object@model, "Armington") && !is(object@model, "TariffLogitALM") &&
        !is(object@model, "TariffCESALM")) return(callNextMethod())
    rows <- checkEquilibrium(object@model, level, tolerance)
    rows[rows$stage == "pre", , drop = FALSE]
  })
