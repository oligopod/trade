# A source's producer surplus share is 1/(1+e) only under the competitive
# interpretation of the entire unconstrained inverse supply schedule.
.arm_supply <- function(supplyElasticity, grossMargins, labels) {
  e <- supplyElasticity %||% rep(NA_real_, length(labels))
  if (is.numeric(e) && length(e) == 1L && is.null(dim(e)) && is.null(names(e)))
    e <- rep(e, length(labels))
  e <- .arm_vector(e, labels, "supplyElasticity", infinite = TRUE, missing_ok = TRUE)
  if (any(e <= 0, na.rm = TRUE)) stop("supplyElasticity must be positive or Inf")
  if (!is.null(grossMargins)) {
    g <- .arm_vector(grossMargins, labels, "grossMargins", missing_ok = TRUE)
    if (any(g < 0 | g >= 1, na.rm = TRUE))
      stop("Producer grossMargins must be in [0, 1)")
    if (any(!is.na(g) & !is.na(e)))
      stop("Supply only one of grossMargins and supplyElasticity per source")
    observed <- !is.na(g)
    e[observed] <- (1 - g[observed]) / g[observed]
    e[observed & g == 0] <- Inf
    if (any(is.infinite(e[observed]) & g[observed] > 0))
      stop("Implied supplyElasticity is outside the supported numerical range")
  }
  if (anyNA(e)) stop("Provide supplyElasticity or grossMargins for every source")
  e
}

# Margins over marginal cost identify demand only under an explicit
# auxiliary pricing assumption. Preserve the auxiliary fit errors separately.
.arm_auxiliary <- function(conduct, p, q, margins, owner, firms, tau) {
  if (!identical(conduct, "bertrand") && !identical(conduct, "moncom"))
    stop("For margins, choose calibration = 'moncom' or 'bertrand' explicitly")
  if (conduct == "bertrand" && (length(owner) != length(p) || length(unique(firms)) < 2L))
    stop("Bertrand calibration requires complete ownership with at least two independent owners")
  m <- .arm_vector(margins, names(p), "margins", missing_ok = TRUE)
  if (all(is.na(m)) || any(m <= 0 | m >= 1, na.rm = TRUE))
    stop("Supply at least one observed marginal-cost margin, strictly between zero and one")
  spending <- sum(p * q)
  w <- p * q / spending
  # A one-ulp excess would fail the parent class's shareInside <= 1 check.
  if (sum(w) != 1) {
    j <- which.max(w)
    w[j] <- 1 - sum(w[-j])
  }
  source <- antitrust::calibrate("ces", conduct, prices = p,
    shares = w, margins = m, ownerPre = firms, labels = names(p),
    insideSize = spending, revenueRetentionPre = unname(1 - tau))
  gamma <- stats::coef(source)$gamma
  if (!.arm_scalar(gamma) || gamma <= 1 ||
      !isTRUE(all.equal(as.numeric(calcQuantities(source)), unname(q), tolerance = 1e-6)) ||
      !isTRUE(all(calcMC(source) > 0)))
    stop("Auxiliary CES fit requires gamma > 1, positive costs and the observed purchases")
  list(conduct = conduct, gamma = unname(gamma), observed = m,
       fitted = stats::setNames(as.numeric(calcMargins(source)), names(p)))
}

.arm_check_fields <- function(x, allowed, what) {
  if (!is.list(x) || (length(x) && (is.null(names(x)) || anyDuplicated(names(x)) ||
      any(!names(x) %in% allowed))))
    stop("Use the named ", what, " documented in ?armington")
}

# For supplied CES primitives expenditure shares are proportional to
# meanval * p^(1-gamma). Use log ratios just as in the reverse conversion.
.arm_specification <- function(prices, parameters, arguments) {
  .arm_check_fields(parameters, c("gamma", "substitution", "meanval", "alpha", "supplyElasticity",
                                  "demandElasticity"), "parameters")
  .arm_check_fields(arguments, c("labels", "owner", "ownerPre", "insideSize",
    "tariffPre", "supplyElasticity", "demandElasticity", "quantities", "shares",
    "baseline"), "specification inputs")
  if (!is.null(arguments$baseline) && !identical(arguments$baseline, "observed"))
    stop("Armington anchors supply at baseline = 'observed'")
  arguments$baseline <- NULL
  if (!is.null(parameters$alpha) && (!.arm_scalar(parameters$alpha) || parameters$alpha != 0))
    stop("Armington has no outside good. Omit alpha or set it to zero")
  gamma <- parameters$gamma %||% parameters$substitution
  if (!.arm_scalar(gamma) || gamma <= 0) stop("Supply a positive finite gamma")
  if (!is.null(parameters$substitution) &&
      (!.arm_scalar(parameters$substitution) || gamma != parameters$substitution))
    stop("Conflicting gamma and substitution")
  for (field in c("supplyElasticity", "demandElasticity")) {
    if (!is.null(parameters[[field]])) {
      if (!is.null(arguments[[field]])) stop("Supply ", field, " only once")
      arguments[[field]] <- parameters[[field]]
    }
  }
  if (!is.null(parameters$meanval)) {
    if (!is.null(arguments$shares) || !is.null(arguments$quantities))
      stop("Supply meanval or observed purchases, not both")
    labels <- .arm_labels(prices, arguments$labels, parameters$meanval)
    p <- .arm_vector(prices, labels, "prices")
    v <- .arm_vector(parameters$meanval, labels, "meanval")
    if (any(p <= 0 | v <= 0)) stop("prices and meanval must be positive")
    logw <- log(v) + (1 - gamma) * log(p)
    w <- exp(logw - max(logw))
    arguments$shares <- w / sum(w)
    arguments$insideSize <- arguments$insideSize %||% 1
    arguments$labels <- labels
  }
  c(list(prices = prices, gamma = gamma), arguments)
}

.arm_fit <- function(spec, inputs, calibration_args = NULL, specification_args = NULL) {
  .arm_check_fields(inputs, names(formals(.arm_calibrate)), "inputs")
  captured <- .trade_capture_conditions(do.call(.arm_calibrate, inputs))
  model <- captured$value
  route <- if (is.null(calibration_args)) "specify" else "calibrate"
  fit <- .trade_fit(spec, model, inputs, captured, route,
                    calibration_args, specification_args)
  fit@parameters <- list(substitution = model@substitution, gamma = model@substitution,
                         supplyElasticity = model@supplyElasticity,
                         demandElasticity = model@demandElasticity)
  fit@diagnostics$auxiliary <- model@reference$calibration$auxiliary
  fit
}
