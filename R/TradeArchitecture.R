#' A calibrated trade model
#'
#' `TradeFit` is a small wrapper around the existing trade S4 model object.
#' The wrapped object remains the implementation of the economic model; the
#' wrapper marks its calibrated baseline before a particular policy scenario.
#'
#' A calibrated or specified TradeFit exposes baseline prices, shares,
#' quantities, revenues, costs, margins and producer surplus through the
#' corresponding antitrust methods supported by its economic model. Use
#' simulate() for the post-policy state. Promoted TariffGameFit results
#' retain their own pre- and post-policy accounts.
#' [armington()] combines CES demand with constant-elasticity supply
#' schedules. Market clearing determines prices and quantities. Producer
#' surplus additionally assumes that inverse supply measures marginal cost.
#'
#' @aliases calcPrices,TradeFit-method calcMargins,TradeFit-method calcMC,TradeFit-method calcShares,TradeFit-method calcQuantities,TradeFit-method calcRevenues,TradeFit-method calcProducerSurplus,TradeFit-method
#' @importClassesFrom antitrust StructuralFit
#' @importFrom antitrust simulate
#' @importFrom antitrust simulate_steps
#' @importFrom antitrust respecify
#' @importFrom antitrust validate_counterfactual
#' @name trade-architecture
NULL

#' @rdname trade-architecture
#' @export
setClass(
  "TradeFit",
  contains = "StructuralFit"
)

.trade_has_slot <- function(object, name) name %in% methods::slotNames(object)

.trade_slot <- function(object, name, default = NULL) {
  if (.trade_has_slot(object, name)) methods::slot(object, name) else default
}

.trade_n_products <- function(arguments, spec) {
  uses_shares <- spec$conduct == "bargaining" ||
      (spec$conduct == "cournot" && spec$demand == "logit")
  candidates <- c(if (uses_shares) "shares", "quantities", "prices")
  for (name in candidates) {
    if (!is.null(arguments[[name]])) {
      value <- arguments[[name]]
      if (is.matrix(value) && name == "quantities") return(ncol(value))
      return(length(value))
    }
  }
  NULL
}

.trade_policy_arguments <- c(
  "tariffPost", "quotaPost", "ownerPost", "mcDelta", "subset",
  "capacitiesPost", "productsPost", "mcfunPost", "vcfunPost",
  "bargpowerPost"
)

.trade_reject_post_arguments <- function(arguments) {
  supplied <- intersect(names(arguments), .trade_policy_arguments)
  if (length(supplied)) {
    stop(
      "post-policy argument(s) ", paste(supplied, collapse = ", "),
      " belong in simulate(), not calibrate() or specify()"
    )
  }
}

.trade_policy_pre <- function(arguments, policy, n) {
  if (policy == "tariff") {
    if (is.null(arguments$tariffPre)) rep(0, n) else arguments$tariffPre
  } else {
    if (is.null(arguments$quotaPre)) rep(Inf, n) else arguments$quotaPre
  }
}

.trade_baseline_arguments <- function(arguments, spec) {
  n <- .trade_n_products(arguments, spec)
  if (is.null(n)) {
    stop("calibration requires prices, shares, or quantities")
  }
  if (!is.null(arguments$prices)) .trade_check_price_length(arguments$prices, n)

  pre <- .trade_policy_pre(arguments, spec$policy, n)
  if (spec$policy == "tariff" && spec$conduct == "cournot" &&
      spec$demand != "logit" && is.null(arguments$tariffPre)) {
    quantities <- arguments$quantities
    pre <- matrix(0, nrow = nrow(quantities), ncol = ncol(quantities))
  }
  if (!is.null(arguments$labels)) {
    pre <- if (is.list(arguments$labels)) .trade_plant_matrix(pre, arguments$labels, spec$policy) else
      .trade_named_vector(pre, arguments$labels, spec$policy)
  }
  if (spec$policy == "tariff") {
    arguments$tariffPre <- pre
    arguments$tariffPost <- pre
  } else {
    arguments$quotaPre <- pre
    arguments$quotaPost <- pre
  }
  arguments
}

.trade_legacy_function <- function(name) {
  get(name, envir = parent.env(environment()), inherits = FALSE)
}

.trade_capture_conditions <- function(expr) {
  warnings <- character()
  messages <- character()
  value <- withCallingHandlers(
    expr,
    warning = function(condition) {
      warnings <<- c(warnings, conditionMessage(condition))
    },
    message = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
    }
  )
  list(value = value, warnings = warnings, messages = messages)
}

.trade_parameters <- function(model) {
  result <- list()
  for (name in c("slopes", "intercepts", "bargpowerPre")) {
    if (.trade_has_slot(model, name)) result[[name]] <- methods::slot(model, name)
  }
  result
}

.trade_fit <- function(spec, model, arguments, conditions, route,
                       calibration_args = NULL, specification_args = NULL) {
  observed <- arguments
  observed$tariffPost <- NULL
  observed$quotaPost <- NULL
  observed$ownerPost <- NULL
  observed$mcDelta <- NULL
  observed$subset <- NULL
  observed$capacitiesPost <- NULL
  observed$productsPost <- NULL
  observed$mcfunPost <- NULL
  observed$vcfunPost <- NULL
  observed$bargpowerPost <- NULL

  fit <- new(
    "TradeFit",
    spec = spec,
    model = model,
    parameters = .trade_parameters(model),
    observed = observed,
    diagnostics = list(
      route = route,
      legacy_class = class(model)[1],
      calibration_args = calibration_args,
      specification_args = specification_args,
      warnings = conditions$warnings,
      messages = conditions$messages
    )
  )
  fit@diagnostics$cournot_calibration <- attr(model, "cournot_calibration", exact = TRUE)
  fit
}

.trade_calibrate_arguments <- function(spec, arguments) {
  arguments <- .trade_baseline_arguments(arguments, spec)

  if (spec$conduct == "cournot" && spec$demand == "logit") {
    # logit_cournot_tariff is the one legacy calibrator whose demand system is
    # implicit in the function name rather than a formal argument.
    if (spec$variant != "alm") arguments$calibration <- "diversion"
  } else if (spec$conduct == "cournot") {
    n <- .trade_n_products(arguments, spec)
    arguments$demand <- rep(if (spec$demand == "loglin") "log" else "linear", n)
  } else {
    arguments$demand <- spec$demand
  }

  if (spec$variant == "alm" && spec$conduct == "cournot") {
    arguments$calibration <- "alm"
  }
  arguments
}

#' Calibrate a trade model from observed market data
#'
#' `calibrate()` dispatches to a complete registered legacy trade constructor.
#' It creates a baseline object with the pre-policy state in both policy
#' slots; post-policy changes are applied by [simulate()].
#'
#' @param demand A demand-system name or a `trade_model_spec` object.
#' @param conduct A conduct name when `demand` is not a specification object.
#' @param variant An implemented model variant.
#' @param policy The baseline policy family, currently `"tariff"` or
#'   `"quota"`.
#' @param ... Baseline inputs accepted by the selected legacy constructor.
#' @return A `TradeFit` object.
#' @rdname trade-architecture
#' @export
calibrate <- function(demand, conduct = NULL, variant = "standard",
                      policy = "tariff", ...) {
  if (inherits(demand, "trade_model_spec")) {
    if (!is.null(conduct)) stop("'conduct' must be omitted when using a model specification")
    spec <- demand
  } else {
    spec <- model_spec(demand, conduct, variant = variant, policy = policy)
  }

  entry <- .trade_registry_entry(spec)
  if (!isTRUE(entry$calibrate)) {
    stop("calibrate() is not supported for trade model '", spec$id, "'")
  }

  arguments <- list(...)
  calibration_args <- c(
    list(demand = spec$demand, conduct = spec$conduct,
         variant = spec$variant, policy = spec$policy),
    arguments
  )
  .trade_reject_post_arguments(arguments)
  if (spec$conduct == "armington") {
    return(.arm_fit(spec, arguments, calibration_args = calibration_args))
  }
  if (identical(spec$demand, "blp")) {
    return(.trade_calibrate_blp(spec, arguments, calibration_args))
  }
  arguments <- .trade_calibrate_arguments(spec, arguments)
  calibrator <- .trade_legacy_function(entry$legacy_calibrator)
  captured <- .trade_capture_conditions(do.call(calibrator, arguments))

  .trade_fit(spec, captured$value, arguments, captured, route = "calibrate",
             calibration_args = calibration_args)
}

.trade_specify_arguments <- function(spec, prices, parameters, arguments) {
  if (!is.list(parameters) || is.null(names(parameters)) ||
      any(!nzchar(names(parameters)))) {
    stop("'parameters' must be a named list of structural parameters")
  }
  if (spec$policy != "tariff") {
    stop("specify() is not supported for policy '", spec$policy, "'")
  }

  n <- length(prices)
  pre <- if (is.null(arguments$tariffPre)) rep(0, n) else arguments$tariffPre
  if (!is.null(arguments$labels))
    pre <- .trade_named_vector(pre, arguments$labels, "tariffPre")
  arguments$prices <- prices
  arguments$demand <- spec$demand
  arguments$supply <- spec$conduct
  arguments$demand.param <- parameters
  arguments$tariffPre <- pre
  arguments$tariffPost <- pre
  arguments
}

#' Load a trade model from supplied structural parameters
#'
#' This route uses the legacy `sim()` parameterized construction path where it
#' exists. Optimizer starting values are not reinterpreted as supplied
#' structural parameters.
#'
#' @param demand A demand-system name or a `trade_model_spec` object.
#' @param conduct A conduct name when `demand` is not a specification object.
#' @param prices A length-kk vector of observed prices.
#' @param parameters A named list of supplied structural parameters.
#' @param variant An implemented model variant.
#' @param policy The policy family; supplied-parameter construction currently
#'   supports tariff paths only.
#' @param ... Additional baseline arguments accepted by `sim()`.
#' @return A `TradeFit` object.
#' @rdname trade-architecture
#' @export
specify <- function(demand, conduct = NULL, prices, parameters,
                    variant = "standard", policy = "tariff", ...) {
  if (inherits(demand, "trade_model_spec")) {
    if (!is.null(conduct)) stop("'conduct' must be omitted when using a model specification")
    spec <- demand
  } else {
    spec <- model_spec(demand, conduct, variant = variant, policy = policy)
  }

  entry <- .trade_registry_entry(spec)
  if (!isTRUE(entry$specify)) {
    stop("specify() is not supported for trade model '", spec$id, "'")
  }

  arguments <- list(...)
  specification_args <- c(
    list(demand = spec$demand, conduct = spec$conduct,
         variant = spec$variant, policy = spec$policy,
         prices = prices, parameters = parameters),
    arguments
  )
  .trade_reject_post_arguments(arguments)
  if (spec$conduct == "armington") {
    inputs <- .arm_specification(prices, parameters, arguments)
    return(.arm_fit(spec, inputs, specification_args = specification_args))
  }
  if (identical(spec$demand, "blp")) {
    return(.trade_specify_blp(spec, prices, parameters, arguments,
                              specification_args))
  }
  arguments <- .trade_specify_arguments(spec, prices, parameters, arguments)
  captured <- .trade_capture_conditions(do.call(.sim_legacy, arguments))

  .trade_fit(spec, captured$value, arguments, captured, route = "specify",
             specification_args = specification_args)
}

.trade_normalize_policy_vector <- function(value, n, name, quota = FALSE) {
  if (quota) .normalize_quota(value, n, name) else .normalize_tariff(value, n, name)
}

.trade_normalize_policy_matrix <- function(value, dims, name) {
  .normalize_tariff_matrix(value, dims, name)
}

.trade_raw_owner <- function(fit, model) {
  if (!is.null(fit@observed$owner)) return(fit@observed$owner)
  model@ownerPre
}

.trade_policy_owner <- function(fit, model) {
  .trade_raw_owner(fit, model)
}

.trade_uses_ownership_matrix <- function(model) {
  if (is(model, "TariffMonComLogit") || is(model, "TariffMonComCES")) return(FALSE)
  is(model, "TariffLogit") || is(model, "TariffCES") ||
    is(model, "TariffAIDS") || is(model, "TariffLogitCournotModels") ||
    is(model, "TariffBargainingLogit") || is(model, "TariffBargainingCES")
}

.trade_recalculate_tariff <- function(fit, tariffPost, subset, priceStart,
                                      bargpowerPost, isMax, arguments) {
  model <- fit@model
  n <- length(model@shares)
  if (is(model, "TariffAIDS") && is.null(priceStart)) priceStart <- rep(0, n)
  tariffPost <- .trade_normalize_policy_vector(tariffPost, n, "tariffPost")

  model@tariffPost <- tariffPost
  model@subset <- subset
  if (.trade_uses_ownership_matrix(model)) {
    owner <- .owner_to_matrix(.trade_policy_owner(fit, model), n,
                              "'owner' must be supplied as a length-k vector or k x k ownership matrix")
    model@ownerPost <- owner
  }
  model <- .set_tariff_retention(model)

  ## Upstream calcMC applies the retention ratio. mcDelta is a physical-cost
  ## shock, so a tariff-only policy must not add the wedge a second time.
  model@mcDelta <- rep(0, n)
  if (is(model, "TariffAIDS")) {
    if (!is.null(priceStart)) model@priceStart <- priceStart
    model@priceDelta <- do.call(
      calcPriceDelta,
      c(list(object = model, isMax = isMax, subset = subset), arguments)
    )
  }
  model@mcPost <- calcMC(model, pre = FALSE)
  if (!is.null(bargpowerPost) &&
      (is(model, "TariffBargainingLogit") || is(model, "TariffBargainingCES"))) {
    model@bargpowerPost <- bargpowerPost
  }
  if (!is.null(priceStart)) model@priceStart <- priceStart
  if (is(model, "Tariff2ndLogit")) {
    model@pricePost <- calcPrices(model, pre = FALSE)
  } else {
    price_arguments <- c(
      list(object = model, pre = FALSE, subset = subset, isMax = isMax),
      arguments
    )
    model@pricePost <- do.call(calcPrices, price_arguments)
  }
  model
}


.tariff_aids_check <- function(object, pre, level, tolerance) {
  match.arg(level, c("basic", "full"))
  if (!is.numeric(tolerance) || length(tolerance) != 1L ||
      !is.finite(tolerance) || tolerance <= 0) stop("Invalid tolerance")
  n <- length(object@shares)
  active <- if (pre) rep(TRUE, n) else object@subset
  owner <- if (pre) object@ownerPre else object@ownerPost
  keep <- 1 - (if (pre) object@tariffPre else object@tariffPost)
  delta <- if (pre) numeric(n) else object@priceDelta
  price <- if (pre) object@pricePre else object@pricePost
  cost <- if (pre) object@mcPre else object@mcPost
  observed <- is.finite(object@prices)
  s <- object@shares + drop(object@slopes %*% log1p(delta))
  margin <- calcMargins(object, pre)
  margin[observed] <- 1 - cost[observed] / price[observed]

  # Multiply each price derivative by own price and divide by market
  # spending. This form avoids dividing by a withdrawn good's zero share.
  derivative <- t(object@slopes) + tcrossprod(s) * (object@mktElast + 1) -
    diag(s, n, n)
  residual <- diag(owner) * s * keep + drop((owner * derivative) %*% (keep * margin))
  residual[!active] <- s[!active]
  row <- function(check, value, product = object@labels) {
    data.frame(stage = if (pre) "pre" else "post", check, product,
               value = abs(value), tolerance,
               status = ifelse(is.finite(value) & abs(value) <= tolerance, "pass", "fail"),
               message = "", row.names = NULL)
  }
  checks <- row(ifelse(active, "budget_share_foc", "exit_share"), residual)
  checks <- rbind(checks, row("share_feasibility", pmin(s, 0)),
                  row("adding_up", sum(s) - 1, NA_character_))
  if (any(observed)) {
    gap <- price[observed] / object@prices[observed] - (1 + delta[observed])
    checks <- rbind(checks, row("price_ratio", gap, object@labels[observed]))
  }
  checks
}

#' @rdname trade-model-registry
#' @export
setMethod("checkEquilibrium", "TariffAIDS",
  function(object, level = c("basic", "full"), tolerance = 1e-6) {
    level <- match.arg(level)
    rbind(.tariff_aids_check(object, TRUE, level, tolerance),
          .tariff_aids_check(object, FALSE, level, tolerance))
  })

.trade_recalculate_quota <- function(fit, quotaPost, subset, priceStart,
                                     isMax, arguments) {
  model <- fit@model
  n <- length(model@shares)
  quotaPost <- .trade_normalize_policy_vector(quotaPost, n, "quotaPost", quota = TRUE)
  model@quotaPost <- quotaPost

  if (is(model, "QuotaLogit")) {
    promotion <- attr(model, "trade_promotion", exact = TRUE)
    quantities <- if (!is.null(promotion)) promotion$quantities else model@shares * model@insideSize
    model@capacitiesPost <- .quota_capacity(quotaPost, quantities)
  }
  model@subset <- subset
  if (!is.null(priceStart)) model@priceStart <- priceStart
  model@mcPost <- calcMC(model, pre = FALSE)
  price_arguments <- c(
    list(object = model, pre = FALSE, subset = subset, isMax = isMax),
    arguments
  )
  model@pricePost <- do.call(calcPrices, price_arguments)
  model
}

.trade_recalculate_cournot <- function(fit, tariffPost, subset, arguments, validate_only) {
  model <- fit@model
  dims <- dim(model@tariffPre)
  tariffPost <- .trade_normalize_policy_matrix(tariffPost, dims, "tariffPost")
  model@tariffPost <- tariffPost
  model@subset <- subset

  if (!is.null(arguments$capacitiesPost)) {
    cap <- arguments$capacitiesPost
    if (!is.numeric(cap) || !is.null(dim(cap)) || length(cap) != dims[1L] ||
        anyNA(cap) || any(cap < 0))
      stop("'capacitiesPost' must give one nonnegative capacity per plant")
    model@capacitiesPost <- cap
  }
  if (!is.null(arguments$productsPost)) {
    mask <- arguments$productsPost
    if (!is.logical(mask) || !identical(dim(mask), dims) || anyNA(mask))
      stop("'productsPost' must be a logical plant-by-product matrix without missing values")
    model@productsPost <- mask
  }
  # A product exit applies at every plant, even if a later step replaces
  # the plant schedule. Resolve the feasible set before the unchanged-policy
  # shortcut so an exit alone cannot copy the original equilibrium.
  if (any(!subset)) model@productsPost[, !subset] <- FALSE
  if (validate_only) {
    feasible <- model@productsPost & (model@capacitiesPost > 0)
    if (any(model@demand != "linear" & colSums(feasible) == 0L))
      stop("Log-linear inverse demand requires positive market output for every product")
    return(model)
  }
  if (!is.null(arguments$quantityStart)) {
    model@quantityStart <- arguments$quantityStart
  }
  if (!is.null(attr(model, "trade_promotion", exact = TRUE)) &&
      isTRUE(all.equal(model@tariffPost, model@tariffPre)) &&
      identical(model@ownerPost, model@ownerPre) &&
      identical(model@productsPost, model@productsPre) &&
      identical(model@capacitiesPost, model@capacitiesPre) &&
      all(model@mcDelta == 0)) {
    model@quantityPost <- model@quantityPre
    model@pricePost <- model@pricePre
    model@mcPost <- calcMC(model, pre = FALSE)
    return(model)
  }
  model@quantityPost <- calcQuantities(model, pre = FALSE)
  model@mcPost <- calcMC(model, pre = FALSE)
  model@pricePost <- calcPrices(model, pre = FALSE)
  model
}

# Legacy TradeFit uses the calibrated baseline for costs and policy wedges.
# Carry forward the last policy level, exit mask and cumulative quality change.
# TariffGameFit advances the baseline separately in TariffGamePath.R.
.trade_simulate_step <- function(fit, model, tariffPost = NULL, quotaPost = NULL,
                                 exit = NULL, subset = NULL, priceStart = NULL,
                                 bargpowerPost = NULL, isMax = FALSE, arguments = list(),
                                 validate_only = FALSE) {
  spec <- fit@spec
  if (is(model, "Armington")) {
    if (!is.null(priceStart) || !is.null(bargpowerPost) || !identical(isMax, FALSE))
      stop("Armington does not use bargaining, price starts or isMax")
    if (!is.null(subset) && !is.logical(subset)) stop("subset must be a logical active mask")
    fields <- list(tariff = tariffPost, quota = quotaPost, exit = subset)
    return(.arm_step(model, Filter(Negate(is.null), fields)))
  }
  step_fit <- fit
  step_fit@model <- model

  # Plant models store one share per cell, but one price per product.
  plant <- is(model, "TariffCournot")
  n <- if (plant) ncol(model@productsPre) else length(model@shares)
  labels <- if (plant) model@labels[[2L]] else .trade_slot(model, "labels")
  subset <- .trade_named_vector(subset, labels, "subset")
  bargpowerPost <- .trade_named_vector(bargpowerPost, labels, "bargpowerPost")
  priceStart <- .trade_named_vector(priceStart, labels, "priceStart")
  if (plant) {
    tariffPost <- .trade_plant_matrix(tariffPost, model@labels, "tariffPost")
    arguments$productsPost <- .trade_plant_matrix(arguments$productsPost, model@labels, "productsPost")
    arguments$capacitiesPost <- .trade_named_vector(arguments$capacitiesPost, model@labels[[1L]], "capacitiesPost")
    arguments$quantityStart <- .trade_plant_matrix(arguments$quantityStart, model@labels, "quantityStart")
  } else {
    tariffPost <- .trade_named_vector(tariffPost, labels, "tariffPost")
    quotaPost <- .trade_named_vector(quotaPost, labels, "quotaPost")
  }
  if (!is.null(bargpowerPost)) {
    if (!is.numeric(bargpowerPost) || !is.null(dim(bargpowerPost)) ||
        length(bargpowerPost) != n || any(!is.finite(bargpowerPost)) ||
        any(bargpowerPost < 0 | bargpowerPost > 1))
      stop("'bargpowerPost' requires one bargaining power in [0, 1] per product")
    if (spec$demand == "blp" && any(bargpowerPost == 1))
      stop("BLP bargaining power must be strictly below one")
  }
  current_subset <- .trade_slot(model, "subset", rep(TRUE, n))
  if (length(current_subset) != n) current_subset <- rep(TRUE, n)
  if (!is.null(exit)) {
    if (!is.null(dim(exit))) stop("'exit' must be a product vector")
    if (plant && is.character(exit) && anyDuplicated(labels))
      stop("Use product indices for duplicate plant-model product labels")
    subset <- current_subset & .counterfactual_subset(exit, n, labels)
  }
  if (is.null(subset)) subset <- current_subset
  if (!is.logical(subset) || !is.null(dim(subset)) || length(subset) != n || anyNA(subset) || !any(subset)) {
    stop("'subset' must be a logical vector the same length as the fitted products with at least one TRUE value")
  }

  if (spec$policy == "tariff") {
    if (!is.null(quotaPost)) stop("'quotaPost' is not supported by a tariff fit")
    ## Default to the currently active tariff level (not tariffPre) so an
    ## untouched tariff field persists across steps instead of resetting to
    ## the calibrated baseline; at the very first step tariffPost==tariffPre
    ## (both set from calibration), so single-shot behavior is unchanged.
    if (is.null(tariffPost)) tariffPost <- model@tariffPost

    if (validate_only && !plant) {
      model@tariffPost <- .normalize_tariff(tariffPost, n, "tariffPost")
      model@subset <- subset
      return(model)
    }
    if (identical(spec$demand, "blp")) {
      .trade_recalculate_blp(step_fit, tariffPost, subset, priceStart,
                             bargpowerPost, isMax, arguments)
    } else if (is(model, "TariffCournot")) {
      .trade_recalculate_cournot(step_fit, tariffPost, subset, arguments, validate_only)
    } else {
      .trade_recalculate_tariff(step_fit, tariffPost, subset,
                                priceStart, bargpowerPost, isMax, arguments)
    }
  } else {
    if (!is.null(tariffPost)) stop("'tariffPost' is not supported by a quota fit")
    if (is.null(quotaPost)) quotaPost <- model@quotaPost
    if (validate_only) {
      model@quotaPost <- .normalize_quota(quotaPost, n, "quotaPost")
      model@subset <- subset
      return(model)
    }
    .trade_recalculate_quota(step_fit, quotaPost, subset, priceStart, isMax, arguments)
  }
}

## Solve the counterfactual steps in order. The previous
## step's raw result becomes the next step's starting state directly (see
## note above on why no slot promotion is applied) -- this is what keeps
## the exit mask and quality shock persistent without resetting tariff/
## quota mechanics that are defined relative to the immutable calibration
## baseline.
.trade_simulate_steps <- function(fit, initial_model, steps, isMax = FALSE, arguments = list(),
                                  validate_only = FALSE) {
  state <- initial_model
  results <- vector("list", length(steps))
  for (i in seq_along(steps)) {
    step <- steps[[i]]
    changes <- step@changes
    # Resume passes new steps directly, bypassing the original fit validator.
    .validate_counterfactual_step(step, fit@spec)
    if (is(state, "Armington")) {
      if (!identical(isMax, FALSE)) stop("Armington does not use isMax")
      state <- .arm_step(state, changes, validate_only)
      results[[i]] <- state
      next
    }
    if (!is.null(changes$quality)) state <- .apply_quality(state, changes$quality)
    step_arguments <- arguments
    if (!is.null(changes$products)) step_arguments$productsPost <- changes$products
    if (!is.null(changes$capacity)) step_arguments$capacitiesPost <- changes$capacity
    result <- .trade_simulate_step(
      fit, state,
      tariffPost = changes$tariff, quotaPost = changes$quota,
      exit = changes$exit, bargpowerPost = changes$bargaining,
      isMax = isMax, arguments = step_arguments, validate_only = validate_only
    )
    if (validate_only && !is.null(changes$quality) &&
        any(names(changes$quality) %in% result@labels[!result@subset]))
      stop("Cannot change quality on an exiting product")
    results[[i]] <- result
    state <- result
  }
  # antitrust passes diagnostics back to simulate_steps() on each resume.
  solved <- list(results = results)
  if (!identical(isMax, FALSE)) solved$isMax <- isMax
  solved
}

#' Simulate a policy counterfactual from a fitted trade model
#'
#' For a one-step `Counterfactual` (or the equivalent direct legacy scenario
#' arguments), `simulate()` returns the existing trade S4 result object
#' unchanged, exactly as before -- a fit can be reused for repeated tariff
#' or quota scenarios without recalibration. For a multi-step
#' `Counterfactual` (built with [add_step()]), each step is solved in turn,
#' carrying forward the previous step's state. [armington()] uses the
#' preceding equilibrium as the baseline. Other standard tariff and quota
#' paths retain the fitted calibration as the baseline. The returned
#' `CounterfactualPath` records each step's result.
#' Resuming that path (via `simulate(path, cf)`) is
#' handled generically by antitrust's own `CounterfactualPath` method,
#' which dispatches the new steps back to trade through [simulate_steps()].
#'
#' `simulate()` is an S4 generic owned by \pkg{antitrust}; this method
#' dispatches on `object`'s class `TradeFit`.
#'
#' @param object A `TradeFit` returned by [calibrate()] or [specify()].
#' @param tariffPost A post-policy tariff vector (or plant-by-product matrix
#'   for Linear and LogLin Cournot) or a `Counterfactual`. Supply fractions
#'   of the buyer price and use zero for a duty-free product. To specify
#'   statutory rates, pass a [counterfactual()] constructed with `duty`.
#' @param quotaPost A post-policy quota vector for quota models.
#' @param subset A logical vector selecting products in the post-policy market.
#' @param priceStart Optional price starting values for the post-policy solve.
#' @param bargpowerPost Post-policy bargaining power for bargaining models.
#' @param isMax Request the local-maximum check where supported. The
#'   initial setting applies to every step, including resumed steps.
#' @param ... Additional named solver or post-state arguments. Supply
#'   `control.equ` for numerical solvers on a standard `TradeFit`. Entries
#'   override the fitted controls for this simulation and its path steps.
#'   `method` selects the BBsolve fallback for supported price solvers.
#'   Plant Cournot also accepts `capacitiesPost`, `productsPost` and
#'   `quantityStart` for direct simulation.
#' @return For a one-step counterfactual, the existing trade S4 result
#'   object, not a new result hierarchy. For a multi-step counterfactual, a
#'   `CounterfactualPath`.
#' @rdname trade-architecture
#' @export
setMethod("simulate", "TradeFit", function(object, tariffPost = NULL,
                                           quotaPost = NULL, subset = NULL,
                                           priceStart = NULL, bargpowerPost = NULL,
                                           isMax = FALSE, ...) {
  .simulate_trade_fit(
    object, tariffPost = tariffPost, quotaPost = quotaPost, subset = subset,
    priceStart = priceStart, bargpowerPost = bargpowerPost, isMax = isMax, ...
  )
})

#' @rdname trade-architecture
#' @export
setMethod(
  "validate_counterfactual", "TradeFit",
  function(object, counterfactual) {
    if (!is(counterfactual, "Counterfactual")) stop("Supply a Counterfactual proposal")
    methods::validObject(counterfactual)
    .trade_simulate_steps(object, object@model, counterfactual@steps, validate_only = TRUE)
    invisible(counterfactual)
  }
)

#' Resolve a sequence of policy-counterfactual steps for a fitted trade model
#'
#' The `simulate_steps()` extension point that antitrust's own
#' `CounterfactualPath` resume method calls when the path was originally
#' produced by simulating a `TradeFit`. Trade's tariff/quota mechanics never
#' promote a `*Post` slot into `*Pre` and track no cumulative cost state
#' (see [.trade_simulate_steps()]). Only the optional `isMax` solver
#' setting needs to be carried across resumes.
#'
#' @param object A `TradeFit` returned by [calibrate()] or [specify()].
#' @param last_result The legacy trade S4 result the path last landed on.
#' @param steps The ordered `CounterfactualStep` objects to solve next.
#' @param ... Solver settings retained in the path diagnostics (`isMax`).
#' @return A list containing `results`, the legacy trade S4 results in
#'   step order, and `isMax` when requested.
#' @rdname trade-architecture
#' @export
setMethod("simulate_steps", "TradeFit", function(object, last_result, steps, ...) {
  arguments <- list(...)
  .trade_check_simulation_options(arguments, "isMax")
  isMax <- arguments[["isMax"]] %||% FALSE
  .trade_simulate_steps(object, last_result, steps, isMax = isMax)
})

.trade_check_simulation_options <- function(arguments, allowed) {
  if (!length(arguments)) return(invisible(NULL))
  keys <- names(arguments)
  if (is.null(keys) || anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys)) {
    stop("simulate() additional arguments must have unique, nonempty names",
         call. = FALSE)
  }
  unknown <- setdiff(keys, allowed)
  if (length(unknown)) {
    stop("simulate() does not support argument(s) ",
         paste(sQuote(unknown, q = FALSE), collapse = ", "), call. = FALSE)
  }
}

.simulate_trade_fit <- function(object, tariffPost = NULL, quotaPost = NULL, subset = NULL,
                                priceStart = NULL, bargpowerPost = NULL,
                                isMax = FALSE, ...) {
  arguments <- list(...)
  cf <- if (inherits(tariffPost, "Counterfactual")) tariffPost else NULL

  spec <- object@spec
  entry <- .trade_registry_entry(spec)
  if (!isTRUE(entry$simulate)) {
    stop("simulate() is not supported for trade model '", spec$id, "'")
  }
  model <- object@model
  if (is(model, "Armington") && is.null(cf) &&
      any(c("ownerPost", "mcDelta", "capacitiesPost") %in% names(arguments))) {
    .trade_check_simulation_options(arguments, c("ownerPost", "mcDelta", "capacitiesPost"))
    if (!is.null(subset) && !is.logical(subset)) stop("subset must be a logical active mask")
    cf <- counterfactual(ownership = arguments$ownerPost, costs = arguments$mcDelta,
                         capacity = arguments$capacitiesPost, tariff = tariffPost,
                         quota = quotaPost, exit = subset)
    arguments <- list()
    subset <- quotaPost <- NULL
  }
  allowed <- if (!spec$conduct %in% c("moncom", "auction2nd", "armington")) "control.equ"
  if (is.null(cf)) {
    if (is(model, "TariffCournot")) {
      allowed <- c(allowed, "capacitiesPost", "productsPost", "quantityStart")
    } else if ("method" %in% names(arguments)) {
      price_method <- as.character(methods::selectMethod("calcPrices", class(model)[1L])@defined)
      if (price_method %in% c("Logit", "LogitCap", "BargainingLogit")) {
        allowed <- c(allowed, "method")
      }
    }
    if (any(c("tariffPre", "quotaPre", "ownerPost", "mcDelta") %in% names(arguments))) {
      bad <- intersect(names(arguments), c("tariffPre", "quotaPre", "ownerPost", "mcDelta"))
      stop("scenario argument(s) ", paste(bad, collapse = ", "),
           " cannot replace the fitted baseline")
    }
  }
  .trade_check_simulation_options(arguments, allowed)
  if (is.null(cf) && !is.null(bargpowerPost) && spec$conduct != "bargaining") {
    stop("'bargpowerPost' requires a bargaining model", call. = FALSE)
  }
  if ("control.equ" %in% names(arguments)) {
    model@control.equ <- .trade_equilibrium_controls(model, arguments[["control.equ"]])
    arguments[["control.equ"]] <- NULL
  }

  if (!is.null(cf)) {
    validate_counterfactual(object, cf)
    conflicts <- c(
      if (!is.null(quotaPost)) "quotaPost",
      if (!is.null(subset)) "subset",
      if (!is.null(priceStart)) "priceStart",
      if (!is.null(bargpowerPost)) "bargpowerPost"
    )
    if (length(conflicts)) {
      stop("cannot combine a Counterfactual with legacy scenario argument(s): ",
           paste(unique(conflicts), collapse = ", "))
    }

    solved <- .trade_simulate_steps(object, model, cf@steps,
                                    isMax = isMax, arguments = arguments)
    if (length(cf@steps) == 1L) {
      return(.counterfactual_attach(solved$results[[1L]], object, cf))
    }
    return(new(
      "CounterfactualPath",
      initial = object@model,
      steps = cf@steps,
      results = solved$results,
      diagnostics = c(list(fit = object), solved[setdiff(names(solved), "results")])
    ))
  }

  fields <- list(tariff = tariffPost, quota = quotaPost, exit = subset)
  fields <- fields[!vapply(fields, is.null, logical(1))]
  cf <- do.call(counterfactual, fields)
  result <- .trade_simulate_step(
    object, model,
    tariffPost = tariffPost, quotaPost = quotaPost, subset = subset,
    priceStart = priceStart, bargpowerPost = bargpowerPost, isMax = isMax,
    arguments = arguments
  )
  .counterfactual_attach(result, object, cf)
}


#' Recalibrate a fitted trade model
#'
#' `update()` rebuilds the stored baseline call and invokes `calibrate()`
#' again. A fit created with `specify()` has no calibration call to update.
#' Supply post-policy arguments to `simulate()`.
#'
#' @param object A `TradeFit` returned by `calibrate()`.
#' @param ... Baseline data, model-specification arguments, or model-specific
#'   calibration options to replace.
#' @param evaluate If `FALSE`, return the reconstructed calibration call.
#' @return A newly calibrated `TradeFit`, or a call when `evaluate` is
#'   `FALSE`.
#' @seealso [`calibrate()`], [`respecify()`]
#' @rdname update
#' @md
#' @examples
#' fit <- calibrate("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   quantities = c(30, 25, 20), margins = c(.30, .26, .23), owner = c("A", "B", "C"))
#' revised <- update(fit, margins = c(.27, .234, .207))
#' rbind(original = calcMC(fit), revised = calcMC(revised))
#' @export
#' @exportS3Method stats::update TradeFit
update.TradeFit <- function(object, ..., evaluate = TRUE) {
  if (!is(object, "TradeFit")) {
    stop("'object' must be a TradeFit returned by calibrate()")
  }
  if (methods::is(object, "TariffGameFit")) {
    .trade_game_error(
      "trade_tariff_unsupported_lifecycle",
      "update() is unsupported for TariffGameFit; promote or simulate from its immutable source fit"
    )
  }
  calibration_args <- object@diagnostics$calibration_args
  if (!is.list(calibration_args) || is.null(names(calibration_args))) {
    if (identical(object@diagnostics$route, "promote")) {
      stop("update() requires a fit created by calibrate(); this fit was created by as_trade_fit() from an already fitted structural model")
    }
    if (identical(object@diagnostics$route, "respecify") ||
        !is.null(object@diagnostics$source_calibration_args)) {
      stop("update() requires a fit whose current specification was created by calibrate(); this fit was created by respecify()")
    }
    stop("this fit does not retain a calibration call; update() requires a fit created by calibrate()")
  }

  replacements <- list(...)
  if (length(replacements)) {
    if (is.null(names(replacements)) || any(!nzchar(names(replacements)))) {
      stop("update() arguments must be named calibration or model-specification arguments")
    }
    specification_replacements <- intersect(
      names(replacements), c("demand", "conduct", "variant", "policy")
    )
    if (length(specification_replacements)) {
      stop("update() reruns the same demand, conduct, variant, and policy calibration; ",
           "use respecify() for registered model transitions")
    }
    calibration_args[names(replacements)] <- replacements
  }

  target <- model_spec(
    calibration_args$demand,
    calibration_args$conduct,
    variant = if (is.null(calibration_args$variant)) {
      "standard"
    } else {
      calibration_args$variant
    },
    policy = if (is.null(calibration_args$policy)) {
      "tariff"
    } else {
      calibration_args$policy
    }
  )
  if (target$conduct == "moncom") calibration_args$owner <- NULL
  if (target$policy == "quota") {
    calibration_args$tariffPre <- NULL
  } else {
    calibration_args$quotaPre <- NULL
  }

  if (!isTRUE(evaluate)) {
    return(as.call(c(list(quote(trade::calibrate)), calibration_args)))
  }
  do.call(calibrate, calibration_args)
}


.trade_structural_parameters <- function(fit) {
  model <- fit@model
  if (.trade_has_slot(model, "slopes") && is.list(methods::slot(model, "slopes"))) {
    result <- methods::slot(model, "slopes")
    if (.trade_has_slot(model, "shareInside") &&
        !is.null(model@shareInside) &&
        is.null(result$shareInside)) {
      result$shareInside <- model@shareInside
    }
    return(result)
  }
  if (is.list(fit@parameters) && !is.null(fit@parameters$slopes) &&
      is.list(fit@parameters$slopes)) {
    return(fit@parameters$slopes)
  }
  stop("source fit does not expose portable demand parameters")
}

.trade_respecify_conduct_arguments <- function(fit, target, transition,
                                               supplied) {
  if (!identical(target$conduct, "bargaining")) return(list())
  value <- supplied$bargpowerPre
  if (is.null(value) && identical(fit@spec$conduct, "bargaining") &&
      .trade_has_slot(fit@model, "bargpowerPre")) {
    value <- fit@model@bargpowerPre
  }
  if (is.null(value)) {
    stop("respecify() transition from '", fit@spec$id, "' to '",
         target$id, "' requires explicit target primitive(s): bargpowerPre")
  }
  list(bargpowerPre = value)
}

#' Respecify a fitted trade model
#'
#' Only transitions with a complete supplied-parameter path are permitted.
#' Demand translations and portable demand-state transitions are delegated to
#' antitrust's transition infrastructure. Trade then reconstructs the target
#' tariff state and target supply equations through `specify()`. Flat
#' Logit/CES translations require any target curvature primitive that is not
#' identified by the source; a target bargaining model additionally requires
#' `bargpowerPre` unless that primitive is already present in the source fit.
#' Source margins are never used to recalibrate translated demand. Tariff
#' state is retained explicitly and target tariff-adjusted costs/equilibrium
#' state are recomputed. This is not a global equivalence claim between
#' price-level Logit and log-price CES.
#'
#' Conduct changes use fitted prices and purchases. When fitting from
#' shares, supply `insideSize` so the quantity scale is known. Second-score
#' auctions use fitted win probabilities, including when the market has
#' no outside good. For promotion-only tariff games, change the source
#' model first and then promote it again.
#'
#' Armington and standard CES Bertrand or monopolistic competition
#' can share a fitted market with fixed spending, no outside good, a
#' substitution elasticity above one and full ownership groups. Bertrand
#' requires at least two owners. CES marginal costs must be positive.
#' The conversion preserves source labels, buyer prices, quantities,
#' tariffs, ownership and the elasticity of substitution. Moving to Bertrand
#' or monopolistic competition recovers marginal costs from the new pricing
#' conditions. Moving to Armington anchors each inverse supply schedule at
#' the fitted quantity and producer price net of duty. Supply
#' `supplyElasticity` as a scalar or source vector, even on the return trip. The other
#' models discard these elasticities. The baseline alone cannot identify them.
#'
#' `respecify()` is an S4 generic owned by \pkg{antitrust}; this method
#' dispatches on `object`'s class `TradeFit`.
#'
#' @param object A `TradeFit` returned by `calibrate()` or `specify()`.
#' @param demand Optional target demand-system name.
#' @param conduct Optional target conduct name.
#' @param variant Optional target model variant.
#' @param ... Transition-specific target primitives. For the registered flat
#'   Logit/CES transitions, supply `alpha` or `gamma` as required. Supply
#'   `bargpowerPre` when the target conduct is bargaining.
#' @return A newly constructed `TradeFit` under the target specification.
#' @seealso [`specify()`], [`update.TradeFit()`]
#' @name respecify
#' @aliases respecify,TradeFit-method
#' @rdname respecify
#' @md
#' @examples
#' fit <- calibrate("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   quantities = c(30, 25, 20), margins = c(.30, .26, .23), owner = c("A", "B", "C"))
#' # Logit reuses the fitted demand parameters. The warning about ignored
#' # shares is expected because only BLP needs them for the contraction mapping.
#' moncom <- respecify(fit, conduct = "moncom")
#' rbind(bertrand = calcMC(fit), moncom = calcMC(moncom))
#'
#' a <- armington(c(1, 1.25, 1), c(120, 19, 23), 1.49, c(2.5, 15, 15),
#'                tariffPre = tariff_rate(c(0, .25, 0)))
#' b <- respecify(a, conduct = "bertrand")
#' m <- respecify(a, conduct = "moncom")
#' back <- respecify(b, conduct = "armington", supplyElasticity = c(2.5, 15, 15))
#' rbind(armington = calcQuantities(back), bertrand = calcQuantities(b),
#'       moncom = calcQuantities(m))
#' @export
setMethod("respecify", "TradeFit", function(object, demand = NULL,
                                            conduct = NULL, variant = NULL,
                                            ...) {
  supplied <- list(...)
  if (length(supplied) &&
      (is.null(names(supplied)) || any(!nzchar(names(supplied))))) {
    stop("respecify() transition arguments must be named")
  }
  unsupported <- setdiff(
    names(supplied), c("alpha", "gamma", "nests", "sigma", "bargpowerPre", "supplyElasticity")
  )
  if (length(unsupported)) {
    stop("unsupported respecify() transition argument(s): ",
         paste(unsupported, collapse = ", "))
  }

  source <- object@spec
  target <- model_spec(
    demand = if (is.null(demand)) source$demand else demand,
    conduct = if (is.null(conduct)) source$conduct else conduct,
    variant = if (is.null(variant)) source$variant else variant,
    policy = source$policy
  )
  if (identical(source$id, target$id)) {
    stop("respecify() requires a different registered model specification")
  }
  transition <- .trade_transition_entry(source, target)
  if (identical(transition$handler, "armington"))
    return(.arm_respecify(object, target, transition, supplied))
  if ("supplyElasticity" %in% names(supplied))
    stop("supplyElasticity applies only to conversions into Armington.")
  demand_arguments <- intersect(
    names(supplied), c("alpha", "gamma", "nests", "sigma")
  )
  if (identical(source$demand, target$demand) && length(demand_arguments)) {
    stop("respecify() transition from '", source$id, "' to '", target$id,
         "' does not accept transition-specific demand arguments")
  }
  if (length(supplied$bargpowerPre) &&
      !identical(target$conduct, "bargaining")) {
    stop("respecify() transition from '", source$id, "' to '", target$id,
         "' does not accept 'bargpowerPre'")
  }

  conduct_arguments <- .trade_respecify_conduct_arguments(
    object, target, transition, supplied
  )

  if (!identical(source$demand, target$demand)) {
    translated <- .translate_trade_demand(object, target, transition,
                                           supplied, conduct_arguments)
    result <- translated$fit
    result@parameters <- .trade_parameters(result@model)
    result@observed <- object@observed
    result@observed$demand <- target$demand
    result@diagnostics$source <- "respecify"
    result@diagnostics$route <- "respecify"
    result@diagnostics$transition <- list(
      from = source$id,
      to = target$id,
      kind = transition$kind,
      required_arguments = transition$required_arguments,
      retained = transition$retain,
      derived = transition$derived,
      discarded = transition$discarded,
      recomputed = transition$recompute,
      invalidated = transition$invalidate,
      calibration_required = transition$calibration_required,
      policy = transition$policy
    )
    result@diagnostics$translation <- translated$diagnostics
    result@diagnostics$local_translation <- translated$diagnostics
    result@diagnostics$source_calibration_args <-
      object@diagnostics$calibration_args
    result@diagnostics$calibration_args <- NULL
    return(result)
  }

  parameters <- .trade_structural_parameters(object)
  portable_translation <- NULL
  state <- .trade_translation_state(object)
  canonical_source_conduct <- .trade_antitrust_conduct(source$conduct)
  canonical_target_conduct <- .trade_antitrust_conduct(target$conduct)
  if (!identical(canonical_source_conduct, canonical_target_conduct)) {
    translation_supplied <- supplied
    if (length(conduct_arguments)) {
      translation_supplied[names(conduct_arguments)] <- conduct_arguments
    }
    portable_translation <- .trade_antitrust_translation(
      object, target, translation_supplied, state
    )
    parameters <- portable_translation$parameters
  }
  missing_parameters <- setdiff(transition$retain, names(parameters))
  if (length(missing_parameters)) {
    stop("source fit does not contain portable parameter(s): ",
         paste(missing_parameters, collapse = ", "))
  }
  parameters <- parameters[transition$retain]

  if (target$demand == "logit") parameters$normIndex <- state$norm_index
  if (target$conduct == "auction2nd" && !is.na(state$norm_index)) {
    # The auction index already includes the price term. Normalize the
    # fitted purchase probabilities to the reference product.
    ref <- state$norm_index
    parameters$meanval <- log(state$quantity_shares / state$quantity_shares[ref])
  }
  # The fitted baseline can differ from the observations used to fit it.
  # Size the market at the fitted prices and purchases, in target units.
  result <- .trade_translation_build(
    state, target, parameters,
    if (target$demand == "ces") sum(state$revenues) else sum(state$quantities),
    state$price_outside, conduct_arguments
  )
  result@parameters <- .trade_parameters(result@model)
  result@observed <- object@observed
  result@diagnostics$source <- "respecify"
  result@diagnostics$route <- "respecify"
  result@diagnostics$transition <- list(
    from = source$id,
    to = target$id,
    kind = transition$kind,
    required_arguments = transition$required_arguments,
    retained = transition$retain,
    derived = transition$derived,
    discarded = transition$discarded,
    recomputed = transition$recompute,
    invalidated = transition$invalidate,
    calibration_required = transition$calibration_required,
    policy = transition$policy
  )
  result@diagnostics$source_calibration_args <-
    object@diagnostics$calibration_args
  result@diagnostics$calibration_args <- NULL
  if (!is.null(portable_translation)) {
    result@diagnostics$translation <- portable_translation$fit@diagnostics$translation
    result@diagnostics$delegated_to <- "antitrust::respecify"
  }
  result
})

.trade_baseline_reader <- function(reader, stored = NULL) {
  force(reader)
  function(object, pre = TRUE, ...) {
    if (!identical(pre, TRUE)) {
      stop("TradeFit represents a baseline. Use simulate(fit, counterfactual(...)) to inspect a policy scenario.", call. = FALSE)
    }
    model <- object@model
    # Extra arguments may request a fresh solve or a different reporting basis.
    if (...length() == 0L && !is.null(stored) &&
        isTRUE(object@diagnostics$route %in% c("calibrate", "specify", "respecify")) &&
        object@spec$demand != "blp" && !is(model, "Tariff2ndLogit")) {
      value <- .trade_slot(model, stored)
      if (length(value)) return(value)
    }
    reader(model, pre = TRUE, ...)
  }
}
setMethod("calcPrices", "TradeFit", .trade_baseline_reader(calcPrices, "pricePre"))
setMethod("calcMargins", "TradeFit", .trade_baseline_reader(calcMargins))
setMethod("calcMC", "TradeFit", .trade_baseline_reader(calcMC))
setMethod("calcShares", "TradeFit", .trade_baseline_reader(calcShares))
setMethod("calcQuantities", "TradeFit", .trade_baseline_reader(calcQuantities, "quantityPre"))
setMethod("calcRevenues", "TradeFit", .trade_baseline_reader(calcRevenues))
setMethod("calcProducerSurplus", "TradeFit", .trade_baseline_reader(calcProducerSurplus))
