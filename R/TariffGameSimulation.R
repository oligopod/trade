#' @include TariffGameFit.R
NULL

.trade_game_unpack_counterfactual <- function(value) {
  if (!methods::is(value, "Counterfactual")) return(NULL)
  if (length(value@steps) != 1L) {
    .trade_game_error("trade_tariff_multiple_steps",
                      "internal one-step adapter requires one counterfactual step")
  }
  changes <- value@steps[[1L]]@changes
  supported <- c("ownership", "costs", "exit", "tariff", "leader", "core")
  bad <- setdiff(names(changes), supported)
  if (length(bad)) {
    .trade_game_error("trade_tariff_unsupported_counterfactual",
                      paste("unsupported counterfactual field(s):", paste(bad, collapse = ", ")))
  }
  list(
    tariffPost = changes$tariff,
    ownerPost = changes$ownership,
    mcDelta = changes$costs,
    subset = changes$exit,
    leadersPost = changes$leader,
    corePost = changes$core
  )
}

.trade_game_simulate_native <- function(state, model, owner, leaders, core,
                                        delta, subset, priceStart, retention) {
  source <- state$source_model
  if (!is.null(priceStart) && .trade_has_slot(source, "priceStart")) {
    if (length(priceStart) != length(state$labels) ||
        any(!is.finite(priceStart)) || any(priceStart <= 0)) {
      .trade_game_error("trade_tariff_invalid_price_start",
                        "'priceStart' must be finite and positive with one value per product")
    }
    source@priceStart <- as.numeric(priceStart)
  }
  if (methods::is(source, "StackelbergLogit") || methods::is(source, "StackelbergCES")) {
    coordination::stackelberg_simulate(
      source, ownerPost = owner, leadersPost = leaders,
      mcDelta = as.numeric(delta), subset = subset,
      revenueRetentionPost = as.numeric(retention)
    )
  } else {
    coordination::core_fringe_simulate(
      source, ownerPost = owner, corePost = core,
      mcDelta = as.numeric(delta), subset = subset,
      revenueRetentionPost = as.numeric(retention)
    )
  }
}

.trade_game_simulate_ordinary <- function(state, owner, delta, subset, priceStart,
                                          retention) {
  if (is.null(state$source_fit)) {
    .trade_game_error("trade_tariff_invalid_source", "ordinary tariff reuse is missing its original source fit")
  }
  ## antitrust owns cost-state interpretation and all ordinary equilibrium
  ## equations.  Passing the immutable source fit prevents cumulative tariff
  ## ratios from entering a repeated scenario.  Auction2ndLogit is the one
  ## registered ordinary model whose mcDelta is an additive physical-cost
  ## level. Retention itself supplies the effective-cost tariff adjustment.
  cost_delta <- as.numeric(delta)
  if (methods::is(state$source_model, "Auction2ndLogit")) {
    cost_delta <- as.numeric(state$cPre) * cost_delta
  }
  args <- list(state$source_fit, owner, mcDelta = cost_delta, subset = subset,
               revenueRetentionPost = as.numeric(retention))
  if (!is.null(priceStart)) args$priceStart <- priceStart
  result <- try(do.call(antitrust::simulate, args), silent = TRUE)
  if (inherits(result, "try-error")) {
    .trade_game_error("trade_tariff_simulation_failed",
                      conditionMessage(attr(result, "condition") %||%
                                       simpleError(as.character(result))))
  }
  if (methods::is(result, "AntitrustFit")) result@model else result
}

.trade_game_simulate <- function(object, tariffPost = NULL, quotaPost = NULL,
                                 ownerPost = NULL, leadersPost = NULL,
                                 corePost = NULL, mcDelta = NULL, subset = NULL,
                                 priceStart = NULL, return_path = FALSE, ...) {
  if (!is.logical(return_path) || length(return_path) != 1L || is.na(return_path)) {
    .trade_game_error("trade_tariff_invalid_simulation", "return_path must be TRUE or FALSE")
  }
  if (!is.null(quotaPost)) {
    .trade_game_error("trade_tariff_unsupported_policy",
                      "TariffGameFit does not support quotaPost")
  }
  extra <- list(...)
  if (length(extra)) {
    .trade_game_error("trade_tariff_invalid_simulation",
                      paste("unsupported simulation argument(s):", paste(names(extra), collapse = ", ")))
  }
  prefix <- object@diagnostics$history_prefix
  if (!is.null(prefix)) {
    object@diagnostics$history_prefix <- NULL
    return_path <- TRUE
  }
  if (return_path && (!methods::is(tariffPost, "Counterfactual") ||
                      !.trade_history_supported(object)))
    stop("Recording requires a Counterfactual and a supported Logit Bertrand tariff game")
  if (methods::is(tariffPost, "Counterfactual")) {
    if ((return_path || length(tariffPost@steps) > 1L) && .trade_history_supported(object) &&
        !identical(object@diagnostics$route, "tariff_reuse_promote"))
      object <- antitrust::restore_market(object, object)
    validate_counterfactual(object, tariffPost)
    environment_change <- any(vapply(tariffPost@steps, function(x)
      any(c("entry", "quality", "combine") %in% names(x@changes)), logical(1)))
    if (length(tariffPost@steps) > 1L || environment_change || return_path) {
      supplied <- c(if (!is.null(ownerPost)) "ownerPost",
                    if (!is.null(leadersPost)) "leadersPost",
                    if (!is.null(corePost)) "corePost",
                    if (!is.null(mcDelta)) "mcDelta",
                    if (!is.null(subset)) "subset",
                    if (!is.null(priceStart)) "priceStart")
      if (length(supplied)) {
        .trade_game_error("trade_tariff_invalid_simulation",
          paste("cannot combine a Counterfactual with:", paste(supplied, collapse = ", ")))
      }
      if (length(tariffPost@steps) > 1L || environment_change ||
          !is.null(tariffPost@steps[[1L]]@changes$exit)) {
        results <- .trade_game_steps(object, tariffPost@steps)
        if (!return_path && length(results) == 1L) return(results[[1L]])
        return(.trade_game_path(object, tariffPost, results, prefix))
      }
      # A fresh baseline needs no extra market advancement. Record the
      # ordinary one-step solve below with the same economic inputs.
      proposal <- tariffPost
    }
  }
  cf <- .trade_game_unpack_counterfactual(tariffPost)
  if (!is.null(cf)) {
    conflicts <- c(if (!is.null(ownerPost)) "ownerPost",
                   if (!is.null(leadersPost)) "leadersPost",
                   if (!is.null(corePost)) "corePost",
                   if (!is.null(mcDelta)) "mcDelta",
                   if (!is.null(subset)) "subset")
    if (length(conflicts)) {
      .trade_game_error("trade_tariff_invalid_simulation",
                        paste("cannot combine a Counterfactual with:", paste(conflicts, collapse = ", ")))
    }
    tariffPost <- cf$tariffPost; ownerPost <- cf$ownerPost
    mcDelta <- cf$mcDelta; subset <- cf$subset
    leadersPost <- cf$leadersPost; corePost <- cf$corePost
  }

  state <- object@tariff_state
  priceStart <- .trade_named_vector(priceStart, state$labels, "priceStart")
  plan <- .trade_game_policy(object, tariffPost, ownerPost, leadersPost, corePost, mcDelta, subset)
  tau <- plan$tau
  subset <- plan$subset
  owner <- plan$owner
  delta_physical <- plan$delta_physical
  delta_effective <- plan$delta_effective
  leaders <- plan$leaders
  core <- plan$core
  kpost <- plan$kpost
  cpost <- plan$cpost
  rpost <- plan$rpost
  native_fit <- .trade_game_native_fit(object)
  unchanged <- !isTRUE(state$environment_changed) && identical(tau, state$tariffPost) &&
    identical(owner, state$ownerPost) && identical(subset, state$subsetPost) &&
    identical(leaders, state$leadersPost) &&
    identical(core, state$corePost) &&
    all(abs(kpost - state$kappaPost) <= 1e-12)
  result_model <- if (unchanged) {
    object@model
  } else if (native_fit) {
    .trade_game_simulate_native(state, object@model, owner, leaders, core,
                                delta_effective, subset, priceStart, rpost)
  } else {
    .trade_game_simulate_ordinary(state, owner, delta_physical, subset, priceStart,
                                  rpost)
  }
  ## Public simulators may reconstruct a new model and drop package-neutral
  ## provenance attributes.  Carry the immutable source model's attributes
  ## forward when available; wrapper attributes are copied separately below.
  if (!unchanged) {
    result_model <- .trade_promotion_copy_attributes(state$source_model, result_model)
    result_model <- antitrust::setRetention(result_model,
      retentionPre = state$retentionPre, retentionPost = rpost)
  }

  if (!native_fit && identical(class(result_model)[[1L]], "Logit")) {
    attr(result_model, "antitrust_owner_pre") <- as.character(state$ownerPre)
    attr(result_model, "antitrust_owner_post") <- as.character(owner)
  }
  result_state <- state
  result_state$tariffPost <- tau
  result_state$retentionPost <- rpost
  result_state$kappaPost <- stats::setNames(kpost, state$labels)
  result_state$effective_cost_post <- result_state$kappaPost
  result_state$cPost <- stats::setNames(cpost, state$labels)
  result_state$physical_cost_post <- result_state$cPost
  result_state$ownerPost <- owner
  result_state$leadersPost <- leaders
  result_state$corePost <- core
  result_state$subsetPost <- subset
  result_state$mcDeltaPhysical <- delta_physical
  result_state$mcDeltaEffective <- delta_effective
  result_state$promotion_solves <- 0L
  result_state$environment_changed <- FALSE
  result <- .trade_game_new_fit(object, result_model, result_state, object@spec,
                      route = if (unchanged) "tariff_reuse_unchanged" else "tariff_reuse_simulate",
                      source_fit = object@source_fit)
  if (return_path) .trade_game_path(object, proposal, list(result), prefix) else result
}

#' @rdname trade-architecture
#' @export
setMethod("simulate", "TariffGameFit", function(object, tariffPost = NULL,
                                                   quotaPost = NULL, ownerPost = NULL,
                                                   leadersPost = NULL, corePost = NULL,
                                                   mcDelta = NULL, subset = NULL,
                                                   priceStart = NULL, return_path = FALSE, ...) {
  .trade_game_simulate(object, tariffPost = tariffPost, quotaPost = quotaPost,
                       ownerPost = ownerPost, leadersPost = leadersPost,
                       corePost = corePost, mcDelta = mcDelta, subset = subset,
                       priceStart = priceStart, return_path = return_path, ...)
})

#' @rdname trade-architecture
#' @export
setMethod("validate_counterfactual", "TariffGameFit",
          function(object, counterfactual) {
            .trade_game_validate_path(object, counterfactual)
            invisible(counterfactual)
          })

#' @rdname trade-architecture
#' @export
setMethod("simulate_steps", "TariffGameFit",
          function(object, last_result, steps, ...) {
            list(results = .trade_game_steps(last_result, steps))
          })

#' @rdname trade-architecture
#' @export
setMethod("respecify", "TariffGameFit", function(object, demand = NULL,
                                                   conduct = NULL, variant = NULL,
                                                   ...) {
  .trade_game_error(
    "trade_tariff_unsupported_lifecycle",
    "respecify() is unsupported for TariffGameFit; promote the immutable source fit under a new specification"
  )
})


# Resolve economic inputs once for both preflight and simulation.
.trade_game_policy <- function(object, tariffPost, ownerPost, leadersPost, corePost, mcDelta, subset) {
  state <- object@tariff_state
  n <- length(state$labels)
  tau <- .trade_game_normalize_tariff(
    if (is.null(tariffPost)) state$tariffPost else tariffPost,
    n, state$labels, "tariffPost"
  )
  subset <- if (is.null(subset)) state$subsetPost else
    .trade_named_vector(subset, state$labels, "subset")
  if (!is.logical(subset) || length(subset) != n || anyNA(subset) || !any(subset)) {
    if (is.numeric(subset) || is.character(subset)) {
      subset <- .counterfactual_subset(subset, n, state$labels)
    } else {
      .trade_game_error("trade_tariff_invalid_subset",
                        "'subset' must retain at least one product")
    }
  }
  owner <- .trade_game_normalize_owner(ownerPost, state$ownerPost, state$labels, subset)
  owner_changed <- !identical(owner, state$ownerPost)
  delta_physical <- .trade_game_normalize_delta(
    if (is.null(mcDelta)) state$mcDeltaPhysical else mcDelta,
    n, state$labels
  )
  ## The native second-score mechanism has no dominant portfolio-selection
  ## rule under different retentions within one bidder. Other games use
  ## product-level retained-profit equations in the upstream simulators.
  if (identical(object@spec$conduct, "auction2nd")) {
    .trade_game_uniform_tariff(tau[subset], owner[subset], "auction post-policy")
  }

  native_fit <- .trade_game_native_fit(object)
  is_stack <- .trade_game_is_stack(object)
  is_core <- .trade_game_is_core(object)
  if (!native_fit && (!is.null(leadersPost) || !is.null(corePost))) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "leadersPost/corePost are only meaningful for native coordination games")
  }
  if (native_fit && is_stack && !is.null(corePost)) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "corePost is only meaningful for CoreFringe games")
  }
  if (native_fit && is_core && !is.null(leadersPost)) {
    .trade_game_error("trade_tariff_invalid_roles",
                      "leadersPost is only meaningful for Stackelberg games")
  }
  leaders <- if (is.null(leadersPost)) {
    if (owner_changed && is_stack) {
      .trade_game_error("trade_tariff_roles_required",
                        "leadersPost must be supplied when ownership changes")
    }
    state$leadersPost
  } else as.character(leadersPost)
  core <- if (is.null(corePost)) {
    if (owner_changed && is_core) {
      .trade_game_error("trade_tariff_roles_required",
                        "corePost must be supplied when ownership changes")
    }
    state$corePost
  } else as.character(corePost)
  if (native_fit) {
    valid_firms <- unique(owner[subset])
    if (length(leaders) && anyDuplicated(leaders)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "leadersPost must contain unique firm IDs")
    }
    if (length(core) && anyDuplicated(core)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "corePost must contain unique firm IDs")
    }
    if (length(leaders) && any(!leaders %in% valid_firms)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "leadersPost contains a firm absent from active post ownership")
    }
    if (length(core) && any(!core %in% valid_firms)) {
      .trade_game_error("trade_tariff_invalid_roles",
                        "corePost contains a firm absent from active post ownership")
    }
  }

  cpost <- state$cPre * (1 + delta_physical)
  rpost <- .tariff_retention(tau)
  kpost <- .tariff_effective_cost(cpost, tau)
  if (any(!is.finite(cpost) | cpost <= 0) || any(!is.finite(kpost) | kpost <= 0)) {
    .trade_game_error("trade_tariff_invalid_cost_state",
                      "post physical and effective costs must be finite and positive")
  }
  delta_effective <- kpost / state$kappaPre - 1

  list(tau = tau, subset = subset, owner = owner, delta_physical = delta_physical,
       delta_effective = delta_effective, leaders = leaders, core = core,
       kpost = kpost, cpost = cpost, rpost = rpost)
}
