## Trade's Counterfactual/CounterfactualStep/CounterfactualPath/Entrant
## infrastructure reuses antitrust's exported S4 classes and generics
## (`add_step()`, `final_result()`, `result_at()`) directly via
## `import(antitrust)`; only the trade-specific capability validation and
## exit-subset handling live here. Historical TradeFit models reject entry;
## the accounting TariffGameFit route assigns entrant tariffs using its policy
## default, entrant extras, or a simultaneous tariff field.

#' Define a post-calibration trade-policy counterfactual
#'
#' `counterfactual()` stores only supplied changes to the economic
#' environment, bundled as the single `CounterfactualStep` of a
#' `Counterfactual`. Demand, conduct, and model variants are deliberately
#' not counterfactual fields; use `update()` or `respecify()` for those
#' changes. Use `add_step()` to append further, sequential steps, including
#' steps from a previously constructed proposal. For example,
#' `add_step(proposal, duty = c(0.10, 0, 0))` sets a 10% statutory duty on
#' the first product in the next step.
#'
#' @param ownership For a `TariffGameFit` or [armington()] model, a full vector of firm IDs or a
#'   named update for selected active products. Legacy trade fits do not
#'   support ownership changes.
#' @param costs Proportional cost changes for supported models. Name products to update a subset. A value of -0.1 reduces cost by ten percent.
#'   In Armington this shifts the inverse supply schedule down by ten percent at every quantity.
#' @param exit Product indices or labels to remove, or a logical active-product vector. In plant Cournot, exit removes a product from every plant through subsequent steps. Log-linear inverse demand requires positive output for every product.
#' @param capacity Positive quantity limits by source for Armington or nonnegative limits by plant for plant Cournot. Zero shuts down a plant. Use Inf for no limit.
#' @param tariff Post-policy tariff fractions of the buyer price. For example,
#'   `tariff = 0.10` corresponds to a statutory duty of `0.10 / 0.90`
#'   (about 11.11%). Supply either `tariff` or `duty`. Use zero for
#'   duty-free entries.
#' @param quota A post-counterfactual quota vector.
#' @param bargaining For bargaining models, one post-policy bargaining power per product. Values must lie between zero and one, with one excluded in BLP.
#' @param leader Post-change leader firm IDs for Stackelberg models. Supply the new IDs when ownership changes.
#' @param products For plant Cournot, a logical matrix of plants by products. FALSE suspends production at that plant. TRUE cannot restore an exited product.
#' @param quality A named numeric vector of proportional attractiveness
#' changes keyed by product label. Logit adds `log1p(quality)` to the
#' utility. BLP scales this shift by the within-nest parameter except in
#' second-score auctions. CES multiplies its positive mean-value weight by `1 + quality`.
#' Verified for every registered trade model whose legacy class wraps a
#' Logit/CES-family
#'   antitrust demand system (moncom, tariff Bertrand/Cournot, second-score
#'   auction, bargaining, and LogitCap-descended quota); unsupported for
#'   AIDS and linear/loglin Cournot tariff models, which have no `meanval`.
#' @param entry An entrant specification. Armington entrants require supplyElasticity. Entry is also available through the
#'   accounting route for its implemented ordinary output models;
#'   historical `TradeFit`, quota, and native coordination entry remain
#'   unsupported. Entrant extra `tariff` overrides the fit's `entrant_tariff`
#'   default, and a simultaneous `tariff` field overrides both.
#' @param combine On a Bertrand Logit accounting tariff fit, replace the selected
#'   offerings using the antitrust combination rules. Costs are physical costs
#'   before tariffs. The replacement follows the usual entrant tariff policy.
#' @param core Core-firm IDs for native CoreFringe tariff games.
#' @param ... Reserved. Model specification fields are rejected.
#' @param label Optional step label for display and lookup by `result_at()`.
#' @param duty Post-policy statutory ad valorem rates as decimals relative to
#'   seller receipts. For example, use `duty = 0.10` for a 10% duty. The
#'   proposal stores the corresponding buyer-price fractions, calculated once
#'   with [tariff_rate()]. Use zero for duty-free entries.
#' @return A `Counterfactual` object with exactly one `CounterfactualStep`.
#' @md
#' @examples
#' source_fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   ownerPre = c("A", "B", "C"), insideSize = 100,
#'   parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
#' fit <- as_trade_fit(source_fit)
#' proposal <- counterfactual(duty = c(.25, 0, 0), label = "Tariff")
#' # Only Prod1 pays duty. Its rivals also raise prices as buyers switch.
#' taxed <- simulate(fit, proposal)
#' data.frame(product = tariff_accounts(taxed)$product,
#'   priceChangePct = round(100 * calcPriceDelta(taxed), 2), row.names = NULL)
#' @name counterfactual
#' @importFrom Rdpack insert_ref
#' @importFrom antitrust counterfactual
#' @export counterfactual
antitrust::counterfactual

#' Combine non-conflicting counterfactual changes into one simultaneous step
#'
#' `combine_counterfactuals()` merges the single steps of several one-step
#' `Counterfactual` objects into one simultaneous `CounterfactualStep`,
#' erroring if any field is supplied with conflicting values. Combining
#' multi-step `Counterfactual` objects is ambiguous and is rejected
#' explicitly; use `add_step()` to sequence changes instead. Supplied step
#' labels are combined by antitrust.
#'
#' @param ... `Counterfactual` objects, each with exactly one step.
#' @return A one-step `Counterfactual`.
#' @md
#' @examples
#' source_fit <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
#'   ownerPre = c("A", "B", "C"), insideSize = 100,
#'   parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
#' fit <- as_trade_fit(source_fit)
#' tariff <- counterfactual(duty = c(.25, 0, 0))
#' efficiency <- counterfactual(costs = c(Prod1 = -.05))
#' result <- simulate(fit, combine_counterfactuals(tariff, efficiency))
#' tariff_accounts(result)[, c("product", "tau", "physical_cost")]
#' @name combine_counterfactuals
#' @importFrom antitrust combine_counterfactuals
#' @export combine_counterfactuals
antitrust::combine_counterfactuals

.counterfactual_subset <- function(exit, n, labels = NULL) {
    if (is.null(exit)) return(rep(TRUE, n))
    if (!is.null(dim(exit))) stop("'exit' must be a product vector")
    if (is.logical(exit)) {
        if (length(exit) != n || anyNA(exit))
            stop("'exit' must be a length-k logical vector without missing values")
        return(unname(antitrust::align_market_vector(exit, labels, "exit")))
    }
    if (is.character(exit)) {
        if (anyDuplicated(labels)) stop("Use product indices for duplicate labels")
        if (is.null(labels) || any(!exit %in% labels)) {
            stop("character 'exit' values must match fitted product labels")
        }
        exit <- match(exit, labels)
    }
    if (!is.numeric(exit) || anyNA(exit) || any(exit < 1) ||
        any(exit > n) || any(exit != as.integer(exit))) {
        stop("'exit' must contain valid product indices or labels")
    }
    active <- rep(TRUE, n)
    active[as.integer(exit)] <- FALSE
    active
}

## Every trade tariff/quota class that wraps a Logit/CES-family antitrust
## demand system has been calibrated and quality-shocked directly to
## confirm the post-shock FOC residual is at machine precision: bare
## Logit/CES moncom (TariffMonComLogit/CES), standard and ALM
## tariff Bertrand (Logit/CES), Logit(ALM)Cournot-descended tariff
## Cournot (TariffLogitCournot/ALM), second-score auction
## (Tariff2ndLogit), bargaining (TariffBargainingLogit/CES), and
## LogitCap-descended quota (QuotaLogit). Trade has no nested-demand
## registry entries, so that family (in scope on the antitrust side)
## simply does not arise here.
.quality_supported_trade_classes <- c(
    "TariffMonComLogit", "TariffMonComCES",
    "TariffLogit", "TariffCES", "TariffLogitALM", "TariffCESALM",
    "TariffLogitCournot", "TariffLogitCournotALM",
    "Tariff2ndLogit",
    "TariffBargainingLogit", "TariffBargainingCES",
    "TariffLogitBLP", "TariffCournotBLP", "TariffAuction2ndBLP",
    "TariffBargainingBLP", "QuotaLogit"
)

.validate_counterfactual_step <- function(step, spec) {
    capabilities <- .trade_counterfactual_capabilities(spec)
    unsupported <- names(step@changes)[!vapply(names(step@changes), function(name) {
        isTRUE(unname(capabilities[name]))
    }, logical(1))]
    if (length(unsupported)) {
        stop("model '", spec$id, "' does not support counterfactual field(s): ",
             paste(unsupported, collapse = ", "))
    }
    invisible(step)
}

.validate_counterfactual <- function(cf, spec) {
    for (step in cf@steps) .validate_counterfactual_step(step, spec)
    invisible(cf)
}

.resolve_named_shock <- function(values, labels, subset, field_name, default = 0) {
    if (is.null(names(values)) || any(!nzchar(names(values)))) {
        stop("'", field_name, "' must be a named vector (product label = value) once the market has changed dimension via exit")
    }
    if (anyDuplicated(names(values))) {
        stop("'", field_name, "' contains duplicate product labels")
    }
    unknown <- setdiff(names(values), labels)
    if (length(unknown)) {
        stop("'", field_name, "' references unknown product label(s): ",
             paste(unknown, collapse = ", "))
    }
    active_labels <- labels[subset]
    excluded <- setdiff(names(values), active_labels)
    if (length(excluded)) {
        stop("'", field_name, "' references product(s) that are not active (exited): ",
             paste(excluded, collapse = ", "))
    }
    full <- stats::setNames(rep(default, length(labels)), labels)
    full[names(values)] <- values
    full
}

.apply_quality <- function(model, quality) {
    if (!(class(model)[[1L]] %in% .quality_supported_trade_classes)) {
        stop("'quality' is only supported for trade models of exact class ",
             paste(.quality_supported_trade_classes, collapse = ", "),
             "; this fit is class '", class(model)[[1L]], "'")
    }
    labels <- .trade_slot(model, "labels")
    subset <- .trade_slot(model, "subset", rep(TRUE, length(labels)))
    unknown <- setdiff(names(quality), labels)
    if (length(unknown)) {
        stop("'quality' references unknown product label(s): ", paste(unknown, collapse = ", "))
    }
    active_labels <- labels[subset]
    excluded <- setdiff(names(quality), active_labels)
    if (length(excluded)) {
        stop("'quality' references product(s) that are not active (exited): ",
             paste(excluded, collapse = ", "))
    }
    if (any(!is.finite(quality) | quality <= -1)) {
        stop("'quality' values must be finite and greater than -1")
    }
    meanval <- model@slopes$meanval
    # Standard paths compare against the fitted market, even on resume.
    if (is.null(attr(model, "antitrust_meanval_pre", exact = TRUE)))
        attr(model, "antitrust_meanval_pre") <- meanval
    idx <- match(names(quality), labels)
    if (methods::is(model, "CES")) {
        ## CES mean values are positive demand weights, so retain the
        ## multiplicative proportional convention.
        meanval[idx] <- meanval[idx] * (1 + quality)
    } else if (methods::is(model, "Logit")) {
        # BLP within-nest weights are exp(utility / sigmaNest).
        # Second-score auctions use the unscaled allocation index.
        scale <- if (is(model, "LogitBLP") || is(model, "TariffBargainingBLP"))
            model@slopes$sigmaNest %||% 1 else 1
        meanval[idx] <- meanval[idx] + scale * log1p(quality)
    } else {
        stop("'quality' is unsupported for this trade demand model")
    }
    model@slopes$meanval <- meanval
    model
}

.counterfactual_attach <- function(result, fit, cf) {
    # Entry and quality change the common demand primitives. A baseline
    # check must evaluate the original market, before those changes.
    if (any(c("entry", "quality") %in% names(cf@steps[[1L]]@changes)))
        attr(result, "equilibrium_baseline") <- fit@model
    attr(result, "counterfactual") <- list(
        model_spec = fit@spec,
        fields = cf
    )
    result
}

# Preserve positional inputs, including scalar defaults. Never use a named
# scalar as a silent instruction to change every product.
.trade_named_vector <- function(x, labels, field) {
  if (is.null(names(x))) return(x)
  unname(antitrust::align_market_vector(x, labels, field))
}

.trade_plant_matrix <- function(x, labels, field) {
  if (!is.matrix(x) || is.null(dimnames(x))) return(x)
  if (!identical(dim(x), unname(lengths(labels))))
    stop("'", field, "' must be a plant-by-product matrix")
  axis <- function(ids, fitted) {
    if (is.null(ids)) return(seq_along(fitted))
    unname(antitrust::align_market_vector(stats::setNames(seq_along(ids), ids), fitted, field))
  }
  x[axis(rownames(x), labels[[1L]]), axis(colnames(x), labels[[2L]]), drop = FALSE]
}
