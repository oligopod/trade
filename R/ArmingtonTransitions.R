# Only ordinary baseline TradeFit models can share this fixed-spending
# CES demand system. Armington is native to trade, outside antitrust's graph.
.arm_transition <- function(from, to) {
  peers <- c("ces::moncom", "ces::bertrand")
  entering <- to$id == "ces::armington"
  if (!(entering && from$id %in% peers ||
        from$id == "ces::armington" && to$id %in% peers))
    stop("Armington conversions require standard tariff CES moncom or Bertrand.")
  list(from = from$id, to = to$id, kind = "conduct_change",
       handler = "armington",
       required_arguments = if (entering) "supplyElasticity" else character(),
       retained = c("prices", "quantities", "substitution", "labels", "owner", "tariffPre"),
       recomputed = c("CES normalization", "marginal costs", "equilibrium state"),
       discarded = if (entering) "strategic markups" else "supplyElasticity",
       calibration_required = FALSE,
       policy = .trade_policy_transition_metadata(from$policy, to))
}

# A firm-ID vector can describe a partition, but not partial ownership.
.arm_ces_owners <- function(fit) {
  m <- fit@model
  own <- m@ownerPre
  n <- length(m@labels)
  ids <- fit@observed$owner
  if (is.null(ids) || is.matrix(ids)) {
    ids <- m@labels[max.col(own, ties.method = "first")]
  }
  if (length(ids) != n || anyNA(ids) ||
      !isTRUE(all(own == outer(ids, ids, "=="))))
    stop("Armington requires full ownership groups. Partial ownership cannot be carried over.")
  unname(as.character(ids))
}

.arm_respecify <- function(fit, target, transition, supplied) {
  if (anyDuplicated(names(supplied)) ||
      length(setdiff(names(supplied), transition$required_arguments)))
    stop("Only conversions into Armington accept supplyElasticity. No other inputs are needed.")
  m <- fit@model
  ids <- m@labels
  n <- length(ids)
  positive_cost <- function(model) {
    cost <- model@mcPre
    if (length(cost) != n || any(!is.finite(cost) | cost <= 0))
      stop("A compatible CES equilibrium requires positive marginal costs for each source.")
  }
  if (is(m, "Armington")) {
    if (m@demandElasticity != -1 || m@substitution <= 1)
      stop("CES conduct models require fixed spending (demandElasticity = -1) and substitution > 1.")
    p <- unname(m@pre$price)
    q <- unname(m@pre$quantity)
    tau <- unname(m@pre$tariff)
    owner <- m@pre$owner
    if (target$conduct == "bertrand" && length(unique(owner)) < 2L)
      stop("Fixed-spending Bertrand requires at least two independent owners.")
    # Revenue weights are proportional to v_i p_i^(1-s), hence v_i
    # is proportional to q_i p_i^s. Normalize at the largest value.
    logv <- log(q) + m@substitution * log(p)
    v <- exp(logv - max(logv))
    if (any(!is.finite(v) | v <= 0))
      stop("CES values cannot be represented at this price scale.")
    result <- specify("ces", target$conduct, prices = p,
      parameters = list(gamma = m@substitution, alpha = 0, meanval = v),
      owner = owner, labels = ids, insideSize = sum(p * q), tariffPre = tau)
    positive_cost(result@model)
    result@model@shares <- p * q / sum(p * q)
  } else {
    if (is.null(supplied$supplyElasticity))
      stop("Specify supplyElasticity explicitly, one value per source.")
    # A sum of shares can fall just short of one after calibration.
    tol <- 32 * .Machine$double.eps
    inside <- sum(calcShares(m, pre = TRUE, revenue = TRUE))
    # antitrust's all-inside MonCom fit stores NULL instead of zero.
    # Require independent confirmation before interpreting that sentinel.
    alpha <- m@slopes[["alpha"]]
    if (is.null(alpha) && is(m, "TariffMonComCES") &&
        isTRUE(abs(m@shareInside - 1) <= tol) && !is.na(m@normIndex)) alpha <- 0
    if (!isTRUE(abs(inside - 1) <= tol) ||
        !.arm_scalar(alpha) || abs(alpha) > tol ||
        !.arm_scalar(m@slopes$gamma) || m@slopes$gamma <= 1)
      stop("Armington requires a compatible CES market without an outside good and substitution > 1.")
    positive_cost(m)
    p <- unname(m@pricePre)
    q <- unname(calcQuantities(m, pre = TRUE))
    tau <- unname(m@tariffPre)
    owner <- .arm_ces_owners(fit)
    result <- armington(p, q, m@slopes$gamma, supplied$supplyElasticity,
                        tariffPre = tau, labels = ids, owner = owner)
  }
  preserved <- function(x, y) {
    length(y) == n && all(is.finite(y)) && all(abs(y / x - 1) <= 1e-6)
  }
  if (!preserved(p, calcPrices(result)) || !preserved(q, calcQuantities(result)))
    stop("Target equilibrium did not reproduce the fitted prices and quantities.")
  result@diagnostics$route <- result@diagnostics$source <- "respecify"
  result@diagnostics$transition <- transition
  result@diagnostics$calibration_args <- NULL
  result
}
