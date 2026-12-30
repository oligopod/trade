# Only muffle known diagnostics of this deliberately imperfect calibration.
conversion_call <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("^('ownerPost' and 'ownerPre' are the same|Negative marginal costs were calibrated|CES calibration fit: weighted margin RMSE)", conditionMessage(w)))
      invokeRestart("muffleWarning")
  })
}

# Compare fitted purchases. Observations supplied to a calibration can differ
# from the fitted quantities, especially with imperfectly fitting margins.
conversion_fixture <- function(demand, conduct, variant) {
  p <- c(.0441, .0328, .0409, .0396, .0387, .0497)
  q <- c(6.6, 17.2, 25.3, 18.7, 9.9, 22.3)
  args <- list(demand = demand, conduct = conduct, variant = variant,
               prices = p, quantities = q,
               owner = c("A", "B", "C", "C", "D", "E"),
               margins = c(.3830, .5515, .5421, .5557, .4453, .3769),
               tariffPre = c(0, 0, 0, 0, .1, .1))
  if (variant == "alm") args$mktElast <- -2
  if (conduct == "moncom") args$owner <- NULL
  if (conduct == "bargaining") {
    # Both inputs are quantity shares. CES converts them to revenue
    # shares within the modeled products. Only Logit has an outside good here.
    args$shares <- q / sum(q)
    if (demand == "logit") args$shares <- .8 * args$shares
    args$insideSize <- if (demand == "ces") sum(p * q) else sum(q)
    args$quantities <- NULL
    args$bargpowerPre <- rep(.6, length(p))
  }
  conversion_call(do.call(calibrate, args))
}

test_that("registered tariff transitions preserve fitted purchases and policy", {
  routes <- .trade_transition_registry()
  expect_false(any(vapply(routes, function(x) {
    x$from %in% c("ces::cournot", "ces::cournot::alm",
                  "ces::bertrand::alm", "logit::bertrand::alm")
  }, logical(1))))
  fits <- list()
  for (route in routes) {
    from <- strsplit(route$from, "::", fixed = TRUE)[[1]]
    to <- strsplit(route$to, "::", fixed = TRUE)[[1]]
    if ("armington" %in% c(from, to)) next
    if (is.null(fits[[route$from]])) {
      fits[[route$from]] <- conversion_fixture(
        from[1], from[2], if (length(from) == 3L) from[3] else "standard")
    }
    fit <- fits[[route$from]]
    inputs <- list(alpha = -25, gamma = 2.5, bargpowerPre = rep(.6, 6))
    target <- conversion_call(do.call(respecify, c(list(object = fit, demand = to[1],
      conduct = to[2], variant = "standard"), inputs[route$required_arguments])))
    context <- paste(route$from, route$to)
    expect_equal(calcPrices(target), calcPrices(fit), tolerance = 1e-6, info = context)
    expect_equal(calcQuantities(target), calcQuantities(fit), tolerance = 1e-6, info = context)
    expect_equal(target@model@tariffPre, fit@model@tariffPre, info = context)
  }
})

test_that("CES without an outside good survives a conduct round trip", {
  for (i in seq_len(nrow(section232))) {
    x <- section232[i, ]
    p <- c(1, 1 + x$duty, 1)
    q <- c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered))
    fit <- calibrate("ces", "moncom", prices = p, quantities = q,
                     margins = rep(1 / x$substitution, 3),
                     tariffPre = tariff_rate(c(0, x$duty, 0)))
    b <- conversion_call(respecify(fit, conduct = "bertrand"))
    expect_equal(b@model@mktSize, sum(p * q))
    expect_equal(unname(calcQuantities(b)), q)
    step <- counterfactual(duty = rep(0, 3))
    post <- simulate(b, step)
    expect_equal(sum(calcPrices(post, FALSE) * calcQuantities(post, FALSE)), sum(p * q))
    back <- conversion_call(respecify(b, conduct = "moncom"))
    expect_equal(calcQuantities(simulate(back, step), FALSE),
                 calcQuantities(simulate(fit, step), FALSE))
  }
})

test_that("an auction retains the outside good even at zero log odds", {
  p <- c(2, 2.2, 2.4)
  f <- specify("logit", "bertrand", prices = p, owner = LETTERS[1:3],
               parameters = list(alpha = -1, meanval = p), insideSize = 100)
  auction <- conversion_call(respecify(f, conduct = "auction2nd"))
  expect_equal(as.numeric(calcShares(auction)), rep(.25, 3))
  expect_equal(calcQuantities(conversion_call(respecify(auction, conduct = "bertrand"))),
               calcQuantities(f))
})

test_that("an unknown market size cannot turn into a one-unit market", {
  f <- calibrate("logit", "bargaining", prices = c(2, 2.2, 2.4),
                 shares = c(.3, .25, .2), margins = c(.3, .2, .25),
                 owner = LETTERS[1:3], bargpowerPre = rep(.5, 3))
  expect_error(respecify(f, conduct = "bertrand"), "insideSize")
})

test_that("roundoff above a unit share does not block auction round trips", {
  f <- specify("logit", "bertrand", prices = c(2, 2.4, 2.6),
               owner = LETTERS[1:3], insideSize = 100,
               parameters = list(alpha = -2, meanval = c(0, .4, .6)))
  auction <- conversion_call(respecify(f, conduct = "auction2nd"))
  expect_equal(calcQuantities(auction), calcQuantities(f))
  back <- conversion_call(respecify(auction, conduct = "bertrand"))
  expect_equal(calcQuantities(back), calcQuantities(f))
})

test_that("market totals decide whether monopolistic competition has an outside good", {
  q <- c(.1, .2, .3, .4, .4)
  for (d in c("logit", "ces")) {
    fit <- function(...) calibrate(d, "moncom", prices = rep(1, 5),
      quantities = q, margins = rep(.3, 5), ...)
    full <- fit()
    expect_equal(full@model@shareInside, 1, tolerance = 0)
    expect_equal(full@model@normIndex, 1)
    expect_equal(unname(calcQuantities(full)), q)
    outside <- fit(mktSize = sum(q) + 1e-8)
    expect_true(is.na(outside@model@normIndex))
    expect_lt(outside@model@shareInside, 1)
    expect_equal(unname(calcQuantities(outside)), q)
  }
})

test_that("CES bargaining uses quantity shares and buyer spending", {
  f <- conversion_fixture("ces", "bargaining", "standard")
  expect_equal(unname(calcQuantities(f)), c(6.6, 17.2, 25.3, 18.7, 9.9, 22.3))
  expect_error(calibrate("ces", "bargaining", prices = c(2, 2.2, 2.4),
      shares = c(.3, .25, .2), margins = c(.3, .2, .25),
      owner = LETTERS[1:3], insideSize = 100), "outside good")
})
