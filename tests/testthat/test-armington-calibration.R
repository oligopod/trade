test_that("observed spending and supplied CES primitives reproduce the same market", {
  spec <- model_spec("ces", "armington")
  expect_true(subset(supportedModels(), conduct == "armington")$specify)
  p <- c(h = 1, m = 2)
  w <- c(m = .5, h = .5)
  tau <- c(m = .2, h = 0)
  e <- c(m = 5, h = 2)
  a <- antitrust::calibrate_model(spec, prices = p, shares = w,
    insideSize = 100, gamma = 4, supplyElasticity = e, tariffPre = tau)
  b <- antitrust::specify_model(spec, prices = p, insideSize = 100,
    parameters = list(gamma = 4, alpha = 0, meanval = c(m = 8, h = 1),
                      supplyElasticity = e), tariffPre = tau, baseline = "observed")
  legacy <- armington(p, c(50, 25), 4, e, tariffPre = tau)
  expect_equal(b@diagnostics$route, "specify")
  expect_error(update(b), "created by calibrate")
  expect_equal(getParms(a), getParms(legacy))
  expect_equal(getParms(b), getParms(legacy))
  expect_equal(calcMC(b), c(h = 1, m = 1.6))
  expect_equal(calcQuantities(a), c(h = 50, m = 25))
  expect_equal(calcQuantities(update(a, insideSize = 50)), calcQuantities(a) / 2)
  roundtrip <- specify(spec, prices = p, parameters = a@parameters, shares = w,
                       insideSize = 100, tariffPre = tau)
  cf <- counterfactual(duty = c(0, .1), capacity = c(100, 26))
  for (fit in list(a, b, roundtrip)) {
    x <- simulate(fit, cf)
    expect_equal(calcQuantities(x, FALSE), calcQuantities(simulate(legacy, cf), FALSE))
    expect_equal(tariff_welfare(x), tariff_welfare(simulate(legacy, cf)))
    expect_true(all(checkEquilibrium(x)$status == "pass"))
  }
})

test_that("gross margins identify supply, including flat supply and missing values", {
  f <- armington(c(a = 2, b = 3, c = 4), c(10, 15, 20), gamma = 1,
    demandElasticity = -.5, tariffPre = c(.2, 0, .1),
    grossMargins = c(b = -0.0, c = NA, a = .25), supplyElasticity = c(NA, NA, 4))
  expect_equal(getParms(f)$supplyElasticity, c(a = 3, b = Inf, c = 4))
  expect_equal(calcDiagnostics(f)[["Gross margin (pp)"]], c(0, 0, NA))
  expect_equal(unname(calcMargins(f)), rep(0, 3))
  # Independent integral of MC at the net-of-duty producer price.
  ps <- 16 - integrate(function(q) 1.6 * (q / 10)^(1/3), 0, 10)$value
  expect_equal(unname(calcProducerSurplus(f)), c(ps, 0, 14.4), tolerance = 1e-6)
  revised <- update(f, grossMargins = c(.2, .1, NA))
  expect_equal(unname(getParms(revised)$supplyElasticity), c(4, 9, 4))
  expect_true(all(checkEquilibrium(simulate(f, counterfactual(capacity = c(8, Inf, Inf))))$status == "pass"))
})

test_that("auxiliary demand comes from explicit conduct, with separate diagnostics", {
  for (k in c("moncom", "bertrand")) {
    f <- armington(c(x = 1, y = 2), shares = c(.5, .5), insideSize = 100,
      ownerPre = 1:2, calibration = k, margins = c(.25, .25), supplyElasticity = 3)
    # m = 1/gamma or 1/(gamma - (gamma - 1)*.5).
    expect_equal(getParms(f)$substitution, if (k == "moncom") 4 else 7, tolerance = 1e-5)
    expect_equal(unname(calcMargins(f)), c(0, 0))
    expect_equal(f@diagnostics$auxiliary$conduct, k)
    expect_lt(max(abs(calcDiagnostics(f)[["Auxiliary margin (pp)"]])), .001)
    expect_gt(getParms(update(f, margins = c(.2, .2)))$substitution, getParms(f)$substitution)
  }
  # Unequal tariff retention within the first owner's portfolio.
  g <- armington(1:3, shares = c(.2, .3, .5), insideSize = 100,
    owner = c("X", "X", "Y"), calibration = "bertrand", tariffPre = c(.1, .2, .3),
    margins = c(.39, .4075, .4), supplyElasticity = 2)
  expect_equal(getParms(g)$substitution, 4, tolerance = 1e-4)
  # All-inside spending can sum to slightly more than one in floating point.
  p <- c(1.3, 2.4, 3.2, 1.7)
  q <- c(15, 37, 38, 20)
  expect_equal(unname(calcQuantities(armington(p, q, margins = rep(.25, 4),
    calibration = "moncom", supplyElasticity = 3))), q)
})

test_that("unidentified and contradictory inputs are rejected", {
  p <- c(a = 1, b = 2)
  q <- c(30, 20)
  m <- c(.25, .3)
  expect_error(armington(p, q, grossMargins = m), "substitution")
  expect_error(armington(p, q, margins = m, supplyElasticity = 2), "explicitly")
  expect_error(armington(p, q, margins = m, calibration = "bertrand",
    ownerPre = c(a = "A"), supplyElasticity = 2), "complete ownership")
  expect_error(armington(p, q, margins = m, calibration = "moncom",
    grossMargins = m), "independent")
  expect_error(armington(p, q, 4, 2, grossMargins = m), "only one")
  expect_error(armington(p, q, 4, grossMargins = c(.1, NA)), "every source")
  expect_error(armington(p, q, 4, grossMargins = c(1, .1)), "grossMargins")
  expect_error(armington(p, q, 4, 2, shares = m), "either quantities")
  expect_error(armington(p, shares = m, insideSize = 10, gamma = 4, supplyElasticity = 2), "sum")
  expect_error(armington(p, shares = c(.5,.5), gamma = 4, supplyElasticity = 2), "insideSize")
  expect_error(armington(p, q, 4, 2, gamma = 3), "either")
  for (alpha in list(.1, FALSE, "0"))
    expect_error(specify("ces", "armington", p, list(gamma = 4, alpha = alpha),
                         quantities = q, supplyElasticity = 2), "outside")
  expect_error(specify("ces", "armington", p, list(gamma = 4, meanval = 1:2),
                       quantities = q, supplyElasticity = 2), "meanval")
})
