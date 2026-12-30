arm_fit <- function(d = -1.7, s = 2.6, e = c(2, 5)) {
  armington(c(home = 7, import = 15), c(90, 32), s, e, d, tariff_rate(c(0, .25)))
}

test_that("Armington is a native CES calibration with source-level market clearing", {
  row <- subset(supportedModels(), conduct == "armington")
  expect_equal(row$id, "ces::armington")
  expect_true(with(row, calibrate && simulate && entry && exit && ownership &&
                     costs && quality && tariff && quota && path && welfare && !promote))
  f <- arm_fit()
  expect_s4_class(f, "TradeFit")
  expect_equal(calcPrices(f, producer = TRUE), c(home = 7, import = 12))
  expect_equal(calcQuantities(f), c(home = 90, import = 32))
  expect_equal(calcMC(f), calcPrices(f, producer = TRUE))
  expect_equal(sum(calcShares(f)), 1)
  expect_true(all(checkEquilibrium(f)$status == "pass"))
  spec <- model_spec("ces", "armington")
  other <- calibrate_model(spec, prices = c(7, 15), quantities = c(90, 32),
    substitution = 2.6, supplyElasticity = c(import = 5, home = 2),
    labels = c("home", "import"), tariffPre = c(import = .2, home = 0))
  expect_equal(other@model, update(f, demandElasticity = -1)@model)
  same <- simulate(f, counterfactual(duty = c(import = .25, home = 0)))
  expect_s4_class(same, "Armington")
  expect_equal(unname(calcPriceDelta(same)), c(0, 0))
  expect_equal(CV(same), 0)
  expect_equal(calcQuantities(same, FALSE), calcQuantities(f))
})

test_that("asymmetric prices and welfare agree with independent direct solutions", {
  # Simultaneous source equations in net prices, with numerical integration
  # of demand and supply to obtain the surplus changes.
  r <- simulate(arm_fit(), counterfactual(duty = c(.15, .08)))
  expect_equal(unname(calcPrices(r, FALSE)), c(7.41789100802, 13.60168936465))
  expect_equal(unname(calcQuantities(r, FALSE)), c(76.420811398, 40.74639882))
  expect_equal(unname(calcPrices(r, FALSE, TRUE)), c(6.450340007, 12.594156819))
  w <- tariff_welfare(r)
  expect_equal(w$monetary_consumer_change, 15.858727388)
  expect_equal(w$physical_producer_surplus_delta, -24.158838199)
  expect_equal(w$importing_government_revenue_delta, 18.994355493)
  expect_true(all(checkEquilibrium(r, "full")$status == "pass"))
  r@post$quantity[1] <- r@post$quantity[1] * 1.1
  expect_true(any(checkEquilibrium(r)$status == "fail"))
})

test_that("fixed expenditure, Cobb-Douglas and flat supply have analytic limits", {
  for (s in c(.7, 1, 1 + 1e-8, 2.6)) {
    a <- simulate(arm_fit(-1, s, c(2, Inf)), tariffPost = c(0, 0))
    expect_equal(sum(calcRevenues(a, FALSE)), 1110)
    expect_equal(unname(calcPrices(a, FALSE)[2]), 12)
    expect_true(all(checkEquilibrium(a)$status == "pass"))
  }
  cd <- simulate(arm_fit(-1, 1), tariffPost = c(0, 0))
  expect_equal(calcRevenues(cd, TRUE), calcRevenues(cd, FALSE))
  flat <- simulate(arm_fit(-1, 2.6, c(Inf, Inf)), tariffPost = c(0, 0))
  expect_equal(unname(calcPrices(flat, FALSE)), c(7, 12))
  expect_equal(sum(calcProducerSurplus(flat, FALSE)), 0)
  expect_equal(calcPriceDelta(flat, market = TRUE, index = "laspeyres"), -96 / 1110)
})

test_that("ownership pools surplus and only efficiencies shift competitive supply", {
  f <- arm_fit()
  merger <- counterfactual(ownership = c(import = "home"))
  merged <- simulate(f, merger)
  expect_identical(calcPrices(merged, FALSE), calcPrices(f))
  expect_identical(calcQuantities(merged, FALSE), calcQuantities(f))
  expect_equal(unique(tariff_accounts(merged)$firm), "home")
  expect_equal(tariff_welfare(merged)$physical_producer_surplus_delta, 0)
  save <- counterfactual(costs = c(import = -.10))
  combined <- simulate(f, combine_counterfactuals(merger, save))
  expect_equal(calcPrices(combined, FALSE), calcPrices(simulate(f, save), FALSE))
  expect_lt(calcPriceDelta(combined)[2], 0)
  expect_true(all(checkEquilibrium(combined)$status == "pass"))
  expect_equal(nrow(compare(merger = merged, efficient = combined, outcomes = "price")), 2L)
})

test_that("entry, exit, quality and named ownership survive path resumption", {
  f <- arm_fit()
  entrant <- antitrust::entrant("new", meanval = .12, cost = 6,
                                supplyElasticity = 3, tariff = .1)
  entry <- counterfactual(entry = entrant, ownership = c(new = "home"))
  exit <- counterfactual(exit = "new")
  path <- simulate(f, add_step(entry, exit))
  one <- result_at(path, 1)
  expect_lt(CV(one), 0)
  expect_equal(tariff_accounts(one, TRUE)["new", "q"], 0)
  expect_equal(tariff_accounts(one)["new", "firm"], "home")
  expect_equal(tariff_accounts(one)["new", "tau"], .1)
  expect_equal(calcQuantities(final_result(path), FALSE)[1:2], calcQuantities(f))
  expect_equal(CV(one) + CV(final_result(path)), 0, tolerance = 1e-8)
  shock <- counterfactual(quality = c(home = .12), costs = c(import = -.05))
  a <- simulate(path, shock)
  b <- simulate(f, add_step(add_step(entry, exit), shock))
  expect_equal(tariff_accounts(final_result(a)), tariff_accounts(final_result(b)))
  expect_true(all(checkEquilibrium(a)$status == "pass"))
  expect_equal(tariff_accounts(final_result(a))["new", "producer_profit"], 0)
  expect_lt(CV(final_result(a)), 0)
  expect_equal(calcQuantities(final_result(a), TRUE), calcQuantities(final_result(path), FALSE))
  expect_error(simulate(path, counterfactual(costs = c(new = -.1))), "inactive")
})

test_that("matched quotas produce the same buyer prices and shift tariff revenue to sellers", {
  f <- armington(c(7, 12), c(90, 32), 2.6, c(2, 5))
  tax <- simulate(f, counterfactual(duty = c(0, .25)))
  cap <- unname(calcQuantities(tax, FALSE))
  limited <- simulate(f, counterfactual(quota = c(Inf, cap[2] / 32)))
  capacity <- simulate(f, counterfactual(capacity = c(Inf, cap[2])))
  expect_equal(calcPrices(limited, FALSE), calcPrices(tax, FALSE))
  expect_equal(unname(calcQuantities(limited, FALSE)), cap)
  expect_equal(calcPrices(limited, FALSE), calcPrices(capacity, FALSE))
  expect_equal(tariff_welfare(limited)$physical_plus_government_delta,
               tariff_welfare(tax)$physical_plus_government_delta)
  expect_true(all(checkEquilibrium(limited)$status == "pass"))
  expect_gt(calcMargins(limited, FALSE)[2], 0)
  expect_equal(sum(tariff_accounts(limited)$government_revenue), 0)
  expect_equal(calcPriceDelta(simulate(f, quotaPost = c(2, Inf))), c(Source1 = 0, Source2 = 0))
})

test_that("Armington rejects ambiguous inputs and unsupported changes", {
  expect_error(arm_fit(e = c(0, 1)), "supplyElasticity")
  expect_error(arm_fit(s = 0), "substitution")
  expect_error(arm_fit(d = .2), "demandElasticity")
  expect_error(armington(c(1, 2), c(0, 1), 2, c(1, 1)), "positive")
  expect_error(armington(c(1, 2), c(a = 2, a = 2), 2, c(1, 1)), "names")
  expect_error(simulate(arm_fit(), tariffPost = c(0, 1)), "less than")
  expect_error(simulate(arm_fit(), counterfactual(exit = 1:2)), "active")
  expect_error(simulate(arm_fit(), counterfactual(bargaining = .7)), "does not support")
  expect_error(simulate(arm_fit(), counterfactual(entry = antitrust::entrant("new", .2, 1))),
               "supplyElasticity")
  expect_error(simulate(arm_fit(s = 1), counterfactual(exit = 1)), "substitution")
  expect_error(simulate(arm_fit(), counterfactual(quality = c(no = .1))), "labels")
})

test_that("near-unit substitution preserves calibration and named exits align", {
  for (s in c(1 - 1e-12, 1 + 1e-15)) {
    f <- armington(rep(1, 3), c(.46, .96, .45), s, 1:3, -.5)
    expect_true(all(checkEquilibrium(f)$status == "pass"))
    expect_equal(unname(calcPriceDelta(simulate(f, counterfactual(duty = 0)))), numeric(3))
  }
  f <- arm_fit()
  r <- simulate(f, counterfactual(exit = c(import = FALSE, home = TRUE)))
  expect_equal(tariff_accounts(r)$active, c(TRUE, FALSE))
  r@post$quantity[2] <- .5
  expect_true(any(checkEquilibrium(r)$status == "fail"))
  expect_error(simulate(f, subset = 2), "logical")
  expect_error(simulate(f, subset = c(a = TRUE, b = FALSE)), "labels")
  fixed <- arm_fit(d = 0)
  expect_equal(calcQuantities(simulate(fixed, quotaPost = c(1.1, 1.2)), FALSE),
               calcQuantities(fixed))
  expect_error(simulate(fixed, quotaPost = c(.5, .8)), "fixed aggregate")
})

test_that("entrant duties can be imposed at entry or in a later step", {
  f <- arm_fit()
  add <- function(t) antitrust::entrant("new", .12, 6, supplyElasticity = 3, tariff = t)
  a <- simulate(f, counterfactual(entry = add(.2)))
  b <- simulate(f, counterfactual(entry = add(0), tariff = c(0, .2, .2)))
  c <- simulate(f, add_step(counterfactual(entry = add(0)), tariff = c(0, .2, .2)))
  expect_equal(tariff_accounts(a), tariff_accounts(b))
  expect_equal(tariff_accounts(a), tariff_accounts(final_result(c)))
  expect_equal(CV(a), CV(result_at(c, 1)) + CV(final_result(c)))
})

test_that("joint capacity, quota, tariff, ownership, quality and efficiency shocks clear", {
  f <- armington(c(5, 10, 15), c(30, 40, 90), 2.4, c(3, 4, 6), -1.4,
                 tariffPre = c(0, .1, .2), labels = letters[1:3])
  z <- simulate(f, counterfactual(ownership = c("x", "x", "y"), costs = c(a = -.15, b = -.1),
    duty = c(0, .33, .1), quality = c(c = .2), capacity = c(22, 200, Inf),
    quota = c(Inf, Inf, 78 / 90)))
  # Independent simultaneous solution with two binding ceilings.
  expect_equal(unname(calcPrices(z, FALSE)), c(5.77598200038, 10.53561022954, 17.43852816476))
  expect_equal(unname(calcQuantities(z, FALSE)), c(22, 36.5891342113, 78))
  expect_equal(CV(z), 68.0858561338)
  expect_true(all(checkEquilibrium(z)$status == "pass"))
  expect_equal(calcMargins(z, FALSE, level = TRUE), calcPrices(z, FALSE, TRUE) - calcMC(z, FALSE))
  expect_equal(calcPriceDelta(z, party = TRUE, levels = TRUE),
               weighted.mean((calcPrices(z, FALSE) - calcPrices(z))[1:2], calcQuantities(z, FALSE)[1:2]))
  expect_equal(unname(rowSums(elast(z, FALSE))), rep(-1.4, 3))
  expect_equal(unname(diag(diversion(z, FALSE))), rep(-1, 3))
  direct <- simulate(f, ownerPost = c("x", "x", "y"), mcDelta = c(a = -.15))
  expect_equal(tariff_accounts(direct), tariff_accounts(simulate(f,
    counterfactual(ownership = c("x", "x", "y"), costs = c(a = -.15)))))
})

test_that("Section 232 uses national inputs and reproduces the competitive benchmark", {
  for (i in 1:2) {
    x <- trade::section232[i, ]
    rates <- c(0, x$duty, 0)
    fit <- armington(1 + rates, c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered)),
                     x$substitution, c(x$domesticSupply, rep(x$importSupply, 2)),
                     tariffPre = tariff_rate(rates))
    r <- simulate(fit, counterfactual(duty = numeric(3)))
    effect <- 100 * (calcQuantities(r) / calcQuantities(r, FALSE) - 1)
    expect_equal(unname(round(effect[1:2], 2)), list(c(1.01, -25.01), c(4.69, -29.83))[[i]])
    expect_lt(abs(effect[2] - x$coveredQuantityEffect), c(1.34, .04)[i])
    expect_equal(sum(calcRevenues(r)), sum(calcRevenues(r, FALSE)))
    flat <- simulate(update(fit, supplyElasticity = rep(Inf, 3)), counterfactual(duty = numeric(3)))
    expect_equal(unname(round(100 * (calcQuantities(flat)[2] / calcQuantities(flat, FALSE)[2] - 1), 2)),
                 c(-27.12, -38.28)[i])
  }
})
