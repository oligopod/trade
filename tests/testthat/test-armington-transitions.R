test_that("only the four approved tariff directions involve Armington", {
  routes <- .trade_transition_registry()
  pairs <- vapply(routes, function(x) paste(x$from, x$to), character(1))
  expect_setequal(grep("armington", pairs, value = TRUE),
    c("ces::armington ces::moncom", "ces::armington ces::bertrand",
      "ces::moncom ces::armington", "ces::bertrand ces::armington"))
})

test_that("both Section 232 markets round trip at unchanged prices and purchases", {
  for (i in seq_len(nrow(section232))) {
    x <- section232[i, ]
    p <- c(home = 1, covered = 1 + x$duty, other = 1)
    q <- c(x$domestic, x$imports * x$covered, x$imports * (1 - x$covered))
    e <- c(home = x$domesticSupply, covered = x$importSupply, other = x$importSupply)
    tau <- tariff_rate(c(0, x$duty, 0))
    a <- armington(p, q, x$substitution, e, tariffPre = tau)
    cut <- counterfactual(duty = rep(0, 3))
    for (conduct in c("moncom", "bertrand")) {
      b <- respecify(a, conduct = conduct)
      expect_equal(b@model@tariffPre, tau)
      expect_equal(as.numeric(calcPrices(b)), unname(p))
      expect_equal(as.numeric(calcQuantities(b)), q)
      expect_equal(names(calcPrices(b)), names(p))
      # With one product per firm, the absolute perceived own elasticity
      # is s in moncom and s - (s - 1) * spending share in Bertrand.
      s <- x$substitution
      share <- p * q / sum(p * q)
      elasticity <- if (conduct == "moncom") s else s - (s - 1) * share
      expect_equal(as.numeric(calcMC(b)), unname(p * (1 - 1 / elasticity)))
      back <- respecify(b, conduct = "armington", supplyElasticity = rev(e))
      expect_equal(getParms(back)$supplyElasticity, e)
      expect_equal(calcMC(back), calcPrices(a, producer = TRUE))
      expect_equal(calcQuantities(simulate(back, cut), FALSE),
                   calcQuantities(simulate(a, cut), FALSE))
      again <- respecify(back, conduct = conduct)
      expect_equal(calcMC(again), calcMC(b))
      expect_equal(calcPrices(simulate(again, cut), FALSE),
                   calcPrices(simulate(b, cut), FALSE))
      if (conduct == "moncom") {
        flat <- respecify(b, conduct = "armington", supplyElasticity = rep(Inf, 3))
        expect_equal(calcQuantities(simulate(flat, cut), FALSE),
                     calcQuantities(simulate(b, cut), FALSE))
      }
    }
  }
})

test_that("conversions retain multiproduct ownership and reject incompatible inputs", {
  a <- armington(c(a = 2, b = 4, c = 3), c(1, 3, 4), 3, 1:3,
                 owner = c("F", "F", "G"))
  for (conduct in c("moncom", "bertrand")) {
    f <- respecify(a, conduct = conduct)
    expect_error(respecify(f, conduct = "armington"), "supplyElasticity")
    common <- respecify(f, conduct = "armington", supplyElasticity = 2)
    expect_equal(unname(getParms(common)$supplyElasticity), rep(2, 3))
    expect_error(respecify(f, conduct = "armington", supplyElasticity = c(2, 3)),
                 "one value per source")
    expect_error(respecify(f, conduct = "armington", supplyElasticity = -1:-3), "positive")
    back <- respecify(f, conduct = "armington", supplyElasticity = 1:3)
    expect_equal(back@model@pre$owner, a@model@pre$owner)
    expect_equal(calcQuantities(back), calcQuantities(a))
    expect_error(respecify(a, conduct = conduct, gamma = 3), "No other inputs")
    expect_error(respecify(update(a, demandElasticity = -2), conduct = conduct), "fixed spending")
    expect_error(respecify(update(a, substitution = 1), conduct = conduct), "substitution")
  }
  expect_error(respecify(a, conduct = "cournot"), "standard tariff")
  expect_error(respecify(a, demand = "logit", conduct = "moncom"), "standard tariff")
  expect_error(respecify(update(a, owner = rep("one", 3)), conduct = "bertrand"),
               "two independent owners")
  outside <- specify("ces", "bertrand", prices = c(2, 3, 4), owner = letters[1:3],
                     parameters = list(alpha = .5, gamma = 3, meanval = c(2, 3, 4)))
  expect_error(respecify(outside, conduct = "armington", supplyElasticity = 1:3),
               "outside good")
})

test_that("negligible rounding in fitted inside spending leaves the market convertible", {
  set.seed(177)
  for (i in seq_len(11)) {
    p <- runif(4, 1, 3)
    q <- runif(4, 1, 3)
  }
  fit <- calibrate("ces", "moncom", prices = p, quantities = q,
                   margins = rep(.3, 4))
  a <- respecify(fit, conduct = "armington", supplyElasticity = rep(3, 4))
  expect_equal(as.numeric(calcQuantities(a)), q)
})

test_that("a negative cost stationary point is not a valid CES Bertrand equilibrium", {
  a <- armington(c(2, 1.1, 1.5), c(30, 50, 3), 2, rep(3, 3),
                 tariffPre = c(0, .3, 0), owner = c("m", "m", "n"))
  expect_error(suppressWarnings(respecify(a, conduct = "bertrand")),
               "positive marginal costs")
})

test_that("promoted CES fits preserve purchases and margins use the target conduct", {
  for (conduct in c("moncom", "bertrand")) {
    f <- antitrust::calibrate("ces", conduct, prices = c(1, 2),
      shares = c(.5, .5), margins = c(.25, .25), ownerPre = c("A", "B"),
      insideSize = 100)
    promoted <- suppressWarnings(as_trade_fit(f, route = "standard", tariffPre = c(0, .2)))
    a <- respecify(promoted, conduct = "armington", supplyElasticity = c(2, 5))
    expect_equal(getParms(a)$substitution, if (conduct == "moncom") 4 else 7,
                 tolerance = 1e-5)
    expect_equal(unname(calcQuantities(a)), c(50, 25))
    expect_equal(unname(calcMC(a)), c(1, 1.6))
    expect_equal(unname(calcMargins(a)), c(0, 0))
    back <- respecify(a, conduct = conduct)
    expect_equal(unname(calcQuantities(back)), c(50, 25))
    expect_equal(unname(calcMargins(back)), c(.25, .25), tolerance = 1e-5)
  }
})
