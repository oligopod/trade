test_that("standard simulations validate options and apply partial controls", {
  b <- antitrust::beer
  args <- list(demand = "logit", prices = b$prices, quantities = 100 * b$shares,
               margins = b$margins, owner = b$ownerPre, labels = b$product)
  fit <- do.call(calibrate, c(list(conduct = "bertrand"), args))
  tau <- c(.12, rep(0, nrow(b) - 1))
  cf <- counterfactual(tariff = tau)
  expect_error(simulate(fit, tarifPost = tau), "tarifPost")
  expect_error(simulate(fit, tariffPost = tau, control.eq = list(maxit = 1L)), "control.eq")
  expect_error(simulate(fit, cf, bogus = 1), "bogus")
  expect_error(simulate(fit, cf, NULL, NULL, NULL, NULL, FALSE, 1), "nonempty names")
  expect_error(simulate(fit, tariffPost = tau, capacitiesPost = 1), "capacitiesPost")

  result <- simulate(fit, tariffPost = tau, control.equ = list(maxit = 500L))
  expect_identical(result@control.equ, utils::modifyList(fit@model@control.equ, list(maxit = 500L)))
  expect_identical(fit@model@control.equ$maxit, 2000L)
  expect_error(simulate(fit, tariffPost = tau, control.equ = list(tol = NaN)), "ftol")
  expect_error(simulate(fit, tariffPost = tau, control.equ = list(maxitt = 1L)), "maxitt")
  expect_error(do.call(bertrand_tariff, c(args, list(control.equ = list(maxitt = 1L)))), "maxitt")

  quota <- do.call(calibrate, c(list(conduct = "bertrand", policy = "quota"), args))
  expect_error(simulate(fit, tariffPost = tau, bargpowerPost = .5), "bargpowerPost")
  expect_error(simulate(quota, quotaPost = rep(Inf, nrow(b)),
                        control.equ = list(price_domain = "rael")), "price_domain")
  unlimited <- simulate(quota, quotaPost = rep(Inf, nrow(b)),
                        control.equ = list(price_domain = "real"))
  expect_identical(unlimited@control.equ$price_domain, "real")
  expect_equal(unlimited@quotaPost, rep(Inf, nrow(b)))

  path <- simulate(fit, add_step(cf, tariff = tau / 2), control.equ = list(maxit = 500L))
  expect_error(simulate(path, cf, tarifPost = tau), "tarifPost")
  expect_error(simulate(path, cf, control.equ = list(maxit = 100L)), "control.equ")
  resumed <- simulate(path, counterfactual(tariff = tau / 3))
  expect_identical(final_result(resumed)@control.equ, result@control.equ)
  expect_equal(final_result(resumed)@pricePost,
               simulate(fit, tariffPost = tau / 3)@pricePost)
  direct <- do.call(bertrand_tariff, c(args, list(tariffPost = tau, control.equ = list(maxit = 500L))))
  expect_identical(direct@control.equ, result@control.equ)
  expect_equal(direct@pricePost, result@pricePost)
})

test_that("tariff validation distinguishes omitted schedules and missing entries", {
  b <- antitrust::beer
  fit <- with(b, calibrate("logit", "bertrand", prices = prices, quantities = 100 * shares,
                           margins = margins, owner = ownerPre))
  expect_equal(simulate(fit)@tariffPost, rep(0, nrow(b)))
  missing_tariff <- c(NA_real_, rep(0, nrow(b) - 1))
  expect_error(simulate(fit, tariffPost = missing_tariff), "'tariffPost'.*missing")
  expect_error(simulate(fit, counterfactual(tariff = missing_tariff)), "'tariffPost'.*missing")
  args <- cournot_benchmark()$args
  matrix_fit <- do.call(calibrate, c(list(demand = "linear", conduct = "cournot"),
                                     args[names(args) != "demand"]))
  expect_equal(simulate(matrix_fit)@tariffPost, args$tariffPre)
  invalid <- args$tariffPre
  invalid[1, 2] <- NA_real_
  expect_error(simulate(matrix_fit, tariffPost = invalid), "'tariffPost'.*missing")
  args$tariffPre <- invalid
  expect_error(do.call(cournot_tariff, args), "'tariffPre'.*missing")
})

test_that("price-length errors identify the short input", {
  b <- antitrust::beer
  args <- list(demand = "logit", prices = b$prices[-1L], quantities = 100 * b$shares,
               margins = b$margins, owner = b$ownerPre)
  expect_error(do.call(calibrate, c(list(conduct = "bertrand"), args)), "'prices'.*expected 6")
  expect_error(do.call(bertrand_tariff, args), "'prices'.*expected 6")
  args <- cournot_benchmark()$args
  args$prices <- args$prices[1L]
  expect_error(do.call(cournot_tariff, args), "'prices'.*expected 2")
})

test_that("auction comparison applies the probability of winning once", {
  b <- antitrust::beer
  tau <- c(.12, 0, 0, 0, 0, .18)
  volume <- 100
  result <- suppressWarnings(with(b, auction2nd_tariff(
    "logit", prices, volume * shares, prices * margins, owner = ownerPre,
    tariffPost = tau, labels = product
  )))
  effective_cost <- result@mcPre / (1 - tau)
  cost_change <- effective_cost - result@mcPre
  score <- result@slopes$meanval + result@slopes$alpha * cost_change
  probability <- exp(score) / (sum(exp(score)) + as.integer(is.na(result@normIndex)))
  firm_probability <- vapply(b$ownerPre, function(firm) {
    sum(probability[b$ownerPre == firm])
  }, numeric(1))
  conditional_price <- effective_cost +
    log1p(-firm_probability) / (result@slopes$alpha * firm_probability)
  expected_quantity <- volume * probability
  profit <- expected_quantity * (conditional_price * (1 - tau) - result@mcPre)
  duty <- expected_quantity * conditional_price * tau
  outcomes <- c("price", "quantity", "profit", "government_revenue")
  products <- compare(result, market = FALSE, outcomes = outcomes)
  totals <- compare(result, outcomes = outcomes[-1])
  expect_equal(products$post, unname(c(conditional_price, expected_quantity, profit, duty)))
  expect_equal(totals$post, c(sum(expected_quantity), sum(profit), sum(duty)))
})

test_that("bargaining comparison distinguishes physical units and CES expenditure", {
  b <- antitrust::beer
  tau <- c(.12, 0, 0, 0, 0, .18)
  for (demand in c("logit", "ces")) {
    result <- suppressWarnings(with(b, bargaining_tariff(
      demand, prices, shares, margins, owner = ownerPre, insideSize = 100,
      tariffPost = tau, labels = product
    )))
    price <- result@pricePost
    if (demand == "logit") {
      weight <- exp(result@slopes$meanval + result@slopes$alpha * (price - result@priceOutside))
      outside <- as.integer(is.na(result@normIndex))
      gross <- 100 * price * weight / (sum(weight) + outside)
    } else {
      weight <- result@slopes$meanval * price^(1 - result@slopes$gamma)
      outside <- if (is.na(result@normIndex)) result@priceOutside^(1 - result@slopes$gamma) else 0
      gross <- result@mktSize * weight / (sum(weight) + outside)
    }
    quantity <- gross / price
    profit <- (1 - tau) * gross - result@mcPre * quantity
    duty <- tau * gross
    products <- compare(result, market = FALSE,
                        outcomes = c("quantity", "profit", "government_revenue"))
    expect_equal(products$post, unname(c(quantity, profit, duty)))
  }
})
