method_market <- function() {
  armington(c(A = 4, B = 5, C = 2), c(10, 20, 30), 2.3, c(3, Inf, 4),
            tariffPre = c(0, .2, 0), owner = c("North", "North", "South"))
}

test_that("Armington reports its calibrated weights and supplied primitives", {
  fit <- method_market()
  pars <- antitrust::getParms(fit, digits = 3)
  expect_equal(pars$weight, c(A = .2, B = .5, C = .3))
  expect_equal(pars$mc, c(A = 4, B = 4, C = 2))
  expect_equal(pars$supplyElasticity, c(A = 3, B = Inf, C = 4))
  expect_equal(pars$substitution, 2.3)
  expect_equal(pars$demandElasticity, -1)
  expect_equal(calcQuantities(fit, market = TRUE), 60)
  expect_equal(calcRevenues(fit, market = TRUE), 200)
  expect_equal(calcSlopes(fit), fit)
  for (reader in list(getParms, hhi, elast, diversion, ownerToMatrix, ownerToVec)) {
    expect_error(reader(fit, pre = FALSE), "baseline")
  }
  d <- calcDiagnostics(fit)
  expect_identical(rownames(d), c("A", "B", "C"))
  expect_true(all(is.na(d[, c("Margins", "Market Elasticity")])))
  expect_equal(as.numeric(unlist(d[, c("Prices", "Shares", "Quantities")])), numeric(9))
  fit@model@reference$weight[1] <- .25
  expect_equal(calcDiagnostics(fit)$Shares[1], 20)
  expect_equal(calcDiagnostics(calcSlopes(fit))$Shares, numeric(3))
  expect_error(calcDiagnostics(fit, labels = c("x", "x", "z")), "unique")
})

test_that("HHI aggregates owner sales, even when prices do not change", {
  f <- method_market()
  expect_equal(ownerToVec(f), c(A = 1L, B = 1L, C = 2L))
  expect_equal(antitrust::hhi(f), 5000)
  expect_equal(hhi(f, revenue = TRUE, insideonly = FALSE), 5800)
  result <- simulate(f, counterfactual(ownership = c(C = "North")))
  expect_equal(hhi(result), 5000)
  expect_equal(hhi(result, FALSE), 10000)
  expect_equal(hhi(result, FALSE, revenue = TRUE), 10000)
  expect_equal(unname(ownerToMatrix(result, FALSE)), matrix(1, 3, 3))
  expect_identical(ownerToMatrix(result), ownerToMatrix(f))
  expect_equal(calcPrices(result, FALSE), calcPrices(f))
})

test_that("path methods separate observed inputs, entry, quality and exit", {
  f <- method_market()
  start <- counterfactual(quality = c(A = .1), duty = c(0, 0, .2))
  step <- add_step(start, entry = antitrust::entrant("D", .15, 3, supplyElasticity = 7))
  path <- simulate(f, add_step(step, exit = c("A", "B", "C")))
  x <- result_at(path, 2)
  y <- final_result(path)
  expect_equal(getParms(x)$weight, c(A = .22, B = .5, C = .3, D = 0))
  expect_equal(getParms(x, pre = FALSE)$weight, c(A = .22, B = .5, C = .3, D = .15))
  expect_identical(getParms(x, pre = FALSE), getParms(y))
  expect_equal(getParms(y, pre = FALSE)$weight, c(A = 0, B = 0, C = 0, D = .15))
  expect_equal(getParms(y, pre = FALSE)$mc, round(calcMC(y, FALSE), 10))
  expect_equal(calcDiagnostics(y)[1:3, ], calcDiagnostics(f))
  expect_true(all(is.na(calcDiagnostics(x)["D", ])))
  expect_identical(rownames(calcDiagnostics(x, labels = letters[1:4])), letters[1:4])
  expect_equal(getParms(calcSlopes(x), pre = FALSE), getParms(x, pre = FALSE))
  expect_equal(hhi(y), hhi(x, FALSE))
  expect_equal(hhi(y, FALSE), 10000)
  expect_equal(calcQuantities(y, FALSE, market = TRUE), sum(calcQuantities(y, FALSE)))
  expect_true(all(is.na(diversion(y, FALSE)[1:3, ])))
})

test_that("Armington diversion values lost and gained units at prevailing prices", {
  f <- method_market()
  x <- simulate(f, counterfactual(duty = c(0, .1, .08)))
  expect_equal(elast(f), elast(x))
  expect_equal(diversion(f), diversion(x))
  p <- calcPrices(x, FALSE)
  # At fixed spending, compute quantities directly from CES budget shares.
  demand <- function(z) {
    w <- c(.2, .5, .3) * (z/c(4, 5, 2))^(1-2.3)
    200 * w/sum(w)/z
  }
  for (i in 1:3) {
    step <- diag(3)[i, ] * 1e-5
    dq <- demand(p+step) - demand(p-step)
    expect_equal(diversion(x, FALSE)[i, ], -dq/dq[i], tolerance = 1e-7)
    expect_equal(diversion(x, FALSE, revenue = TRUE)[i, ], -(p*dq)/(p[i]*dq[i]),
                 tolerance = 1e-7)
  }
})

test_that("Armington plots use buyer units and respect availability and caps", {
  skip_if_not_installed("ggplot2")
  f <- method_market()
  x <- simulate(f, counterfactual(capacity = c(Inf, 10, Inf), exit = "C"))
  base <- plot(f)
  expect_s3_class(base, "ggplot")
  expect_equal(as.character(unique(base$data$stage)), "Baseline")
  expect_equal(unique(base$data$price[base$data$source == "B" & base$data$curve == "Supply"]), 5)
  steep <- plot(update(f, supplyElasticity = c(.0001, .3, Inf)))
  expect_true(all(is.finite(steep$data$price)))
  expect_lt(max(steep$data$price), 6)
  expect_error(plot(x, scale = 1), "scale")
  result <- plot(x, scale = .15)
  expect_silent(ggplot2::ggplot_build(result))
  dat <- result$data
  after <- dat[dat$stage == "After", ]
  expect_false(any(after$source == "C"))
  b <- after[after$source == "B" & after$curve == "Supply", ]
  expect_equal(max(b$quantity), 10)
  expect_gte(max(b$price), unname(calcPrices(x, FALSE)["B"]))
})

test_that("Armington readers cannot misreport a promoted game's effective costs", {
  native <- suppressWarnings(antitrust::specify("logit", "bertrand",
    prices = c(2, 2.2, 2.4), ownerPre = c("A", "A", "B"), insideSize = 100,
    parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2))))
  game <- as_trade_fit(native)
  expect_error(getParms(game), "Armington baseline")
  expect_error(hhi(game), "Armington baseline")
  expect_error(calcDiagnostics(game), "Armington baseline")
})
