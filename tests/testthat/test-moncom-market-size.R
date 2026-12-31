test_that("CES market elasticity preserves sales and scales tariff welfare by total spending", {
  p <- c(1, 1.25, 1)
  q <- c(120, 20, 25)
  sigma <- 1.5
  s0 <- .2
  spending <- sum(p * q) / (1 - s0)
  fit <- calibrate("ces", "moncom", prices = p, quantities = q,
                   margins = rep(1 / sigma, 3), tariffPre = c(0, .2, 0),
                   mktElast = -1 - (sigma - 1) * s0)
  z <- simulate(fit, counterfactual(duty = c(0, .10, 0)))
  # Hicksian price index including the outside good at its unchanged price.
  ratio <- c(1, 1.10 / 1.25, 1)
  mass <- s0 + sum(p * q / spending * ratio^(1 - sigma))
  expect_equal(unname(calcQuantities(fit)), q)
  expect_equal(sum(calcShares(z, revenue = TRUE)), 1 - s0)
  expect_equal(unname(calcQuantities(z, FALSE)), q * ratio^(-sigma) / mass)
  expect_equal(as.numeric(CV(z)), spending * (mass^(1 / (1 - sigma)) - 1))
})

test_that("Logit outside demand inferred from elasticity preserves volumes and the welfare scale", {
  p <- c(2, 3, 4)
  q <- c(20, 30, 50)
  markup <- .4
  s0 <- .25
  z <- monopolistic_competition_tariff("logit", p, q, markup / p,
    mktElast = -s0 * weighted.mean(p, q) / markup, tariffPost = c(0, .2, 0))
  # Gross price increases by the duty on the physical cost, markup stays fixed.
  odds <- exp(-c(0, .25 * (p[2] - markup), 0) / markup)
  mass <- s0 + (1 - s0) * weighted.mean(odds, q)
  expect_equal(unname(calcQuantities(z)), q)
  expect_equal(sum(calcShares(z)), 1 - s0)
  expect_equal(unname(calcQuantities(z, FALSE)), q * odds / mass)
  expect_equal(as.numeric(CV(z)), -sum(q) / (1 - s0) * markup * log(mass))
})

test_that("noisy CES outside-share and margin moments cannot resize observed sales", {
  p <- c(2, 2.5, 3, 4)
  q <- rep(10, 4)
  z <- monopolistic_competition_tariff("ces", p, q, c(.5, .4, NA, .25),
                                        mktElast = -2, mktSize = 65)
  expect_equal(unname(calcQuantities(z)), q)
  expect_equal(sum(calcShares(z, revenue = TRUE)), 1 - 1 / (z@slopes$gamma - 1))
  # A second fit must use the original outside-share observation.
  expect_equal(antitrust::calcSlopes(z)@slopes, z@slopes)
})
