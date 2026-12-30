test_that("BLP tariff comparisons preserve the baseline and value post-policy flows", {
  p <- c(2, 2.5, 3)
  mu <- c(.5, .2, -.1)
  nodes <- c(-1, 1)
  weights <- c(.3, .7)
  demand <- function(prices, delta) {
    draw <- vapply(nodes, function(z) {
      w <- exp(delta + (-1.5 + .2 * z) * prices)
      w / (1 + sum(w))
    }, numeric(3))
    as.numeric(draw %*% weights)
  }
  shares <- demand(p, mu)
  tau <- rep(.05, 3)
  for (conduct in c("bertrand", "cournot", "bargaining", "auction2nd")) {
    fit <- specify(
      "blp", conduct, prices = p, shares = shares, s0 = 1 - sum(shares),
      owner = LETTERS[1:3], labels = letters[1:3], insideSize = 100 * sum(shares),
      parameters = list(alphaMean = -1.5, sigma = .2, meanval = mu),
      integration = "provided", draws = nodes, integrationWeights = weights,
      bargpowerPre = rep(.5, 3), output = TRUE
    )
    result <- simulate(fit, counterfactual(tariff = tau, quality = c(a = .1)))
    expect_equal(unname(calcShares(result, TRUE)), shares, tolerance = 1e-8)
    expect_equal(unname(result@slopes$meanval), mu + c(log1p(.1), 0, 0))
    price <- result@pricePost
    q <- calcQuantities(result, FALSE)
    if (conduct != "auction2nd")
      expect_equal(unname(q), 100 * demand(price, mu + c(log1p(.1), 0, 0)),
                   tolerance = 1e-7)
    revenue <- price * q * tau
    profit <- q * ((1 - tau) * price - result@mcPre)
    products <- compare(result, market = FALSE,
                        outcomes = c("price", "quantity", "profit", "government_revenue"))
    expect_equal(products$post, unname(c(price, q, profit, revenue)), tolerance = 1e-7)
    expect_equal(compare(result, outcomes = c("profit", "government_revenue"))$post,
                 c(sum(profit), sum(revenue)), tolerance = 1e-7)
    if (conduct == "bargaining") {
      smaller <- simulate(fit, counterfactual(exit = "c", quality = c(a = .1), tariff = tau))
      expect_true(is.na(smaller@pricePost[3]))
      expect_equal(smaller@pricePost[1:2] - smaller@mcPost[1:2],
                   calcMargins(smaller, pre = FALSE, level = TRUE)[1:2],
                   tolerance = 1e-6, ignore_attr = TRUE)
      power <- c(.4, .5, .6)
      changed <- simulate(fit, counterfactual(bargaining = power, tariff = tau))
      legacy <- simulate(fit, bargpowerPost = power, tariffPost = tau)
      expect_equal(changed@pricePost, legacy@pricePost)
      expect_gt(max(abs(changed@pricePost - simulate(fit, tariffPost = tau)@pricePost)), 1e-4)
      expect_error(simulate(fit, counterfactual(bargaining = c(.5, .7))), "per product")
    }
    if (conduct %in% c("auction2nd", "bargaining")) {
      method <- methods::selectMethod("CV", class(result)[1L])
      welfare <- compare(result, outcomes = "consumer_welfare")$delta
      if (as.character(method@defined)[1L] %in% c("Auction2ndLogit", "Logit"))
        expect_true(is.na(welfare))
      else
        expect_equal(welfare, -sum(CV(result)))
    }
  }
})

test_that("input BLP comparison values the buyer's marginal surplus", {
  p <- c(1, 1.2, 1.4)
  shares <- c(.1, .2, .3)
  fit <- specify(
    "blp", "bertrand", prices = p, shares = shares, s0 = .4,
    parameters = list(alphaMean = 1.5, sigma = 0, meanval = log(shares / .4) - 1.5 * p),
    owner = LETTERS[1:3], labels = letters[1:3], insideSize = 60,
    integration = "provided", draws = c(-1, 1), integrationWeights = c(.5, .5),
    output = FALSE
  )
  result <- simulate(fit, tariffPost = numeric(3))
  products <- compare(result, market = FALSE, outcomes = c("price", "profit", "margin"))
  # Single-product monopsonists pay a markdown of 1 / (alpha * (1 - share)).
  markdown <- 1 / (1.5 * (1 - shares))
  expected <- c(p, 100 * shares * markdown, markdown / p)
  expect_equal(products$pre, expected, tolerance = 1e-6)
  expect_equal(products$post, expected, tolerance = 1e-6)
  expect_true(all(products$unit[products$outcome == "price"] == "input price"))
  expect_true(is.na(compare(result, outcomes = "consumer_welfare")$delta))

  tau <- c(.05, .08, .1)
  changed <- simulate(fit, tariffPost = tau)
  q <- calcQuantities(changed, FALSE)
  markdown <- p + markdown - (1 - tau) * changed@pricePost
  expect_equal(compare(changed, market = FALSE, outcomes = "profit")$post,
               unname(q * markdown), tolerance = 1e-6)
})
