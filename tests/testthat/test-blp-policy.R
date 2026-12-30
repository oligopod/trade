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
