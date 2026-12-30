section232_steel_fixture <- function() {
  steel <- subset(section232, metal == "Steel")
  quantity <- with(steel, c(
    Domestic = domestic,
    Covered = imports * covered,
    Uncovered = imports * (1 - covered)
  ))
  duty <- c(0, steel$duty, 0)
  price <- 1 + duty
  fit <- calibrate("ces", "moncom", prices = price, quantities = quantity,
    margins = rep(1 / steel$substitution, 3), tariffPre = tariff_rate(duty),
    labels = names(quantity))
  list(fit = fit, price = price, quantity = quantity, sigma = steel$substitution)
}

test_that("statutory Section 232 steel duties give the CES quantity responses", {
  steel <- section232_steel_fixture()
  duty <- c(.25, .10, 0)
  covered_change <- c(0, 19.895, 37.219)
  domestic_change <- c(0, -.898, -1.594)
  spending <- sum(steel$price * steel$quantity)
  expenditure_share <- steel$price * steel$quantity / spending
  for (i in seq_along(duty)) {
    result <- simulate(steel$fit, counterfactual(duty = c(0, duty[i], 0)))
    q_pre <- calcQuantities(result, pre = TRUE)
    q_post <- calcQuantities(result, pre = FALSE)
    p_post <- calcPrices(result, pre = FALSE)

    # With fixed total expenditure, CES demand scales each product's
    # relative-price response by the same expenditure adjustment.
    buyer_price <- c(1, 1 + duty[i], 1)
    relative_price <- buyer_price / steel$price
    expected <- steel$quantity * relative_price^(-steel$sigma) /
      sum(expenditure_share * relative_price^(1 - steel$sigma))

    expect_equal(q_pre, steel$quantity, tolerance = 1e-9)
    expect_equal(unname(p_post), buyer_price, tolerance = 1e-9)
    expect_equal(q_post, expected, tolerance = 1e-9)
    expect_equal(sum(q_post * p_post), spending, tolerance = 1e-9)
    expect_equal(round(100 * unname(q_post / q_pre - 1), 3),
      c(domestic_change[i], covered_change[i], domestic_change[i]))
  }
})

test_that("steel summaries distinguish changes in quantity and shares", {
  steel <- section232_steel_fixture()
  statutory <- simulate(steel$fit, counterfactual(duty = c(0, .10, 0)))
  raw <- simulate(steel$fit, counterfactual(tariff = c(0, .10, 0)))
  expect_equal(unname(calcPrices(raw, pre = FALSE)[2]), 1 / .90)
  expect_equal(round(100 * unname(calcQuantities(raw, pre = FALSE)[2] /
    calcQuantities(raw, pre = TRUE)[2] - 1), 3), 18.199)

  printed <- capture.output(shares <- summary(statutory))
  expect_match(printed, "Quantity share change (%)", fixed = TRUE, all = FALSE)
  expect_match(printed, "relative to the pre-policy share", fixed = TRUE, all = FALSE)
  expect_match(printed, "change in percentage points", fixed = TRUE, all = FALSE)
  expect_match(printed, "1.250", fixed = TRUE, all = FALSE)
  expect_match(printed, "18.121", fixed = TRUE, all = FALSE)
  expect_named(shares, c("isForeign", "pricePre", "pricePost", "priceDelta",
    "sharesPre", "sharesPost", "outputDelta", "tariffPre", "tariffPost"))
  precise <- capture.output(same <- summary(statutory, digits = 5))
  expect_match(precise, "18.12145", fixed = TRUE, all = FALSE)
  expect_identical(same, shares)
  expect_equal(round(shares$outputDelta[2], 3), 18.121)
  expect_equal(round((shares$sharesPost - shares$sharesPre)[2], 3), 2.092)

  printed_raw <- capture.output(raw_shares <- summary(raw))
  expect_match(printed_raw, "16.602", fixed = TRUE, all = FALSE)
  expect_equal(round(raw_shares$outputDelta[2], 3), 16.602)
  expect_equal(round((raw_shares$sharesPost - raw_shares$sharesPre)[2], 3), 1.916)

  printed_revenue <- capture.output(revenue <- summary(statutory, revenue = TRUE))
  expect_match(printed_revenue, "Revenue share change (%)", fixed = TRUE, all = FALSE)
  expect_equal(round(revenue$outputDelta[2], 3), 5.508)
  expect_equal(round((revenue$sharesPost - revenue$sharesPre)[2], 3), .772)

  revenue_levels <- capture.output(summary(statutory, levels = TRUE, revenue = TRUE))
  expect_match(revenue_levels, "Revenue pre (value units)", fixed = TRUE, all = FALSE)
  expect_match(revenue_levels, "Price pre (per unit)", fixed = TRUE, all = FALSE)

  printed_levels <- capture.output(levels <- summary(statutory, levels = TRUE))
  expect_match(printed_levels, "Quantity change (units)", fixed = TRUE, all = FALSE)
  expect_equal(levels$outputDelta, levels$quantityPost - levels$quantityPre)
  expect_equal(round(100 * (levels$quantityPost[2] / levels$quantityPre[2] - 1), 3),
    19.895)
  expect_equal(shares$sharesPre, 100 * levels$quantityPre / sum(levels$quantityPre))
  expect_equal(shares$sharesPost, 100 * levels$quantityPost / sum(levels$quantityPost))
})

test_that("standard steel steps retain the fitted baseline", {
  steel <- section232_steel_fixture()
  cut <- counterfactual(duty = c(0, .10, 0))
  path <- simulate(steel$fit, add_step(cut, duty = numeric(3)))
  reduced <- result_at(path, 1)
  removed <- result_at(path, 2)
  expect_equal(unname(calcPrices(reduced, pre = FALSE)[2]), 1.10)
  expect_equal(unname(calcPrices(removed, pre = TRUE)[2]), 1.25)
  expect_equal(unname(calcPrices(removed, pre = FALSE)[2]), 1)
  expect_equal(calcQuantities(removed, pre = TRUE), steel$quantity)
})
