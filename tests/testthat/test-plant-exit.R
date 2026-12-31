test_that("Cournot product withdrawal stops all plants and persists after a tariff", {
  a <- cournot_benchmark()$args
  a$demand <- "linear"
  fit <- do.call(calibrate, c(a, list(conduct = "cournot")))
  removed <- simulate(fit, counterfactual(exit = 1L))
  expect_equal(unname(removed@quantityPost[, 1]), numeric(3))
  expect_false(any(removed@productsPost[, 1]))
  # Constant plant costs and independent inverse demands leave product 2 unchanged.
  expect_equal(unname(removed@quantityPost[, 2]), a$quantities[, 2], tolerance = 1e-6)
  expect_equal(unname(removed@pricePost[1]), a$prices[1] + sum(a$quantities[, 1]),
               tolerance = 1e-6)

  tariff <- matrix(c(.2, .1, .3, .05, .15, .2), 3L)
  both <- simulate(fit, counterfactual(exit = "P1", tariff = tariff))
  mask <- matrix(c(rep(FALSE, 3), rep(TRUE, 3)), 3L)
  explicit <- simulate(fit, tariffPost = tariff, productsPost = mask)
  expect_equal(both@quantityPost, explicit@quantityPost)
  expect_equal(both@pricePost, explicit@pricePost)
  expect_equal(simulate(fit, subset = c(FALSE, TRUE))@quantityPost, removed@quantityPost)
  tax <- compare(both, outcomes = "government_revenue")
  expect_equal(tax$post, sum(tariff[, 2] * both@quantityPost[, 2]) * both@pricePost[[2]])
  expect_true(all(checkEquilibrium(both)$status == "pass"))

  path <- simulate(fit, add_step(counterfactual(exit = 1L), tariff = tariff))
  resumed <- simulate(path, counterfactual(products = matrix(TRUE, 3L, 2L)))
  expect_equal(final_result(resumed)@quantityPost, both@quantityPost)
  expect_equal(final_result(resumed)@pricePost, both@pricePost)
  expect_true(all(fit@model@productsPre))
  expect_error(simulate(path, counterfactual(quality = c(P2 = .1))), "quality")
  closed <- simulate(fit, counterfactual(capacity = c(0, Inf, Inf)))
  expect_equal(unname(closed@quantityPost[1, ]), c(0, 0))
  expect_true(all(colSums(closed@quantityPost) > 0))
  expect_error(simulate(fit, counterfactual(capacity = 2)), "per plant")
  expect_error(simulate(fit, counterfactual(products = diag(2) > 0)), "plant-by-product")
  expect_error(simulate(fit, counterfactual(exit = 3L)), "indices")
})

test_that("log-linear Cournot rejects a zero-output product before solving", {
  a <- cournot_benchmark()$args
  a$demand <- "loglin"
  fit <- do.call(calibrate, c(a, list(conduct = "cournot")))
  expect_error(simulate(fit, counterfactual(exit = 2L)), "positive.*output")
  expect_error(simulate(fit, capacitiesPost = rep(0, 3)), "positive.*output")
})

test_that("plant schedules and tariff matrices match named axes", {
  a <- cournot_benchmark()$args
  a$demand <- "linear"
  fit <- do.call(calibrate, c(a, list(conduct = "cournot")))
  rate <- matrix(c(.2, .1, .3, .05, .15, .2), 3L, dimnames = fit@model@labels)
  cap <- setNames(c(0, Inf, Inf), rownames(rate))
  x <- simulate(fit, counterfactual(tariff = rate[3:1, 2:1], capacity = rev(cap)))
  y <- simulate(fit, tariffPost = unname(rate), capacitiesPost = unname(cap))
  expect_equal(x@quantityPost, y@quantityPost)
  expect_equal(unname(x@quantityPost[1, ]), c(0, 0))
  extra <- rbind(rate, rate[1, ])
  rownames(extra) <- NULL
  expect_error(antitrust::validate_counterfactual(fit, counterfactual(tariff = extra)),
               "plant-by-product")
  colnames(rate) <- c("P1", "P1")
  expect_error(antitrust::validate_counterfactual(fit, counterfactual(tariff = rate)))
})
