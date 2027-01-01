trade_cf_data <- function() {
    list(
        prices = c(.0441, .0328, .0409, .0396, .0387, .0497),
        quantities = c(.066, .172, .253, .187, .099, .223) * 100,
        margins = c(.3830, .5515, .5421, .5557, .4453, .3769),
        owner = c("BUD", "OLD STYLE", "MILLER", "MILLER", "OTHER-LITE", "OTHER-REG")
    )
}

test_that("trade Counterfactual preserves legacy tariff simulations", {
    x <- trade_cf_data()
    fit <- calibrate("logit", "bertrand", prices = x$prices,
                     quantities = x$quantities, margins = x$margins,
                     owner = x$owner)
    tariff <- rep(.01, length(x$prices))
    old <- simulate(fit, tariffPost = tariff)
    cf <- counterfactual(tariff = tariff)
    new <- simulate(fit, cf)
    expect_equal(new@pricePost, old@pricePost, tolerance = 1e-8)
    expect_equal(attr(new, "counterfactual")$fields, cf)
    expect_equal(unname(fit@model@pricePre), unname(x$prices), tolerance = 1e-12)
})

test_that("statutory duties preserve the shared proposal and legacy tariff positions", {
    duty <- c(Domestic = 0, Covered = .25, Subsidized = -.10)
    tariff <- tariff_rate(duty)
    proposal <- counterfactual(duty = duty, label = "Duty")
    expect_identical(attr(proposal@steps[[1]], "requested_duty"), duty)
    normalized <- proposal
    attr(normalized@steps[[1]], "requested_duty") <- NULL
    expect_identical(normalized, counterfactual(tariff = tariff, label = "Duty"))
    expect_identical(normalized, counterfactual(NULL, NULL, NULL, NULL, tariff,
                                             label = "Duty"))
    expect_identical(proposal@steps[[1]]@changes, list(tariff = tariff))

    duty_matrix <- matrix(duty, nrow = 3, dimnames = list(names(duty), "Steel"))
    expect_identical(counterfactual(duty = duty_matrix)@steps[[1]]@changes$tariff,
                     duty_matrix / (1 + duty_matrix))
    expect_identical(add_step(proposal, duty = duty)@steps[[2]]@changes,
                     add_step(proposal, counterfactual(tariff = tariff))@steps[[2]]@changes)

    expect_error(counterfactual(tariff = 0, duty = .25), "either 'duty' or 'tariff'")
    expect_error(add_step(proposal, tariff = 0, duty = .25), "either 'duty' or 'tariff'")
    expect_error(counterfactual(duty = c(0, NA_real_)), "finite numeric")
    expect_error(counterfactual(duty = -1), "must exceed -1")
})

test_that("an empty trade Counterfactual preserves the baseline prices", {
    x <- trade_cf_data()
    fit <- calibrate("logit", "bertrand", prices = x$prices,
                     quantities = x$quantities, margins = x$margins,
                     owner = x$owner)
    result <- simulate(fit, counterfactual())
    expect_equal(unname(result@pricePost), unname(fit@model@pricePre),
                 tolerance = 1e-8)
})

test_that("trade Counterfactual supports exit and validates capabilities", {
    x <- trade_cf_data()
    fit <- calibrate("logit", "bertrand", prices = x$prices,
                     quantities = x$quantities, margins = x$margins,
                     owner = x$owner)
    result <- simulate(fit, counterfactual(exit = 6))
    logical_result <- simulate(fit, counterfactual(
        exit = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE)
    ))
    expect_true(inherits(result, "TariffLogit"))
    expect_true(inherits(logical_result, "TariffLogit"))
    expect_error(simulate(fit, counterfactual(quota = rep(1, 6))),
                 "does not support")
    expect_error(simulate(fit, counterfactual(tariff = rep(.01, 6)),
                          subset = rep(TRUE, 6)), "cannot combine")
})
