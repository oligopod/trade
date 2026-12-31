test_that("legacy quantity calibration uses ALM and preserves the original estimator", {
  b <- antitrust::beer
  for (family in c("logit", "ces")) {
    parent <- if (family == "logit") "TariffLogit" else "TariffCES"
    leaf <- paste0(parent, "ALM")
    f <- calibrate(family, "bertrand", prices = b$prices, quantities = 100*b$shares,
                   margins = b$margins, owner = b$ownerPre)
    m <- f@model
    expect_identical(class(m)[[1L]], leaf)
    expect_s4_class(m, parent)
    expect_s4_class(m, if (family == "logit") "LogitALM" else "CESALM")
    expect_true(suppressWarnings(validObject(m)))
    expect_true(all(checkEquilibrium(f, "full")$status == "pass"))
    expect_no_warning(checked <- calcPrices(m, isMax = TRUE))
    expect_equal(checked, calcPrices(m), tolerance = 1e-9)
    # Build the old serialized layout: parent class with an ALM start vector.
    old <- as(m, parent)
    attr(old, "parmsStart") <- m@parmsStart
    old <- .trade_promotion_copy_attributes(m, old)
    restored <- calcSlopes(old)
    expect_s4_class(restored, leaf)
    expect_equal(restored@slopes, m@slopes, tolerance = 1e-9)
    expect_equal(antitrust::getRetention(restored, TRUE), antitrust::getRetention(m, TRUE))
    bad <- m
    bad@tariffPre[1] <- 1
    expect_error(suppressWarnings(validObject(bad)), "less than")
    x <- simulate(f, counterfactual(quality = c(Prod2 = .04),
                                    tariff = c(0, 0, 0, 0, .1, .2)))
    check <- checkEquilibrium(x)
    expect_true(all(check$status[check$check == "stationarity"] == "pass"))
    expect_equal(sum(check$check == "tariff_retention"), 12)
    x@tariffPost[5] <- 0
    expect_true(any(checkEquilibrium(x)$status == "fail"))
  }
})

test_that("specified and promoted models avoid ALM while MonCom retains its pricing rule", {
  for (family in c("logit", "ces")) {
    parent <- if (family == "logit") "TariffLogit" else "TariffCES"
    pars <- if (family == "logit") list(alpha = -2, meanval = c(0, .4, .2)) else
      list(alpha = 0, gamma = 4, meanval = c(.5, 1, .9))
    p <- c(2, 2.2, 2.4)
    for (conduct in c("bertrand", "moncom")) {
      f <- specify(family, conduct, prices = p, parameters = pars,
                   owner = 1:3, insideSize = 100)
      a <- suppressWarnings(antitrust::specify(family, conduct, prices = p,
        parameters = pars, ownerPre = 1:3, insideSize = 100))
      standard <- suppressWarnings(as_trade_fit(a, route = "standard"))
      for (m in list(f@model, standard@model)) {
        expect_s4_class(m, parent)
        expect_false("parmsStart" %in% slotNames(m))
        expect_identical(.trade_uses_ownership_matrix(m), conduct == "bertrand")
        expect_equal(unname(calcQuantities(m)), unname(calcQuantities(a)), tolerance = 1e-6)
        if (conduct == "moncom")
          expect_equal(unname(calcMargins(m)),
                       if (family == "logit") 1/(2*p) else rep(.25, 3), tolerance = 1e-6)
      }
    }
  }
})
