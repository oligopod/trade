test_that("trade model specifications normalize historical aliases", {
  spec <- model_spec("Log-It", "monopolistic competition")

  expect_s3_class(spec, "trade_model_spec")
  expect_equal(spec$demand, "logit")
  expect_equal(spec$conduct, "moncom")
  expect_equal(spec$variant, "standard")
  expect_equal(spec$policy, "tariff")
  expect_equal(spec$id, "logit::moncom")

  quota <- model_spec("logit", "bertrand", variant = "quota")
  expect_equal(quota$policy, "quota")
  expect_equal(quota$id, "logit::bertrand::quota")
})

test_that("registry contains only complete implemented trade models", {
  registry <- supportedModels()

  expect_true(nrow(registry) >= 10)
  expect_true(all(nzchar(registry$id)))
  expect_equal(length(unique(registry$id)), nrow(registry))
  expect_true(all(registry$simulate))
  expect_equal(registry$promote, registry$conduct != "armington")
  expect_true(all(registry$validation[registry$class == "TariffCournot"] == "quantity_kkt"))
  expect_equal(registry$quality[registry$accounting], registry$entry[registry$accounting])
  expect_true(all(registry$tariff | registry$quota))

  reuse <- registry[registry$promotion_handler == "tariff_reuse", , drop = FALSE]
  expect_true(nrow(reuse) >= 1L)
  expect_true(all(!reuse$calibrate & !reuse$specify & reuse$simulate &
                  reuse$promote & reuse$tariff))
  expect_setequal(reuse$id, c(
    "ces::cournot", "logit::bertrand::alm", "ces::bertrand::alm",
    "ces::cournot::alm", "logit::stackelberg", "ces::stackelberg",
    "logit::core_fringe", "ces::core_fringe"
  ))

  expect_true(any(registry$demand == "logit" & registry$conduct == "bertrand" &
    registry$policy == "tariff"))
  expect_true(any(registry$demand == "logit" & registry$conduct == "bertrand" &
    registry$policy == "quota"))
  expect_true(any(registry$demand == "linear" & registry$conduct == "cournot"))
})

test_that("registered trade counterfactual capabilities have behavioral anchors", {
  capabilities <- getFromNamespace(
    ".trade_counterfactual_capabilities", "trade"
  )
  fit <- calibrate(
    "logit", "bertrand",
    prices = c(2, 2.2, 2.5),
    quantities = c(17.5, 11.36363636, 8),
    margins = c(.4, .35, .3),
    owner = c("A", "B", "C")
  )
  model_capabilities <- capabilities(fit@spec)

  expect_true(all(model_capabilities[c("exit", "tariff", "quality")]))
  expect_false(any(model_capabilities[c(
    "ownership", "costs", "capacity", "bargaining", "leader", "products",
    "quota", "entry"
  )]))

  quality <- simulate(fit, counterfactual(quality = c(Prod1 = .1)))
  tariff <- simulate(fit, counterfactual(tariff = rep(.01, 3)))
  expect_true(all(is.finite(quality@pricePost)))
  expect_true(all(is.finite(tariff@pricePost)))
  expect_error(
    simulate(fit, counterfactual(ownership = c("A", "A", "C"))),
    "does not support.*ownership"
  )
  expect_error(
    simulate(fit, counterfactual(entry = antitrust::entrant(
      "E1", meanval = .1, cost = 1.5, priceStart = 2.2
    ))),
    "does not support.*entry"
  )

  ces_spec <- model_spec("ces", "moncom")
  ces_capabilities <- capabilities(ces_spec)
  expect_true(all(ces_capabilities[c("exit", "tariff", "quality")]))
  expect_false(any(ces_capabilities[c(
    "ownership", "costs", "capacity", "bargaining", "leader", "products",
    "quota", "entry"
  )]))

  cournot_spec <- model_spec("linear", "cournot")
  cournot_capabilities <- capabilities(cournot_spec)
  expect_true(all(cournot_capabilities[c("exit", "products", "capacity", "tariff")]))
  expect_false(any(cournot_capabilities[c(
    "ownership", "costs", "bargaining", "leader", "quality",
    "quota", "entry"
  )]))

  blp_cournot_capabilities <- capabilities(model_spec("blp", "cournot"))
  expect_false(blp_cournot_capabilities[["products"]])
})

test_that("unsupported combinations fail clearly", {
  expect_error(model_spec("ces", "auction2nd"), "unsupported trade model")
  expect_equal(model_spec("logit", "stackelberg")$id,
               "logit::stackelberg")
  expect_equal(model_spec("ces", "core_fringe")$id,
               "ces::core_fringe")
  expect_error(model_spec("not-a-demand", "bertrand"), "unsupported demand")
})

test_that("trade transition registry records only supported supplied paths", {
    transitions <- getFromNamespace(
        ".trade_transition_registry", "trade"
    )()
    keys <- vapply(
        transitions,
        function(entry) paste(entry$from, entry$to, sep = "->"),
        character(1)
    )

    expect_false(anyDuplicated(keys) > 0L)
    expect_true(all(vapply(
        transitions,
        function(entry) entry$kind %in% c(
            "structural-restriction", "algebraic-translation",
            "conditional-translation", "conduct_change"
        ),
        logical(1)
    )))
    expect_true(any(keys == "logit::bertrand->ces::bertrand"))
    expect_true(any(keys == "logit::bertrand->logit::moncom"))
    expect_true(any(grepl("cournot->", keys)))
    expect_false(any(grepl("->.*cournot", keys)))
})

test_that("fitted capabilities distinguish the actual trade route and restrictions", {
  status <- function(x) {
    cap <- antitrust::model_capabilities(x)
    stats::setNames(cap$status, cap$operation)
  }
  source <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
    ownerPre = LETTERS[1:3], insideSize = 100, labels = letters[1:3],
    parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
  standard <- suppressWarnings(as_trade_fit(source, route = "standard"))
  accounting <- as_trade_fit(source)
  expect_equal(status(standard)[["ownership"]], "unavailable")
  expect_equal(status(accounting)[["ownership"]], "supported")
  expect_equal(status(accounting)[["entry"]], "conditional")
  fixed <- armington(c(a = 7, b = 15), c(90, 32), 1, c(2, 5))
  expect_true(all(status(fixed)[c("exit", "entry", "quality")] == "unavailable"))
  expect_error(antitrust::validate_counterfactual(fixed, counterfactual(exit = "b")), "substitution")
  role <- coordination::core_fringe(prices = 2:4, shares = c(.25, .23, .22), alpha = 1.5,
    ownerPre = LETTERS[1:3], corePre = "B")
  promoted <- as_trade_fit(role)
  expect_equal(status(promoted)[["ownership"]], "conditional")
  expect_equal(status(promoted)[["core"]], "supported")
  expect_error(antitrust::validate_counterfactual(promoted, counterfactual(exit = 2)),
               class = "trade_tariff_invalid_roles")
})

test_that("permuted policy and exit labels preserve the same trade experiment", {
  source <- antitrust::specify("logit", "bertrand", prices = c(2, 2.2, 2.4),
    ownerPre = LETTERS[1:3], insideSize = 100, labels = letters[1:3],
    parameters = list(alpha = -1.5, meanval = c(3, 2.5, 2)))
  keep <- c(c = FALSE, a = TRUE, b = TRUE)
  first <- counterfactual(exit = keep, tariff = c(c = 0, b = .1, a = .05))
  later <- add_step(first, quality = c(b = .1))
  standard <- suppressWarnings(as_trade_fit(source, route = "standard"))
  for (fit in list(standard, as_trade_fit(source))) {
    expect_identical(antitrust::validate_counterfactual(fit, later), later)
    expect_error(antitrust::validate_counterfactual(fit,
      counterfactual(exit = keep, quality = c(c = .1))))
    expect_error(antitrust::validate_counterfactual(fit, counterfactual(quota = rep(1, 3))))
    for (x in list(keep[-1], replace(keep, 1, NA), setNames(keep, c("a", "a", "b")),
                   setNames(keep, c("missing", "a", "b"))))
      expect_error(antitrust::validate_counterfactual(fit, counterfactual(exit = x)))
    expect_error(antitrust::validate_counterfactual(fit, add_step(first, quality = c(c = .1))))
    expect_error(antitrust::validate_counterfactual(fit, add_step(first, tariff = c(a = .2))))
    once <- simulate(fit, first)
    reference <- simulate(fit, counterfactual(exit = "c", tariff = c(.05, .1, 0)))
    expect_equal(calcPrices(once, FALSE), calcPrices(reference, FALSE))
    expect_true(is.na(calcPrices(once, FALSE)[3]))
    path <- simulate(fit, later)
    resume <- counterfactual(exit = rev(keep), tariff = c(c = .3, a = 0, b = 0))
    result <- final_result(simulate(path, resume))
    original <- final_result(simulate(fit, add_step(later, resume)))
    expect_equal(calcPrices(result, FALSE), calcPrices(original, FALSE))
    expect_true(is.na(calcPrices(result, FALSE)[3]))
  }
})
