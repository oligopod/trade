test_that("USITC industry purchases retain all four annual panels and units", {
  x <- section232Industries
  expect_identical(names(x), c("industry", "elasticity", "steel_dom", "steel_imp",
                               "alum_dom", "alum_imp", "output", "exports", "imports", "Year"))
  expect_identical(dim(x), c(132L, 10L))
  expect_false(anyNA(x))
  expect_true(all(is.finite(as.matrix(x))))
  expect_true(all(x$output > x$exports & x$elasticity > 1))
  expect_true(all(as.matrix(x[3:9]) >= 0))
  expect_identical(x$Year, rep(2018:2021, each = 33))
  expect_equal(length(unique(x$industry)), 33)
  expect_identical(x$industry, rep(unique(x$industry), 4))
  # Annual vectors from the Commission's notebooks, in thousands of dollars.
  expect_equal(unname(rowsum(as.matrix(x[3:9]), x$Year)), rbind(
    c(68285463,18006093,35117113,9073164,1772336137,349286674,724707274),
    c(62250803,14657371,32343180,8345510,1712898135,360912281,696997615),
    c(51283835,10519126,26521804,6017537,1483882622,308986252,624845578),
    c(51283835,20224962,26521804,9268922,1673882622,393900365,808713353)
  ), tolerance = 0)
})
