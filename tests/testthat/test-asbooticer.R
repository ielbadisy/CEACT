test_that("asbooticer reproduces booticer from its own replicates", {
  df <- simulatecetrial(n = 100, seed = 11)
  b <- booticer(cost + effect ~ group, data = df, ref = "control", R = 200, ci.type = "perc")
  a <- asbooticer(b$boot_dist[, 1], b$boot_dist[, 2], b$observed[1:2])
  num <- c("Metric", "Observed", "BootstrapMean", "StdError", "Bias")
  expect_equal(as.data.frame(a$summary)[num], as.data.frame(b$summary)[num])
  expect_equal(a$quadrants, b$quadrants)
  k <- seq(0, 50000, 5000)
  expect_equal(as.data.frame(computenmbceac(a, wtp_range = k)), as.data.frame(computenmbceac(b, wtp_range = k)),
               ignore_attr = TRUE)
  expect_s3_class(plotceplane(a, k = 20000), "ggplot")
  expect_output(summary(computenmbceac(a, wtp_range = k)), "WTP range")
})

test_that("asbooticer rejects unpaired or missing replicates", {
  expect_error(asbooticer(1:3, 1:2, c(1, 1)), "same length")
  expect_error(asbooticer(c(1, NA), 1:2, c(1, 1)), "missing")
  expect_error(asbooticer(1:2, 1:2, 1), "observed")
})
