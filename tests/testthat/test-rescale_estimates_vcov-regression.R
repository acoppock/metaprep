test_that("rescaling cannot leave inference attached to a degenerate estimate", {
  d <- data.frame(estimate = 1:2, statistic = 1:2, p.value = c(.317, .046))
  x <- make_estimates_vcov(d, diag(2))
  for (s in c(0, NA_real_, Inf, NaN)) {
    expect_error(rescale_estimates_vcov(x, c(1, s)), "finite, nonzero")
  }
  expect_equal(rescale_estimates_vcov(x, c(-1, 2))$estimates$statistic, c(-1, 2))
})
