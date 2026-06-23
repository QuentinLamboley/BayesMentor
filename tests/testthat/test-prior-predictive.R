test_that("prior predictive simulation returns matrix draws", {
  d <- data.frame(y = rnorm(15), x = rnorm(15))
  m <- bayes_model(y ~ x, d)
  pp <- bayes_prior_predictive(m, draws = 50)
  expect_s3_class(pp, "bayes_mentor_prior_predictive")
  expect_equal(dim(pp$y_rep), c(15, 50))
})
