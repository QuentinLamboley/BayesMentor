test_that("generated Stan code includes model components", {
  d <- data.frame(y = rnorm(20), x = rnorm(20))
  m <- bayes_model(y ~ x, d)
  code <- bayes_stan_code(m)
  expect_match(code, "generated quantities")
  expect_match(code, "log_lik")
  expect_match(code, "normal")
})

test_that("generated Stan data matches model dimensions", {
  d <- data.frame(y = rpois(20, 3), x = rnorm(20))
  m <- bayes_model(y ~ x, d, family = "poisson")
  x <- bayes_stan_data(m)
  expect_equal(x$N, 20)
  expect_equal(nrow(x$X), 20)
})
