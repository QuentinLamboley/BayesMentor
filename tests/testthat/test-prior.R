test_that("priors validate their required parameters", {
  p <- bayes_prior("normal", 0, 1)
  expect_s3_class(p, "bayes_mentor_prior")
  expect_error(bayes_prior("normal", 0, -1), "scale")
})

test_that("prior advice is explicit", {
  d <- data.frame(y = rnorm(20), x = rnorm(20))
  a <- bayes_prior_advice(bayes_plan(d, "y", "x"))
  expect_s3_class(a, "bayes_mentor_prior_advice")
  expect_s3_class(a$priors, "bayes_mentor_prior_set")
})
