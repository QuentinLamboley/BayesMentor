test_that("template model stores transparent metadata", {
  d <- data.frame(y = rnorm(20), x = rnorm(20), site = rep(letters[1:4], each = 5))
  m <- bayes_model(y ~ x, d, group = "site")
  expect_s3_class(m, "bayes_mentor_model")
  expect_equal(m$family, "gaussian")
  expect_equal(length(m$group_levels), 4)
})

test_that("binary factor can be used in Bernoulli template", {
  d <- data.frame(y = factor(rep(c("no", "yes"), 10)), x = rnorm(20))
  m <- bayes_model(y ~ x, d)
  expect_equal(m$family, "bernoulli")
  expect_true(all(m$y %in% 0:1))
})
