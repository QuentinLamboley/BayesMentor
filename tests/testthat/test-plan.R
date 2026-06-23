test_that("bayes_plan identifies common outcomes", {
  d <- data.frame(y = c(0L, 1L, 0L, 1L), x = 1:4)
  p <- bayes_plan(d, "y", "x")
  expect_s3_class(p, "bayes_mentor_plan")
  expect_equal(p$inferred_family, "bernoulli")
})

test_that("backend status returns a data frame", {
  expect_s3_class(bayes_backend_status(), "data.frame")
})
