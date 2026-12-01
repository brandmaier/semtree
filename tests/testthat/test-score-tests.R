#context("test basic splitting based on level of covariate with score tests")

# skip long running tests on CRAN
testthat::skip_on_cran()

library(lavaan)
library(semtree)

# generate observations of an ordered factor with labels
test_that("score splitting finds the unordered-factor partition", {
  group <- factor(rep(
    c("lightning", "rain", "sunshine", "snow"),
    each = 25
  ))
  
  noise <- rep(seq(-1, 1, length.out = 25), times = 4)
  df <- data.frame(
    x = noise + ifelse(group %in% c("rain", "sunshine"), 20, 0),
    var_unordered = group
  )
  
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)
  tree <- semtree(
    model, data = df,
    control = semtree_control(
      method = "score",
      max.depth = 1,
      min.N = 40,
      min.bucket = 20
    )
  )
  
  selected <- as.character(tree$rule$value)
  
  expect_equal(tree$rule$relation, "%in%")
  expect_true(
    setequal(selected, c("lightning", "snow")) ||
      setequal(selected, c("rain", "sunshine"))
  )
})


test_that("score splitting finds the boundary in an ordered predictor", {
  group <- ordered(
    rep(c("A", "B", "C", "D"), each = 25),
    levels = c("A", "B", "C", "D")
  )
  
  # Same within-group variation; a clear mean shift between B and C.
  noise <- rep(seq(-1, 1, length.out = 25), times = 4)
  df <- data.frame(
    x = noise + ifelse(group >= "C", 10, 0),
    var_ordered = group
  )
  
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)
  
  tree <- semtree(
    model,
    data = df,
    control = semtree_control(
      method = "score",
      max.depth = 1,
      min.N = 40,
      min.bucket = 20
    )
  )
  
  expect_equal(tree$rule$value, "B")
  expect_equal(tree$rule$relation, ">")
})




test_that("score splitting separates a numeric mean shift", {
  predictor <- seq(-10, 10, length.out = 100)
  noise <- rep(seq(-1, 1, length.out = 50), times = 2)
  
  df <- data.frame(
    x = noise + ifelse(predictor >= 0, 10, 0),
    var_metric = predictor
  )
  
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)
  tree <- semtree(
    model, data = df,
    control = semtree_control(
      method = "score",
      max.depth = 1,
      min.N = 40,
      min.bucket = 20
    )
  )
  
  expect_equal(tree$rule$relation, ">=")
  
  # Check the partition rather than a particular threshold convention.
  selected <- df$var_metric >= tree$rule$value
  expect_equal(selected, df$var_metric >= 0)
})