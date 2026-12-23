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
  expect_equal(tree$result$test.type, "LM")
  expect_equal(tree$result$test.value, tree$lr)
  expect_match(paste(capture.output(print(tree)), collapse = "\n"), "LM=")
  expect_match(plot(tree, type = 2, no.plot = TRUE)$frame$crit[1], "^LM=")
  expect_match(plotTreeStructure(tree, no.plot = TRUE)$frame$crit[1], "^LM=")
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
  expect_equal(tree$result$test.type, "maxLMo")
  expect_equal(tree$result$test.value, tree$lr)
  expect_match(paste(capture.output(print(tree)), collapse = "\n"), "maxLMo=")
  expect_match(plot(tree, type = 2, no.plot = TRUE)$frame$crit[1], "^maxLMo=")
  expect_match(plotTreeStructure(tree, no.plot = TRUE)$frame$crit[1], "^maxLMo=")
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
  expect_equal(tree$result$test.type, "maxLM")
  expect_equal(tree$result$test.value, tree$lr)
  expect_match(paste(capture.output(print(tree)), collapse = "\n"), "maxLM=")
  expect_match(plot(tree, type = 2, no.plot = TRUE)$frame$crit[1], "^maxLM=")
  expect_match(plotTreeStructure(tree, no.plot = TRUE)$frame$crit[1], "^maxLM=")
})

test_that("naive, fair, maxLR, and legacy nodes report expected test.type and labels", {
  predictor <- seq(-10, 10, length.out = 60)
  noise <- rep(seq(-1, 1, length.out = 30), times = 2)
  df <- data.frame(
    x = noise + ifelse(predictor >= 0, 10, 0),
    var_metric = predictor
  )
  model <- lavaan::lavaan("x ~~ x; x ~ mu*1", data = df)

  tree_naive <- semtree(
    model,
    data = df,
    control = semtree_control(method = "naive", max.depth = 1, min.N = 20, min.bucket = 10)
  )
  expect_equal(tree_naive$result$test.type, "LR")
  expect_equal(tree_naive$result$test.value, tree_naive$lr)
  expect_match(paste(capture.output(print(tree_naive)), collapse = "\n"), "LR=")
  expect_match(plot(tree_naive, type = 2, no.plot = TRUE)$frame$crit[1], "^LR=")

  tree_maxlr <- semtree(
    model,
    data = df,
    control = semtree_control(
      method = "naive",
      use.maxlr = TRUE,
      max.depth = 1,
      min.N = 20,
      min.bucket = 10
    )
  )
  expect_equal(tree_maxlr$result$test.type, "maxLR")
  expect_equal(tree_maxlr$result$test.value, tree_maxlr$lr)
  expect_match(paste(capture.output(print(tree_maxlr)), collapse = "\n"), "maxLR=")
  expect_match(plot(tree_maxlr, type = 2, no.plot = TRUE)$frame$crit[1], "^maxLR=")

  tree_fair <- semtree(
    model,
    data = df,
    control = semtree_control(
      method = "fair",
      max.depth = 1,
      min.N = 20,
      min.bucket = 10,
      seed = 42
    )
  )
  expect_equal(tree_fair$result$test.type, "LR")
  expect_equal(tree_fair$result$test.value, tree_fair$lr)

  legacy_tree <- list(
    caption = "var_metric >= 0",
    N = 60,
    lr = 12.34,
    df = 2,
    node_id = 1,
    left_child = list(caption = "TERMINAL", N = 30, node_id = 2),
    right_child = list(caption = "TERMINAL", N = 30, node_id = 3)
  )
  class(legacy_tree) <- "semtree"
  expect_match(paste(capture.output(print(legacy_tree)), collapse = "\n"), "LR=12.34")
  expect_equal(plotTreeStructure(legacy_tree, no.plot = TRUE)$frame$crit[1], "LR=12.3(df=2)")
})