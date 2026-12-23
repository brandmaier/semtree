# Resolve test statistic type and value with fallback for legacy or synthetic nodes
getNodeTestStat <- function(node) {
  test_type <- node$result$test.type
  if (is.null(test_type) || length(test_type) != 1L || is.na(test_type)) {
    test_type <- "LR"
  }
  test_value <- node$result$test.value
  if (is.null(test_value) || length(test_value) != 1L) {
    test_value <- node$lr
  }
  list(type = as.character(test_type), value = test_value)
}

# Format the node criterion label displayed in rpart-based tree plots
formatNodeCrit <- function(node, digits = 1) {
  stat <- getNodeTestStat(node)
  paste0(stat$type, "=", round(stat$value, digits), "(df=", node$df, ")")
}

nodeFunSemtree <- function(x, labs, digits, varlen) {
  paste(
    ifelse(x$frame$var == "<leaf>", x$frame$estimates, x$frame$yval), "\n\n",
    paste0("N=", x$frame$n), x$frame$crit
  )
}
