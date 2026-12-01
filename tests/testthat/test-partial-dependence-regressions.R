test_that("grids preserve user id columns and accept data.tables", {
  dat <- data.frame(id = 11:13, z = 1:3, w = 4:6)
  grid <- partialDependence_data(dat, "z", support = 2)
  expect_equal(grid$id, rep(11:13, 2))
  expect_equal(grid$z, rep(c(1L, 3L), each = 3))
  expect_equal(grid, partialDependence_data(data.table::as.data.table(dat), "z", support = 2))
  expect_equal(nrow(partialDependence_data(dat, "id", support = 2)), 6L)
  identified <- partialDependence_data(dat, "z", support = 2, keep_id = TRUE)
  expect_equal(identified$.pd_id, rep(1:3, 2))
  expect_equal(dat$id, 11:13)
})

test_that("grids retain multiplicity and validate inputs", {
  dat <- data.frame(z = c(1L, 2L, 3L))
  expect_equal(nrow(partialDependence_data(dat, "z", support = 2)), 6L)
  expect_equal(nrow(partialDependence_data(dat, "z", support = 2, mc = 1)), 2L)
  expect_error(partialDependence_data(dat, "absent"), "reference.var")
  expect_error(partialDependence_data(dat, "z", support = 0), "support")
  expect_error(partialDependence_data(dat, "z", mc = -1), "mc")
  expect_error(partialDependence_data(dat, "z", points = list(other = 1)), "points")
})

test_that("ordered and integer grids use valid stable support", {
  ordered_values <- ordered(c("high", "low", "mid"), levels = c("low", "mid", "high"))
  grid_values <- function(x, support) {
    unique(partialDependence_data(data.frame(z = x), "z", support = support)$z)
  }
  grid <- grid_values(ordered_values, 2)
  expect_equal(as.character(grid), c("low", "high"))
  expect_identical(grid, grid_values(sort(ordered_values), 2))
  expect_true(all(grid_values(1:4, 3) %in% 1:4))
  expect_equal(length(grid_values(1:4, 3)), 3L)
})

test_that("growth output preserves a single time and uses stored data", {
  testthat::local_mocked_bindings(predict = function(object, data, ...) {
    data.table::data.table(a = data$w)
  }, .package = "semtree")
  forest <- list(data = data.frame(z = 1:3, w = 1:3))
  pd <- partialDependence_growth(forest, reference.var = "z", support = 2,
                                 times = matrix(1, 1, 1))
  expect_equal(nrow(pd$samples), 2L)
  expect_equal(pd$samples$Time, c(1L, 1L))
  expect_equal(pd$samples$value, c(2, 2))
  expect_error(partialDependence_growth(forest, reference.var = "z"), "times")
  expect_error(partialDependence_growth(forest, reference.var = "z", times = diag(2)),
               "parameters")
})

test_that("growth quantiles retain their identity at each time", {
  testthat::local_mocked_bindings(predict = function(object, data, ...) {
    data.table::data.table(a = data$w, b = 2 * data$w)
  }, .package = "semtree")
  pd <- partialDependence_growth(list(), data.frame(z = 1:3, w = 1:3),
    reference.var = "z", support = 2, times = diag(2), FUN = "quantile",
    probs = c(.25, .75))
  expect_equal(sort(unique(pd$samples$Time)), 1:2)
  expect_equal(sort(unique(pd$samples$Statistic)), c("25%", "75%"))
  expect_equal(nrow(pd$samples), 8L)
  expect_equal(pd$samples$value[pd$samples$Time == 1L], rep(c(1.5, 2.5), 2))
  expect_equal(pd$samples$value[pd$samples$Time == 2L], rep(c(3, 5), 2))
})

test_that("growth plots map named columns and separate numeric trajectories", {
  samples <- expand.grid(z = c(1, 2), other = c("a", "b"), Time = 1:2)
  samples$value <- samples$Time + samples$z
  before <- samples
  gp <- semtree:::plot_growth.default(data.table::as.data.table(samples))
  layer <- ggplot2::ggplot_build(gp)$data[[2L]]
  expect_equal(length(unique(layer$group)), 4L)
  expect_equal(sort(unique(layer$x)), c(1, 2))
  expect_equal(sort(layer$y), sort(samples$value))
  expect_identical(samples, before)
})

test_that("partial-dependence plots honor labels, geometry and facets", {
  pd <- list(reference.var = "z", samples = data.frame(z = 1:3, mu = 2:4))
  gp <- semtree:::plot_partialDependence(pd, "mu", type = "p",
                                        xlab = "Predictor", ylab = "Estimate", colour = "red")
  expect_equal(gp$labels$x, "Predictor")
  expect_equal(gp$labels$y, "Estimate")
  expect_s3_class(gp$layers[[1L]]$geom, "GeomPoint")
  expect_true(all(ggplot2::ggplot_build(gp)$data[[1L]]$colour == "red"))
  pd$reference.var <- c("category", "z")
  pd$samples <- expand.grid(category = factor(c("a", "b")), z = 1:3)
  pd$samples$mu <- seq_len(nrow(pd$samples))
  gp <- semtree:::plot_partialDependence(pd, "mu")
  expect_equal(length(unique(ggplot2::ggplot_build(gp)$data[[1L]]$PANEL)), 2L)
})

test_that("ordinary partial dependence integrates predictions at each grid point", {
  testthat::local_mocked_bindings(predict = function(object, data, ...) {
    data.table::data.table(mu = data$z + data$w)
  }, .package = "semtree")
  forest <- structure(list(), parameters = "mu")
  pd <- semtree:::partialDependence.semforest_stripped(forest,
    data = data.frame(z = 1:3, w = 1:3), reference.var = "z",
    points = list(z = c(2, 4)), FUN = "mean")
  expect_equal(pd$samples$z, c(2, 4))
  expect_equal(pd$samples$mu, c(4, 6))
  expect_equal(names(pd$samples), c("z", "mu"))
})

test_that("one integration row retains all growth measurement occasions", {
  testthat::local_mocked_bindings(predict = function(object, data, ...) {
    data.table::data.table(a = rep(2, nrow(data)), b = rep(3, nrow(data)))
  }, .package = "semtree")
  pd <- partialDependence_growth(list(), data.frame(z = 1), reference.var = "z",
    support = 1, times = cbind(1, c(0, 1, 2)))
  expect_equal(pd$samples$Time, 1:3)
  expect_equal(pd$samples$value, c(2, 5, 8))
})
