#' Compute partial dependence
#'
#' Compute the partial dependence of a predictor, or set of predictors,
#' on a model parameter.
#'
#' @param x An object for which a method exists
#' @param data Optional \code{data.frame} that was used to train the
#' model.
#' @param reference.var Character vector, referring to the (independent)
#' reference variable or variables for which partial dependence is calculated.
#' Providing two (or more) variables allows for probing interactions, but note
#' that this is computationally expensive.
#' @param support Integer. Number of grid points for interpolating the
#' \code{reference.var}. Integer grids use observed integer values. Alternatively, use \code{points} for one or more
#' variables named in \code{reference.var}.
#' @param points Named list, with elements corresponding to \code{reference.var}
#' . Use this argument to provide specific points for which to obtain marginal
#' dependence values; for example, the mean and +/- 1SD of \code{reference.var}.
#' @param mc Integer. If \code{mc} is not \code{NULL}, the function will sample
#' \code{mc} number of rows from \code{data} without replacement, to estimate
#' marginal dependency using Monte Carlo integration. This is less
#' computationally expensive.
#' @param FUN Character string with function used to integrate predictions
#' across all elements of \code{x}.
#' @param ... Extra arguments passed to \code{FUN}.
#' @author Caspar J. Van Lissa, , Andreas M. Brandmaier
#' @export
partialDependence <- function(x, data, reference.var, support = 20, points = NULL, mc = NULL, FUN = "median", ...) {
  UseMethod("partialDependence", x)
}

#' @method partialDependence semforest
#' @importFrom methods hasArg
#' @export
partialDependence.semforest <- function(x, data, reference.var, support = 20, points = NULL, mc = NULL, FUN = "median", ...) {
  if (!all(reference.var %in% x$covariates)) {
    ui_stop(
      "The following predictors are not in the forest: ",
      paste0(reference.var[!(reference.var %in% x$covariates)]),
      ". Try any of those: ", paste0(x$covariates, collapse = ","), "."
    )
  }
  if (missing(data)) data <- x$data
  partialDependence(strip(x), data = data, reference.var = reference.var,
                    support = support, points = points, mc = mc, FUN = FUN, ...)
}

#' @method partialDependence semforest_stripped
#' @export
#' @import data.table
partialDependence.semforest_stripped <- function(x, data, reference.var, support = 20, points = NULL, mc = NULL, FUN = "median", ...) {
  mp <- partialDependence_data(data, reference.var, support, points, mc)
  preds <- data.table::as.data.table(predict(x, data = mp, type = "pars"))
  if (any(reference.var %in% names(preds))) {
    stop("Reference variables and model parameters must have distinct names.")
  }
  mp <- cbind(mp[, reference.var, with = FALSE], preds)

  # Use median or quantile
  pd_samples <- mp[, do.call("c", lapply(.SD, function(thiscol) {
    as.list(do.call(FUN, c(list(thiscol), list(...))))
  })), by = reference.var, .SDcols = attr(x, "parameters")]

  ret <- list(samples = pd_samples, reference.var = reference.var, support = support, points = points, FUN = FUN, type = "pd")
  class(ret) <- c("partialDependence", class(ret))
  return(ret)
}

#' Compute partial dependence for latent growth models
#'
#' Compute the partial dependence of a predictor, or set of predictors,
#' on the predicted trajectory of a latent growth model.
#'
#' @param x An object for which a method exists
#' @param data Optional \code{data.frame} that was used to train the
#' model.
#' @param reference.var Character vector, referring to the (independent)
#' reference variable or variables for which partial dependence is calculated.
#' Providing two (or more) variables allows for probing interactions, but note
#' that this is computationally expensive.
#' @param support Integer. Number of grid points for interpolating the
#' \code{reference.var}. Integer grids use observed integer values. Alternatively, use \code{points} for one or more
#' variables named in \code{reference.var}.
#' @param points Named list, with elements corresponding to \code{reference.var}
#' . Use this argument to provide specific points for which to obtain marginal
#' dependence values; for example, the mean and +/- 1SD of \code{reference.var}.
#' @param mc Integer. If \code{mc} is not \code{NULL}, the function will sample
#' \code{mc} number of rows from \code{data} without replacement, to estimate
#' marginal dependency using Monte Carlo integration. This is less
#' computationally expensive.
#' @param FUN Character string with function used to integrate predictions
#' across all elements of \code{x}.
#' @return For growth partial dependence, samples contain the reference variables,
#' \code{Time} (row index in \code{times}) and \code{value}. Vector-valued
#' summaries also include a \code{Statistic} column, such as quantile labels.
#' @param times Required numeric matrix, representing the factor loadings of a latent
#' growth model, with columns equal to the number of growth \code{parameters},
#' and rows equal to the number of measurement occasions.
#' @param parameters Character vector of the names of the growth parameters;
#' defaults to \code{NULL}, which assumes that the growth parameters are the
#' only parameters and are in the correct order.
#' @param ... Extra arguments passed to \code{FUN}.
#' @author Caspar J. Van Lissa
#' @export
partialDependence_growth <- function(x, data, reference.var, support = 20, points = NULL, mc = NULL, FUN = "median", times = NULL, parameters = NULL, ...) {
  if (missing(data)) {
    data <- x$data
    if (is.null(data)) stop("Argument 'data' is required for this object.")
  }
  if (!is.matrix(times) || !is.numeric(times) ||
      !nrow(times) || !ncol(times) || any(!is.finite(times))) {
    stop("'times' must be a non-empty finite numeric loading matrix.")
  }
  if (any(reference.var %in% c("Time", "value", "Statistic"))) {
    stop("Growth reference variables cannot be named Time, value or Statistic.")
  }
  mp <- partialDependence_data(data, reference.var, support, points, mc)
  preds <- as.matrix(predict(x, data = mp, type = "pars", parameters = parameters))
  if (ncol(preds) != ncol(times)) {
    stop("The number of predicted growth parameters must match ncol(times).")
  }
  trajectories <- preds %*% t(times)
  out <- data.table::rbindlist(lapply(seq_len(nrow(times)), function(j) {
    values <- cbind(mp[, reference.var, with = FALSE],
                    data.table::data.table(value = trajectories[, j]))
    result <- values[, {
      summary <- do.call(FUN, c(list(.SD[[1L]]), list(...)))
      labels <- names(summary)
      if (is.null(labels)) labels <- as.character(seq_along(summary))
      list(Statistic = labels, value = as.numeric(summary))
    }, by = reference.var, .SDcols = "value"]
    result[, "Time" := j]
    result
  }))
  counts <- out[, .N, by = c(reference.var, "Time")]
  if (all(counts$N == 1L)) out[, "Statistic" := NULL]
  data.table::setcolorder(out, c(reference.var, "Time",
                               intersect("Statistic", names(out)), "value"))
  ret <- list(samples = out, reference.var = reference.var, support = support, points = points, FUN = FUN, type = "growth")
  class(ret) <- c("partialDependence", class(ret))
  return(ret)
}

#' Create dataset to compute partial dependence
#'
#' Create a dataset with fixed values for \code{reference.var} for all other
#' values of \code{data}, or using \code{mc} random samples from \code{data}
#' (Monte Carlo integration).
#'
#' @param data The \code{data.frame} that was used to train the
#' model.
#' @param reference.var Character vector, referring to the (independent)
#' reference variable or variables for which partial dependence is calculated.
#' Providing two (or more) variables allows for probing interactions, but note
#' that this is computationally expensive.
#' @param support Integer. Number of grid points for interpolating the
#' \code{reference.var}. Integer grids use observed integer values. Alternatively, use \code{points} for one or more
#' variables named in \code{reference.var}.
#' @param points Named list, with elements corresponding to \code{reference.var}
#' . Use this argument to provide specific points for which to obtain marginal
#' dependence values; for example, the mean and +/- 1SD of \code{reference.var}.
#' @param mc Integer. If \code{mc} is not \code{NULL}, the function will sample
#' \code{mc} number of rows from \code{data} without replacement, to estimate
#' marginal dependency using Monte Carlo integration. This is less
#' computationally expensive.
#' @param keep_id Include an integration-row identifier named \code{id}, or
#' \code{.pd_id} (with additional underscores if needed) when that name exists.
#' @author Caspar J. Van Lissa
#' @export
partialDependence_data <- function(data, reference.var, support = 20,
                                   points = NULL, mc = NULL, keep_id = FALSE) {
  data <- as.data.frame(data)
  if (!nrow(data)) stop("'data' must contain at least one row.")
  if (!length(reference.var) || anyDuplicated(reference.var) ||
      !all(reference.var %in% names(data))) {
    stop("'reference.var' must name distinct columns in data.")
  }
  positive_integer <- function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 1 && x == floor(x)
  }
  if (!positive_integer(support)) stop("'support' must be a positive integer.")
  if (!is.null(mc) && !positive_integer(mc)) stop("'mc' must be a positive integer.")
  if (is.null(points)) points <- list()
  if (!is.list(points) || (length(points) &&
      (is.null(names(points)) || anyDuplicated(names(points)) ||
       !all(names(points) %in% reference.var)))) {
    stop("'points' must be a list named by reference variables.")
  }
  for (name in setdiff(reference.var, names(points))) {
    points[[name]] <- seq_unif(data[[name]], length.out = support)
  }
  points <- points[reference.var]
  if (any(lengths(points) == 0L)) stop("Each reference variable needs grid points.")
  grid <- expand.grid(points, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  rows <- seq_len(nrow(data))
  if (!is.null(mc)) rows <- sample(rows, min(mc, length(rows)), replace = FALSE)
  row_index <- rep(rows, times = nrow(grid))
  grid_index <- rep(seq_len(nrow(grid)), each = length(rows))
  out <- data.table::as.data.table(data[row_index, , drop = FALSE])
  for (name in reference.var) {
    data.table::set(out, j = name, value = grid[[name]][grid_index])
  }
  if (keep_id) {
    id_name <- if ("id" %in% names(out)) ".pd_id" else "id"
    while (id_name %in% names(out)) id_name <- paste0(id_name, "_")
    data.table::set(out, j = id_name, value = row_index)
  }
  out
}

seq_unif <- function(x, length.out) {
  UseMethod("seq_unif", x)
}
seq_unif.numeric <- function(x, length.out) {
  seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = length.out)
}

seq_unif.integer <- function(x, length.out) {
  values <- sort(unique(x[!is.na(x)]))
  if (!length(values)) stop("Cannot construct a grid from all-missing data.")
  values[unique(round(seq(1, length(values), length.out = min(length.out, length(values)))))]
}

seq_unif.character <- function(x, length.out) {
  x.length <- length(unique(x))
  if (length.out < x.length) {
    warning("length.out is less than the number of unique values")
  }
  sample(unique(x), size = min(length.out, x.length))
}

seq_unif.factor <- function(x, length.out) {
  values <- sort(unique(x[!is.na(x)]))
  x.length <- length(values)
  if (!x.length) stop("Cannot construct a grid from all-missing data.")
  if (length.out >= x.length) {
    values
  } else {
    if (is.ordered(x)) {
      values[unique(round(seq(1, x.length, length.out = length.out)))]
    } else {
      warning("length.out is less than the number of levels")
      sort(sample(values, size = length.out))
    }
  }
}

seq_unif.logical <- seq_unif.factor



# Plot methods ------------------------------------------------------------

#' @method plot partialDependence
#' @export
plot.partialDependence <- function(x, y, ...) {
  switch(x$type,
    "growth" = plot_growth(x$samples, ...),
    plot_partialDependence(x = x, ...)
  )
}
