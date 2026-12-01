#' @importFrom rlang .data
plot_partialDependence <- function(x, parameter = NULL, type = "l",
                                   xlab = NULL, ylab = NULL, ...) {
  if (is.null(parameter) || length(parameter) != 1L ||
      !parameter %in% names(x$samples)) {
    stop("Please specify a parameter column present in the partial dependence samples.")
  }
  reference <- x$reference.var
  if (!length(reference) || length(reference) > 2L) {
    stop("Plots are supported with one or two reference variables.")
  }
  categorical <- function(name) {
    is.factor(x$samples[[name]]) || is.character(x$samples[[name]]) ||
      is.logical(x$samples[[name]])
  }
  if (length(reference) == 2L) {
    if (categorical(reference[1L]) && !categorical(reference[2L])) {
      reference <- rev(reference)
    }
    if (!categorical(reference[2L])) {
      stop("Two-variable plots require at least one categorical reference variable.")
    }
  }
  x_name <- reference[1L]
  gp <- ggplot2::ggplot(x$samples,
                       ggplot2::aes(x = .data[[x_name]], y = .data[[parameter]]))
  if (categorical(x_name)) {
    gp <- gp + ggplot2::geom_col(ggplot2::aes(fill = .data[[x_name]]), ...)
  } else {
    type <- match.arg(type, c("l", "p", "b"))
    if (type %in% c("l", "b")) gp <- gp + ggplot2::geom_line(...)
    if (type %in% c("p", "b")) gp <- gp + ggplot2::geom_point(...)
  }
  if (length(reference) == 2L) {
    gp <- gp + ggplot2::facet_wrap(ggplot2::vars(!!rlang::sym(reference[2L])))
  }
  gp + ggplot2::theme_light() + ggplot2::ggtitle("Partial Dependence Plot") +
    ggplot2::labs(x = if (is.null(xlab)) x_name else xlab,
                  y = if (is.null(ylab)) parameter else ylab)
}
