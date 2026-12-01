plot_growth <- function(x, ...) {
  UseMethod("plot_growth", x)
}

#' @importFrom rlang .data
plot_growth.default <- function(x, ...) {
  reference <- setdiff(names(x), c("Time", "value", "Statistic"))
  if (!all(c("Time", "value") %in% names(x))) {
    stop("Growth samples must contain Time and value columns.")
  }
  groups <- c(reference, intersect("Statistic", names(x)))
  # Work on a copy so plotting never adds columns to the result by reference.
  samples <- as.data.frame(x)
  group_name <- ".pd_group"
  while (group_name %in% names(samples)) group_name <- paste0(group_name, "_")
  samples[[group_name]] <- if (length(groups)) {
    do.call(interaction, c(samples[groups], list(drop = TRUE, lex.order = TRUE)))
  } else {
    factor(rep(1L, nrow(samples)))
  }
  ggplot2::ggplot(samples, ggplot2::aes(
    x = .data[["Time"]], y = .data[["value"]],
    colour = .data[[group_name]], group = .data[[group_name]]
  )) +
    ggplot2::geom_point() +
    ggplot2::geom_line(...) +
    ggplot2::labs(colour = paste(groups, collapse = ":")) +
    ggplot2::theme_bw()
}

.trajectory <- function(m, L) {
  as.vector(L %*% m)
}
