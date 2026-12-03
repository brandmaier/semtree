#' Leaf plot: parameters as points
#'
#' This function is not supposed to be called directly.
#'
#' @params node A SEM tree node
#' @params dots extra arguments
#'
#' @export 
leaf_plot_parameters_as_points <- function(node, ...) {
  

  
  estimates <- node$params
  
  df <- data.frame(
    parameter = names(estimates),
    estimate = unname(estimates)
  )
  
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = estimate, y = parameter)
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = "grey80"
    ) +
    ggplot2::geom_point(
      colour = "#336699",
      size = 2
    ) +
    ggplot2::labs(
      x = "Estimate",
      y = NULL
    ) +
    ggplot2::xlim(min_x,max_x
    )+
    ggplot2::theme_minimal(base_size = 8) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      plot.background = ggplot2::element_rect(
        fill = "transparent",
        colour = NA
      ),
      plot.margin = ggplot2::margin(3, 3, 3, 3)
    ) 
}