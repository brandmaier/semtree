leafPlot <- function(tree) {
  
  p <- parameters(tree)
  
  limits_df <- data.frame(
    parameter = rownames(p),
    lower = apply(p,1,min)*1.1,
    upper = apply(p,1,max)*1.1
  )
  
  return(function(node, ...){

    
    df <- data.frame(
      parameter = names(node$params),
      estimate =   unname(node$params)
    )
    
    library(ggplot2)
    
    ggplot(df, aes(x = estimate, y = 0)) +
      geom_blank(
        data = limits_df,
        aes(x = lower, y = 0),
        inherit.aes = FALSE
      ) +
      geom_blank(
        data = limits_df,
        aes(x = upper, y = 0),
        inherit.aes = FALSE
      ) +
      geom_point(size = 1.5) +
      facet_wrap(
        vars(parameter),
        ncol = 1,
        scales = "free_x",
        strip.position = "left"
      ) +
      scale_x_continuous(expand = expansion(mult = 0)) +
      scale_y_continuous(NULL, limits = c(-1, 1), breaks = NULL) +
      labs(x = NULL) +
      theme_minimal()+
      theme(text = element_text(size = 4),
            axis.text.y = element_blank())
  })
}



#' Leaf plot density
#' 
#' 
#' @returns a function that is used by the \code{plot()} function to render the leaf nodes.
#' @export
leafPlotDensity <- function(tree, parametername_mean, parametername_variance) {
  
  # collect all leaf parameters
  sapply(getLeafs(tree), function(x){x$params})
  mins <- apply(sapply(getLeafs(tree), function(x){x$params}), 1,min, na.rm=TRUE)
  maxs <- apply(sapply(getLeafs(tree), function(x){x$params}), 1,max, na.rm=TRUE)
  
  lbound <- mins[parametername_mean] - 2*sqrt(maxs[parametername_variance])
  ubound <- maxs[parametername_mean] + 2*sqrt(maxs[parametername_variance])
  
  xlim <- c(lbound, ubound)
  
  # find tallest peak
  peak <- 1/sqrt(2*maxs[parametername_variance])
  ylim <- c(0, peak*1.01)
  
  return(function(node, ...){

  mu <- node$params[parametername_mean]
  sigma <- sqrt(node$params[parametername_variance])

  
  ggplot() +
    stat_function(
      fun = dnorm,
      args = list(mean = mu, sd = sigma),
      xlim = c( mu- 4*sigma, mu+4*sigma)
    )+
    coord_cartesian(xlim=xlim, ylim=ylim)+
    theme_minimal()+
    theme(text = element_text(size = 4))+
    labs(x="",y="")+ theme(axis.text.y = element_blank())+
    theme(plot.margin = margin(t = 0, r = 1, b = -2, l = -2, unit = "pt"))+
    geom_vline(xintercept=0, color="#22222211",lwd=2)
  })
  
}

#' @returns a function that is used by the \code{plot()} function to render the leaf nodes.

#' @export
leafPlotGrowthCurves <- function(timepoint_ids, xlab, ylab) {
  return(
    function(node, ...) {
      
      model <- node$model
      
      if (inherits(model,"OpenMx")) {
        mydata<- model@Data@X
      } else if (inherits(model,"lavaan")) {
        mydata <- model$data$observed
      } else
        stop("Not implemented")
      
      new_id_name <- tail(make.unique(c(names(mydata), "id")), 1)
      
      
      mydata %>%  
        dplyr::mutate(id = dplyr::row_number()) %>%
        pivot_longer( timepoint_ids )%>% 
        ggplot2::ggplot(aes(x=name,y=value,group=id)) +
        geom_line()+
        xlab(xlab)+
        ylab(ylab)
      
      
    }
  )
}

#' Leaf Plot Function: Lavaan path diagram
#'
#'
#' @returns a function that is used by the \code{plot()} function to render the leaf nodes.
#' @export
leafPlotLavaanPathdiagram <- function() {
  

  return(
  function(node, ...) {
    
    if (!inherits(node$model,"lavaan")) stop("Only lavaan models are currently supported")
    
    tidySEM::graph_sem(node$model, text_size=1)#+theme(text = element_text(size = 5))
  }
  )
}

#' Leaf Plot Function: Empirical 2D Density
#' 
#' @param xlab Character. Optional label for the x-axis.
#' @param ylab Character. Optional label fot the y-axis.
#' @param density_bins Integer. Number of bins for the density plot.
#' @param density_color Color for the density contours.
#'
#' @returns a function that is used by the \code{plot()} function to render the leaf nodes.
#' @export
leafPlotDensity2DEmpirical <- function(xlab=NULL, ylab=NULL, 
                                       density_bins = 5, 
                                       density_color="steelblue",
                                       density_linewidth=0.7) {
  
  return(function(node, ...) {
  
  
  ggplot(node$model$data@observed, aes(x = Agreeableness, 
                                      y = Extraversion)) +
    geom_point(alpha = 0.4) +
    geom_density_2d(colour = density_color, linewidth = density_linewidth,bins = density_bins) +
    labs(
      x = xlab,
      y = ylab
    ) + 
    theme_minimal()+theme(text = element_text(size = 4))
  
})
}

#' @export
leafPlotDensity2D <- function(parametername_mean_x, parametername_variance_x,
                                parametername_mean_y, parametername_variance_y,
                                parametername_covariance_xy, bins = 5){
  
  return(function(node, ...){

  
  params <- coef(node$model)
  mean_x <- params[parametername_mean_x]
  mean_y <- params[parametername_mean_y]
  sd_x <- sqrt(params[parametername_variance_x])
  sd_y <- sqrt(params[parametername_variance_y])
  rho <- params[parametername_covariance_xy] / sqrt(sd_x^2*sd_y^2)
  # Evaluate the density over ±4 standard deviations on each axis
  grid <- expand.grid(
    x = seq(mean_x - 4 * sd_x, mean_x + 4 * sd_x, length.out = 200),
    y = seq(mean_y - 4 * sd_y, mean_y + 4 * sd_y, length.out = 200)
  )
  
  zx <- (grid$x - mean_x) / sd_x
  zy <- (grid$y - mean_y) / sd_y
  q <- (zx^2 - 2 * rho * zx * zy + zy^2) / (1 - rho^2)
  grid$density <- exp(-q / 2) / (2 * pi * sd_x * sd_y * sqrt(1 - rho^2))
  
  ggplot(grid, aes(x, y, z = density)) +
#    geom_contour_filled(bins = 10) +
    geom_contour(bins = bins,color="#222222")+
    annotate("point", x = mean_x, y = mean_y, shape = 4, size = 3) +
    labs(
     # title = "Bivariate normal distribution",
      x = "X",
      y = "Y",
      fill = "Joint density"
    ) +
    xlim(1,6)+
    ylim(1,6)+
    theme_minimal()+ theme(legend.position = "none")+
    theme(text = element_text(size = 4))

})

}
