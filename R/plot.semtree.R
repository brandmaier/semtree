#' Plot a SEM Tree
#'
#' Plot the structure of a SEM tree and parameter estimates in its terminal nodes.
#'
#' @method plot semtree
#' @param x A \code{\link{semtree}} object.
#' @param type Tree layout type passed to \code{\link[rpart.plot]{prp}}. Default is 2.
#' @param no.plot If TRUE, return the converted \code{rpart} object without drawing a plot.
#' @param show.nonconvergence If TRUE, mark terminal nodes whose models did not converge.
#' @param filter.parameters Character vector of parameter names to display in terminal nodes. If NULL, display all parameters. An error is raised if no names match a node's model parameters.
#' @param ... Additional arguments passed to \code{\link[rpart.plot]{prp}}.
#' @return If \code{no.plot = TRUE}, an \code{rpart} object representing the tree. Otherwise, the result of \code{\link[rpart.plot]{prp}} is returned invisibly and a plot is drawn.
#' @seealso \code{\link{semtree}}, \code{\link{plotTreeStructure}},
#'   \code{\link[rpart.plot]{prp}}
#' @examples
#' data(lgcm)
#' model <- lavaan::lavaan("o1 ~ mu*1; o1 ~~ v*o1", data = lgcm)
#' tree <- semtree(model, data = lgcm, predictors = "training",
#'                 control = semtree_control(max.depth = 1))
#' plot(tree)
#' plot(tree, filter.parameters = "mu")
#'
#' @exportS3Method plot semtree
plot.semtree <- function(x,
                         type = NULL,
                         no.plot = FALSE,
                         show.nonconvergence = FALSE,
                         filter.parameters = NULL,
                         ...) {
  if (is.null(x) || !inherits(x,"semtree")) {
    ui_error("Argument is not a SEM tree!")

    return(NULL)
  }
  if (!is.null(type)) {
    .plot.semtree.rpart(x, type, no.plot, show.nonconvergence, filter.parameters, ...)
  } else {
    .ggplotSemtree(x, parameters = filter.parameters, ...)
  }
}

.plot.semtree.rpart <- function(x,
                                type = 2,
                                no.plot = FALSE,
                                show.nonconvergence = FALSE,
                                filter.parameters = NULL,
                                ...) {

  tree <- x

  to.rpart.rec <- function(x, xx) {
    if (is.null(xx)) {
      num <- 0
      level <- 1
    } else {
      num <- sum(2^(length(xx):1 - 1) * xx)
      level <- 2**length(xx)
    }

    num <- num + level

    data <- c()
      
      #
      # create a data row for a terminal node
      #
      
      # delete duplicate paramters in lavaan model with equality constraints
      if (inherits(x$model, "lavaan")) {
        unique_params <- !duplicated(names(x$params))
        param_names <- names(x$params)[unique_params]
        param_values <- round(x$params[unique_params], digits = 3)
      } else {
        param_names <- x$param_names
        param_values <- round(x$params, digits = 3)
      }
    
    if (!is.null(filter.parameters)) {
      mtchs <-  param_names %in% filter.parameters 
      if (all(mtchs==FALSE)) {
        stop("No filter.parameter matched a parameter in the model") 
      } else {
        param_names <- param_names[mtchs]
        param_values <- param_values[mtchs]
      }
    }
    
    # var   n  wt dev yval complexity ncompete nsurrogate
    if (x$caption == "TERMINAL") {
      leaf_text <-  paste(paste(
        param_names, "=", param_values
      ), collapse = "\n")
      
      if (show.nonconvergence) {
        convergence_message <- ifelse(hasConverged(x$model),"","* NOT CONVERGED *\n")
        leaf_text <- paste(convergence_message, leaf_text)
      }
      
      row <-
        c(
          "<leaf>",
          x$N,
          x$N,
          NA,
          x$node_id,
          0,
          0,
          0,
          num,
         leaf_text,
          ""
        )
      data <- rbind(data, row)
    } else {
      #
      # create data row for a decision node
      #

      # -- prepare statistic and/or p-value
      # crit <- "?"
      # 	options("scipen"=5)
      # if (tree$p.values.valid) {
      #  	  	if(x$p<.001){crit <- paste("p<0.001")}
      #  		else{crit <- paste("p=",round(x$p,3),sep="")}
      # } else {
      crit <- paste("LR=", round(x$lr, 1), "(df=", x$df, ")", sep = "")
      # }

      row <- c(x$caption, x$N, x$N, 0, x$node_id, 0, 0, 0, num, NA, crit)

      data <- rbind(data, row)
      row <- to.rpart.rec(x$left_child, append(xx, 0))

      data <- rbind(data, row)
      row <- to.rpart.rec(x$right_child, append(xx, 1))

      data <- rbind(data, row)
    }
    return(data)
  }


  l <- list()
  data <- to.rpart.rec(x, NULL)


  l$frame <- data
  l$frame <- data.frame(l$frame, row.names = l$frame[, 9])
  names(l$frame) <-
    c(
      "var",
      "n",
      "wt",
      "dev",
      "yval",
      "complexity",
      "ncompete",
      "nsurrogate",
      "label",
      "estimates",
      "crit"
    )



  l$frame[, 1] <- as.factor(l$frame[, 1])
  l$frame$dev <- as.numeric(as.character(l$frame$dev))
  # l$frame$yval <- as.numeric(as.character(l$frame$yval))
  l$frame$yval <- as.numeric(as.character(l$frame$yval))
  l$frame$wt <- as.numeric(as.character(l$frame$wt))
  l$frame$complexity <- as.numeric(as.character(l$frame$complexity))
  l$frame$n <- as.numeric(as.character(l$frame$n))
  l$frame$ncompete <- as.numeric(l$frame$ncompete)
  l$frame$estimates <- as.character(l$frame$estimates)

  l$frame$nsurrogate <- as.numeric(l$frame$nsurrogate)

  l$method <- "anova" # "semtree"

  # kindly borrowed from rpart
  formatg <-
    function(x,
             digits = getOption("digits"),
             format = paste0(
               "%.",
               digits, "g"
             )) {
      if (!is.numeric(x)) {
        stop("'x' must be a numeric vector")
      }
      temp <- sprintf(format, x)
      if (is.matrix(x)) {
        matrix(temp, nrow = nrow(x))
      } else {
        temp
      }
    }


  l$functions$summary <-
    function(yval, dev, wt, ylevel, digits) {
      paste("  mean=",
        formatg(yval, digits),
        ", MSE=",
        formatg(
          dev / wt,
          digits
        ),
        sep = ""
      )
    }


  l$functions$text <-
    function(yval, dev, wt, ylevel, digits, n, use.n) {
      # if (use.n) {
      paste("#", yval, ", N=", n, sep = "")
      # }
      # else {
      #   paste(formatg(yval, digits))
      # }
    }

  class(l) <- "rpart"

  if (no.plot) {
    return(l)
  } else {
    rpart.plot::prp(
      l,
      left = F,
      type = type,
      roundint = FALSE,
      node.fun = nodeFunSemtree,
      varlen = 0,
      ...
    )
  }
}
