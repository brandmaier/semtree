#' @noRd
getData <- function(x, ...) {
  UseMethod("getData")
}

#' @noRd

getData.semforest <- function(x, ...) {
  if (!inherits(x, "semforest")) {
    stop("x must inherit from class 'semforest'")
  } 
}

#' @noRd
getData.semtree <- function(x, ...) {
  if (!inherits(x, "semtree")) {
    stop("x must inherit from class 'semtree'")
  }
  
  if (is.null(x$data)) {
    stop("tree object does not contain a 'data' component")
  }
  
  # additional checks here
  x$data
}