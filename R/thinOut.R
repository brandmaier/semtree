#' Thin Out a Forest
#' 
#' This is a function that removes all "empty" trees, that is, those
#' that contain only the root node and no splits
#' 
#' @param x A SEM forest
#' @param verbose Boolean. Return a message.
#' 
#' @export
thinOut <- function(x, verbose=FALSE)
{
  stopifnot(inherits(x,"semforest"))
  
  is.root <- sapply(X=x$forest, FUN=getHeight)==0
  
  if (sum(is.root)>0) {
    x$forest = x$forest[!is.root]
    x$forest.data = x$forest.data[!is.root]
    if (isTRUE(verbose)) ui_message("A total of ",sum(is.root)," trees were thinned out.")
  } else {
    if (isTRUE(verbose)) ui_message("No trees were thinned out.")
  }
  
  return(x)
}
