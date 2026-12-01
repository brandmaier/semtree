#' SEM Tree: Recursive Partitioning for Structural Equation Models
#'
#' Structural equation model (SEM) trees combine SEM with decision-trees (a paradigm also known as
#' recursive partitioning).
#' 
#' Core idea:
#' Instead of assuming that one SEM fits all individuals equally well, SEM Trees recursively split the sample into subgroups based on covariates (e.g., age, gender, SES) such that model parameters differ between subgroups.
#' This results in a tree where each node contains an SEM, revealing heterogeneity in model structure or parameters across groups.
#'
#' The package supports model specification in lavaan and OpenMx.
#'
#' @details
#' Calling \code{semtree} with an \code{\link[OpenMx]{mxModel}} or
#' \code{\link[lavaan]{lavaan}} model fits the template model to the entire data set and
#' then recurses over the following steps until no further meaningful partition
#' into sub groups is found:
#' \enumerate{
#'   \item Fit the model on the current node's data and compute model fit.
#'   \item For each predictor, find the split point that best 
#'  improves model fit --  this is either done by likelihood ratio tests or
#'  score-based tests as determined in the   \code{\link{semtree.control}}.
#'   \item Select the best-performing predictor/split combination unless
#'   a stopping rule applies, e.g., split is not significant given a
#'   significance criterion (\code{alpha}), there are too few observations in
#'   a node (\code{min.N}, \code{min.bucket}, a maximum depth is reached, \code{max.depth}, or a
#'   custom stopping rule applies.
#'   \item Continue the procedure independently on each resulting sub group
#' }
#'
#' Predictors can be categorical (ordered or unordered) or continuous. When
#' using unordered categorical predictors with many levels, the number of
#' candidate partitions grows quickly, so limiting the predictor set can reduce
#' computation and the number of multiple comparisons.
#'
#' Splitting quality can be evaluated with three built-in strategies:
#'
#' 1. "naive" selection compares all possible split values across all
#' predictors and chooses the best overall improvement.
#'
#' 2. "fair" selection uses a two-step procedure at each node: a first phase on
#' half the sample identifies the best split value per predictor, and a second
#' phase on the remaining data picks the most promising predictor among those
#' candidates.
#'
#' 3. "score" relies on score-based statistics that provide faster evaluations
#' while retaining favorable statistical properties for detecting parameter
#' instabilities.
#'
#' All other parameters controlling the tree growing process are adjusted
#' in the \code{\link{semtree.control}} object.
#' 
#' Use \code{\link{plot.semtree}} to plot a SEM tree. Use \code{\link{summary.semtree}}
#' to get a summary.
#' 
#' In order to get robust estimates of the importance of predictors,
#' consider growing a \code{\link{semforest}}
#'
#' @aliases semtree print.semtree summary.semtree toLatex.semtree nodeFunSemtree
#' @param model A template model specification from \pkg{OpenMx} using
#' the \code{\link[OpenMx]{mxModel}} function or a \pkg{lavaan} model
#' using the \code{\link[lavaan]{lavaan}} function with option do.fit=FALSE).
#' Model must be syntactically correct within the framework chosen, and
#' converge to a solution.
#' @param data A \code{data.frame} used for growing the tree. The order
#' of manifest variables and predictors is not important when providing a
#' dataset to \code{semtree}. Use the argument 'predictors' to explicitly
#' specify which variables should be considered as split candidates.
#' @param control A \code{\link{semtree_control}} object contains all hyper-parameters that govern the splitting procedure.
#' @param constraints A \code{\link{semtree.constraints}} object setting model
#' parameters as constrained from the beginning of the \code{semtree}
#' computation. This includes the specification of focus parameters (i.e., parameter subsets that
#' exclusively go into the function evaluating splits). Also, options for
#' measurement invariance testing in trees are included.
#' @param predictors A vector of variable names matching variable names in the
#' data set. If NULL (default) all variables that are in data set and not part of
#' the model are potential predictors. 
#' @param \dots Optional arguments.
#' @return A \code{semtree} object. This can be further examined with
#' \code{summary}, \code{plot}, and \code{print}.
#' @author Andreas M. Brandmaier, John J. Prindle, Manuel Arnold
#' @seealso \code{\link{semtree.control}}, \code{\link{summary.semtree}},
#' \code{\link{parameters}}, \code{\link{se}}, \code{\link{prune.semtree}},
#' \code{\link{subtree}}, \code{\link[OpenMx]{OpenMx}},
#' \code{\link[lavaan]{lavaan}}
#' @references
#' Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U. (2013). Structural equation model trees. \emph{Psychological Methods}, 18(1), 71--86.
#' @references
#' Arnold, M., Voelkle, M. C., & Brandmaier, A. M. (2021). Score-guided structural equation model trees. \emph{Frontiers in Psychology}, 11, Article 564403. https://doi.org/10.3389/fpsyg.2020.564403
#'
#' @examples{
#' 
#' model <- lavaan::lavaan("bwt~~bwt; bwt~1")
#' ctrl <- semtree_control(method="score", 
#'  max.depth = 2, alpha = 0.01)
#' bw <- with(MASS::birthwt, {
#'  ui <- factor(ui, labels=c("no","yes"))
#'  ht <- factor(ht, labels=c("no","yes"))
#'  smoke <- factor(smoke, labels=c("no","yes"))
#'  data.frame( bwt, uterine_irritability=ui, 
#'  hypertension=ht, smoke, num_premature_labours=ptl, 
#'  physician_visits=ftv )
#' })
#' 
#' tree <- semtree(model = model, data = bw, control = ctrl)
#' plot(tree)
#' }
#' 
#' @keywords tree models multivariate
#'
#' @export
semtree <- function(model, data = NULL, control = NULL, constraints = NULL,
                    predictors = NULL, ...) {
  
  # some checks on the data
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      stop("Error with 'data' argument: semtree currently only supports data frames.")
    }
  }
  if (inherits(data,"tbl_df")) {
    stop("Tibbles are currently not supported. Please convert your data to data.frame.")
  }

  # obtain dots arguments and test for deprecated use of arguments
  arguments <- list(...)
  if ("global.constraints" %in% names(arguments)) {
    stop("Deprecated use of argument 'global.constraints'.")
  }
  
  if ("invariance" %in% names(arguments)) {
    stop("Deprecated use of argument 'invariance'. Please use constraints object with property 'local.invariance'")
  }

  if (is.null(constraints)) {
    constraints <- semtree.constraints()
  }

  covariates <- predictors

  # backwards-compatibility
  if ((!is.null(arguments)) & ("covariates" %in% names(arguments))) {
    if (is.null(predictors)) {
      # report(paste("Setting arguments to ",paste(arguments$covariates)),1)
      covariates <- arguments$covariates
    } else {
      stop("Cannot have both arguments 'predictors' and 'covariates' in SEM Tree model.")
    }
  }



  invariance <- constraints$local.invariance



  # create default control object, if not specified
  if (is.null(control)) {
    control <- semtree_control()
    if (control$verbose) {
      ui_message("Default SEM tree settings established since no Controls provided.")
    }
  } else {
    if (checkControl(control) != TRUE) {
      stop("Unknown options in semtree.control object!")
    }
  }

  # here we decide between four cases depending
  # on whether min.N is given and/or min.bucket is given
  # this is a really dumb heuristic
  # please can someone replace this with something more useful
  # this based on (Bentler & Chou, 1987; see also Bollen, 1989)
  
  if (is.null(control$min.N)) {
    
    if (is.null(control$min.bucket)) {
      
      npars <- 0
      try({npars <- npar(model)})
      
      # both values were not specified 
      control$min.N <- max(20, 5 * npars)
      control$min.bucket <- max(10, control$min.N / 2)
    } else {
      # only min.bucket was given, min.N was not specified
      control$min.N <- control$min.bucket * 2
    }
  } else {
    if (is.null(control$min.bucket)) {
      # only min.N was given, min.bucket was not specified
      control$min.bucket <- max(10, control$min.N / 2)     
    } else {
      # do nothing, both values were specified
      if (control$min.bucket > control$min.N) {
        warning("Min.bucket parameter should probably be smaller than min.N!")
      }
    }
  }
  
  if (is.null(control$min.N)) {

  }

  # set min.bucket and min.N heuristically
  if (is.null(control$min.bucket)) {

  }

  if (control$method == "cv") {
    ui_stop("This method ceased to exist. Please see modern score-based tests.")
  }

  # check whether data is complete for score-tests
  # this probably should be a more fine-grained check some day
  # that tests only model variables and selected predictors
  if (control$method == "score" & (inherits(model, "MxModel") |
                                   inherits(model, "MxRAMModel"))) {
    check_complete <- all(stats::complete.cases(data))
    if (!check_complete) {
      ui_stop("If score tests are used to investigate OpenMx models, data must
      not contain N/A in either the predictors or model variables.")
    }
  }
  
  # check whether maxLR was used with score-based tests
 # if (isTRUE(control$use.maxlr) && control$method == "score") {
#    stop("Score-based tests and usage of maxLR is incompatible.")
#  }

  # check for correct model entry
  if (inherits(model, "MxModel") || inherits(model, "MxRAMModel")) {
    if (control$verbose) {
      message("Detected OpenMx model.")
    }
    control$sem.prog <- "OpenMx"
  } else if (inherits(model, "lavaan")) {
    # if (control$verbose) { ui_message("Detected lavaan model.") }
    control$sem.prog <- "lavaan"
  } else if ((inherits(model, "ctsemFit")) || (inherits(model, "ctsemInit"))) {
    # if (control$verbose) { ui_message("Detected ctsem model.") }
    control$sem.prog <- "ctsem"
    
    check_ctsem_available()
    
  } else {
    ui_stop("Unknown model type selected. Use OpenMx or lavaanified lavaan models!")
  }

  # set the mtry value to default=0 if not set
  if (is.na(control$mtry)) control$mtry <- 0


  # some checks
  if (!is.null(constraints$focus.parameters)) {
    # lavaan: focus parameters are supported for score-based splitting only
    # (naive/fair refit invariance-constrained models, which is OpenMx-specific)
    if (control$sem.prog == "lavaan" && control$method != "score") {
      ui_stop("Focus parameters with lavaan are only supported with method = 'score'!")
    }
    if (!control$sem.prog %in% c("OpenMx", "lavaan")) {
      ui_stop("This type of SEM is not supported with focus parameters.")
    }
    
    free_pars <- if (control$sem.prog == "OpenMx") {
      names(OpenMx::omxGetParameters(model))
    } else {
      names(lavaan::coef(model))   # e.g. "simuvar1|t1", "Eta1=~simuvar2"
    }
    
    if (!all(constraints$focus.parameters %in% free_pars)) {
      ui_stop("Error! Not all focus parameters are free parameters in the model: ",
              paste(setdiff(constraints$focus.parameters, free_pars), collapse = ", "))
    }
  }

  # add data to model if not already done and sort covariates from model variables
  ###########################################################
  ###               OPENMX USED HERE                      ###
  ###########################################################
  if ((control$sem.prog == "OpenMx") || (control$sem.prog == "ctsem")) {
    if ((control$sem.prog == "ctsem")) {
      ## 11.08.2022: check data format. Currently, only wide format is supported.
      if (all(is.na(match(
        paste0(model$ctmodelobj$manifestNames, "_T0"),
        colnames(data)
      )))) {
        stop("Long format data detected. Data need to be in wide format.")
        # Check if the model unsupported components
        # to be done
      }

      model$mxobj@manifestVars <- paste0(
        model$ctmodelobj$manifestNames, "_T",
        rep(0:(model$ctmodelobj$Tpoints - 1),
          each = model$ctmodelobj$n.manifest
        )
      )
      mxmodel <- model$mxobj
    } else {
      mxmodel <- model
    }

    if (is.null(data)) {
      if (is.null(mxmodel@data)) {
        stop("MxModel has no data associated!")
      }
      data <- mxmodel@data@observed
    }

    # sanity check
    if (any(!(covariates %in% names(data)))) {
      stop(
        paste(
          "Some of the specified predictors are not in the dataset provided: ",
          paste(covariates[(!(covariates %in% names(data)))], sep = "", collapse = ",")
        )
      )
    }

    tmp <- getPredictorsOpenMx(mxmodel, data, covariates)
    model.ids <- tmp[[1]]
    covariate.ids <- tmp[[2]]

    # check whether character columns are given as predictors
    for (i in covariate.ids) {
      if (!is.factor(data[, i]) && !is.numeric(data[, i])) {
        # this column is neither numeric or a factor, thus cannot be handled
        # probably a vector of strings
        ui_stop("Predictor '", colnames(data)[i], "' is neither a factor nor numeric. This is likely causing trouble. Please remove or specify as factor or ordered.")
      }
    }

    # check whether numeric covariates have more than 9 observed values
    # if score-tests are used, otherwise score statistics can become
    # unstable
    if (control$method == "score") {
      for (i in covariate.ids) {
        if (!is.factor(data[, i]) && is.numeric(data[, i])) {
          # this column is numeric, should have more than 9 unique values!
          check_9levels <- length(unique(data[, i])) > 9
          if (!check_9levels) {
            ui_warn("Predictor '", colnames(data)[i], "' has 9 or fewer unique values. Consider coding as ordinal to avoid instability with score-based tests.")
          }
        }
      }
    }

    # 15.08.2022: all OpenMx models are estimated here if not already estimated
    ## ctsem are already estimated once
    if (control$sem.prog == "OpenMx" && !summary(model)$wasRun) {
      ui_message("Model was not run. Estimating parameters now.")
      suppressMessages(model <- OpenMx::mxTryHard(model = model, paste = FALSE, silent = TRUE))
    }


    # Prepare objects for fast score calculation
    ## Only for linear models (semtree$linear == TRUE) or for models with definition variables
    # Note: model must be run - this is assured by previous code block that performs mxTryHard()
    if (control$method == "score" & control$sem.prog == "OpenMx") {
      control <- c(
        control,
        list(scores_info = OpenMx_scores_input(
          x = model,
          control = control
        ))
      )
    }
  }

  ###########################################################
  ###               lavaan USED HERE                      ###
  ###########################################################
  if (control$sem.prog == "lavaan") {
    if (is.null(data)) {
      ui_stop("Must include data for analysis!")
    }

    tmp <- getPredictorsLavaan(model, data, covariates)
    model.ids <- tmp[[1]]
    covariate.ids <- tmp[[2]]
  }

  meta <- list()
  meta$model.ids <- model.ids
  meta$covariate.ids <- covariate.ids

  # ID function generator (actually starts at node id 1!)
  next_id <- function() {
    id <- 0L
    
    function() {
      id <<- id + 1L
      id
    }
  }

  # create default constraints if none specified for invariance testing of nested models
  if (is.null(invariance)) {
    invariance <- NULL
  } else {
    if (control$method != "naive") {
      ui_message("Invariance is only implemented for naive variable selection.")
      return(NULL)
    }
    if (is.na(control$alpha.invariance)) {
      ui_message("No Invariance alpha selected. alpha.invariance set to:", control$alpha)
      control$alpha.invariance <- control$alpha
    }

    if (is(invariance, "character")) {
      invariance <- list(invariance)
    } else {
      if (!is(invariance, "list")) {
        ui_stop("Invariance must contain an array of parameter names or a list of such arrays.")
      }
    }
  }

  # heuristic checks whether variables are correctly coded
  # to avoid problems in the computation of test statistics
  for (cid in covariate.ids) {
    column <- data[, cid]
    if (is.numeric(column)) {
      if (length(unique(column)) <= 10) {
        ui_warn("Variable ", names(data)[cid], " is numeric but has only few unique values. Consider recoding as ordered factor.")
      }
    }
  }

  # check for no missing data in covariates if score statistics are used
  if (control$method == "score") {
    for (cid in covariate.ids) {
      column <- data[, cid]
      if (sum(is.na(column)) > 0) {
        ui_stop("Variable ", names(data)[cid], " has missing values. Computation of score statistic not possible.")
        return(NULL)
      }
    }
  }



  # correct method selection check
  method.int <- pmatch(control$method, c("cv", "naive", "fair", "fair3", "score"))
  if (is.na(method.int)) {
    ui_stop("Unknown method in control object! Try either 'naive', 'fair', 'fair3', 'score', or 'cv'.")
  }

  # if this is still null, no data was given
  if (is.null(data)) {
    ui_stop("No data were provided!")
  }

  # sanity checks, duplicated col names?
  if (any(duplicated(names(data)))) {
    ui_stop("Dataset contains duplicated columns names!")
  }

  # set a seed for user to repeat results if no seed provided
  if (!is.null(control$seed) & !is.na(control$seed)) {
    set.seed(control$seed)
  }
  ###########################################################
  ###               OPENMX USED HERE                      ###
  ###########################################################


  # grow tree
  if (control$sem.prog == "OpenMx") {
    if (control$verbose) {
      message("OpenMx model estimation selected!")
    }
  } else if (control$sem.prog == "lavaan") {
    if (control$verbose) {
      message("lavaan model estimation selected!")
    }
  } else if (control$sem.prog == "ctsem") {
    if (control$verbose) {
      message("ctsem model estimation selected!")
    }
  } else {
    stop("Unknown model type. Use OpenMx or lavaans models only!")
  }



  # save time before starting the actual tree growing
  start.time <- proc.time()

  # start the recursive growTree() function to do the
  # actual heavy lifting
  tree <- growTree(
    model = model, mydata = data, control = control,
    invariance = invariance, meta = meta,
    constraints = constraints, next_id = next_id(), 
    ...
  )


  # determine time elapsed
  elapsed <- proc.time() - start.time


  # save various information in the result object and
  # assign it class 'semtree'
  tree$elapsed <- elapsed
  tree$control <- control
  tree$constraints <- constraints
  tree$version <- tryCatch(sessionInfo()$otherPkgs$semtree$Version)
  class(tree) <- "semtree"

  # tell the user that everything is OK
  ui_ok(
    "Tree construction finished [took ",
    human_readable_time(elapsed[3]), "]."
  )

  return(tree)
}
