# Changelog

## semtree 0.10.0 (2026)

### Breaking changes and changed defaults

- Forests constructed with
  [`semforest_control()`](../reference/semforest_control.md) now use
  `method = "naive"` with MaxLR-based split-point selection instead of
  the previous `"fair"` method. This can change the resulting forests
  and variable importance estimates. To retain fair splitting, pass
  `control = semtree_control(method = "fair", alpha = 1)` explicitly.
- [`semtree.control()`](../reference/semtree_control.md) is deprecated
  in favor of [`semtree_control()`](../reference/semtree_control.md).
  Existing calls issue a warning; use the new name in scripts. The same
  is true for [`semforest_control()`](../reference/semforest_control.md)
  which is now favored.
- Removed the deprecated `folds` argument and the unused `fold` option
  from tree controls.
- Removed `global.invariance` from
  [`semtree.constraints()`](../reference/semtree.constraints.md). This
  option fixed parameters at their maximum likelihood estimates;
  equivalent constraints should now be specified directly in the model.
- Tree construction now checks model convergence by default. Set
  `check.convergence = FALSE` in
  [`semtree_control()`](../reference/semtree_control.md) to disable this
  check.
- Package now depends on R\>=3.5.0 (because it relies on precomputed
  data for vignettes)

### Bug fixes

- Fixed incorrect split descriptions in
  [`toTable()`](../reference/toTable.md) and added default rounding of
  parameter estimates.
- Fixed tree-depth calculations.
- Fixed score-based tests with multiple focus parameters.
- Removed duplicate parameter labels from tree plots for lavaan models
  with equality constraints.
- Removed outdated information from printed tree controls.

### New features

- Added support for focus parameters in lavaan models. Focus parameters
  are not yet supported with `method = "fair"`.
- Variable importance estimation now selects the permutation scheme
  automatically according to whether focus parameters are specified.
- Exported [`aggregateVarimp()`](../reference/aggregateVarimp.md) for
  aggregating variable importance estimates across a forest.
- Added a `scale.by` argument to
  [`aggregateVarimp()`](../reference/aggregateVarimp.md).
- Added [`thinOut()`](../reference/thinOut.md) to remove trees without
  splits from a forest.
- Trees now record the number of model comparisons at each node.
- Added support for pruning non-converged daughter nodes.
- Added `show.nonconvergence` to
  [`plot.semtree()`](../reference/plot.semtree.md) to mark terminal
  nodes whose models did not converge.
- Added `filter.parameters` to
  [`plot.semtree()`](../reference/plot.semtree.md) to select which
  parameter estimates are displayed.

### Documentation and maintenance

- Added a dedicated help page for
  [`plot.semtree()`](../reference/plot.semtree.md).
- Added missing usage documentation for
  [`hellinger()`](../reference/hellinger.md),
  [`semforest_control()`](../reference/semforest_control.md),
  [`semforest_score_control()`](../reference/semforest_control.md), and
  [`varimpConvergencePlot()`](../reference/varimpConvergencePlot.md).
- Improved input validation and diagnostic messages.

## semtree 0.9.23 (2025)

CRAN release: 2025-11-26

- In semtree control object, the option ‘use.maxlm’ was renamed to
  ‘use.maxlr’ for clarity because it refers to the maxLR statistic as
  proposed by Arnold et al. (2021)
- bug fixes in score function: ensured symmetric labeling in the S
  matrix — this prevents issues with S_deriv creation; corrected
  labeling in the M matrix to allow proper subsetting and avoid
  duplicated mean labels; contributed by Moritz John
- removed `naive.bonferroni.correction` in `semtree.control` object.
  This used to be an option to choose how the number of test was
  computed. This is now always the number of variables. Bonferroni
  correction is now also numerically more stable
- moved code for Bonferroni correction outside the stopping rule code.
- new vignettes to demonstrate parallel processing and Bonferroni
  correction

## semtree 0.9.22 (2025)

CRAN release: 2025-07-28

- added multivariate density to evaluate loglikelihood of lavaan models
  (thanks to Yves Rosseel for support). New option in semtree.control
  allows to choose between different approaches for lavaan models. New
  default ist multivariate normal computation for lavaan models as it
  fixes bug with likelihood evaluation when the number of cases is small
- now shipping a preliminary boruta implementation

## semtree 0.9.21 (2024)

- added merge functions for varimp objects
- fixed error in to.table() which convert everything to strings
- fixed issue in OpenMx models with unnamed parameters in matrices
- fixed a bug in toLatex() of trees, where edge labels were undefined

## semtree 0.9.20 (2024)

CRAN release: 2024-04-08

- added an error handler for score-based tests when the vcov matrix
  cannot be computed (e.g., models with Heywood cases)
- leaner package imports: removed dependency on bitops and stringr
  package
- prefer [`semforest_control()`](../reference/semforest_control.md) over
  [`semforest.control()`](../reference/semforest_control.md) and
  [`semtree_control()`](../reference/semtree_control.md) over
  [`semtree.control()`](../reference/semtree_control.md)
- added heuristics for choosing `mtry` in forests (if `NULL`) and for
  choosing `min.N` and `min.bucket` (if `NULL`)
- moved dependency on `ctsemOMX` to suggested package

## semtree 0.9.19 (2023)

CRAN release: 2023-11-26

- changed default behavior of print function of `varimp`, such that
  na.omit=TRUE, which is consistent with other packages like party or
  partykit
- fixed issues with [`toTable()`](../reference/toTable.md)-command, by
  default, all parameters are shown now, also fixed a bug with
  score-based tests and toTable()
- fixed problem with focus-parameters and variable importance
- bugfix in score-based tests that sometimes did not respect min.N
  constraints
- new functionality for parameter contribution evaluation
- more verbose vignettes
- removed dependency on set, plotrix and digest package to make package
  imports leaner

## semtree 0.9.18 (2022)

CRAN release: 2022-05-13

- happily welcoming Caspar van Lissa to the developer team
- more efficient implementation of partial dependence and proximity
- new predict() functions
- bugfix in handling factors with non-numeric levels
- removed crossvalidation splitting after deprecation in v0.9.15
- exporting strip() function for lighter SEM trees in forests
- introducing new classed tree_stripped and forest_stripped

## semtree 0.9.16 (2021)

CRAN release: 2021-06-11

- removed all code based on parallel-package and replace by
  future-equivalent. Thanks to Michael Krause!
- restored semtree.print() generic function that was accidentally
  dropped in 0.9.15
- fix to score-based tests to support definition variables in OpenMx.
  Thanks to Manuel Arnold!

## semtree 0.9.15 (2021)

CRAN release: 2021-04-28

- roll-out of score-based tests - use method “score” to enable
- use of method “cross-validation” is now deprecated and discouraged
- added variable importance for focus parameters
- added new vignettes
- fixed compatibility with new OpenMx version

## semtree 0.9.14 (2020)

CRAN release: 2020-01-07

- added requirement rpart.plot \> 3.0.6 to avoid error w.r.t. to missing
  round.int
- Manuel Arnold joined the team to work on a score-test implementation
- fixed behavior of min.N in semtree.control()
- semtree captions uses signif for truncating decision thresholds to
  three significant digits
- fixed class type checks to be compatible with upcoming R 4.0.0

## semtree 0.9.13 (2018)

CRAN release: 2018-11-05

- bugfix in invariance testing
- fix to remove warning from rpart plot (version 3.0.0 and above)

## semtree 0.9.12 (2018)

CRAN release: 2018-02-13

- bugfix in split evaluation procedure for cases where variables are
  named ‘c’, which crashed semtree
- bugfix in varimpConvergencePlot: na.omit command logic was inverted

## semtree 0.9.11 (2017)

CRAN release: 2017-12-14

- semforests support for lavaan models including variable importance and
  partial dependence
- crossvalidated likelihood supported with lavaan
- plots of semtrees show correct \#df when using focus parameters
- added diversity functions

## semtree 0.9.10 (2017)

CRAN release: 2017-04-05

- added NEWS.md file
- bugfix to partial dependence on variables of type factor
- bugfixes to plotting of partial dependence
- deprecated partialDependencePlot and introduced partialDependence()
  function with S3 plotting method
- added parallel computation option to partialDependence
- added new demo scripts
- added extra.legend parameter to varimpConvergencePlot
- bugfix in traverse() that led to underestimations of variable
  importance in some cases
- added error message when trying to use lavaan and global constraints
