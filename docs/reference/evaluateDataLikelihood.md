# Compute the Negative Two-Loglikelihood of some data given a model (either OpenMx or lavaan)

This helper function is used in the [`semforest`](semforest.md)
[`varimp`](varimp.md) and [`proximity`](proximity.md) aggregate
functions.

## Usage

``` r
evaluateDataLikelihood(
  model,
  data,
  data_type = "raw",
  loglik = c("default", "model", "mvn")
)
```

## Arguments

- model:

  A model as used in [`semtree`](semtree.md) and
  [`semforest`](semforest.md).

- data:

  Data set to apply to a fitted model.

- data_type:

  Type of data ("raw", "cov", "cor")

- loglik:

  Character. Either 'model' for model-based evaluation or 'mvn' for
  multivariate normal density.

## Value

Returns a -2LL model fit for the model

## References

Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U.
(2013). Structural equation model trees. *Psychological Methods*, 18(1),
71-86.

## See also

[`semtree`](semtree.md), [`semforest`](semforest.md)

## Author

Andreas M. Brandmaier, John J. Prindle
