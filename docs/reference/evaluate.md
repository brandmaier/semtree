# Average Deviance of a Dataset given a Forest

Evaluates the average deviance (-2LL) of a dataset given a forest.

## Usage

``` r
evaluate(x, data = NULL, ...)
```

## Arguments

- x:

  A fitted [`semforest`](semforest.md) object

- data:

  A data.frame

- ...:

  No extra parameters yet.

## Value

Average deviance

## References

Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U.
(2013). Structural equation model trees. *Psychological Methods*, 18(1),
71-86.

## See also

[`evaluateDataLikelihood`](evaluateDataLikelihood.md),
[`semtree`](semtree.md), [`semforest`](semforest.md)

## Author

Andreas M. Brandmaier
