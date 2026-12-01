# Plot a SEM Tree

Plot the structure of a SEM tree and parameter estimates in its terminal
nodes.

## Usage

``` r
# S3 method for class 'semtree'
plot(
  x,
  type = 2,
  no.plot = FALSE,
  show.nonconvergence = FALSE,
  filter.parameters = NULL,
  ...
)
```

## Arguments

- x:

  A [`semtree`](semtree.md) object.

- type:

  Tree layout type passed to
  [`prp`](https://rdrr.io/pkg/rpart.plot/man/prp.html). Default is 2.

- no.plot:

  If TRUE, return the converted `rpart` object without drawing a plot.

- show.nonconvergence:

  If TRUE, mark terminal nodes whose models did not converge.

- filter.parameters:

  Character vector of parameter names to display in terminal nodes. If
  NULL, display all parameters. An error is raised if no names match a
  node's model parameters.

- ...:

  Additional arguments passed to
  [`prp`](https://rdrr.io/pkg/rpart.plot/man/prp.html).

## Value

If `no.plot = TRUE`, an `rpart` object representing the tree. Otherwise,
the result of [`prp`](https://rdrr.io/pkg/rpart.plot/man/prp.html) is
returned invisibly and a plot is drawn.

## See also

[`semtree`](semtree.md), [`plotTreeStructure`](plotTreeStructure.md),
[`prp`](https://rdrr.io/pkg/rpart.plot/man/prp.html)

## Examples

``` r
data(lgcm)
model <- lavaan::lavaan("o1 ~ mu*1; o1 ~~ v*o1", data = lgcm)
tree <- semtree(model, data = lgcm, predictors = "training",
                control = semtree_control(max.depth = 1))
#> ✖ Variable training is numeric but has only few unique values. Consider recoding as ordered factor.
#> ✔ Tree construction finished [took less than a second].
plot(tree)

plot(tree, filter.parameters = "mu")

```
