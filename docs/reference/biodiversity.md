# Quantify bio diversity of a SEM Forest

A function to calculate biodiversity of a [`semforest`](semforest.md)
object.

## Usage

``` r
biodiversity(x, aggregate.fun = median)
```

## Arguments

- x:

  A [`semforest`](semforest.md) object

- aggregate.fun:

  Takes a function to apply to the vector of pairwise diversities. By
  default, this is the median.

## Author

Andreas M. Brandmaier
