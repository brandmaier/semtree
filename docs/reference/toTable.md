# Tabular Representation of a SEM Tree

Converts a tree into a tabular representation. This may be useful as a
textual representation for use in manuscripts.

## Usage

``` r
toTable(tree, added.param.cols = NULL, round.param = 3)
```

## Arguments

- tree:

  A SEM Tree object.

- added.param.cols:

  String. Add extra columns with parameter estimates. Pass a vector with
  the names of the parameters that should be rendered in the table.

- round.param:

  Integer. Number of digits to round parameter estimates. Default is
  rounding to three digits after the decimal point.

## References

Brandmaier, A. M., Ram, N., Wagner, G. G., & Gerstorf, D. (in press).
Terminal decline in well-being: The role of multi-indicator
constellations of physical health and psychosocial correlates.
*Developmental Psychology*.

## Author

Andreas M. Brandmaier
