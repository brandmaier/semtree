# Find Other Node Split Values

Search tool to search nodes for alternative splitting values found
during the [`semtree`](semtree.md) process. Given a particular node,
competing split values are listed assuming they also meet the criteria
for a significant splitting value as set by
[`semtree.control`](semtree_control.md).

## Usage

``` r
findOtherSplits(node, tree)
```

## Arguments

- node:

  A node from a [`semtree`](semtree.md) object.

- tree:

  A [`semtree`](semtree.md) object which the node is part of.

## Value

A [`data.frame()`](https://rdrr.io/r/base/data.frame.html) with rows
corresponding to the variable names and split values for alternative
splits found in the node of interest. ...

## References

Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U.
(2013). Structural equation model trees. *Psychological Methods*, 18(1),
71-86.

## Author

Andreas M. Brandmaier, John J. Prindle
