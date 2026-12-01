# SEMtree Partitioning Tool

The `subtree` function returns a tree from a selected node of the
[`semtree`](semtree.md) returned tree.

## Usage

``` r
subtree(tree, startNode = NULL, level = 0, foundNode = FALSE)
```

## Arguments

- tree:

  A SEMtree object obtained from [`semtree`](semtree.md)

- startNode:

  Node id, which will be future root node (0 to max node number of
  `tree)`

- level:

  Ignore. Only used internally.

- foundNode:

  Ignore. Only used internally.

## Value

Returns a [`semtree`](semtree.md) object which is a partitioned tree
from the input `semtree`.

## Details

The row names of the resulting data frame correspond to internal node
ids and the column names correspond to standard errors in the SEM.
Standard errors of the estimates can be obtained from [`se`](se.md).

## References

Brandmaier, A.M., Oertzen, T. v., McArdle, J.J., & Lindenberger, U.
(2013). Structural equation model trees. *Psychological Methods*, 18(1),
71-86.

## See also

[`semtree`](semtree.md), [`semtree.control`](semtree_control.md)

## Author

Andreas M. Brandmaier, John J. Prindle
