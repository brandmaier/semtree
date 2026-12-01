# Variable Importance Convergence Plot

Plot cumulative variable importance estimates as trees are added to a
forest.

## Usage

``` r
varimpConvergencePlot(
  x,
  lty = NULL,
  idx = NULL,
  legend.x = "topright",
  clw = 4,
  legend.cex = 1.5,
  ylim = NULL,
  cex.lab = 1,
  xlim = NULL,
  xlab = NULL,
  ylab = NULL,
  legend.bg = NULL,
  legend.bty = "n",
  na.omit = TRUE,
  extra.legend = NULL,
  aggregate = "mean",
  ...
)
```

## Arguments

- x:

  A variable importance object returned by [`varimp`](varimp.md).

- lty:

  Line types for the covariates. If NULL, selected automatically.

- idx:

  Tree indices to display. If NULL, all trees are displayed.

- legend.x:

  Legend position, or NULL to omit the legend.

- clw:

  Numeric. Line width.

- legend.cex:

  Character expansion factor for the legend.

- ylim:

  Vertical axis limits. If NULL, selected automatically.

- cex.lab:

  Character expansion factor for axis labels.

- xlim:

  Horizontal axis limits. If NULL, selected automatically.

- xlab:

  Horizontal axis label. If NULL, uses "Number of Trees".

- ylab:

  Vertical axis label. If NULL, uses "Absolute Increase in Misfit".

- legend.bg:

  Legend background color.

- legend.bty:

  Legend box type.

- na.omit:

  Boolean. If TRUE, missing estimates are excluded from cumulative
  means. If FALSE, they are replaced by zero.

- extra.legend:

  Additional right margin for a legend outside the plotting region, or
  NULL.

- aggregate:

  Aggregation method: "mean" or "median". Missing estimates are replaced
  by zero for cumulative medians.

- ...:

  Additional arguments passed to
  [`graphics::plot()`](https://rdrr.io/r/graphics/plot.default.html).

## Value

Draws a plot as a side effect.

## See also

[`varimp`](varimp.md)
