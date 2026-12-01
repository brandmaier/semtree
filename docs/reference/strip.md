# Retain only basic tree structure

Removes all elements of a `semforest` or `semtree` except for the tree
structure and terminal node parameters. This is to reduce the heavy
memory footprint of sem trees and forests.

## Usage

``` r
strip(x, parameters = NULL)
```

## Arguments

- x:

  An object for which a method exists.

- parameters:

  Character vector, referencing parameters in the SEM model. Defaults to
  `NULL`, in which case all free model parameters are returned.

## Value

List

## Details

Objects of class `semforest` and `semtree` are very large, which
complicates downstream operations such as making partial dependence
plots, or using the model in interactive contexts (like Shiny apps).
Running `strip` removes all elements of the model except for the tree
structure and terminal node parameters. Note that some methods are no
longer available for the resulting object - e.g., [`varimp`](varimp.md)
requires the terminal node SEM models to compute the likelihood ratio.

## Examples

``` r
if (FALSE) { # \dontrun{
if(interactive()){
 #EXAMPLE1
 }
} # }
```
