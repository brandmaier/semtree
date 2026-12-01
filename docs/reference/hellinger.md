# Hellinger distance of two multivariate normal distributions

Compute distance between two multivariate normal distribution of
matching dimension. To be used with the diversity function.

## Usage

``` r
hellinger(mu1, cov1, mu2, cov2)
```

## Arguments

- mu1:

  Mean vector of the first distribution

- cov1:

  Covariance matrix of the first distribution

- mu2:

  Mean vector of the second distribution

- cov2:

  Covariance matrix of the second distribution

## Examples

``` r
mu1 <- c(0, 0)
mu2 <- c(1, 0)
cov1 <- diag(2)
cov2 <- diag(2)
hellinger(mu1, cov1, mu2, cov2)
#>           [,1]
#> [1,] 0.1175031
```
