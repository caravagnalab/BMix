# Plot the clustering of the data.

This functions plots the data as histogram, coloured according to the
hard clustering assignments. This function must receive in input exactly
the same data used for the fit.

## Usage

``` r
plot_clusters(x, data)
```

## Arguments

- x:

  An object of class `bmix` that represents a fit.

- data:

  The data used to compute the fit `x`.

## Value

A ggplot object.

## Examples

``` r
# The same dataset used in the package vignette
data = data.frame(successes = c(rbinom(30, 100, .4), rbinom(70, 100, .7)), trials = 100)

# BMix fit with default parameters
x = bmixfit(data)
#> 
#> ── BMix fit ────────────────────────────────────────────────────────────────────
#> 
#> ℹ Binomials k_B = 1 and 2, Beta-Binomials k_BB = 0; 4 fits to run.
#> 
#> ℹ Bmix best fit completed in 0 mins
#> 
#> ── [ BMix ] My BMix model n = 100 with k = 2 component(s) (2 + 0) ──────────────
#> • Clusters: π = 70% [Bin 2] and 30% [Bin 1], with π > 0.
#> • Binomial Bin 1 with mean = 0.393862912920511.
#> • Binomial Bin 2 with mean = 0.706608106791864.
#> ℹ Score (model selection): ICL = 745.12.

plot_clusters(x, data)
#> Warning: Removed 4 rows containing missing values or values outside the scale range
#> (`geom_bar()`).
```
