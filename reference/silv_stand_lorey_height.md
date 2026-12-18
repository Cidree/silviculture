# Calculate Lorey's mean height (`h_lorey` / `hL`)

Calculates the stand mean height weighted by basal area (`h_L`, in `m`).

## Usage

``` r
silv_stand_lorey_height(height, g, ntrees = NULL)
```

## Arguments

- height:

  Numeric vector of total tree heights (`h`, from ground level to apex)
  in `m`.

- g:

  Numeric vector of individual tree basal areas (`g`) in `m^2` (or
  expanded stand basal area in `m^2/ha` when weighted by `ntrees`).

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

## Value

A numeric vector of Lorey's mean heights (`h_lorey`) in `m`.

## Details

The function calculates Lorey's mean height according to:

\$\$h_L = \frac{\sum n_i g_i h_i}{\sum n_i g_i}\$\$

When ntrees is not provided (i.e. `ntrees = NULL`) the formula is simply
the weighted mean of the provided heights and basal areas:

\$\$h_L = \frac{\sum g_i h_i}{\sum g_i}\$\$

## Examples

``` r
## Calculate Lorey's Height by plot and species
library(dplyr)
inventory_samples |>
  mutate(g = silv_tree_basal_area(diameter)) |>
  summarise(
    lh  = silv_stand_lorey_height(height, g),
    .by = c(plot_id, species)
  )
#> # A tibble: 14 × 3
#>    plot_id species    lh
#>      <int>   <int> <dbl>
#>  1       7      27 18.5 
#>  2       8      83  5.46
#>  3       8      28 17.7 
#>  4       8     294  6.95
#>  5       8      81  6.14
#>  6      10      81  7.51
#>  7      10      72 14.2 
#>  8      10      83  6.37
#>  9      10      27 28.6 
#> 10      53      27 23.5 
#> 11     189      81 12.6 
#> 12     189      84 12.9 
#> 13     189      82 10.9 
#> 14     189      83  9.49
```
