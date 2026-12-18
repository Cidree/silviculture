# Calculate stand basal area (`G`)

Calculates basal area in square meters (`m^2`) or square meters per
hectare (`m^2/ha`, `G`) when `ntrees` gives trees per hectare.

## Usage

``` r
silv_stand_basal_area(diameter, ntrees = NULL, units = "cm")
```

## Arguments

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

- units:

  Character. Measurement units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or
  `"m"`). Default is `"cm"`.

## Value

A numeric vector of basal area in `m^2` (or `m^2/ha` when `ntrees`
represents trees per hectare).

## Details

The function uses the formula:

\\G = \frac{\pi}{40000} \cdot D^2 \cdot \text{ntrees}\\

where `G` is the basal area in \\m^2\\, and `D` is the diameter in `cm`.
If `ntrees` is the number of trees per hectare (`N`, trees/ha), then the
result is in \\m^2/ha\\. For grouped diameter classes, it is recommended
to use the quadratic mean diameter (`dg`) calculated with
[`silv_stand_qmean_diameter()`](https://cidree.github.io/silviculture/reference/silv_stand_qmean_diameter.md).

Note that if `ntrees = NULL`, the output of the function will be exactly
the same as in
[`silv_tree_basal_area()`](https://cidree.github.io/silviculture/reference/silv_tree_basal_area.md).

## Examples

``` r
## calculate G for inventory data grouped by plot_id and species
library(dplyr)
inventory_samples |>
mutate(dclass = silv_tree_dclass(diameter)) |>
  summarise(
    height = mean(height, na.rm = TRUE),
    ntrees = n(),
    .by    = c(plot_id, species, dclass)
  ) |>
  mutate(
    ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 10),
    dg        = silv_stand_qmean_diameter(dclass, ntrees_ha),
    g         = silv_stand_basal_area(dclass, ntrees_ha),
    .by       = c(plot_id, species)
  )
#> # A tibble: 57 × 8
#>    plot_id species dclass height ntrees ntrees_ha    dg     g
#>      <int>   <int>  <dbl>  <dbl>  <int>     <dbl> <dbl> <dbl>
#>  1       7      27     50  18         3      95.5  57.9 18.8 
#>  2       7      27     55  17.6       5     159.   57.9 37.8 
#>  3       7      27     35  16.5       1      31.8  57.9  3.06
#>  4       7      27     45  14.6       2      63.7  57.9 10.1 
#>  5       7      27     60  19.1       3      95.5  57.9 27   
#>  6       7      27     25  12.9       1      31.8  57.9  1.56
#>  7       7      27    120  20.9       1      31.8  57.9 36   
#>  8       8      83     20   5.10      3      95.5  15.1  3   
#>  9       8      83     10   6.10      4     127.   15.1  1   
#> 10       8      28     55  15.5       1      31.8  57.6  7.56
#> # ℹ 47 more rows
```
