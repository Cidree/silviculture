# Calculate stand dominant height (`h0` / `Ho`)

Calculates stand dominant height (`h0` / `Ho`, in `m`) using the Assmann
or Hart definition.

## Usage

``` r
silv_stand_dominant_height(
  diameter,
  height,
  ntrees = NULL,
  which = c("assman", "hart")
)
```

## Arguments

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

- height:

  Numeric vector of total tree heights (`h`, from ground level to apex)
  in `m`.

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

- which:

  Character. Method to calculate dominant height: `"assman"` (default,
  Assmann's definition) or `"hart"`. See Details.

## Value

A numeric vector of dominant heights (`h0`) in `m`.

## Details

The dominant height \\H_0\\ (`Ho`, in `m`) is the mean height of
dominant trees, which is less affected than overall mean height by
thinning or other treatments.

- **Assmann** (`which = "assman"`): calculates \\H_0\\ as the mean
  height of the 100 thickest trees per hectare.

- **Hart** (`which = "hart"`): calculates \\H_0\\ as the mean height of
  the 100 tallest trees per hectare.

When `ntrees = NULL`, the function will assume that each diameter and
height belongs to only one tree. If you have data aggregated by hectare,
supply the number of trees per hectare (`trees/ha`) in this argument.

## References

Assmann, E. (1970) The principles of forest yield study: Studies in the
organic production, structure, increment, and yield of forest stands.
Pergamon Press, Oxford.

## Examples

``` r
## calculate h0 for inventory data grouped by plot_id and species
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
    h0        = silv_stand_dominant_height(dclass, height, ntrees_ha),
    .by       = c(plot_id, species)
  )
#> # A tibble: 57 × 7
#>    plot_id species dclass height ntrees ntrees_ha    h0
#>      <int>   <int>  <dbl>  <dbl>  <int>     <dbl> <dbl>
#>  1       7      27     50  18         3      95.5 19.7 
#>  2       7      27     55  17.6       5     159.  19.7 
#>  3       7      27     35  16.5       1      31.8 19.7 
#>  4       7      27     45  14.6       2      63.7 19.7 
#>  5       7      27     60  19.1       3      95.5 19.7 
#>  6       7      27     25  12.9       1      31.8 19.7 
#>  7       7      27    120  20.9       1      31.8 19.7 
#>  8       8      83     20   5.10      3      95.5  5.15
#>  9       8      83     10   6.10      4     127.   5.15
#> 10       8      28     55  15.5       1      31.8 17.5 
#> # ℹ 47 more rows
```
