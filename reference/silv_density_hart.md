# Hart or Hart-Becking spacing index (`S`)

Calculates the Hart or Hart-Becking spacing index (`S_hart`, in `%`) for
even-aged stands.

## Usage

``` r
silv_density_hart(h0, ntrees, which = c("hart", "hart-becking"))
```

## Arguments

- h0:

  Numeric vector of stand dominant heights (`h0` / `Ho`) in `m`.

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

- which:

  Character. Spacing index formula: `"hart"` (default, square planting
  pattern) or `"hart-becking"` (staggered triangular planting pattern).
  See Details.

## Value

A numeric vector of Hart-Becking spacing indices (`S`) in `%`.

## Details

The spacing index (`%`) can be used to determine whether a thinning is
needed and to evaluate its intensity.

- **Hart Index** (`"hart"`): assumes even-aged stands with square
  planting pattern.

- **Hart-Becking Index** (`"hart-becking"`): assumes staggered
  (triangular) planting pattern.

## References

Assmann, E. (1970) The principles of forest yield study: Studies in the
organic production, structure, increment, and yield of forest stands.
Pergamon Press, Oxford.

## Examples

``` r
library(dplyr)
## Calculate spacing index for each plot
inventory_samples |>
  summarise(
    h0     = silv_stand_dominant_height(diameter, height),
    ntrees = n(),
    .by    = plot_id
  ) |>
  ## calculate number of trees per hectare
  mutate(ntrees_ha = silv_density_ntrees_ha(ntrees, plot_size = 14.1)) |>
  mutate(spacing = silv_density_hart(h0, ntrees_ha))
#> # A tibble: 5 × 5
#>   plot_id    h0 ntrees ntrees_ha spacing
#>     <int> <dbl>  <int>     <dbl>   <dbl>
#> 1       7 17.4      16      256.    35.9
#> 2       8  7.21     22      352.    73.9
#> 3      10 13.0      25      400.    38.4
#> 4      53 21.3      19      304.    26.9
#> 5     189 11.0      80     1281.    25.4
```
