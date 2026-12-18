# Summarize plot data by species

Calculates stand density (`N`, trees/ha), basal area (`G`, `m^2/ha`),
and optional volume (`V`, `m^3/ha`), biomass (`W`, `t/ha`), and carbon
(`C`, `t/ha`) per hectare for each species in a plot, optionally
pivoting the top `N` species into wide columns.

## Usage

``` r
silv_summary_species(
  data,
  plot_id,
  species,
  expan = NULL,
  g_ha = NULL,
  diameter = NULL,
  volume = NULL,
  volume_units = "dm3",
  biomass = NULL,
  carbon = NULL,
  top_n = 3
)
```

## Arguments

- data:

  A `data.frame` or `tibble` of tree-level data.

- plot_id:

  Unquoted column name with the plot identifier.

- species:

  Unquoted column name with the species identifier.

- expan:

  Unquoted column name with the tree expansion factor (`trees/ha`). If
  `NULL`, each row is assumed to represent `1` tree/ha.

- g_ha:

  Unquoted column name with the expanded tree basal area per hectare
  (`m^2/ha`, e.g., `g_ha` from
  [`silv_tree_summary()`](https://cidree.github.io/silviculture/reference/silv_tree_summary.md)).
  If `NULL`, `diameter` must be provided.

- diameter:

  Unquoted column name with tree DBH (`d`, in `cm`). Used to calculate
  expanded basal area (`m^2/ha`) if `g_ha` is `NULL`.

- volume:

  Unquoted column name with individual tree volume (`dm^3` or `m^3`),
  optional.

- volume_units:

  Character. Units of individual tree `volume` (`"dm3"` or `"m3"`).
  Default is `"dm3"`.

- biomass:

  Unquoted column name with individual tree biomass (`kg`), optional.

- carbon:

  Unquoted column name with individual tree carbon (`kg`), optional.

- top_n:

  Integer. Number of top species (ranked by basal area) to pivot into
  wide columns (`sp1`, `G_sp1`, `N_sp1`, ...; default: `3`). If `0`,
  returns long format.

## Value

A `tibble` with species-level summaries (`N_sp*` in `trees/ha`, `G_sp*`
in `m^2/ha`, and optional `V_sp*` in `m^3/ha`, `W_sp*` in `t/ha`,
`C_sp*` in `t/ha`).

## Examples

``` r
library(dplyr)
inventory_samples |>
  mutate(expan = silv_density_ntrees_ha(1, 10)) |>
  silv_summary_species(plot_id, species, expan, diameter = diameter, top_n = 3)
#> # A tibble: 5 × 10
#>   plot_id   sp1   sp2   sp3 G_sp1 G_sp2 G_sp3  N_sp1 N_sp2 N_sp3
#>     <int> <int> <int> <int> <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl>
#> 1       7    27    NA    NA 135.  NA    NA     509.    NA    NA 
#> 2       8    28    81    83  15.9  4.55  4.05   63.7  255.  223.
#> 3      10    27    72    81 118.  17.2   4.87  191.   127.  318.
#> 4      53    27    NA    NA  88.6 NA    NA     605.    NA    NA 
#> 5     189    84    81    82  46.1 15.8  10.4  1337.   446.  414.
```
