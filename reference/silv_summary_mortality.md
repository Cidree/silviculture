# Summarize plot data by mortality status

Calculates stand density (`N`, trees/ha), basal area (`G`, `m^2/ha`),
and optional volume (`V`, `m^3/ha`), biomass (`W`, `t/ha`), and carbon
(`C`, `t/ha`) per hectare partitioned between alive and dead trees in
each plot.

## Usage

``` r
silv_summary_mortality(
  data,
  plot_id,
  dead,
  expan = NULL,
  g_ha = NULL,
  diameter = NULL,
  volume = NULL,
  volume_units = "dm3",
  biomass = NULL,
  carbon = NULL
)
```

## Arguments

- data:

  A `data.frame` or `tibble` of tree-level data.

- plot_id:

  Unquoted column name with the plot identifier.

- dead:

  Unquoted column name indicating whether the tree is dead
  (`TRUE`/`FALSE` or `1`/`0`).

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

## Value

A `tibble` with plot-level mortality summaries (`N_alive`/`N_dead` in
`trees/ha`, `G_alive`/`G_dead` in `m^2/ha`, and optional
`V_alive`/`V_dead` in `m^3/ha`, `W_alive`/`W_dead` in `t/ha`,
`C_alive`/`C_dead` in `t/ha`).

## Examples

``` r
library(dplyr)
inventory_samples |>
  mutate(expan = silv_density_ntrees_ha(1, 10)) |>
  mutate(is_dead = sample(c(TRUE, FALSE), n(), replace = TRUE, prob = c(0.1, 0.9))) |>
  silv_summary_mortality(plot_id, is_dead, expan, diameter = diameter)
#> # A tibble: 5 × 5
#>   plot_id N_alive N_dead G_alive G_dead
#>     <int>   <dbl>  <dbl>   <dbl>  <dbl>
#> 1       7    509.    0     135.    0   
#> 2       8    605.   95.5    25.5   1.55
#> 3      10    732.   63.7   139.    3.68
#> 4      53    573.   31.8    82.0   6.60
#> 5     189   2196.  350.     67.0  11.1 
```
