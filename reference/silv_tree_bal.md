# Calculate Basal Area of Larger trees (`bal`)

Calculates the Basal Area of Larger trees (`bal`, in `m^2/ha`) for each
tree within each plot, i.e., the cumulative expanded basal area of trees
strictly larger in DBH than the subject tree.

## Usage

``` r
silv_tree_bal(
  data,
  plot_id,
  tree_id,
  diameter = NULL,
  expansion_factor = NULL,
  basal_area_ha = NULL,
  units = "cm"
)
```

## Arguments

- data:

  A data frame containing tree-level measurements.

- plot_id:

  Unquoted column name with the plot identifier.

- tree_id:

  Unquoted column name with the unique tree identifier within the plot.

- diameter:

  Unquoted column name with tree DBH (`d`, default in `cm`). Optional if
  `basal_area_ha` is supplied.

- expansion_factor:

  Unquoted column name with the tree expansion factor (`expan`,
  trees/ha). Optional if `basal_area_ha` is supplied.

- basal_area_ha:

  Unquoted column name with already expanded tree basal area (`g_ha`, in
  `m^2/ha`). If provided, `expansion_factor` is ignored and `diameter`
  is only used for sorting.

- units:

  Character. Measurement units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or
  `"m"`). Default is `"cm"`.

## Value

A numeric vector with `bal` values in `m^2/ha` for each tree.

## Examples

``` r
if (FALSE) { # \dontrun{
inventory_samples |>
  dplyr::mutate(bal = silv_tree_bal(
    inventory_samples, plot_id, tree_id, diameter, exp_factor))
} # }
```
