# Calculate tree basal area per hectare (`ba_ha` / `g_ha`)

Expands individual tree basal area (`g`, in `m^2`) to stand level per
hectare (`m^2/ha`) using the tree expansion factor (`expan`).

## Usage

``` r
silv_tree_basal_area_ha(
  diameter = NULL,
  basal_area = NULL,
  expansion_factor,
  units = "cm"
)
```

## Arguments

- diameter:

  Numeric vector of tree DBH (`d`) in `units` (default: `cm`). Optional
  if `basal_area` is provided.

- basal_area:

  Numeric vector of individual tree basal area (`g`) in `m^2`. Optional
  if `diameter` is provided.

- expansion_factor:

  Numeric vector representing the tree expansion factor (`expan`,
  trees/ha represented by each measured tree).

- units:

  Character. Measurement units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or
  `"m"`). Default is `"cm"`.

## Value

A numeric vector of expanded tree basal area per hectare (`g_ha`) in
`m^2/ha`.

## Examples

``` r
silv_tree_basal_area_ha(diameter = 20, expansion_factor = 127)
#> [1] 3.989823
```
