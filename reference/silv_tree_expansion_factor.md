# Calculate tree expansion factor (`expan`)

Calculates the tree expansion factor (`expan`, number of trees per
hectare represented by each sampled tree) for fixed-area plots or
Spanish National Forest Inventory (SNFI) concentric circular plots.

## Usage

``` r
silv_tree_expansion_factor(
  type = c("fixed_area", "snfi"),
  plot_area = NULL,
  diameter = NULL,
  d_units = "cm",
  a_units = "m2"
)
```

## Arguments

- type:

  Character. Plot sampling design: `"fixed_area"` (default) or `"snfi"`.

- plot_area:

  Numeric vector with plot surface area in `m^2` (or `ha` if
  `a_units = "ha"`). Required when `type = "fixed_area"`.

- diameter:

  Numeric vector of tree DBH (`d`, default in `cm`). Required when
  `type = "snfi"`, where concentric subplot radii are 5 m
  (`7.5 <= d < 12.5` cm), 10 m (`12.5 <= d < 22.5` cm), 15 m
  (`22.5 <= d < 42.5` cm), and 25 m (`d >= 42.5` cm).

- d_units:

  Character. Units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or `"m"`).
  Default is `"cm"`.

- a_units:

  Character. Units of `plot_area` (`"m2"` or `"ha"`). Default is `"m2"`.

## Value

A numeric vector with the tree expansion factor (`expan`, in
`trees/ha`).

## Examples

``` r
silv_tree_expansion_factor(type = "fixed_area", plot_area = 500)
#> [1] 20
silv_tree_expansion_factor(type = "snfi", diameter = 15)
#> [1] 31.83099
```
