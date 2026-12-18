# Calculate individual tree or log volume (`v`)

Calculates the stem or log volume in cubic meters (`m^3`) using
Pressler, Huber, Smalian, or Newton formulas.

## Usage

``` r
silv_tree_volume(
  diameter_base = NULL,
  diameter_top = NULL,
  diameter_center = NULL,
  diameter = NULL,
  height = NULL,
  formula = "pressler",
  ntrees = NULL
)
```

## Arguments

- diameter_base:

  Numeric vector of base diameters in `cm` (required for `"pressler"` if
  `diameter` is not supplied, `"smalian"`, and `"newton"`).

- diameter_top:

  Numeric vector of top diameters in `cm` (required for `"smalian"` and
  `"newton"`).

- diameter_center:

  Numeric vector of mid-section diameters in `cm` (required for
  `"huber"` and `"newton"`).

- diameter:

  Numeric vector of diameters at breast height (DBH, `d`) in `cm` (used
  by `"pressler"` when `diameter_base` is not supplied).

- height:

  Numeric vector of tree or log heights (`h`) in `m` (required for all
  formulas; for `"pressler"`, the Pressler directrix height in `m`).

- formula:

  Character. Volume formula to use: `"pressler"` (default), `"huber"`,
  `"smalian"`, or `"newton"`.

- ntrees:

  Numeric vector with the number of trees of the same dimensions (`N`).
  Defaults to `1` if `NULL`.

## Value

A numeric vector of volumes (`v`) in `m^3`.

## Examples

``` r
silv_tree_volume(diameter_base = 30, height = 20, formula = "pressler")
#> ! When using Pressler formula, height is assumed to be the Pressler directrix point (i.e., the height at which the stem diameter is half the base diameter).
#> [1] 0.9424778
silv_tree_volume(diameter_center = 25, height = 15, formula = "huber")
#> [1] 0.7363108
silv_tree_volume(diameter_base = 30, diameter_top = 20, height = 20, formula = "smalian")
#> [1] 1.021018
```
