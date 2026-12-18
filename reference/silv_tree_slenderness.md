# Calculate individual tree slenderness coefficient

Computes the individual tree slenderness coefficient (`h / d`) after
converting `height` and `diameter` to the same length unit (`cm`).

## Usage

``` r
silv_tree_slenderness(diameter, height, d_units = "cm", h_units = "m")
```

## Arguments

- diameter:

  Numeric vector of tree DBH (`d`, default in `cm`).

- height:

  Numeric vector of total tree height (`h`, default in `m`).

- d_units:

  Character. Units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or `"m"`).
  Default is `"cm"`.

- h_units:

  Character. Units of `height` (`"mm"`, `"cm"`, `"dm"`, or `"m"`).
  Default is `"m"`.

## Value

A numeric vector of dimensionless slenderness ratios (`h_cm / d_cm`,
numerically equivalent to `(h_m / d_cm) * 100`).

## Examples

``` r
silv_tree_slenderness(diameter = 20, height = 15)
#> [1] 75
```
