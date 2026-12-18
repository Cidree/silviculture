# Calculate normal trunk circumference

Computes the normal trunk circumference (`diameter * pi`) at breast
height (1.30 m).

## Usage

``` r
silv_tree_circumference(diameter, units = "cm")
```

## Arguments

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

- units:

  Character. Measurement units of `diameter` (`"mm"`, `"cm"`, `"dm"`, or
  `"m"`). Output is returned in the same units as `diameter`.

## Value

A numeric vector of normal circumferences in the same units as
`diameter` (default: `cm`).

## Examples

``` r
silv_tree_circumference(20)
#> [1] 62.83185
```
