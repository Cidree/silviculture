# Calculate mean DBH (`d`) or derive it from circumference

Calculates the arithmetic mean diameter at breast height (DBH, `d`) from
two perpendicular cross-caliper measurements (`dbh_1`, `dbh_2`), or
derives DBH from trunk circumference at 1.30 m (`perimeter`).

## Usage

``` r
silv_tree_mean_dbh(dbh1 = NULL, dbh2 = NULL, perimeter = NULL, units = "cm")
```

## Arguments

- dbh1:

  Numeric vector with the first caliper DBH measurement (`d_1`, e.g., in
  `cm`).

- dbh2:

  Numeric vector with the second perpendicular caliper DBH measurement
  (`d_2`, e.g., in `cm`).

- perimeter:

  Numeric vector with trunk circumference at 1.30 m (e.g., in `cm`).

- units:

  Character. Measurement units of inputs (`"mm"`, `"cm"`, `"dm"`, or
  `"m"`). Kept for interface consistency; output is returned in the same
  units as the input.

## Value

A numeric vector with the mean DBH (`d`) in the same units as the
inputs.

## Examples

``` r
silv_tree_mean_dbh(dbh1 = 20, dbh2 = 22)
#> [1] 21
silv_tree_mean_dbh(perimeter = 65)
#> [1] 20.69014
```
