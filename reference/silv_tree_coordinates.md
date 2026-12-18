# Calculate relative and absolute tree coordinates

Converts polar plot measurements (horizontal `distance` and clockwise
azimuthal `bearing` from North) into Cartesian coordinates (`x_rel`,
`y_rel`) relative to the plot center, and optionally into absolute
coordinates (`x_abs`, `y_abs`) when `x_center` and `y_center` are
supplied.

## Usage

``` r
silv_tree_coordinates(
  distance,
  bearing,
  x_center = NULL,
  y_center = NULL,
  dist_units = "m",
  bearing_units = "grad"
)
```

## Arguments

- distance:

  Numeric vector of horizontal distances from plot center to tree
  (default in `m`).

- bearing:

  Numeric vector of clockwise azimuthal bearings measured from North
  (`0` = North, `90` deg / `100` grad = East).

- x_center:

  Numeric scalar or vector with plot center X coordinate (e.g., UTM
  Easting in `m`), optional.

- y_center:

  Numeric scalar or vector with plot center Y coordinate (e.g., UTM
  Northing in `m`), optional.

- dist_units:

  Character. Units of `distance` (`"mm"`, `"cm"`, `"dm"`, or `"m"`).
  Default is `"m"`.

- bearing_units:

  Character. Angular units of `bearing`: `"grad"` (centesimal gradians,
  0–400, default), `"degree"` (0–360), or `"radian"` (0–2\*pi).

## Value

A `tibble` with relative Cartesian coordinates (`x_rel`, `y_rel`, in
`m`) and, if `x_center` and `y_center` are provided, absolute
coordinates (`x_abs`, `y_abs`, in `m`).

## Examples

``` r
silv_tree_coordinates(distance = 10, bearing = 100)
#> # A tibble: 1 × 2
#>   x_rel    y_rel
#>   <dbl>    <dbl>
#> 1    10 6.12e-16
```
