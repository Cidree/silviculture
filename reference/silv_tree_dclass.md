# Classify diameters into diameter classes

Classifies measured diameters at breast height (DBH, `d`) into diameter
classes (`dclass`) of a specified width.

## Usage

``` r
silv_tree_dclass(
  diameter,
  dmin = 7.5,
  dmax = NULL,
  class_length = 5,
  include_lowest = TRUE,
  return_intervals = FALSE
)
```

## Arguments

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

- dmin:

  Numeric scalar. Minimum diameter at breast height (DBH, `d`) threshold
  in `cm` (default: `7.5`).

- dmax:

  Numeric scalar. Maximum DBH (`d`) threshold in `cm`. Values greater
  than `dmax` are included in the upper class.

- class_length:

  Numeric scalar. Diameter class width in `cm` (default: `5`).

- include_lowest:

  Logical. If `TRUE` (the default), class intervals are left-closed
  `[d1, d2)`. If `FALSE`, intervals are right-closed `(d1, d2]`.

  \[d1, d2)`. If `FALSE`, intervals are right-closed `(d1, d2\]:
  R:d1,%20d2)%60.%20If%20%60FALSE%60,%20intervals%20are%20right-closed%20%60(d1,%20d2

- return_intervals:

  Logical. If `FALSE` (the default), returns numeric class centers in
  `cm`. If `TRUE`, returns a factor of class intervals.

## Value

A numeric vector of class centers (`dclass`) in `cm`, or a factor of
class intervals if `return_intervals = TRUE`.

## Examples

``` r
library(dplyr)
inventory_samples |>
  mutate(dclass = silv_tree_dclass(diameter))
#> # A tibble: 162 × 5
#>    plot_id species diameter height dclass
#>      <int>   <int>    <dbl>  <dbl>  <dbl>
#>  1       7      27     50.6   18.9     50
#>  2       7      27     57.2   19.8     55
#>  3       7      27     36.4   16.5     35
#>  4       7      27     46.4   18.5     45
#>  5       7      27     55.5   19.5     55
#>  6       7      27     59.5   17.7     60
#>  7       7      27     24.3   12.9     25
#>  8       7      27     50.5   16.6     50
#>  9       7      27     55.3   19.3     55
#> 10       7      27     48.6   18.5     50
#> # ℹ 152 more rows
```
