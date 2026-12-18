# Calculate live crown ratio (`cr`)

Computes the individual tree live crown ratio as
`(height - height_base_crown) / height`.

## Usage

``` r
silv_tree_crown_ratio(height, height_base_crown)
```

## Arguments

- height:

  Numeric vector of total tree heights (`h`) in `m`.

- height_base_crown:

  Numeric vector of heights to the base of the live crown (`hcb`) in
  `m`.

## Value

A numeric vector of dimensionless live crown ratios in `[0, 1]`
(multiply by `100` to express as percentage).

## Examples

``` r
silv_tree_crown_ratio(height = 20, height_base_crown = 8)
#> [1] 0.6
```
