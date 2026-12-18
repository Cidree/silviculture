# Calculate Forest Fraction Cover from LiDAR Data

This function calculates the forest fraction cover (Fcov) from LiDAR
data. The Fcov in LiDAR is defined as the proportion of first returns
above a specified height threshold (default: 5 meters) relative to the
total number of first returns.

## Usage

``` r
lid_fcov(z, rn, th = 5)
```

## Arguments

- z:

  Numeric vector of LiDAR return heights above ground (`Z`) in `m`.

- rn:

  Integer vector indicating the return number for each LiDAR point.
  First returns are identified by `1L`.

- th:

  Numeric scalar specifying the height threshold in `m` (default: `5`).

## Value

A numeric scalar representing the forest fraction cover (`Fcov`) as a
dimensionless proportion in `[0, 1]` (proportion of first returns above
`th`).

## Examples

``` r
# Example data
z <- c(2, 6, 10, 4, 15)
rn <- c(1, 1, 2, 1, 1)

# Calculate forest fraction cover
lid_fcov(z, rn)
#> [1] 0.5
```
