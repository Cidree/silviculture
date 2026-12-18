# Classify Stand Density Index (`SDI`)

Classifies Stand Density Index (`sdi`, dimensionless) into qualitative
density classes or calculates relative SDI (`%` of `max_sdi`) based on
USDA thresholds.

## Usage

``` r
silv_density_sdi_class(sdi, max_sdi, classify = TRUE)
```

## Arguments

- sdi:

  Numeric vector representing the dimensionless absolute Stand Density
  Index (`SDI`).

- max_sdi:

  Numeric vector representing the dimensionless maximum SDI (`SDImax`)
  for the species/site.

- classify:

  Logical. Whether to classify values into density classes (default is
  `TRUE`). If `FALSE`, returns relative SDI as a percentage (`%`,
  `0-100`).

## Value

A character vector with density classes when `classify = TRUE`, or a
numeric vector of relative SDI percentages (`%`) when
`classify = FALSE`.

## Details

When `classify = TRUE`, relative SDI (`(sdi / max_sdi) * 100`, in `%`)
is classified into four competitive and growth conditions: low density
(`<= 24%`), moderate density (`> 24%` and `<= 34%`), high density
(`> 34%` and `<= 55%`), and extremely high density (`> 55%`).

## References

USDA Forest Service. (n.d.). Stand Density Index.
https://www.fs.usda.gov/Internet/FSE_DOCUMENTS/stelprdb5270993.pdf

## Examples

``` r
## calculate SDI for a Pinus sylvestris stand (max 990)
sdi_val <- silv_density_sdi(ntrees = 800, dg = 23.4)

## check base classification
silv_density_sdi_class(sdi = sdi_val, max_sdi = 990)
#> [1] "Extremely high density"

## get relative SDI percentage
silv_density_sdi_class(sdi = sdi_val, max_sdi = 990, classify = FALSE)
#> [1] 70.84156
```
