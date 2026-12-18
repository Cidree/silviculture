# Calculate Reineke's Stand Density Index (`SDI`)

Computes Reineke's Stand Density Index (`SDI`, dimensionless), relating
stand density (`N`, trees/ha) and quadratic mean diameter (`dg`, cm)
standardized to a reference diameter of `25.4 cm`.

## Usage

``` r
silv_density_sdi(ntrees, dg, beta = 1.605)
```

## Arguments

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

- dg:

  Numeric vector of stand quadratic mean diameters (`dg`) in `cm`.

- beta:

  Numeric scalar or vector. Stand Density Index exponent (default is
  `1.605`, corresponding to Reineke's slope `r = -1.605`; sign is
  handled automatically via `-abs(beta)`).

## Value

A numeric vector representing the dimensionless absolute `SDI`.

## Details

Calculated as \\SDI = N \cdot (25.4 / dg)^{-\|\beta\|}\\ where `N` is in
`trees/ha` and `dg` is in `cm`. The SDI has different interpretations
depending on the species, location, and management type (even-aged,
uneven-aged...). The value of maximum SDI (`SDImax`) must be determined
from the literature and used carefully. The `beta` exponent allows
adjustments for different species or mixed stands.

## References

Reineke, L. H. (1933). Perfecting a stand-density index for even-aged
forests. Journal of Agricultural Research, 46(7), 627-638. URL:
https://research.fs.usda.gov/download/treesearch/60134.pdf

## Examples

``` r
## calculate SDI for a Pinus sylvestris stand (beta = 1.605)
silv_density_sdi(ntrees = 800, dg = 23.4)
#> [1] 701.3315

## calculate SDI with custom beta
silv_density_sdi(ntrees = 800, dg = 23.4, beta = 1.7)
#> [1] 695.8884
```
