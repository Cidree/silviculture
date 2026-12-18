# Predict Stand Density Index automatically

`silv_density_sdi_auto()` is a vectorized function that automatically
selects the best available Stand Density Index exponent (`beta`) for
each row based on a provided species, country, and region from the
internal `sdi_coefficients` database.

If an exact species, country, and region match is not found, the
function falls back to a country-wide species model (`region = "all"`),
then searches other countries, then falls back to a genus-level fallback
(e.g., "Pinus spp."), and finally to the default SDI exponent
(`beta = -1.605` from Reineke 1933).

## Usage

``` r
silv_density_sdi_auto(
  ntrees,
  dg,
  species,
  country = NULL,
  region = NULL,
  classify = FALSE,
  climatic_model = NULL,
  clim_value = NULL,
  quiet = FALSE
)
```

## Arguments

- ntrees:

  Numeric vector of tree counts or stand density (`N`, trees/ha) for
  each observation or diameter class. If `ntrees = NULL`, each element
  is assumed to represent one individual tree (`1`).

- dg:

  Numeric vector of stand quadratic mean diameters (`dg`) in `cm`.

- species:

  Character string or vector of scientific species names (e.g.,
  `"Pinus sylvestris"`).

- country:

  Character string or vector of country names (e.g., `"Spain"`).
  Defaults to `NULL` (no country specified).

- region:

  Character string or vector of region names (e.g.,
  `"Castilla y León"`). Defaults to `NULL` (no region specified).

- classify:

  Logical. Whether to automatically calculate `SDImax` and classify
  relative stand density (default is `FALSE`).

- climatic_model:

  Character. Specific climate-dependent model name (e.g., `"P1"`,
  `"MXT3"`). Passed to
  [`silv_density_sdimax()`](https://cidree.github.io/silviculture/reference/silv_density_sdimax.md)
  when `classify = TRUE`.

- clim_value:

  Numeric vector of climatic variable values corresponding to
  `climatic_model` (e.g., precipitation in `mm` or temperature). Passed
  to
  [`silv_density_sdimax()`](https://cidree.github.io/silviculture/reference/silv_density_sdimax.md)
  when `classify = TRUE`.

- quiet:

  Logical. If `FALSE`, informs the user about fallbacks to genus or
  default models.

## Value

A `data.frame` with columns:

- `sdi`: Dimensionless absolute Stand Density Index (`SDI`).

- `beta`: Reineke beta exponent (slope) used in the calculation.

- `sdi_model`: Reference and geographic scope of the `beta` exponent
  used.

- `sdimax`: (If `classify = TRUE`) Dimensionless maximum SDI (`SDImax`)
  for the species.

- `sdi_class`: (If `classify = TRUE`) Qualitative density class based on
  relative SDI.

## Examples

``` r
# Calculate SDI with automatic selection
silv_density_sdi_auto(
  ntrees = 800,
  dg = 23.4,
  species = "Pinus sylvestris",
  region = "Castilla y León"
)
#> ℹ Exact country  not found for "Pinus sylvestris". Using fallback country "Spain" from "del-rio-2006".
#>        sdi  beta                             sdi_model
#> 1 693.0407 -1.75 del-rio-2006 (Spain, Castilla y León)

# With automatic classification
silv_density_sdi_auto(
  ntrees = 800,
  dg = 23.4,
  species = "Pinus sylvestris",
  classify = TRUE
)
#> ℹ Exact region  not found for "Pinus sylvestris". Using fallback region "all" from "aguirre-2017".
#>        sdi    beta                         sdi_model   sdimax
#> 1 698.2438 -1.6588 aguirre-2017 (Spain, all regions) 1114.795
#>                sdi_class
#> 1 Extremely high density
# Fallback to default
silv_density_sdi_auto(
  ntrees = 800,
  dg = 23.4,
  species = "Unknown species"
)
#> ℹ Exact model for "Unknown species" not found. Using default beta -1.605.
#>        sdi   beta             sdi_model
#> 1 701.3315 -1.605 reineke-1933 (-1.605)
```
