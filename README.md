
# silviculture <a href="https://cidree.github.io/silviculture/"><img src="man/figures/logo.png" alt="silviculture website" align="right" height="138"/></a>

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/silviculture)](https://CRAN.R-project.org/package=silviculture)
[![Lifecycle:
stable](https://img.shields.io/badge/lifecycle-stable-brightgreen.svg)](https://lifecycle.r-lib.org/articles/stages.html#stable)
[![Codecov test
coverage](https://codecov.io/gh/Cidree/silviculture/graph/badge.svg)](https://app.codecov.io/gh/Cidree/silviculture)
[![License: GPL
v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![Last Month
Downloads](https://cranlogs.r-pkg.org/badges/last-month/silviculture?color=green)](https://CRAN.R-project.org/package=silviculture)
[![Total
Downloads](https://cranlogs.r-pkg.org/badges/grand-total/silviculture?color=blue)](https://CRAN.R-project.org/package=silviculture)
<!-- badges: end -->

`silviculture` is an R package designed to streamline forest inventory
processing and silvicultural analysis. It provides modular, vectorized
functions built with Tidyverse and `S7` conventions for tree- and
stand-level dendrometry, stand density and site quality indices,
allometric predictions (volume, biomass, carbon, height), thinning
simulations, sampling design, and LiDAR structural metrics.

## Installation

You can install the released version of `silviculture` from
[CRAN](https://CRAN.R-project.org/package=silviculture) with:

``` r
install.packages("silviculture")
```

Or install the development version from
[GitHub](https://github.com/Cidree/silviculture) with:

``` r
# install.packages("pak")
pak::pak("Cidree/silviculture")
```

## Overview

Functions are organized into consistent module prefixes:

- **`silv_tree_*()`**: individual tree metrics (`silv_tree_dclass()`,
  `silv_tree_basal_area()`, `silv_tree_basal_area_ha()`,
  `silv_tree_volume()`, `silv_tree_mean_dbh()`,
  `silv_tree_circumference()`, `silv_tree_slenderness()`,
  `silv_tree_crown_ratio()`, `silv_tree_bal()`, `silv_tree_bas()`,
  `silv_tree_expansion_factor()`, `silv_tree_coordinates()`,
  `silv_tree_summary()`).
- **`silv_stand_*()`** & **`silv_site_factor()`**: stand-level metrics
  (`silv_stand_basal_area()`, `silv_stand_dominant_diameter()`,
  `silv_stand_dominant_height()`, `silv_stand_lorey_height()`,
  `silv_stand_qmean_diameter()`, `silv_stand_slenderness()`,
  `silv_site_factor()`).
- **`silv_density_*()`**: stand density and spacing indices
  (`silv_density_ntrees_ha()`, `silv_density_hart()`,
  `silv_density_sdi()`, `silv_density_sdi_auto()`,
  `silv_density_sdimax()`, `silv_density_sdi_class()`).
- **`silv_predict_*()`** & **`eq_*()`**: allometric predictions for SNFI
  volume (`silv_predict_snfi_volume()`), tree biomass
  (`silv_predict_biomass()`, `silv_predict_biomass_auto()`,
  `silv_predict_biomass_components()`), carbon stock
  (`silv_predict_carbon()`, `silv_predict_carbon_auto()`), and
  height–diameter curves (`silv_predict_height()`).
- **`silv_summary*()`**: inventory aggregation by diameter class, plot,
  dominant species, and mortality status (`silv_summary()`,
  `silv_summary_species()`, `silv_summary_mortality()`).
- **`silv_treatment_thinning()`**: thinning simulations from below or
  above.
- **`silv_sample_size_*()`**: sample size estimation for simple and
  stratified forest inventories (`silv_sample_size_simple()`,
  `silv_sample_size_stratified()`).
- **`lid_*()`**: LiDAR-derived metrics (`lid_fcov()`, `lid_lhdi()`).

## Quick Example

``` r
library(dplyr)
library(silviculture)

# Enrich tree-level records with dendrometric and competition metrics
trees <- inventory_samples |>
  filter(plot_id == 8) |>
  silv_tree_summary(
    diameter    = diameter,
    height      = height,
    plot_id     = plot_id,
    species     = species,
    plot_size   = 10,
    compute_bal = TRUE
  )

head(trees, 4)
#> # A tibble: 4 × 11
#>   plot_id species diameter height dclass      g expan  g_ha slenderness   bal
#>     <int>   <int>    <dbl>  <dbl>  <dbl>  <dbl> <dbl> <dbl>       <dbl> <dbl>
#> 1       8      83     17.8   4.70     20 0.0249  31.8 0.792        26.4  19.9
#> 2       8      83     11.6   4.5      10 0.0106  31.8 0.336        38.8  25.6
#> 3       8      83     21.4   4.90     20 0.0360  31.8 1.14         22.9  17.9
#> 4       8      83     18.3   5.70     20 0.0263  31.8 0.837        31.1  19.0
#> # ℹ 1 more variable: bas <dbl>

# Summarize stand- and diameter-class metrics
inv <- inventory_samples |>
  silv_summary(
    diameter  = diameter,
    height    = height,
    plot_size = 10,
    .groups   = c("plot_id", "species")
  )

head(inv@group_metrics, 4)
#> # A tibble: 4 × 16
#>   plot_id species d_mean d_median  d_sd    dg h_mean h_median  h_sd h_lorey
#>     <int>   <int>  <dbl>    <dbl> <dbl> <dbl>  <dbl>    <dbl> <dbl>   <dbl>
#> 1       7      27   54.7       55 19.2   57.9  17.4     17.6  1.92    18.1 
#> 2       8      28   57.5       55  2.5   57.6  17.5     15.5  2       17.7 
#> 3       8      81   15         15  6.12  16.2   6.29     5.87 0.525    6.43
#> 4       8      83   14.3       10  4.95  15.1   5.67     6.10 0.495    5.41
#> # ℹ 6 more variables: h0 <dbl>, ntrees <int>, ntrees_ha <dbl>, g_ha <dbl>,
#> #   spacing <dbl>, slenderness <dbl>
```

## Nomenclature and Units

Variables, symbols, and units are standardized across the package
(aligned with forest inventory standards and the SIMANFOR variables
database):

### Tree-level variables

| Argument / Column | Symbol | Description | Units |
|----|----|----|----|
| `diameter`, `dbh` | `d` | Diameter at breast height (measured at 1.30 m) | `cm` |
| `dclass` | `dclass` | Diameter class center | `cm` |
| `rcd` | `d0` | Root collar diameter (young stands / plantations) | `cm` |
| `height`, `h` | `h` | Total tree height (ground level to apex) | `m` |
| `height_base_crown` | `hcb` | Height to live crown base | `m` |
| `cr` | `cr` | Live crown ratio (`(h - hcb) / h`) | `[0, 1]` |
| `g` / `basal_area` | `g` | Individual tree cross-sectional area at 1.30 m | `m^2` |
| `g_ha` | `ba_ha` | Expanded tree basal area per hectare | `m^2/ha` |
| `expan`, `expansion_factor` | `expan` | Tree expansion factor (trees/ha represented per tree) | `trees/ha` |
| `bal`, `bas` | `bal`, `bas` | Basal area of larger / smaller trees in the plot | `m^2/ha` |
| `slenderness` | `h / d` | Tree slenderness coefficient (`(h [m] / d [cm]) * 100`) | `%` |
| `distance`, `x_rel`, `y_rel` | `d_plot`, `x`, `y` | Horizontal distance and Cartesian coordinates from plot center | `m` |
| `bearing` | `bearing` | Clockwise azimuthal bearing from North (`0` = North) | `grad` / `deg` / `rad` |
| `volume` (geometric) | `v` | Individual stem or log volume (`silv_tree_volume()`) | `m^3` |
| `vcc`, `vsc`, `vle` | `vcc`, `vsc`, `vle` | SNFI over-bark, under-bark, and firewood tree volume | `dm^3` |
| `iavc` | `iavc` | SNFI annual over-bark volume increment | `dm^3/year` |
| `biomass` | `w` | Individual tree dry biomass (total or component) | `kg` |
| `carbon` | `c` | Individual tree carbon stock (total or component) | `kg` |

### Stand / Plot-level variables

| Argument / Column | Symbol | Description | Units |
|----|----|----|----|
| `ntrees`, `ntrees_ha`, `N_*` | `N` | Stand density (number of trees per hectare) | `trees/ha` |
| `dg` | `dg` | Quadratic mean diameter | `cm` |
| `d0` | `Do` | Stand dominant diameter (Assmann or Weise) | `cm` |
| `h0` | `Ho` | Stand dominant height (Assmann or Hart) | `m` |
| `h_lorey` | `hL` | Lorey’s mean height (basal-area-weighted) | `m` |
| `g_ha`, `G_*` | `G` | Stand basal area per hectare | `m^2/ha` |
| `sdi`, `sdimax` | `SDI`, `SDImax` | Reineke’s Stand Density Index (`dg_ref = 25.4 cm`) | `-` |
| `spacing` | `S` | Hart / Hart-Becking spacing index | `%` |
| `SF` | `SF` | Site Factor / Stand Form (Aguirre et al., 2022) | `m` |
| `v_ha`, `V_*` | `V` | Stand timber volume per hectare | `m^3/ha` |
| `w_ha`, `W_*` | `W` | Stand dry biomass per hectare | `t/ha` |
| `c_ha`, `C_*` | `C` | Stand carbon stock per hectare | `t/ha` |
| `plot_area`, `total_area` | `A` | Plot or stratum surface area (`silv_sample_size_*()`, `silv_tree_expansion_factor()`) | `m^2` |

## Citation

If you use `silviculture` in your research, please cite both the package
and the poster (`citation("silviculture")`):

``` r
citation("silviculture")
```

- Cidre González A, Vázquez Veloso A (2026). *silviculture: Utility
  Functions for Forest Inventory and Silviculture*. R package version
  0.3.0, <https://cidree.github.io/silviculture/>.
- Cidre-González A, Vázquez-Veloso A (2025). “silviculture: An R Package
  for Forest Inventory and Silvicultural Workflows.” Poster,
  ResearchGate. DOI:
  [10.13140/RG.2.2.28098.75205](https://doi.org/10.13140/RG.2.2.28098.75205).

## Contributing

Contributions to `silviculture` are highly appreciated! See
[CONTRIBUTING.md](CONTRIBUTING.md) for local setup details, or feel free
to:

- Open an [issue](https://github.com/Cidree/silviculture/issues) for
  bugs or feature requests.
- Submit a [pull request](https://github.com/Cidree/silviculture/pulls)
  for code contributions.
- Share feedback on usage, examples, or additional allometric models.

## License

This project is licensed under the GPL-3 License.
