# Changelog

## silviculture 0.3.0

### New functions

- [`silv_predict_carbon()`](https://cidree.github.io/silviculture/reference/predict_carbon.md):
  converts biomass estimates to carbon stock for a given species,
  component, and carbon model.
  ([\#19](https://github.com/Cidree/silviculture/issues/19))

- [`silv_predict_carbon_auto()`](https://cidree.github.io/silviculture/reference/predict_carbon.md):
  automatically selects the best available carbon model for a species,
  with genus-level fallback when species-level data are unavailable.
  ([\#19](https://github.com/Cidree/silviculture/issues/19))

- [`silv_predict_snfi_volume()`](https://cidree.github.io/silviculture/reference/silv_predict_snfi_volume.md):
  predicts tree volume using allometric coefficients from the Spanish
  National Forest Inventory (SNFI3 and SNFI4) by province and species.
  ([\#20](https://github.com/Cidree/silviculture/issues/20))

- [`silv_snfi_provinces()`](https://cidree.github.io/silviculture/reference/silv_snfi_provinces.md):
  returns a lookup table of SNFI province codes and names.
  ([\#20](https://github.com/Cidree/silviculture/issues/20))

- [`silv_snfi_species()`](https://cidree.github.io/silviculture/reference/silv_snfi_species.md):
  returns a lookup table of SNFI species codes and names for a given
  inventory version (`"SNFI3"` or `"SNFI4"`).
  ([\#20](https://github.com/Cidree/silviculture/issues/20))

- [`silv_predict_biomass_auto()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_auto.md):
  automatically selects the best available biomass model for a given
  species and computes above- and below-ground biomass.
  ([\#18](https://github.com/Cidree/silviculture/issues/18))

- [`silv_predict_biomass_components()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_components.md):
  returns a per-component biomass breakdown (e.g. stem, bark, branches,
  roots) for a given species and model.
  ([\#18](https://github.com/Cidree/silviculture/issues/18))

- [`silv_tree_expansion_factor()`](https://cidree.github.io/silviculture/reference/silv_tree_expansion_factor.md):
  dynamic expansion factors for fixed-area or concentric SNFI plots
  (radii 5, 10, 15, 25 m).
  ([\#27](https://github.com/Cidree/silviculture/issues/27))

- [`silv_tree_bal()`](https://cidree.github.io/silviculture/reference/silv_tree_bal.md)
  and
  [`silv_tree_bas()`](https://cidree.github.io/silviculture/reference/silv_tree_bas.md):
  Basal Area in Larger/Smaller trees competition indices per plot.
  ([\#27](https://github.com/Cidree/silviculture/issues/27))

- [`silv_tree_crown_ratio()`](https://cidree.github.io/silviculture/reference/silv_tree_crown_ratio.md),
  [`silv_tree_coordinates()`](https://cidree.github.io/silviculture/reference/silv_tree_coordinates.md),
  [`silv_tree_circumference()`](https://cidree.github.io/silviculture/reference/silv_tree_circumference.md),
  [`silv_tree_mean_dbh()`](https://cidree.github.io/silviculture/reference/silv_tree_mean_dbh.md),
  [`silv_tree_slenderness()`](https://cidree.github.io/silviculture/reference/silv_tree_slenderness.md):
  new tree-level metric functions adapted from SNFI support scripts.
  ([\#27](https://github.com/Cidree/silviculture/issues/27))

- [`silv_density_sdi_auto()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_auto.md):
  automatically computes Reineke’s Stand Density Index (SDI) and selects
  the correct `beta` coefficient via a cascading fallback (exact match
  -\> region -\> country -\> genus -\> default Reineke -1.605). Also
  returns `sdimax` and `sdimax_model` via SDImax auto-selection, with
  optional `classify = TRUE` for qualitative density classes.
  ([\#23](https://github.com/Cidree/silviculture/issues/23),
  [\#26](https://github.com/Cidree/silviculture/issues/26))

- [`silv_density_sdimax()`](https://cidree.github.io/silviculture/reference/silv_density_sdimax.md):
  computes Maximum Stand Density Index (SDImax) using Rodríguez de
  Prado (2020) models, including climate-dependent variants.
  ([\#25](https://github.com/Cidree/silviculture/issues/25))

- [`silv_density_sdi_class()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_class.md):
  classifies Stand Density Index (SDI) into USDA density classes or
  returns relative SDI percentages.
  ([\#26](https://github.com/Cidree/silviculture/issues/26))

- [`silv_site_factor()`](https://cidree.github.io/silviculture/reference/silv_site_factor.md):
  calculates Site Factor / Stand Form (`SF`, in `m`) from dominant
  diameter and dominant height following Aguirre et al. (2022).

- [`silv_stand_slenderness()`](https://cidree.github.io/silviculture/reference/silv_stand_slenderness.md):
  computes the stand-level slenderness metric (H0/dg).
  ([\#28](https://github.com/Cidree/silviculture/issues/28))

- [`silv_summary_species()`](https://cidree.github.io/silviculture/reference/silv_summary_species.md):
  pivots stand metrics for the top N dominant species (`sp1`, `sp2`,
  `G_sp1`, `N_sp1`, …).
  ([\#28](https://github.com/Cidree/silviculture/issues/28))

- [`silv_summary_mortality()`](https://cidree.github.io/silviculture/reference/silv_summary_mortality.md):
  summarizes stand metrics partitioned into alive vs dead trees
  (`G_alive`, `G_dead`, `N_alive`, `N_dead`).
  ([\#28](https://github.com/Cidree/silviculture/issues/28))

- [`silv_tree_summary()`](https://cidree.github.io/silviculture/reference/silv_tree_summary.md):
  computes per-tree class (`dclass`), basal area (`g`), expansion factor
  (`expan`), expanded basal area (`g_ha`), slenderness, and competition
  indices (`bal`, `bas`), with optional on-the-fly volume, biomass, and
  carbon predictions (`vcc`, `vsc`, `iavc`, `biomass`, `carbon`).
  Supports concentric SNFI plots via `plot_shape = "snfi"`.
  ([\#29](https://github.com/Cidree/silviculture/issues/29))

### Enhancements

- [`silv_predict_biomass()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass.md):
  extended to support all 7 allometric models. New `rcd` (root collar
  diameter) and `bp` (bark proportion) arguments added; `rcd` defaults
  to `diameter` when not supplied.
  ([\#16](https://github.com/Cidree/silviculture/issues/16))

- [`eq_biomass_cudjoe_2024()`](https://cidree.github.io/silviculture/reference/eq_biomass_cudjoe_2024.md):
  fixed `equation` slot returning `"cudjoe-2017"` instead of
  `"cudjoe-2024"`.
  ([\#16](https://github.com/Cidree/silviculture/issues/16))

- [`silv_predict_height()`](https://cidree.github.io/silviculture/reference/silv_predict_height.md):
  now defaults to `eq_hd_vazquez_veloso_2025("All the species")` when no
  model is specified.
  ([\#21](https://github.com/Cidree/silviculture/issues/21))

- [`silv_predict_biomass()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass.md):
  young-plantation support extended — root collar diameter (`rcd`) and
  biomass packing (`bp`) can now be used when DBH/diameter is absent
  (Menéndez 2022 models).
  ([\#21](https://github.com/Cidree/silviculture/issues/21))

- S7 `plot` methods: documentation consolidated into a single `plot`
  generic page (`@rdname plot`); generic signatures aligned to fix R CMD
  check `codoc` mismatches.
  ([\#21](https://github.com/Cidree/silviculture/issues/21))

- [`silv_summary()`](https://cidree.github.io/silviculture/reference/silv_summary.md):
  now includes `slenderness`; extended to calculate and aggregate stand
  volume (`v_ha`, m3/ha), biomass (`w_ha`, t/ha), and carbon (`c_ha`,
  t/ha). ([\#28](https://github.com/Cidree/silviculture/issues/28),
  [\#29](https://github.com/Cidree/silviculture/issues/29))

- [`silv_summary_species()`](https://cidree.github.io/silviculture/reference/silv_summary_species.md):
  extended with volume, biomass, and carbon columns (`V_sp1`, `W_sp1`,
  `C_sp1`). ([\#29](https://github.com/Cidree/silviculture/issues/29))

- [`silv_summary_mortality()`](https://cidree.github.io/silviculture/reference/silv_summary_mortality.md):
  extended with volume, biomass, and carbon columns split by alive/dead
  (`V_alive`/`V_dead`, `W_alive`/`W_dead`, `C_alive`/`C_dead`).
  ([\#29](https://github.com/Cidree/silviculture/issues/29))

- `Inventory` S7 class validator: now accounts for the `slenderness`
  field and handles ungrouped (`NULL`) `groups` cleanly.
  ([\#28](https://github.com/Cidree/silviculture/issues/28))

- Standardized variable names, mathematical symbols, and measurement
  units across function documentation, Roxygen templates,
  `vignettes/biomass.qmd`, and `README` (including `dg` nomenclature,
  `Assmann`/`hart-becking` spelling, `R^2` vs `RMSE` parameter
  descriptions, and full `biomass_models`/`inventory_samples` column
  schemas).

- Added `CITATION.cff` for GitHub repository citation integration and
  updated `inst/CITATION` and `DESCRIPTION` metadata (ORCIDs, URLs, and
  dynamic package version/year).

- Added GitHub Actions workflows for automated multi-platform CRAN
  checks (`R-CMD-check.yaml`, with Quarto support) and Codecov test
  coverage (`test-coverage.yaml`).

### Breaking changes in post-0.2.0 functions

- [`silv_summary_species()`](https://cidree.github.io/silviculture/reference/silv_summary_species.md)
  and
  [`silv_summary_mortality()`](https://cidree.github.io/silviculture/reference/silv_summary_mortality.md):
  renamed the pre-computed basal area column argument from `g` to `g_ha`
  (`m^2/ha`) to prevent unit confusion with individual-tree `g` (`m^2`)
  returned by
  [`silv_tree_summary()`](https://cidree.github.io/silviculture/reference/silv_tree_summary.md).

- [`silv_tree_coordinates()`](https://cidree.github.io/silviculture/reference/silv_tree_coordinates.md):
  updated azimuthal `bearing` trigonometry to the standard
  clockwise-from-North forestry convention (`x = d * sin(b)`,
  `y = d * cos(b)`).

### Bug fixes

- [`silv_predict_biomass_components()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_components.md):
  AGB/BGB column names are now correctly capitalised; the function now
  aborts with a clear message when the requested species is not
  supported by the chosen model.
  ([\#18](https://github.com/Cidree/silviculture/issues/18))

- [`silv_predict_biomass_components()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_components.md):
  informative error messages added when BGB or total-tree components are
  missing for a given species/model combination.
  ([\#17](https://github.com/Cidree/silviculture/issues/17))

- [`eq_biomass_ruiz_peinado_2012()`](https://cidree.github.io/silviculture/reference/eq_biomass_ruiz_peinado_2012.md):
  the `equation` slot was incorrectly returning `"ruiz-peinado-2011"`
  instead of `"ruiz-peinado-2012"`.
  ([\#14](https://github.com/Cidree/silviculture/issues/14))

- [`eq_hd_vazquez_veloso_2025()`](https://cidree.github.io/silviculture/reference/eq_hd_vazquez_veloso_2025.md):
  fixed the `b` coefficient referencing the wrong variable.
  ([\#13](https://github.com/Cidree/silviculture/issues/13))

- Fixed `silv_tree_summary(predict_volume = TRUE)` passing `dbh` in `mm`
  to
  [`silv_predict_snfi_volume()`](https://cidree.github.io/silviculture/reference/silv_predict_snfi_volume.md)
  (which already multiplies `dbh` in `cm` by 10), preventing volume
  inflation.

- Fixed
  [`silv_sample_size_stratified()`](https://cidree.github.io/silviculture/reference/silv_sample_size_stratified.md)
  referencing a hardcoded `area` column instead of the user-supplied
  `total_area` column, and separated S7 class names
  (`StratifiedSampleSize` and `SimpleSampleSize`).

- Fixed broken `@examples` syntax and duplicate `NAMESPACE` exports for
  [`silv_density_sdi_auto()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_auto.md)
  and
  [`silv_density_sdi_class()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_class.md),
  and declared all NSE variables in
  [`utils::globalVariables()`](https://rdrr.io/r/utils/globalVariables.html).

- Fixed
  [`lid_lhdi()`](https://cidree.github.io/silviculture/reference/lid_lhdi.md)
  documented precision issue and `vignettes/biomass.qmd` height units
  (`m`, not `cm`).

- Fixed vectorization in
  [`eq_biomass_cudjoe_2024()`](https://cidree.github.io/silviculture/reference/eq_biomass_cudjoe_2024.md),
  [`eq_biomass_dieguez_aranda_2009()`](https://cidree.github.io/silviculture/reference/eq_biomass_dieguez_aranda_2009.md),
  and
  [`eq_biomass_montero_2005()`](https://cidree.github.io/silviculture/reference/eq_biomass_montero_2005.md)
  when `species` has length \> 1, normalized case-insensitive `species`
  matching in
  [`eq_hd_vazquez_veloso_2025()`](https://cidree.github.io/silviculture/reference/eq_hd_vazquez_veloso_2025.md),
  and added `units` validation to
  [`silv_tree_mean_dbh()`](https://cidree.github.io/silviculture/reference/silv_tree_mean_dbh.md)
  and
  [`silv_tree_circumference()`](https://cidree.github.io/silviculture/reference/silv_tree_circumference.md).

### Data updates

- New datasets `snfi3_volume_coefficients` and
  `snfi4_volume_coefficients` with allometric volume coefficients from
  the 3rd and 4th Spanish National Forest Inventories, stored as
  compressed `.rda` files.
  ([\#20](https://github.com/Cidree/silviculture/issues/20))

- New dataset `carbon_models` (264 x 13), with full documentation.
  ([\#14](https://github.com/Cidree/silviculture/issues/14))

- `biomass_models` rebuilt (427 × 15, 0 parse errors) from corrected
  source spreadsheet.
  ([\#14](https://github.com/Cidree/silviculture/issues/14))

- New dataset `sdi_coefficients`: beta exponents by article, country,
  region, and species, used by
  [`silv_density_sdi_auto()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_auto.md).
  ([\#23](https://github.com/Cidree/silviculture/issues/23))

- New dataset `sdimax_models` (88 x 13): reference (“basic”) and
  climate-dependent SDImax parameters.
  ([\#25](https://github.com/Cidree/silviculture/issues/25))

- New dataset `site_factor_models` (24 x 7): Site Factor / Stand Form
  model parameters from Aguirre et al. (2022).

- Fixed typos and unit wording in `obs` metadata of `biomass_models` and
  `carbon_models`, and removed Unicode ligature in
  `sdimax_models$title`.

## silviculture 0.2.0

CRAN release: 2025-09-27

This new version brings new naming conventions that will be useful for
sorting the package into “modules” of related functions.

- `silv_tree_*()`: tree-level metrics (although some can be also used as
  stand-level using the `ntrees` argument).

- `silv_stand_*()`: stand or plot-level metrics

- `silv_predict_*()`: predictions based on models

The old functions are now deprecated and will be eliminated in a future
release.

### New functions

- [`silv_density_sdi()`](https://cidree.github.io/silviculture/reference/silv_density_sdi.md):
  calculates the Stand Density Index

- [`silv_predict_height()`](https://cidree.github.io/silviculture/reference/silv_predict_height.md):
  estimates height from diameter, using the so-called h-d curves. The
  argument `equation` allows to choose which equations to use.
  Currently, only `eq_hd_aitor2025()` available.

- [`silv_stand_dominant_diameter()`](https://cidree.github.io/silviculture/reference/silv_stand_dominant_diameter.md):
  calculates dominant diameter using two methods:

  - `Assman`: the mean diameter of the 100 thickest trees per hectare

  - `Weise`: the quadratic mean diameter of the 20% thickest trees per
    hectare

- `eq_biomass_*()`: equations to be used inside the `model` argument of
  [`silv_predict_biomass()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass.md).

### Bug Fixes

- Fix an error with the validator of variable names in
  `silviculture::Inventory` S7 class.

- `biomass_models`: some were failing because the “-” sign was parsed as
  an em dash.

### Enhancements

- Prediction functions (`silv_predict_*()`) will now have common
  arguments, and specific arguments that depend of the model used that
  are specified as a function
  (e.g. `silv_predict_height(model = eq_hd_aitor2025())`).

- [`silv_volume()`](https://cidree.github.io/silviculture/reference/silv_volume.md):
  it assumed diameter to be in meters. Now the diameter must be given in
  centimeters. An informing message was added to the function.

- S7 `silviculture::Inventory` class now stores groups.

### Deprecated functions

- [`silv_diametric_class()`](https://cidree.github.io/silviculture/reference/silv_diametric_class.md)
  deprecated in favour of
  [`silv_tree_dclass()`](https://cidree.github.io/silviculture/reference/silv_tree_dclass.md)

- [`silv_basal_area()`](https://cidree.github.io/silviculture/reference/silv_basal_area.md)
  deprecated in favour of
  [`silv_tree_basal_area()`](https://cidree.github.io/silviculture/reference/silv_tree_basal_area.md)
  and
  [`silv_stand_basal_area()`](https://cidree.github.io/silviculture/reference/silv_stand_basal_area.md)

- [`silv_volume()`](https://cidree.github.io/silviculture/reference/silv_volume.md)
  deprecated in favour of
  [`silv_tree_volume()`](https://cidree.github.io/silviculture/reference/silv_tree_volume.md)

- [`silv_dominant_height()`](https://cidree.github.io/silviculture/reference/silv_dominant_height.md)
  deprecated in favour of
  [`silv_stand_dominant_height()`](https://cidree.github.io/silviculture/reference/silv_stand_dominant_height.md)

- [`silv_lorey_height()`](https://cidree.github.io/silviculture/reference/silv_lorey_height.md)
  deprecated in favour of
  [`silv_stand_lorey_height()`](https://cidree.github.io/silviculture/reference/silv_stand_lorey_height.md)

- [`silv_sqrmean_diameter()`](https://cidree.github.io/silviculture/reference/silv_sqrmean_diameter.md)
  deprecated in favour of
  [`silv_stand_qmean_diameter()`](https://cidree.github.io/silviculture/reference/silv_stand_qmean_diameter.md)

- [`silv_spacing_index()`](https://cidree.github.io/silviculture/reference/silv_spacing_index.md)
  deprecated in favour of
  [`silv_density_hart()`](https://cidree.github.io/silviculture/reference/silv_density_hart.md)

- [`silv_ntrees_ha()`](https://cidree.github.io/silviculture/reference/silv_ntrees_ha.md)
  deprecated in favour of
  [`silv_density_ntrees_ha()`](https://cidree.github.io/silviculture/reference/silv_density_ntrees_ha.md)

- [`silv_biomass()`](https://cidree.github.io/silviculture/reference/silv_biomass.md)
  deprecated in favour of
  [`silv_predict_biomass()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass.md)

## silviculture 0.1.0

CRAN release: 2025-05-29

- Initial CRAN submission.
