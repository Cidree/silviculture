# Package index

## Predictions

Functions for estimating forest variables from models or equations

- [`silv_predict_biomass()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass.md)
  : Calculate Tree Biomass
- [`silv_predict_biomass_auto()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_auto.md)
  : Automatically Predict Biomass Using the Best Available Model
- [`silv_predict_biomass_components()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_components.md)
  : Predict All Individual Biomass Components for Trees
- [`silv_predict_carbon()`](https://cidree.github.io/silviculture/reference/predict_carbon.md)
  [`silv_predict_carbon_auto()`](https://cidree.github.io/silviculture/reference/predict_carbon.md)
  : Predict carbon content from biomass
- [`silv_predict_height()`](https://cidree.github.io/silviculture/reference/silv_predict_height.md)
  : Estimates tree height (m) from DBH (cm)
- [`silv_predict_snfi_volume()`](https://cidree.github.io/silviculture/reference/silv_predict_snfi_volume.md)
  : Predict tree volume using Spanish National Forest Inventory
  equations
- [`silv_snfi_provinces()`](https://cidree.github.io/silviculture/reference/silv_snfi_provinces.md)
  : List provinces supported by SNFI volume equations
- [`silv_snfi_species()`](https://cidree.github.io/silviculture/reference/silv_snfi_species.md)
  : List species supported by SNFI volume equations

## Models and equations

Models and equations used in silv_predict\_\* functions

- [`eq_hd_vazquez_veloso_2025()`](https://cidree.github.io/silviculture/reference/eq_hd_vazquez_veloso_2025.md)
  : Height-diameter equations from Vázquez-Veloso et al. (2025)
- [`eq_biomass_cudjoe_2024()`](https://cidree.github.io/silviculture/reference/eq_biomass_cudjoe_2024.md)
  : Biomass equations for 2 species in Castille and León (Spain)
- [`eq_biomass_dieguez_aranda_2009()`](https://cidree.github.io/silviculture/reference/eq_biomass_dieguez_aranda_2009.md)
  : Biomass equations for Galician species
- [`eq_biomass_manrique_2017()`](https://cidree.github.io/silviculture/reference/eq_biomass_manrique_2017.md)
  : Biomass equations two Quercus species
- [`eq_biomass_menendez_2022()`](https://cidree.github.io/silviculture/reference/eq_biomass_menendez_2022.md)
  : Biomass equations for young Spanish plantations
- [`eq_biomass_montero_2005()`](https://cidree.github.io/silviculture/reference/eq_biomass_montero_2005.md)
  : Biomass equations for Spanish species
- [`eq_biomass_ruiz_peinado_2011()`](https://cidree.github.io/silviculture/reference/eq_biomass_ruiz_peinado_2011.md)
  : Biomass equations for Spanish softwood species
- [`eq_biomass_ruiz_peinado_2012()`](https://cidree.github.io/silviculture/reference/eq_biomass_ruiz_peinado_2012.md)
  : Biomass equations for Spanish hardwood species

## Tree level metrics

Metrics to be calculated tree by tree

- [`silv_tree_dclass()`](https://cidree.github.io/silviculture/reference/silv_tree_dclass.md)
  : Classify diameters into diameter classes

- [`silv_tree_basal_area()`](https://cidree.github.io/silviculture/reference/silv_tree_basal_area.md)
  :

  Calculate individual tree basal area (`g`)

- [`silv_tree_volume()`](https://cidree.github.io/silviculture/reference/silv_tree_volume.md)
  :

  Calculate individual tree or log volume (`v`)

- [`silv_tree_mean_dbh()`](https://cidree.github.io/silviculture/reference/silv_tree_mean_dbh.md)
  :

  Calculate mean DBH (`d`) or derive it from circumference

- [`silv_tree_circumference()`](https://cidree.github.io/silviculture/reference/silv_tree_circumference.md)
  : Calculate normal trunk circumference

- [`silv_tree_basal_area_ha()`](https://cidree.github.io/silviculture/reference/silv_tree_basal_area_ha.md)
  :

  Calculate tree basal area per hectare (`ba_ha` / `g_ha`)

- [`silv_tree_bal()`](https://cidree.github.io/silviculture/reference/silv_tree_bal.md)
  :

  Calculate Basal Area of Larger trees (`bal`)

- [`silv_tree_bas()`](https://cidree.github.io/silviculture/reference/silv_tree_bas.md)
  :

  Calculate Basal Area of Smaller trees (`bas`)

- [`silv_tree_slenderness()`](https://cidree.github.io/silviculture/reference/silv_tree_slenderness.md)
  : Calculate individual tree slenderness coefficient

- [`silv_tree_expansion_factor()`](https://cidree.github.io/silviculture/reference/silv_tree_expansion_factor.md)
  :

  Calculate tree expansion factor (`expan`)

- [`silv_tree_coordinates()`](https://cidree.github.io/silviculture/reference/silv_tree_coordinates.md)
  : Calculate relative and absolute tree coordinates

- [`silv_tree_crown_ratio()`](https://cidree.github.io/silviculture/reference/silv_tree_crown_ratio.md)
  :

  Calculate live crown ratio (`cr`)

- [`silv_tree_summary()`](https://cidree.github.io/silviculture/reference/silv_tree_summary.md)
  : Tree-level inventory summary

## Stand level metrics

Metrics to be calculated per stand or plot of trees

- [`silv_stand_basal_area()`](https://cidree.github.io/silviculture/reference/silv_stand_basal_area.md)
  :

  Calculate stand basal area (`G`)

- [`silv_stand_dominant_diameter()`](https://cidree.github.io/silviculture/reference/silv_stand_dominant_diameter.md)
  :

  Calculate stand dominant diameter (`d0` / `Do`)

- [`silv_stand_dominant_height()`](https://cidree.github.io/silviculture/reference/silv_stand_dominant_height.md)
  :

  Calculate stand dominant height (`h0` / `Ho`)

- [`silv_stand_lorey_height()`](https://cidree.github.io/silviculture/reference/silv_stand_lorey_height.md)
  :

  Calculate Lorey's mean height (`h_lorey` / `hL`)

- [`silv_stand_qmean_diameter()`](https://cidree.github.io/silviculture/reference/silv_stand_qmean_diameter.md)
  :

  Calculate quadratic mean diameter (`dg`)

- [`silv_stand_slenderness()`](https://cidree.github.io/silviculture/reference/silv_stand_slenderness.md)
  : Calculate stand slenderness index

- [`silv_site_factor()`](https://cidree.github.io/silviculture/reference/silv_site_factor.md)
  :

  Calculate Site Factor / Stand Form (`SF`)

- [`silv_summary()`](https://cidree.github.io/silviculture/reference/silv_summary.md)
  : Summarize forest inventory data

- [`silv_summary_species()`](https://cidree.github.io/silviculture/reference/silv_summary_species.md)
  : Summarize plot data by species

- [`silv_summary_mortality()`](https://cidree.github.io/silviculture/reference/silv_summary_mortality.md)
  : Summarize plot data by mortality status

## Stand density metrics

Stand density and competition metrics

- [`silv_density_ntrees_ha()`](https://cidree.github.io/silviculture/reference/silv_density_ntrees_ha.md)
  :

  Calculate number of trees per hectare (`N`)

- [`silv_density_hart()`](https://cidree.github.io/silviculture/reference/silv_density_hart.md)
  :

  Hart or Hart-Becking spacing index (`S`)

- [`silv_density_sdi()`](https://cidree.github.io/silviculture/reference/silv_density_sdi.md)
  :

  Calculate Reineke's Stand Density Index (`SDI`)

- [`silv_density_sdi_auto()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_auto.md)
  : Predict Stand Density Index automatically

- [`silv_density_sdimax()`](https://cidree.github.io/silviculture/reference/silv_density_sdimax.md)
  :

  Calculate Maximum Stand Density Index (`SDImax`)

- [`silv_density_sdi_class()`](https://cidree.github.io/silviculture/reference/silv_density_sdi_class.md)
  :

  Classify Stand Density Index (`SDI`)

## Inventory Sample Size

Calculate and explore forest inventory sample size

- [`silv_sample_size_simple()`](https://cidree.github.io/silviculture/reference/silv_sample_size_simple.md)
  : Calculates sample size for a simple random sampling (SRS)
- [`silv_sample_size_stratified()`](https://cidree.github.io/silviculture/reference/silv_sample_size_stratified.md)
  : Calculates sample size for a stratified sampling

## Treatments

Functions for forest treatments

- [`silv_treatment_thinning()`](https://cidree.github.io/silviculture/reference/silv_treatment_thinning.md)
  : Calculate Forestry Thinning Schemes

## LiDAR metrics

Extract and calculate forest structural metrics using LiDAR data

- [`lid_fcov()`](https://cidree.github.io/silviculture/reference/lid_fcov.md)
  : Calculate Forest Fraction Cover from LiDAR Data
- [`lid_lhdi()`](https://cidree.github.io/silviculture/reference/lid_lhdi.md)
  : LiDAR-derived Height Diversity Index (LHDI)

## Data

Datasets included in the package

- [`biomass_models`](https://cidree.github.io/silviculture/reference/biomass_models.md)
  : Biomass models
- [`carbon_models`](https://cidree.github.io/silviculture/reference/carbon_models.md)
  : Carbon content models
- [`sdi_coefficients`](https://cidree.github.io/silviculture/reference/sdi_coefficients.md)
  : SDI beta coefficients
- [`sdimax_models`](https://cidree.github.io/silviculture/reference/sdimax_models.md)
  : Maximum stand density index (SDImax) models
- [`site_factor_models`](https://cidree.github.io/silviculture/reference/site_factor_models.md)
  : Site Factor models
- [`snfi3_volume_coefficients`](https://cidree.github.io/silviculture/reference/snfi3_volume_coefficients.md)
  : SNFI3 tree volume coefficients
- [`snfi4_volume_coefficients`](https://cidree.github.io/silviculture/reference/snfi4_volume_coefficients.md)
  : SNFI4 tree volume coefficients
- [`inventory_samples`](https://cidree.github.io/silviculture/reference/inventory_samples.md)
  : Forest inventory samples

## Objects

S7 methods

- [`plot()`](https://cidree.github.io/silviculture/reference/plot.md) :
  Plot an object

## Deprecated functions

Superseded functions kept for backward compatibility (scheduled for
removal)

- [`silv_diametric_class()`](https://cidree.github.io/silviculture/reference/silv_diametric_class.md)
  **\[deprecated\]** : Classify diameters in classes
- [`silv_basal_area()`](https://cidree.github.io/silviculture/reference/silv_basal_area.md)
  **\[deprecated\]** : Calculates Basal Area
- [`silv_volume()`](https://cidree.github.io/silviculture/reference/silv_volume.md)
  **\[deprecated\]** : Calculate Tree Volume
- [`silv_dominant_height()`](https://cidree.github.io/silviculture/reference/silv_dominant_height.md)
  **\[deprecated\]** : Calculates the dominant height
- [`silv_lorey_height()`](https://cidree.github.io/silviculture/reference/silv_lorey_height.md)
  **\[deprecated\]** : Calculates Lorey's Height
- [`silv_sqrmean_diameter()`](https://cidree.github.io/silviculture/reference/silv_sqrmean_diameter.md)
  **\[deprecated\]** : Calculates the quadratic mean diameter (QMD)
- [`silv_spacing_index()`](https://cidree.github.io/silviculture/reference/silv_spacing_index.md)
  **\[deprecated\]** : Hart or Hart-Becking spacing index
- [`silv_ntrees_ha()`](https://cidree.github.io/silviculture/reference/silv_ntrees_ha.md)
  **\[deprecated\]** : Calculates number of trees per hectare
- [`silv_biomass()`](https://cidree.github.io/silviculture/reference/silv_biomass.md)
  **\[deprecated\]** : Calculate Tree Biomass
- [`silv_sample_size()`](https://cidree.github.io/silviculture/reference/silv_sample_size.md)
  **\[deprecated\]** : Calculates sample size for a random sampling
  inventory
