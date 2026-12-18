# Summarize forest inventory data

Computes stand- and diameter-class-level dendrometric metrics from
tree-level inventory data, with optional on-the-fly volume, biomass, and
carbon predictions.

## Usage

``` r
silv_summary(
  data,
  diameter,
  height,
  plot_size = NULL,
  .groups = NULL,
  plot_shape = c("circular", "rectangular", "snfi"),
  dmin = 7.5,
  dmax = NULL,
  class_length = 5,
  include_lowest = TRUE,
  which_h0 = "assman",
  which_spacing = "hart",
  volume = NULL,
  volume_units = "dm3",
  biomass = NULL,
  carbon = NULL,
  predict_volume = FALSE,
  province = NULL,
  species = NULL,
  predict_biomass = FALSE,
  biomass_component = "tree",
  predict_carbon = FALSE
)
```

## Arguments

- data:

  A `data.frame` or `tibble` of tree-level inventory data.

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

- height:

  Numeric vector of total tree heights (`h`, from ground level to apex)
  in `m`.

- plot_size:

  Numeric scalar or length-2 vector in `m` (radius if `"circular"`, side
  lengths if `"rectangular"`). Not required when `plot_shape = "snfi"`.
  See
  [`silv_density_ntrees_ha()`](https://cidree.github.io/silviculture/reference/silv_density_ntrees_ha.md).

- .groups:

  Character vector of column names to group by (e.g.,
  `c("plot_id", "species")`).

- plot_shape:

  Character. Sampling plot design: `"circular"` (default),
  `"rectangular"`, or `"snfi"` (concentric SNFI plots).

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

- which_h0:

  Character. Method to calculate dominant height (`h0`): `"assman"`
  (default) or `"hart"`. See
  [`silv_stand_dominant_height()`](https://cidree.github.io/silviculture/reference/silv_stand_dominant_height.md).

- which_spacing:

  Character. Hart spacing index formula: `"hart"` (default) or
  `"hart-becking"`. See
  [`silv_density_hart()`](https://cidree.github.io/silviculture/reference/silv_density_hart.md).

- volume:

  Unquoted column name with individual tree volume (`dm^3` or `m^3`),
  optional.

- volume_units:

  Character. Units of `volume` (`"dm3"` or `"m3"`). Default is `"dm3"`.

- biomass:

  Unquoted column name with individual tree biomass (`kg`), optional.

- carbon:

  Unquoted column name with individual tree carbon (`kg`), optional.

- predict_volume:

  Logical. If `TRUE`, predicts tree volume (`vcc`, `dm^3`) using
  [`silv_predict_snfi_volume()`](https://cidree.github.io/silviculture/reference/silv_predict_snfi_volume.md)
  (default: `FALSE`).

- province:

  Unquoted column name or scalar string/integer with the SNFI province
  code/name.

- species:

  Unquoted column name with tree species identifier (scientific name or
  SNFI code).

- predict_biomass:

  Logical. If `TRUE`, predicts tree biomass (`kg`) using
  [`silv_predict_biomass_auto()`](https://cidree.github.io/silviculture/reference/silv_predict_biomass_auto.md)
  (default: `FALSE`).

- biomass_component:

  Character. Tree component to predict for biomass (default: `"tree"`).

- predict_carbon:

  Logical. If `TRUE`, predicts tree carbon (`kg`) using
  [`silv_predict_carbon_auto()`](https://cidree.github.io/silviculture/reference/predict_carbon.md)
  (default: `FALSE`).

## Value

An S7 `Inventory` object containing two `tibbles`:

- **dclass_metrics**: metrics summarized by `.groups` and diameter class
  (`dclass` in `cm`, `height` in `m`, `ntrees`, `ntrees_ha` in
  `trees/ha`, `h0` in `m`, `dg` in `cm`, `g_ha` in `m^2/ha`, plus
  optional `v_ha` in `m^3/ha`, `w_ha` in `t/ha`, `c_ha` in `t/ha`).

- **group_metrics**: stand metrics summarized by `.groups` (`d_mean`,
  `d_median`, `d_sd`, `dg` in `cm`; `h_mean`, `h_median`, `h_sd`,
  `h_lorey`, `h0` in `m`; `ntrees`, `ntrees_ha` in `trees/ha`; `g_ha` in
  `m^2/ha`; `spacing` in `%`; `slenderness` as
  `100 * h_mean [m] / dg [cm]`; plus optional `v_ha` in `m^3/ha`, `w_ha`
  in `t/ha`, `c_ha` in `t/ha`).

- **groups**: character vector of grouping columns.

## Details

Volume is aggregated at stand level in \\m^3/\text{ha}\\ (`v_ha`).
Biomass and carbon are aggregated at stand level in \\t/\text{ha}\\
(`w_ha`, `c_ha`).

## Examples

``` r
silv_summary(
  data      = inventory_samples,
  diameter  = diameter,
  height    = height,
  plot_size = 10,
  .groups   = c("plot_id", "species")
 )
#> <silviculture::Inventory>
#>  @ dclass_metrics:  tibble [57 × 9] (S3: tbl_df/tbl/data.frame)
#>  $ plot_id  : int [1:57] 7 7 7 7 7 7 7 8 8 8 ...
#>  $ species  : int [1:57] 27 27 27 27 27 27 27 28 28 81 ...
#>  $ dclass   : num [1:57] 50 55 35 45 60 25 120 55 60 10 ...
#>  $ height   : num [1:57] 18 17.6 16.5 14.6 19.1 ...
#>  $ ntrees   : int [1:57] 3 5 1 2 3 1 1 1 1 3 ...
#>  $ ntrees_ha: num [1:57] 95.5 159.2 31.8 63.7 95.5 ...
#>  $ h0       : num [1:57] 19.7 19.7 19.7 19.7 19.7 ...
#>  $ dg       : num [1:57] 57.9 57.9 57.9 57.9 57.9 ...
#>  $ g_ha     : num [1:57] 18.75 37.81 3.06 10.12 27 ...
#>  @ group_metrics :  tibble [14 × 16] (S3: tbl_df/tbl/data.frame)
#>  $ plot_id    : int [1:14] 7 8 8 8 8 10 10 10 10 53 ...
#>  $ species    : int [1:14] 27 28 81 83 294 27 72 81 83 27 ...
#>  $ d_mean     : num [1:14] 54.7 57.5 15 14.3 14 ...
#>  $ d_median   : num [1:14] 55 55 15 10 15 85 35 15 15 40 ...
#>  $ d_sd       : num [1:14] 19.16 2.5 6.12 4.95 2 ...
#>  $ dg         : num [1:14] 57.9 57.6 16.2 15.1 14.1 ...
#>  $ h_mean     : num [1:14] 17.42 17.5 6.29 5.67 6.74 ...
#>  $ h_median   : num [1:14] 17.64 15.5 5.87 6.1 7.12 ...
#>  $ h_sd       : num [1:14] 1.924 2 0.525 0.495 0.77 ...
#>  $ h_lorey    : num [1:14] 18.1 17.67 6.43 5.41 7.07 ...
#>  $ h0         : num [1:14] 19.65 17.5 6.39 5.15 7.12 ...
#>  $ ntrees     : int [1:14] 16 2 8 7 5 6 4 10 5 19 ...
#>  $ ntrees_ha  : num [1:14] 509.3 63.7 254.6 222.8 159.2 ...
#>  $ g_ha       : num [1:14] 134.31 16.56 5.25 4 2.5 ...
#>  $ spacing    : num [1:14] 22.6 71.6 98.1 130.2 111.3 ...
#>  $ slenderness: num [1:14] 30.1 30.4 38.8 37.5 47.7 ...
#>  @ groups        : chr [1:2] "plot_id" "species"
```
