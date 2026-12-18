# Calculates sample size for a simple random sampling (SRS)

Calculates the sample size needed for a SRS inventory, estimated from
pilot inventory data.

## Usage

``` r
silv_sample_size_simple(
  x,
  plot_size,
  total_area,
  max_error = 0.05,
  conf_level = 0.95,
  max_iter = 1000,
  quiet = FALSE
)
```

## Arguments

- x:

  Numeric vector of the measured variable in the pilot inventory (e.g.,
  basal area in `m^2/ha`, volume in `m^3/ha`).

- plot_size:

  Numeric scalar with sampling plot area in `m^2`.

- total_area:

  Numeric scalar with total surface area of the study area in `m^2`.

- max_error:

  Numeric scalar. Maximum allowed relative error as a proportion in
  `(0, 1)` (default: `0.05`).

- conf_level:

  Numeric scalar. Confidence level in `(0, 1)` (default: `0.95`).

- max_iter:

  Integer scalar. Maximum number of convergence iterations (default:
  `1000`).

- quiet:

  Logical. If `TRUE`, console messages are suppressed.

## Value

SimpleSampleSize object

## Details

Sample size is very important to be optimized, since a small sample size
will entail a higher error, while a huge sample size will entail higher
costs. The SRS is typically used for random sampling, although it might
be used also for regular sampling. The number of samples is calculated
using the expression:

\\n \ge \frac{t^2 \cdot CV^2}{\epsilon^2 + \frac{t^2 \cdot CV^2}{N}}\\

Where:

- **t**: the value of student's t for given sample size of the pilot
  inventory

- **CV**: the coefficient of variation of `x`

- \\\epsilon\\: the relative error (`max_error`)

- **N**: the size of the pilot inventory

`x` is a variable measured in a pilot inventory. Let's say we measure
forest variables in 10 pilot plots, aiming at basal area measurement so
we have to measure only the DBH. After some calculations, we will have
the basal area per hectare in each of the 10 plots. The sample size is
then calculated from the variation of these values and the error that we
will allow.

## Examples

``` r
## pilot inventory measuring 4 plots of 25x25 meters
## total forest area 15 ha
## measured variable (x): basal area per hectare
silv_sample_size_simple(
  x          = c(33, 37.5, 42, 35.2),
  plot_size  = 25 * 25,  # squared plot of 25x25
  total_area = 15 * 1e4, # 15 ha
  max_error  = 0.05,
  conf_level = 0.95,
  max_iter   = 100
)
#> 
#> ── Simple Random Sampling ──────────────────────────────────────────────────────
#> Estimating minimum sample size using Simple Random Sampling.
#> 
#> ── Pilot inventory ──
#> 
#> • Plots measured: 4
#> • Plot size: 625 m²
#> • Total area: 15 ha
#> • Coefficient of variation: 10.43%
#> 
#> ── Results ──
#> 
#> • Minimum sampling plots: 18
#> • Maximum allowed error: 5%
#> • Confidence interval: 95% CI [35.08, 38.77]
#> • Sampling effort: 1.2 plots/ha
#> 
#> ℹ Calculations assume simple random sampling across the entire area.
#> <silviculture::SimpleSampleSize>
#>  @ sampling_res : List of 4
#>  .. $ min_plots      : num 18
#>  .. $ ci_lo          : num 35.1
#>  .. $ ci_up          : num 38.8
#>  .. $ sampling_effort: num 1.2
#>  @ sampling_opts: List of 5
#>  .. $ pilot_plots: num [1:4] 33 37.5 42 35.2
#>  .. $ plot_size  : num 625
#>  .. $ total_area : num 150000
#>  .. $ max_error  : num 0.05
#>  .. $ conf_level : num 0.95
```
