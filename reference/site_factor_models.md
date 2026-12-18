# Site Factor models

Coefficients for calculating the Site Factor (`SF`, also known as Stand
Form, in `m`) based on Aguirre et al. (2022). The site factor is used in
growth equations as an alternative to site index and is derived from
dominant height (`h0` / `Ho`, in `m`) and dominant diameter (`d0` /
`Do`, in `cm`).

## Usage

``` r
site_factor_models
```

## Format

A `tibble` with 24 rows and 7 variables:

- species:

  Character. Scientific name of the tree species.

- species_code:

  Numeric. SNFI species numeric code.

- d_ref:

  Numeric. Reference dominant diameter (`Dref`) in `cm`.

- model:

  Character. Model shape and expanded parameter.

- param_a:

  Numeric. Parameter `a`.

- param_b:

  Numeric. Parameter `b`.

- param_c:

  Numeric. Parameter `c`.

## References

Aguirre, A., Moreno-Fernández, D., Alberdi, I., Hernández, L., Adame,
P., Cañellas, I., & Montes, F. (2022). Mapping forest site quality at
national level. Forest Ecology and Management, 508, 120043.
[doi:10.1016/j.foreco.2022.120043](https://doi.org/10.1016/j.foreco.2022.120043)
