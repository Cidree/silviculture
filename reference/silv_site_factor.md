# Calculate Site Factor / Stand Form (`SF`)

Computes the Site Factor (`SF`, also known as Stand Form, in `m`), a
diameter-height based site quality index used in growth models for
mixed, uneven-aged, or unknown-age stands, following Aguirre et al.
(2022).

## Usage

``` r
silv_site_factor(species, d0, h0)
```

## Arguments

- species:

  Character vector of scientific names of the tree species (e.g.,
  `"Pinus sylvestris"`).

- d0:

  Numeric vector of stand dominant diameters (`Do`) in `cm`.

- h0:

  Numeric vector of stand dominant heights (`Ho`) in `m`.

## Value

A numeric vector representing the Site Factor (`SF`, expected dominant
height in `m` at reference diameter `d_ref`), or `NA_real_` for
unsupported species.

## References

Aguirre, A., Moreno-Fernández, D., Alberdi, I., Hernández, L., Adame,
P., Cañellas, I., & Montes, F. (2022). Mapping forest site quality at
national level. Forest Ecology and Management, 508, 120043.
[doi:10.1016/j.foreco.2022.120043](https://doi.org/10.1016/j.foreco.2022.120043)

## Examples

``` r
silv_site_factor(species = "Pinus sylvestris", d0 = 25, h0 = 15)
#> [1] 17.57314
```
