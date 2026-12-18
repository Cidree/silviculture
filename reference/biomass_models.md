# Biomass models

Allometric biomass equations available in the `silviculture` package
(output biomass in `kg`). If you would like to suggest new models,
please open a new issue.

## Usage

``` r
biomass_models
```

## Format

A `tibble` with 427 rows and 15 variables:

- article_id:

  Character. Short identifier of the source article (e.g.,
  `"ruiz-peinado-2011"`).

- title:

  Character. Full title of the source article.

- doi_url:

  Character. DOI or reference URL of the source article.

- country:

  Character. Country where the study was conducted.

- region:

  Character. Region within the country.

- species:

  Character. Scientific name of the tree species (or functional group).

- tree_age:

  Character. Stand age group (`"mature"` or `"young"`).

- stand_composition:

  Character. Stand composition (`"pure"` or `"mixed"`).

- biomass_group:

  Character. Biomass group (`"AGB"` or `"BGB"`, or `NA` for pre-summed
  total tree).

- tree_group:

  Character. Structural tree group (e.g., `"stem"`, `"branches"`,
  `"roots"`, `"tree"`).

- tree_component:

  Character. Specific tree component (e.g., `"stem"`,
  `"thick branches"`, `"leaves"`, `"roots"`).

- expression:

  Character. R arithmetic expression predicting dry biomass in `kg` from
  `d` (`cm`), `h` (`m`), `rcd` (`cm`), or `bp` (`m^3`).

- r2:

  Numeric. Coefficient of determination (\\R^2\\) of the fitted model,
  if reported.

- rmse:

  Numeric. Root mean square error (RMSE, in `kg`) of the fitted model,
  if reported.

- obs:

  Character. Additional observations on input variables and units.
