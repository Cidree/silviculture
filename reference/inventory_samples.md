# Forest inventory samples

Sample tree-level forest inventory data from the Spanish National Forest
Inventory.

## Usage

``` r
inventory_samples
```

## Format

A `tibble` with 162 rows and 4 variables:

- plot_id:

  Integer. Unique plot identifier.

- species:

  Integer. Spanish National Forest Inventory (SNFI) numeric species
  code.

- diameter:

  Numeric. Tree diameter at breast height (DBH, `d`) in `cm`.

- height:

  Numeric. Total tree height (`h`) in `m`.
