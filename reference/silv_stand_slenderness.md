# Calculate stand slenderness index

The stand slenderness index is defined as `(H / D) * 100`, where `H` is
height in `m` and `D` is diameter in `cm` (equivalent to the
dimensionless ratio `H / D` expressed as a percentage). It can be
applied to mean height and quadratic mean diameter (`dg`), or to
dominant height (`Ho`) and dominant diameter (`Do`).

## Usage

``` r
silv_stand_slenderness(height, diameter)
```

## Arguments

- height:

  Numeric vector of total tree heights (`h`, from ground level to apex)
  in `m`.

- diameter:

  Numeric vector of tree diameters at breast height (DBH, `d`, measured
  at 1.30 m) or diameter class centers (`dclass`) in `cm`.

## Value

A numeric vector representing the stand slenderness index (dimensionless
`H / D` ratio scaled to `%`, i.e., `100 * height [m] / diameter [cm]`).

## Details

The formula used is: \$\$Slenderness = \frac{H}{D} \times 100\$\$ where
H is the height in meters and D is the diameter in centimeters.

## Examples

``` r
## Calculate slenderness using mean height and quadratic mean diameter
silv_stand_slenderness(height = 18, diameter = 25)
#> [1] 72
```
