# Aboveground biomass of six boreal tree groups in northern Manitoba

Predicts dry aboveground biomass using the pooled equations in Tables 2
and 3 of Bond-Lamberty et al. (2002).

## Usage

``` r
agb_bondlamberty2002(
  DBH = NULL,
  species,
  stand_age,
  D0 = NULL,
  variant = c("dbh", "d0")
)
```

## Arguments

- DBH:

  Numeric stem diameter at 1.37 m above ground (cm). Required for
  `"dbh"`; otherwise leave `NULL`.

- species:

  NFI species codes: `POPU.TRE`, `BETU.PAP`, `PICE.MAR`, `PINU.BAN`,
  `LARI.LAR`, or `SALI.SPP` (pooled willow). Compact codes such as
  `PICEMAR` are accepted.

- stand_age:

  Numeric stand age (years since the stand-replacing wildfire), not
  individual tree age or breast-height age.

- D0:

  Numeric stem diameter at the soil surface (cm), measured immediately
  above any root-collar swelling. Required for `"d0"`; otherwise leave
  `NULL`.

- variant:

  One of `"dbh"` (default; Table 3) or `"d0"` (Table 2).

## Value

A tibble with `agb_stem`, `agb_branches`, `agb_branches_new`,
`agb_branches_old`, `agb_foliage`, `agb_foliage_new`, `agb_foliage_old`,
`agb_wood`, and `agb_total`, in kg of oven-dry biomass per tree. New and
old foliage fits are available only for black spruce and jack pine;
other species return `NA` for those two components. `agb_wood` is the
paper's separate Wood fit, which is not assumed to be bark-free stem
wood.

## Details

The total is fitted independently; it is not the sum of the predicted
components. Each equation uses its published back-transformation
correction factor. Diameter and stand age must be positive, and
length-one inputs are recycled to the common length. Diameters outside
the reported range for the selected species and variant, or stand ages
outside the study-wide range of 4 to 130 years, return extrapolated
predictions with a warning. The study-wide age range is not a
calibration range for every individual fit.

## References

Bond-Lamberty, B., Wang, C., and Gower, S.T. (2002). Aboveground and
belowground biomass and sapwood area allometric equations for six boreal
tree species of northern Manitoba. Canadian Journal of Forest Research,
32, 1441–1450. [doi:10.1139/X02-063](https://doi.org/10.1139/X02-063) .

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_bondlamberty2002(DBH = c(4, 8), species = "PICE.MAR", stand_age = 32)
#> # A tibble: 2 × 9
#>   agb_stem agb_branches agb_branches_new agb_branches_old agb_foliage
#>      <dbl>        <dbl>            <dbl>            <dbl>       <dbl>
#> 1     2.26        0.942           0.0208            0.848        1.40
#> 2     8.20        2.70            0.0346            2.44         3.27
#> # ℹ 4 more variables: agb_foliage_new <dbl>, agb_foliage_old <dbl>,
#> #   agb_wood <dbl>, agb_total <dbl>
agb_bondlamberty2002(species = "SALI.SPP", stand_age = 10, D0 = 1, variant = "d0")
#> # A tibble: 1 × 9
#>   agb_stem agb_branches agb_branches_new agb_branches_old agb_foliage
#>      <dbl>        <dbl>            <dbl>            <dbl>       <dbl>
#> 1   0.0185      0.00810          0.00123          0.00680     0.00798
#> # ℹ 4 more variables: agb_foliage_new <dbl>, agb_foliage_old <dbl>,
#> #   agb_wood <dbl>, agb_total <dbl>
```
