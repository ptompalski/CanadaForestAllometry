# Aboveground biomass of small peatland black spruce

Predicts individual-tree oven-dry biomass with equations 1 and 2 and the
weighted fits in Table 1 of Voicu et al. (2026).

## Usage

``` r
agb_voicu2026(
  DBH = NULL,
  height = NULL,
  species = "PICE.MAR",
  ecozone = "BP+TP",
  BD = NULL,
  variant = paste0(if (is.null(BD)) "dbh" else "bd", if (is.null(height)) "" else
    "_height")
)
```

## Arguments

- DBH:

  Numeric diameter at breast height (1.3 m), in cm. Required for the
  `dbh` and `dbh_height` variants; otherwise leave `NULL`.

- height:

  Numeric total tree height (m). Required for the `bd_height` and
  `dbh_height` variants; otherwise leave `NULL`.

- species:

  NFI species code. Only black spruce (`PICE.MAR`, the default) is
  supported; compact `PICEMAR` is also accepted.

- ecozone:

  Boreal Plains (9, `"BP"`), Taiga Plains (4, `"TP"`), or `"BP+TP"`
  (pooled, the default). Accepts numeric codes, numeric strings, and
  English or French names. The height-inclusive variants are only
  available for `"BP+TP"`.

- BD:

  Numeric basal diameter (cm), measured at the base of the tree.
  Required for the `bd` and `bd_height` variants; otherwise leave
  `NULL`.

- variant:

  One of `"dbh"`, `"bd"`, `"dbh_height"`, or `"bd_height"`. If omitted,
  uses the supplied diameter and includes height when it is not `NULL`.
  Supply only one diameter; use basal diameter when DBH cannot be
  measured.

## Value

A tibble with `agb_stem_wood` (inside bark), `agb_stem_bark`,
`agb_branches`, `agb_foliage`, and `agb_total` (the sum of the four
components), in kg of oven-dry biomass per tree.

## Details

Diameters and height must be positive, and `dbh_height` requires height
of at least 1.3 m. Tree-level inputs must have a common length or length
one (recycled). Predictions outside the observed field ranges (BD
0.6–12.3 cm, DBH 0.1–7.7 cm, or height 0.4–7.74 m) are returned with an
extrapolation warning. Both height-inclusive variants use metres, as in
Equation 2; the BD-H summary on page 4 lists centimetres, which are
inconsistent with the fitted coefficients and companion tree data.

## References

Voicu, M., Metsaranta, J., Hararuk, O., Shaw, C., Rea, T., Groenewegen,
K., Smith, L., Zhang, G., Fellows, M., Kurz, W., and Bona, K. (2026).
Revised allometric representations for small black spruce trees on treed
peatlands of Canada: individual-tree and plot-level models and their
implementation into the Canadian model for peatlands. Wetlands Ecology
and Management, 34, 76.
[doi:10.1007/s11273-026-10146-8](https://doi.org/10.1007/s11273-026-10146-8)
.

## See also

[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
for national biomass equations.

Other aboveground biomass models:
[`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md),
[`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md),
[`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md),
[`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md),
[`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md),
[`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md),
[`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md),
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
[`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md),
[`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md),
[`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)

## Examples

``` r
agb_voicu2026(DBH = c(2, 4), ecozone = "TP")
#> # A tibble: 2 × 5
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_total
#>           <dbl>         <dbl>        <dbl>       <dbl>     <dbl>
#> 1         0.322         0.129        0.182       0.195     0.827
#> 2         1.49          0.531        0.582       0.432     3.03 
agb_voicu2026(BD = c(1, 2), height = c(0.6, 1.2), variant = "bd_height")
#> # A tibble: 2 × 5
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_total
#>           <dbl>         <dbl>        <dbl>       <dbl>     <dbl>
#> 1        0.0123       0.00539       0.0135      0.0233    0.0545
#> 2        0.0774       0.0308        0.0605      0.0779    0.247 
```
