# Huang et al. (2026) height-age models for Alberta with or without climate

Vectorized implementation of the non-climate equations 3.2, 3.4, 3.6 and
3.8 (Table 3.4 coefficients), or climate equations 3.1, 3.3, 3.5 and 3.7
(Table 3.1 coefficients). Covers aspen (`POPU.TRE`), white spruce
(`PICE.GLA`), lodgepole pine (`PINU.CON`), black spruce (`PICE.MAR`),
balsam poplar (`POPU.BAL`), balsam fir (`ABIE.BAL`), Douglas-fir
(`PSEU.MEN`) and jack pine (`PINU.BAN`).

## Usage

``` r
si_huang2026(
  age,
  height = NULL,
  si = NULL,
  species,
  MAP = NULL,
  MWMT = NULL,
  MAP_normal = NULL,
  MWMT_normal = NULL,
  variant = c("non_climate", "climate")
)
```

## Arguments

- age:

  Numeric vector. Positive total tree age (years).

- height:

  Optional numeric vector. Positive dominant/codominant tree height (m).
  If supplied, `si` is predicted.

- si:

  Optional numeric vector. Site index (m) at 50 years total age for the
  non-climate version; height index before climate adjustment (m) for
  the climate version, as described above. If supplied, `height` is
  predicted.

- species:

  Character vector of NFI species codes; compact codes are normalized
  (e.g. `"PICEGLA"` becomes `"PICE.GLA"`).

- MAP, MWMT:

  Optional numeric vectors, required for the climate variant.
  Respectively the average annual precipitation (mm) and average mean
  warmest month temperature (degrees C) over the species-specific
  previous-years period described above. Both must be positive and
  finite. `MWMT` is not mean annual temperature; do not convert to
  kelvin.

- MAP_normal, MWMT_normal:

  Optional numeric vectors, required for the climate variant. The
  location's 1961–1990 averages for annual precipitation (mm) and mean
  warmest month temperature (degrees C). Both must be positive and
  finite; no provincial defaults are assumed.

- variant:

  Character scalar. `"non_climate"` (default) or `"climate"`. Climate
  inputs supplied to the non-climate variant raise an error.

## Value

A tibble with one column: `height` (m) when `si` is supplied, or `si`
(m) when `height` is supplied.

## Details

Provide exactly one of `height` or `si`. Height is predicted directly
from age and site index. To estimate site index, the function finds the
value that reproduces the supplied height at the given age. Both age and
the reference age use **total age**, not breast-height age.

For the default non-climate version, `si` is tree height at 50 years
total age. Predictions beyond total age 180 generate a warning.
Estimating site index from young trees, especially before approximately
15–20 years, can be inaccurate.

For aspen, balsam poplar and black spruce, the published logarithm
requires \\b_0 SI^{b_1-1} \> 1\\. For white spruce and balsam fir, the
square root of \\\ln(SI)\\ requires `si >= 1`. Impossible height-age
pairs and multiple site-index solutions under extrapolation raise
explicit errors.

With `variant = "climate"`, `si` describes height before the climate
adjustment, not necessarily actual height at age 50. The climate
equations multiply the height curve by a factor \\C\\, so \\H(50) = C
\times HI\\, where \\HI\\ is the supplied or estimated `si`. Site-index
values from the climate and non-climate versions therefore have
different meanings.

Climate averages exclude the current year and use the previous 20 years
for aspen, balsam poplar, white spruce and balsam fir; previous 10 years
for black spruce; and all previous years since tree establishment for
lodgepole pine, Douglas-fir and jack pine. For young trees, use only
previous years since tree establishment, not climate before the tree
existed. Supply averages calculated over the correct years; the function
cannot check those years from an average alone. Do not omit missing
years when calculating them. The reference climate averages are for
1961–1990 at the location and remain fixed between scenarios. Values
outside the published climate ranges produce a warning but are used as
supplied.

The function predicts height at a given age and climate setting, not a
year-by-year growth sequence. Changing climate inputs between ages while
holding `si` fixed can produce abrupt height changes. A continuous
growth projection would require recalculating `si` from the current
height before each new climate period; that procedure is not implemented
here.

The two model versions were fitted separately. Setting the climate
factor \\C = 1\\ does not reproduce the non-climate model.

## References

Huang, S., Stadt, K., Hossain, K., and Odell, R. (2026). Improved Height
Growth Models for Major Alberta Tree Species with and without Climate
Variables. Technical Report T/2026-RIBS01. Alberta Ministry of Forestry
and Parks, Edmonton, Alberta.

## Examples

``` r
si_huang2026(age = c(25, 50, 80), si = 15, species = "PICE.GLA")
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1   5.75
#> 2  15   
#> 3  22.8 
si_huang2026(age = c(40, 70), height = c(12, 20), species = "POPU.TRE")
#> # A tibble: 2 × 1
#>      si
#>   <dbl>
#> 1  14.5
#> 2  16.0
si_huang2026(
  age = c(20, 50, 80), si = 16, species = "POPU.TRE",
  MAP = 400, MWMT = 18, MAP_normal = 500, MWMT_normal = 15.5,
  variant = "climate"
)
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1   5.91
#> 2  13.6 
#> 3  18.5 
```
