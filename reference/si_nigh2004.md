# Nigh (2004) juvenile height-age (site index) model for British Columbia

Unified, vectorized implementation of the juvenile height-age (site
index) models in Nigh (2004) for lodgepole pine (*Pinus contorta* var.
*latifolia*) and interior spruce (*Picea glauca*, *P. engelmannii*, and
their hybrid) in British Columbia.

## Usage

``` r
si_nigh2004(age, height = NULL, si = NULL, species, bec_zone = NULL)
```

## Arguments

- age:

  Numeric vector. Total age (years).

- height:

  Optional numeric vector. Site height (m). If provided, `si` is
  predicted.

- si:

  Optional numeric vector. Site index (m total height at 50 years
  breast-height age). If provided, `height` is predicted.

- species:

  Character vector of NFI species codes: `"PINU.CON"` (lodgepole pine),
  `"PICE.GLA"` or `"PICE.ENG"` (shared interior spruce coefficients).
  Recycled to a common length with the other inputs.

- bec_zone:

  Optional character vector selecting zone-specific coefficients. One of
  `"BWBS"`, `"ESSF"`, `"ICH"`, `"IDF"`, `"MS"`, `"SBS"`, `"SBPS"`.
  `NULL` (default), `NA` and valid unsampled zones use the province-wide
  parameters.

## Value

A tibble with a single column:

- height:

  Predicted site height (m), returned when `si` is provided.

- si:

  Predicted site index (m), returned when `height` is provided.

## Details

**Model scope (species coverage):** lodgepole pine (NFI code `PINU.CON`)
and interior spruce. White spruce (`PICE.GLA`) and Engelmann spruce
(`PICE.ENG`) use the same coefficients, following the source
publication.

**Age definition note:** `age` is *total* age (years), not breast-height
age. The juvenile curve approaches zero at total age zero; the function
requires strictly positive ages.

**SI definition note:** SI is total site height at 50 years
breast-height age, although the supplied `age` is total age. This model
is for young trees; it should not be used to predict height at mature
ages or assumed to return `height = si` at input age 50. The package
uses conservative total-age limits of 15 years for lodgepole pine and 20
years for interior spruce based on the juvenile ranges discussed in the
report. Direct calls warn above these ages;
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
excludes them from automatic selection.

**Model form:** the base model (eq. 3) is \$\$H = a_1 \times SI \times
A^{a_2 + a_3 SI} \times a_4^{A}\$\$ where \\H\\ is height (m), \\SI\\ is
site index (m), \\A\\ is total age (years), and \\a_1, a_2, a_3, a_4\\
are fitted parameters. The parameters are available for the whole
province or for individual biogeoclimatic zones.

**Zone selection:** supply `bec_zone` to use a zone-specific parameter
set (one of `"BWBS"`, `"ESSF"`, `"ICH"`, `"IDF"`, `"MS"`, `"SBS"`,
`"SBPS"`). When `bec_zone` is `NULL` (the default), `NA`, or a valid
unsampled zone, the province-wide average parameters are used, as
recommended by the author when the zone is unknown or was not sampled.

To estimate site index, the function finds the \\SI\\ value that
reproduces the supplied height at the given age, using the increasing
branch if the curve turns. The numerical search ceiling of 60 m is not a
published applicability limit or an endorsement of extrapolation.

Provide exactly one of `height` or `si`:

- If `si` is provided, the function predicts `height`.

- If `height` is provided, the function predicts `si`.

## References

Nigh, G.D. 2004. Juvenile height models for lodgepole pine and interior
spruce: validation of existing models and development of new models.
Res. Rep. 25. B.C. Ministry of Forests, Forest Science Program,
Victoria, B.C.

## Examples

``` r
# Province-wide: predict height from age + site index
si_nigh2004(age = c(5, 10, 15), species = "PINU.CON", si = 20)
#> # A tibble: 3 × 1
#>   height
#>    <dbl>
#> 1  0.733
#> 2  2.59 
#> 3  4.92 

# Zone-specific interior spruce
si_nigh2004(age = 12, species = "PICE.GLA", si = 18, bec_zone = "SBS")
#> # A tibble: 1 × 1
#>   height
#>    <dbl>
#> 1   1.28

# Predict site index from age + height
si_nigh2004(age = 10, species = "PINU.CON", height = 2.5)
#> # A tibble: 1 × 1
#>      si
#>   <dbl>
#> 1  19.6
```
