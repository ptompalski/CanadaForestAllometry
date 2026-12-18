# Convert volume to aboveground biomass components (Boudewyn et al. 2007)

High-level wrapper for the Boudewyn et al. (2007) model-based
volume-to-biomass conversion for live trees. Given gross merchantable
volume per hectare, the function:

1.  converts volume to stem wood biomass components (Tables 3–5; Eqs.
    1–3),

2.  computes biomass proportions using the volume-based
    multinomial-logit models (Table 6; Eqs. 4–7),

3.  substitutes the Table 7 boundary proportions outside the calibration
    range,

4.  returns total aboveground biomass and components (bark, branches,
    foliage).

## Usage

``` r
v2b(
  vol_merchantable,
  species,
  jurisdiction,
  ecozone,
  include_props = FALSE,
  include_intermediates = FALSE,
  renormalize = TRUE,
  clamp_x = FALSE
)
```

## Arguments

- vol_merchantable:

  Nonnegative finite numeric vector (or NA). Gross merchantable volume
  (m³/ha).

- species:

  Character vector. NFI species codes (e.g., `"PICE.MAR"`). Genus-level
  codes (`"PICE.SPP"`) and variety-level codes (`"PICE.MAR.AAA"`) are
  supported.

- jurisdiction:

  Character vector. Jurisdiction code (e.g., `"AB"`).

- ecozone:

  Ecozone code (1–15, number or string), English or French name, or
  two-letter abbreviation (e.g. `"BP"` for Boreal Plains), matched
  without regard to case or accents.

- include_props:

  Logical. If TRUE, include biomass proportions (`p_sw`, `p_sb`, `p_br`,
  `p_fl`) in the output.

- include_intermediates:

  Logical. If TRUE, include intermediate stem-biomass quantities (`b_m`,
  `b_n`, `b_nm`, `b_s`) and factors (`f_nm`, `f_s`, `has_sapling`,
  `b_stem_total`).

- renormalize:

  Logical. If TRUE (default), normalize proportions to sum to 1,
  removing any rounding error in the Table 7 values.

- clamp_x:

  Logical. If TRUE, suppress the out-of-range proportion warning and
  include `volume_used` (the input limited to the Table 7 range) when
  `include_intermediates = TRUE`. This does not change predictions.

## Value

A tibble with one row per input observation. By default includes:

- b_total:

  Total aboveground tree biomass (t/ha).

- b_bark:

  Bark biomass (t/ha).

- b_branches:

  Branch biomass (t/ha).

- b_foliage:

  Foliage biomass (t/ha).

Additional columns are included when `include_props` and/or
`include_intermediates` are TRUE.

## Details

The four vector inputs must have compatible lengths: length-one inputs
are recycled, and zero-length inputs are compatible only with lengths
zero or one and produce zero rows. The function can be used inside
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
(typically followed by
[`tidyr::unnest()`](https://tidyr.tidyverse.org/reference/unnest.html)).

The stemwood expansion factors cannot be less than 1, since adding
non-merchantable or sapling stemwood cannot reduce stemwood biomass.

Table 6 is used within the calibration range (including its endpoints).
Below or above that range, the corresponding Table 7 boundary
proportions are used, regardless of `clamp_x`. Stemwood biomass is
always calculated from the supplied volume, not `volume_used`.

## References

Boudewyn, P. A., Song, X., Magnussen, S., and Gillis, M. D. (2007).
Model-based, volume-to-biomass conversion for forested and vegetated
land in Canada. Canadian Forest Service, Information Report BC-X-411, p.
12 (stemwood expansion limits) and Appendix 2, Table 7 (boundary
proportions). <https://ostrnrcan-dostrncan.canada.ca/handle/1845/221201>

## Examples

``` r
# Single case (one stand)
v2b(
  vol_merchantable = 350,
  species = "PSEU.MEN",
  jurisdiction = "BC",
  ecozone = 13
)
#> # A tibble: 1 × 4
#>   b_total b_bark b_branches b_foliage
#>     <dbl>  <dbl>      <dbl>     <dbl>
#> 1    287.   33.2       47.9      28.1

# Include proportions and intermediate quantities used in the calculation
v2b(
  vol_merchantable = 350,
  species = "PSEU.MEN",
  jurisdiction = "BC",
  ecozone = 13,
  include_props = TRUE,
  include_intermediates = TRUE
)
#> # A tibble: 1 × 16
#>   b_total b_bark b_branches b_foliage  p_sw  p_sb  p_br   p_fl   b_m   b_n  b_nm
#>     <dbl>  <dbl>      <dbl>     <dbl> <dbl> <dbl> <dbl>  <dbl> <dbl> <dbl> <dbl>
#> 1    287.   33.2       47.9      28.1 0.620 0.116 0.167 0.0979  153.  24.7  177.
#> # ℹ 5 more variables: b_s <dbl>, f_nm <dbl>, f_s <dbl>, has_sapling <lgl>,
#> #   b_stem_total <dbl>

# Tidyverse workflow: compute biomass for multiple stands
# (one row per stand) and bind results as new columns.
library(dplyr)
library(tidyr)

stands <- tibble::tibble(
  stand_id = 1:3,
  vol_merchantable = c(120, 350, 300),
  species = c("PICE.MAR", "PSEU.MEN", "PINU.BAN"),
  jurisdiction = c("AB", "BC", "ON"),
  ecozone = c(5, 13, 6)
)

stands |>
  mutate(
    v2b = v2b(
      vol_merchantable = vol_merchantable,
      species = species,
      jurisdiction = jurisdiction,
      ecozone = ecozone,
      include_props = TRUE
    )
  ) |>
  unnest(v2b)
#> # A tibble: 3 × 13
#>   stand_id vol_merchantable species  jurisdiction ecozone b_total b_bark
#>      <int>            <dbl> <chr>    <chr>          <dbl>   <dbl>  <dbl>
#> 1        1              120 PICE.MAR AB                 5    151.   15.5
#> 2        2              350 PSEU.MEN BC                13    287.   33.2
#> 3        3              300 PINU.BAN ON                 6    178.   13.4
#> # ℹ 6 more variables: b_branches <dbl>, b_foliage <dbl>, p_sw <dbl>,
#> #   p_sb <dbl>, p_br <dbl>, p_fl <dbl>
```
