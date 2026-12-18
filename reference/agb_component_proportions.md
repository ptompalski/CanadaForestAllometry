# Boudewyn biomass component proportions (Tables 6–7)

Compute component proportions (stemwood, bark, branches, foliage) using
the multinomial-logit models (Table 6) and bounds (Table 7), either as a
function of merchantable volume ("vol") or total aboveground biomass
("agb").

## Usage

``` r
agb_component_proportions(
  x,
  value_type = c("vol", "agb"),
  species,
  jurisdiction,
  ecozone,
  renormalize = TRUE,
  clamp_x = FALSE
)
```

## Arguments

- x:

  Nonnegative finite numeric vector (or NA). Input to the proportion
  models: merchantable volume (m³/ha) when value_type = "vol", or total
  biomass (t/ha) when value_type = "agb".

- value_type:

  One of "vol" or "agb".

- species:

  Character vector. NFI species codes (e.g., "PICE.MAR").

- jurisdiction:

  Character vector. Jurisdiction code (e.g., "AB").

- ecozone:

  Ecozone code (1–15, number or string), English or French name, or
  two-letter abbreviation (e.g. `"BP"` for Boreal Plains), matched
  without regard to case or accents.

- renormalize:

  Logical. If TRUE (default), normalize proportions to sum to 1,
  removing any rounding error in the Table 7 values.

- clamp_x:

  Logical. If TRUE, return `x_used`, the input limited to the Table 7
  calibration range, and suppress the out-of-range warning. This does
  not change the proportions.

## Value

Tibble with p_sw, p_sb, p_br, p_fl and optional x_used.

- p_sw:

  Proportion of total biomass in stem wood.

- p_sb:

  Proportion of total biomass in bark.

- p_br:

  Proportion of total biomass in branches.

- p_fl:

  Proportion of total biomass in foliage.

## Details

Table 6 is used within the calibration range (including its endpoints).
Below or above that range, the corresponding Table 7 boundary
proportions are used, regardless of `clamp_x`. When no bounds are
supplied for a fit, Table 6 is used without boundary substitution. The
four vector inputs must have compatible lengths: length-one inputs are
recycled, and zero-length inputs are compatible only with lengths zero
or one and produce zero rows.

## See also

[`v2b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/v2b.md)

## Examples

``` r
# ---- Volume-based proportions (most common use) ---------------------------

# Single stand
agb_component_proportions(
  x = 350,
  value_type = "vol",
  species = "PICE.MAR",
  jurisdiction = "AB",
  ecozone = 6
)
#> # A tibble: 1 × 4
#>    p_sw   p_sb   p_br   p_fl
#>   <dbl>  <dbl>  <dbl>  <dbl>
#> 1 0.745 0.0923 0.0968 0.0658


# ---- Biomass-based proportions --------------------------------------------

agb_component_proportions(
  x = 120,
  value_type = "agb",
  species = "PICE.MAR",
  jurisdiction = "AB",
  ecozone = 6
)
#> # A tibble: 1 × 4
#>    p_sw  p_sb  p_br  p_fl
#>   <dbl> <dbl> <dbl> <dbl>
#> 1 0.641 0.105 0.121 0.133


# ---- Vectorized / tidyverse workflow --------------------------------------

library(dplyr)
#> 
#> Attaching package: ‘dplyr’
#> The following objects are masked from ‘package:stats’:
#> 
#>     filter, lag
#> The following objects are masked from ‘package:base’:
#> 
#>     intersect, setdiff, setequal, union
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
    props = agb_component_proportions(
      x = vol_merchantable,
      value_type = "vol",
      species = species,
      jurisdiction = jurisdiction,
      ecozone = ecozone
    )
  ) |>
  unnest(props)
#> # A tibble: 3 × 9
#>   stand_id vol_merchantable species  jurisdiction ecozone  p_sw   p_sb   p_br
#>      <int>            <dbl> <chr>    <chr>          <dbl> <dbl>  <dbl>  <dbl>
#> 1        1              120 PICE.MAR AB                 5 0.660 0.103  0.117 
#> 2        2              350 PSEU.MEN BC                13 0.620 0.116  0.167 
#> 3        3              300 PINU.BAN ON                 6 0.792 0.0756 0.0835
#> # ℹ 1 more variable: p_fl <dbl>
```
