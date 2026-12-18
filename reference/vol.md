# Calculate tree volume: choose best available model or run all candidate models

**\[experimental\]**

`vol()` is the main convenience wrapper for estimating total and
merchantable stem volume from diameter and height. It automatically
selects and runs one (or more) of the volume models implemented in
CanadaForestAllometry, based on the model registry returned by
[`volume_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/volume_model_registry.md).

## Usage

``` r
vol(
  DBH,
  height = NA_real_,
  species,
  jurisdiction,
  subregion = NA_character_,
  pick_best = TRUE,
  keep_model_id = TRUE
)
```

## Arguments

- DBH:

  Numeric vector. Finite, positive diameter at breast height (cm).

- height:

  Numeric vector. Finite total height (m), at least 1.3 m. Can be `NA`
  to use the DBH-only model. Individual engines may impose stricter
  limits.

- species:

  Character vector. Species codes (e.g., "PICE.GLA").

- jurisdiction:

  Character scalar or vector. Province/territory code (e.g., "BC",
  "QC").

- subregion:

  Optional vector. BEC zone or `"Coast"`/`"Interior"` in BC, natural
  subregion in Alberta, ecozone in Manitoba, or forest district in
  Newfoundland and Labrador. Use `NA` when not supplied.

- pick_best:

  Logical. If `TRUE` (default), pick one model per tree. If `FALSE`,
  compute all candidate model outputs per tree and return a list-column
  (one tibble per tree) that can be unnested for comparison.

- keep_model_id:

  Logical. If `TRUE`, include a `model_id` column with the volume model
  used (registry ID, see
  [`volume_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/volume_model_registry.md)).

## Value

If `pick_best = TRUE`, a tibble with one row per tree and columns:
`vol_total`, `vol_merchantable`, and optionally `model_id`.

If `pick_best = FALSE`, a list (suitable for use as a list-column in
[`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html))
with one element per tree. Each element is a tibble of candidate model
outputs (`vol_total`, `vol_merchantable`, and optionally `model_id`).

## Model selection logic

Model selection is driven by the model registry and occurs per input
tree:

1.  Geographic applicability: models are filtered to those whose
    `province_scope` includes the provided `jurisdiction` (or `"ALL"`).

2.  Species coverage: models are filtered to those that include the
    provided `species` in their parameter tables. Some models may
    include parent species for variety codes, and genus/group codes
    (e.g., `"PICE.SPP"`) for matching species within that genus/group.

3.  Required inputs: models that require total height are excluded when
    `height` is missing. Models that require a subregion (e.g., BEC zone
    for certain provincial models) are excluded when `subregion` is
    missing.

4.  Model ranking: `pick_best = TRUE` prefers a model that estimates
    both total and merchantable volume, then uses `rank` to choose among
    models. If no model returns both estimates, the highest-ranked
    result is used. Partial results such as Fortin in Quebec remain
    available with `pick_best = FALSE`; estimates from different models
    are not combined.

## Fallback behavior

Availability is evaluated at the species level, not only by
jurisdiction. This means a regional/provincial model may exist for a
jurisdiction but may not include coefficients for the provided species.
In such cases, `vol()` automatically falls back to another eligible
model (e.g., a multi-province regional model or a national model) that
*does* cover the species and required inputs. Invalid inputs and model
execution errors are reported rather than treated as missing fits.

## Important limitations and recommended use

- This is an automatic wrapper. Because selection is registry-driven,
  `vol()` may use a model that is not the one you intended (e.g., a
  national model instead of a regional model, or a different regional
  model than you expected), especially when the preferred model is not
  available for the input species or missing required inputs.

- Model outputs differ. Different models will generally return slightly
  different volume estimates for the same DBH/height/species due to
  differences in model form, fitted data, geographic scope, and
  merchantability assumptions. These differences are expected.

- If you require a specific model, do not use `vol()`. Instead, call the
  relevant model function directly (e.g.,
  [`vol_huang94()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_huang94.md),
  [`vol_kozak94()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_kozak94.md),
  [`vol_ung2013()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_ung2013.md),
  etc.) to ensure full control and reproducibility.

- Investigate before operational use. It is strongly recommended to run
  `vol()` with `pick_best = FALSE` during exploratory analyses to
  inspect which models are eligible and how sensitive results are to
  model choice. When `pick_best = FALSE`, `vol()` returns a list-column
  (one element per tree) containing a tibble of candidate model outputs;
  this can be unnested to compare models.

## Vector inputs

Scalars are recycled; non-scalar inputs must share a length. Zero-length
inputs combined with scalars produce zero rows. Rows missing DBH,
species, or jurisdiction return missing estimates (or an empty candidate
tibble). A missing height can use a DBH-only model.

## Examples

``` r
## --- Basic usage: pick best available model (default) ---
vol(
  DBH = 20,
  height = 20,
  species = "PICE.MAR",
  jurisdiction = "ON"
)
#> # A tibble: 1 × 3
#>   vol_total vol_merchantable model_id               
#>       <dbl>            <dbl> <chr>                  
#> 1     0.286            0.261 regional_zakrzewski2013

## --- Return all applicable models (one row per engine) ---
## Note: national Ung DBH-only and DBH+HT variants are collapsed
## into a single result (preferring the height-based variant).
vol(
  DBH = 20,
  height = 20,
  species = "PICE.MAR",
  jurisdiction = "ON",
  pick_best = FALSE,
  keep_model_id = TRUE
)
#> [[1]]
#> # A tibble: 4 × 3
#>   vol_total vol_merchantable model_id               
#>       <dbl>            <dbl> <chr>                  
#> 1     0.260            0.226 regional_honer83       
#> 2     0.282            0.267 regional_sharma2021    
#> 3     0.279            0.247 national_ung_dbh_ht    
#> 4     0.286            0.261 regional_zakrzewski2013
#> 

## --- Missing height: height-dependent models are skipped ---
## Falls back to DBH-only models where available (e.g. national Ung).
vol(
  DBH = 25,
  species = "BETU.PAP",
  jurisdiction = "QC"
)
#> # A tibble: 1 × 3
#>   vol_total vol_merchantable model_id        
#>       <dbl>            <dbl> <chr>           
#> 1     0.451            0.426 national_ung_dbh

## --- Regional model with required subregion (BC example) ---
## Kozak (1994) requires a BEC zone; if provided, it is preferred.
vol(
  DBH = 30,
  height = 22,
  species = "THUJ.PLI",
  jurisdiction = "BC",
  subregion = "CWH"
)
#> # A tibble: 1 × 3
#>   vol_total vol_merchantable model_id        
#>       <dbl>            <dbl> <chr>           
#> 1     0.655            0.565 regional_kozak94

## --- Automatic fallback when a regional model does not cover species ---
## If no provincial model covers the species, a suitable national or
## multi-province regional model is used instead.
vol(
  DBH = 18,
  height = 15,
  species = "ACER.SAC",
  jurisdiction = "MB"
)
#> # A tibble: 1 × 3
#>   vol_total vol_merchantable model_id           
#>       <dbl>            <dbl> <chr>              
#> 1     0.164            0.141 national_ung_dbh_ht

## --- Vectorized input ---
vol(
  DBH = c(18, 25, 32),
  height = c(15, 20, 25),
  species = c("PICE.MAR", "BETU.PAP", "ACER.RUB"),
  jurisdiction = "ON",
  keep_model_id = TRUE
)
#> # A tibble: 3 × 3
#>   vol_total vol_merchantable model_id               
#>       <dbl>            <dbl> <chr>                  
#> 1     0.173            0.151 regional_zakrzewski2013
#> 2     0.414            0.356 regional_zakrzewski2013
#> 3     0.773            0.643 regional_zakrzewski2013

#' ## --- Tidyverse workflow with multiple species and jurisdictions ---
library(dplyr)

trees <- tibble::tibble(
  DBH = c(18, 22, 30, 26),
  height = c(15, 18, 22, 20),
  species = c("PICE.MAR", "BETU.PAP", "POPU.TRE", "PSEU.MEN"),
  jurisdiction =  c("AB", "ON", "QC", "BC"),
  subregion = c(NA, NA, NA, "CWH")
)

trees |>
  dplyr::mutate(
    vol(
      DBH = DBH,
      height = height,
      species = species,
      jurisdiction = jurisdiction,
      subregion = subregion,
      keep_model_id = TRUE
    )
  )
#> Warning: There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `.out = purrr::map2(.data$engine, .data$.args,
#>   call_engine_one)`.
#> Caused by warning:
#> ! There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `merch = purrr::pmap(...)`.
#> Caused by warning:
#> ! There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `merch = purrr::pmap(...)`.
#> Caused by warning:
#> ! bec_zone missing; using conservative BC 'UNKNOWN' utilization.
#> # A tibble: 4 × 8
#>     DBH height species  jurisdiction subregion vol_total vol_merchantable
#>   <dbl>  <dbl> <chr>    <chr>        <chr>         <dbl>            <dbl>
#> 1    18     15 PICE.MAR AB           NA            0.158            0.145
#> 2    22     18 BETU.PAP ON           NA            0.293            0.235
#> 3    30     22 POPU.TRE QC           NA            0.596            0.577
#> 4    26     20 PSEU.MEN BC           CWH           0.387            0.305
#> # ℹ 1 more variable: model_id <chr>

## --- Same data, return all applicable volume models per tree ---
trees |>
  dplyr::mutate(
    vol(
      DBH = DBH,
      height = height,
      species = species,
      jurisdiction = jurisdiction,
      subregion = subregion,
      pick_best = FALSE,
      keep_model_id = TRUE
    )
  )
#> Warning: There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `.out = purrr::map2(.data$engine, .data$.args,
#>   call_engine_one)`.
#> Caused by warning:
#> ! There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `merch = purrr::pmap(...)`.
#> Caused by warning:
#> ! There was 1 warning in `dplyr::mutate()`.
#> ℹ In argument: `merch = purrr::pmap(...)`.
#> Caused by warning:
#> ! bec_zone missing; using conservative BC 'UNKNOWN' utilization.
#> # A tibble: 4 × 6
#>     DBH height species  jurisdiction subregion `vol(...)`      
#>   <dbl>  <dbl> <chr>    <chr>        <chr>     <list>          
#> 1    18     15 PICE.MAR AB           NA        <tibble [2 × 3]>
#> 2    22     18 BETU.PAP ON           NA        <tibble [4 × 3]>
#> 3    30     22 POPU.TRE QC           NA        <tibble [4 × 3]>
#> 4    26     20 PSEU.MEN BC           CWH       <tibble [3 × 3]>


```
