# Predict tree height: choose best available DBH–height model or run all candidates

**\[experimental\]**

`hd()` is a convenience wrapper that predicts total tree height (m) from
DBH by selecting, per tree, one (or more) of the DBH–height (`hd_*()`)
models listed in
[`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md).
It is the DBH–height counterpart of
[`vol()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol.md).

## Usage

``` r
hd(
  DBH,
  species,
  jurisdiction,
  ...,
  bec_zone = NA_character_,
  bc_region = NA_character_,
  stand_origin = "natural",
  pick_best = TRUE,
  keep_model_id = TRUE
)
```

## Arguments

- DBH:

  Numeric vector. Diameter at breast height (cm); must be `>= 0`. `NA`
  values return `NA` height.

- species:

  Character vector. NFI species codes (e.g. `"PICE.MAR"`).

- jurisdiction:

  Character vector. Province/territory code (e.g. `"ON"`).

- ...:

  Named predictors, using the `hd_*()` argument names (e.g. `BA`,
  `HDOM`, `TPH`, `natural_subregion`, `ecoregion`). Vectors are recycled
  to a common length with `DBH`, `species` and `jurisdiction`; `NA`
  marks the predictor as unavailable for that tree. See
  [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md)
  for the predictors each model uses.

- bec_zone:

  Optional character vector. BC biogeoclimatic zone code (e.g. `"CWH"`,
  `"IDF"`), used to infer `bc_region`: `CWH`, `CDF`, `MH` and `CMA` are
  coastal; `BG`, `BWBS`, `ESSF`, `ICH`, `IDF`, `IMA`, `MS`, `PP`,
  `SBPS`, `SBS`, `SWB` and `BAFA` are interior. Ignored outside BC.

- bc_region:

  Optional character vector, `"coastal"` or `"interior"`. Alternative to
  `bec_zone`; if both are given they must agree. Ignored outside BC.

- stand_origin:

  Character vector, `"natural"` (default) or `"plantation"`. `NA` is
  treated as `"natural"`.

- pick_best:

  Logical. If `TRUE` (default), use the single best model per tree. If
  `FALSE`, run all eligible models and return a list (one tibble per
  tree), suitable as a list-column.

- keep_model_id:

  Logical. If `TRUE` (default), include a `model_id` column with the
  registry model ID used.

## Value

If `pick_best = TRUE`, a tibble with one row per tree and column
`height` (m), plus `model_id` if requested. Rows with `NA` in `DBH`,
`species` or `jurisdiction` return `NA` height silently; non-missing
trees for which no model is eligible or succeeds get `NA` with a
warning. Zero-length inputs return a zero-row tibble (or
[`list()`](https://rdrr.io/r/base/list.html) when `pick_best = FALSE`).
Warnings are also issued when a plantation tree uses a natural-stand
model, or when a coastal- or interior-only BC model is used without
`bec_zone`/`bc_region`. Temesgen (2004) also warns when used in a
supplied BEC zone outside `IDF`. Extrapolation warnings refer to
original input rows and only to predictions that are returned.

If `pick_best = FALSE`, a list with one tibble per tree containing the
outputs of every successful candidate model (`height`, and optionally
`model_id`), ordered from most to least preferred.

## Model selection logic

Selection is registry-driven and occurs per input tree:

1.  Geographic applicability: the model's `province_scope` must include
    `jurisdiction`.

2.  Species coverage: the model must have coefficients for `species`
    (exact match; no genus-level fallback).

3.  Stand origin: plantation-only models are used only when
    `stand_origin = "plantation"`. For plantation trees, models fitted
    to plantations (or to both origins) are preferred; natural-stand
    models are used only as a fallback, with a warning.

4.  British Columbia coast vs interior: models fitted to coastal or
    interior BC only (see `bc_region` in
    [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md))
    are restricted to trees in that region when `bec_zone` or
    `bc_region` is given. When neither is given, they remain eligible
    and a warning is issued if one is used.

5.  Required predictors: the tree must have all the model's required
    predictors, including those specific to its species (see
    [`find_hd_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_hd_models.md)).
    Optional predictors (e.g. a region code) are passed on when
    non-missing.

6.  Ranking: among eligible models the highest adjusted `rank` is used.
    Alberta black spruce prefers Huang (2016) to Huang (2009) unless the
    Lower Foothills subregion is supplied. Ontario tamarack and eastern
    hemlock prefer Eslamdoust M4 to M5, because M5 uses an inferred
    coefficient for tamarack and had higher validation bias for hemlock.
    The uncalibrated Rijal NLME fit is available only through
    [`hd_rijal2012()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_rijal2012.md).
    If the model cannot predict a valid height for a tree (e.g. a class
    code is not covered for that species, or extrapolation yields a
    height below breast height), the next-ranked model is tried. Invalid
    predictor types, out-of-domain bounds or unrecognised region/class
    codes raise an error upfront.

## Important limitations and recommended use

- Predictor definitions differ between sources. For example, basal area
  (`BA`) is all-species stand basal area (computed with different
  minimum DBH thresholds across sources), whereas species-specific stand
  predictors use dedicated names (`BA_species`, `HDOM_species`);
  dominant height (`HDOM`) is defined differently by each source. `hd()`
  passes each argument to every model that uses it, so check the
  definitions with
  [`get_hd_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_hd_model_info.md)
  before supplying stand-level predictors.

- The ranking is a pragmatic default (more stand information, newer and
  more local models are preferred). If you require a specific model,
  call the `hd_*()` function directly.

- Run with `pick_best = FALSE` during exploratory analyses to inspect
  which models are eligible and how sensitive results are to model
  choice.

- Out-of-range warnings are reported for returned predictions; models'
  informational messages (e.g. which internal variant was used) are
  suppressed, since `model_id` reports the model used.

## See also

[`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md),
[`find_hd_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_hd_models.md),
[`get_hd_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_hd_model_info.md)

## Examples

``` r
## DBH only: best available DBH-only model
hd(DBH = c(12, 25), species = "PICE.MAR", jurisdiction = c("ON", "AB"))
#> # A tibble: 2 × 2
#>   height model_id           
#>    <dbl> <chr>              
#> 1   10.9 sharmazhang2004_eq5
#> 2   19.2 huang2016          

## Stand predictors unlock stand-level models where available
hd(
  DBH = 20, species = "PICE.MAR", jurisdiction = "ON",
  HDOM = 18, BA = 25, TPH = 1200
)
#> # A tibble: 1 × 2
#>   height model_id        
#>    <dbl> <chr>           
#> 1   16.5 sharmaparton2007

## BC: the BEC zone (or bc_region) selects coastal vs interior models
hd(DBH = c(30, 30), species = "PSEU.MEN", jurisdiction = "BC", bec_zone = c("CWH", "IDF"))
#> # A tibble: 2 × 2
#>   height model_id                
#>    <dbl> <chr>                   
#> 1   22.7 staudhammerlemay2000_dbh
#> 2   22.0 temesgen2004_m2         

## Compare all eligible models
hd(
  DBH = 20, species = "PICE.MAR", jurisdiction = "ON",
  HDOM = 18, BA = 25, TPH = 1200, pick_best = FALSE
)[[1]]
#> # A tibble: 4 × 2
#>   height model_id           
#>    <dbl> <chr>              
#> 1   16.5 sharmaparton2007   
#> 2   16.5 sharma2016_natural 
#> 3   20.4 sharmazhang2004_eq2
#> 4   16.1 sharmazhang2004_eq5

## Inside dplyr::mutate()
trees <- tibble::tibble(
  DBH = c(15, 22, 30),
  species = c("PINU.BAN", "PICE.GLA", "PICE.MAR"),
  jurisdiction = c("ON", "AB", "AB"),
  natural_subregion = c(NA, "CM", "LF")
)
trees |>
  dplyr::mutate(hd(DBH, species, jurisdiction,
    natural_subregion = natural_subregion
  ))
#> # A tibble: 3 × 6
#>     DBH species  jurisdiction natural_subregion height model_id         
#>   <dbl> <chr>    <chr>        <chr>              <dbl> <chr>            
#> 1    15 PINU.BAN ON           NA                  14.5 zhang2002_overall
#> 2    22 PICE.GLA AB           CM                  21.3 huang2016        
#> 3    30 PICE.MAR AB           LF                  21.1 huang2016        
```
