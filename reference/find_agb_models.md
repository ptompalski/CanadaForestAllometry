# Find aboveground biomass models

Filters
[`agb_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_model_registry.md)
without running the models. Predicted-tree eligibility, local
calibration conditions, and input values are not checked.

## Usage

``` r
find_agb_models(
  jurisdiction = NULL,
  species = NULL,
  available = NULL,
  weight_basis = NULL,
  ecozone = NULL
)
```

## Arguments

- jurisdiction:

  Optional single province or territory code. Includes national fits and
  fits listing that jurisdiction.

- species:

  Optional single NFI code or named species pool. Matches explicit
  species selectors only, ignoring case; unnamed pooled fits are not
  returned when a species is supplied.

- available:

  Optional vector of available predictor names. If supplied, every
  required predictor must be in this vector.

- weight_basis:

  Optional `"oven_dry"` or `"fresh"`.

- ecozone:

  Optional single ecozone code, name, or two-letter abbreviation.
  Matches only fits listing that ecozone in their scope; a pooled fit
  can list more than one ecozone. In code order (1–15), abbreviations
  are `AC`, `NA`, `SA`, `TP`, `TS`, `BS`, `AM`, `MP`, `BP`, `PR`, `TC`,
  `BC`, `PM`, `MC`, and `HP`.

## Value

A filtered tibble with the same columns as
[`agb_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_model_registry.md).

## Examples

``` r
find_agb_models(species = "LARI.LAR", available = c("DBH", "MAT"))
#> # A tibble: 4 × 11
#>   model_id       engine scope jurisdictions ecozones species required_predictors
#>   <chr>          <chr>  <chr> <list>        <list>   <list>  <list>             
#> 1 casehall2008   agb_c… regi… <chr [5]>     <int>    <chr>   <chr [1]>          
#> 2 ker1980        agb_k… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#> 3 lambert_ung_d… agb_l… nati… <chr [1]>     <int>    <chr>   <chr [1]>          
#> 4 xu2021_mat     agb_x… nati… <chr [1]>     <int>    <chr>   <chr [2]>          
#> # ℹ 4 more variables: optional_predictors <list>, fixed_args <list>,
#> #   weight_basis <list>, components <list>
find_agb_models("NT", available = "measurement", ecozone = "TS")
#> # A tibble: 10 × 11
#>    model_id      engine scope jurisdictions ecozones species required_predictors
#>    <chr>         <chr>  <chr> <list>        <list>   <list>  <list>             
#>  1 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  2 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  3 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  4 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  5 flade2020_co… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  6 flade2020_co… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  7 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  8 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#>  9 flade2020_sh… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#> 10 flade2020_co… agb_f… regi… <chr [1]>     <int>    <chr>   <chr [1]>          
#> # ℹ 4 more variables: optional_predictors <list>, fixed_args <list>,
#> #   weight_basis <list>, components <list>
```
