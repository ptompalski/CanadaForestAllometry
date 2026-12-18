# Get volume-model parameters from the CanadaForestAllometry registry

Retrieves the parameter table for a given volume model using
[`volume_model_registry`](https://ptompalski.github.io/CanadaForestAllometry/reference/volume_model_registry.md)
and the parameter objects bundled with the CanadaForestAllometry package
(e.g., `parameters_NationalTaperModelsDBH`).

## Usage

``` r
get_volume_params(
  model_id,
  species,
  jurisdiction = NA_character_,
  subregion = NULL,
  strict = FALSE
)
```

## Arguments

- model_id:

  A single model id from `volume_model_registry()$model_id`, e.g.
  `"national_ung_dbh"` or `"regional_NL"`.

- species:

  Species code (e.g., `"POPU.TRE"`). Required for all current models.
  Within the selected context, lookups try the exact code, then the
  parent species for a variety, then the genus group (`GENUS.SPP`).

- jurisdiction:

  Province/jurisdiction code (e.g., `"BC"`, `"AB"`). Used for regional
  models when the parameter table includes a `Province` column.

- subregion:

  Subregion identifier (BEC zone in BC). Used for regional models when
  the parameter table includes a `Subregion` column. Omit it or use
  `NULL` or `NA` to search all subregions. Supply `"ALL"` or
  `"Province"` to select only province-wide rows, if the model has them.
  This does not substitute a broader regional fit. For Klos, accepts the
  same ecozone identifiers as
  [`vol_klos2007()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_klos2007.md).

- strict:

  Logical. If `TRUE`, throw an error when no matching parameters are
  found. If `FALSE` (default), returns an empty tibble.

## Value

A tibble containing the filtered parameter rows for the requested model.
If no rows match and `strict = FALSE`, returns an empty tibble with the
same columns as the underlying parameter table.

## Details

The function then applies **context filters** (when relevant / available
in the parameter table), typically by `species`, and for regional models
also by `jurisdiction` and `subregion`.

This function does **not** refactor or run any volume engines; it only
returns the parameter rows needed for a given model/context. For Sharma
(2021) it includes the published outside-bark total-volume coefficients;
[`vol_sharma2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_sharma2021.md)
uses only the inside-bark fits.

## Examples

``` r
# National DBH-only (Ung et al.)
get_volume_params("national_ung_dbh", species = "POPU.TRE")
#> # A tibble: 1 × 9
#>   Species     b0    b1    b2   Di1  Dij1   Di2   Dij2   Dijk
#>   <chr>    <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#> 1 POPU.TRE  6.72 0.455  2.16 0.221     0     0 0.0699 0.0653

# Province-wide Newfoundland parameters
get_volume_params("regional_NL", species = "ABIE.BAL", subregion = "ALL")
#> # A tibble: 1 × 14
#>   param_set    district plant_code Species     t     a     b     c      d      e
#>   <chr>           <int> <chr>      <chr>   <dbl> <dbl> <dbl> <dbl>  <dbl>  <dbl>
#> 1 NX122_NX67_…       NA ABBA       ABIE.B… 0.152  2.14  302. 0.960 -0.166 -0.787
#> # ℹ 4 more variables: nv_a <dbl>, nv_b <dbl>, nv_c <dbl>, Subregion <chr>

# BC Kozak 94 (BEC zone as subregion)
get_volume_params("regional_kozak94", species = "PSEU.MEN", subregion = "SBS")
#> # A tibble: 1 × 14
#>   Species  Subregion    a0    a1    a2    b0    b1    b2    b3    b4     b5
#>   <chr>    <chr>     <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>  <dbl>
#> 1 PSEU.MEN SBS        1.12 0.987 0.999  168. -425.  406. -148. -92.3 -0.424
#> # ℹ 3 more variables: b6 <dbl>, log_bias_factor <dbl>, bias_signf <dbl>
```
