# Registry of tree and shrub aboveground biomass models

Lists the implemented allometric fits, their inputs and documented
scope. This is discovery metadata, not a prediction dispatcher.

## Usage

``` r
agb_model_registry()
```

## Value

A tibble with a unique `model_id`, exported `engine` name, and `scope`
(`"national"`, `"regional"`, or `"local"`). List columns contain
`jurisdictions` (calibration areas or `"ALL"` for national fits),
`ecozones` (numeric ecozone codes where the fit's scope is expressed by
ecozone), `species` (taxon or named pool selectors, empty for an unnamed
pooled fit), `required_predictors`, `optional_predictors`, `fixed_args`
(arguments selecting the fit), `weight_basis`, and `components` (biomass
output column names, some of which can be `NA`). Jurisdictions and
ecozones describe scope, not blanket applicability within those areas.
See each model's help for input units, calibration ranges, and component
availability.

## See also

[`find_agb_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_agb_models.md)
to filter the registry.

## Examples

``` r
agb_model_registry()[c("model_id", "engine", "scope")]
#> # A tibble: 50 × 3
#>    model_id                              engine           scope   
#>    <chr>                                 <chr>            <chr>   
#>  1 casehall2008                          agb_casehall2008 regional
#>  2 freedman1982                          agb_freedman1982 regional
#>  3 ker1980                               agb_ker1980      regional
#>  4 lambert_ung_dbh                       agb_lambert_ung  national
#>  5 lambert_ung_dbh_height                agb_lambert_ung  national
#>  6 campbell1985_fort_mcmurray_dbh        agb_campbell1985 local   
#>  7 campbell1985_yukon_dbh                agb_campbell1985 local   
#>  8 campbell1985_carbondale_river_dbh     agb_campbell1985 local   
#>  9 campbell1985_drywood_creek_dbh        agb_campbell1985 local   
#> 10 campbell1985_fort_mcmurray_dbh_height agb_campbell1985 local   
#> # ℹ 40 more rows
```
