# Look up a site-index model and its required inputs

**\[experimental\]**

Returns information about one model version, including its species, age
and height definitions, required inputs and usage limits. Does not
calculate predictions.

## Usage

``` r
get_si_model_info(model_id)
```

## Arguments

- model_id:

  Single identifier from
  [`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md).

## Value

A named list containing the model's registry information, including:

- `species`: supported NFI species codes.

- `operations`: calculations the model supports.

- `effective_args`: default argument values with settings for the
  selected model version applied, excluding settings used only for
  plots.

- `native_scientific_definitions`: age, height and SI definitions under
  those settings, with separate rows where species differ.
  `scientific_definitions` also includes other documented settings.

- `unresolved_evidence`: information that has not been fully confirmed.

- `limitations`: usage limits and points needing further review.

`operation_inputs` lists the inputs, units and definitions for each
calculation. `input_constraints` records supported ages, ecological-code
combinations, additional requirements and climate-input requirements.
Missing information about where a model can be used does not mean it is
suitable everywhere. SI values from different models should not be
treated as interchangeable.

## See also

[`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md),
[`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md)

## Examples

``` r
info <- get_si_model_info("pregent2010")
info$native_scientific_definitions
#> # A tibble: 1 × 17
#>   model_id    input_age_basis reference_age reference_age_basis
#>   <chr>       <chr>                   <dbl> <chr>              
#> 1 pregent2010 total_age                  25 total_age          
#> # ℹ 13 more variables: productivity_quantity <chr>, si_datum <chr>,
#> #   height_datum <chr>, reference_age_role <chr>, limitations <chr>,
#> #   species <chr>, condition <chr>, definition_id <chr>, age_definition <chr>,
#> #   height_definition <chr>, source_locator <chr>, evidence_kind <chr>,
#> #   status <chr>
info$native_defaults$base_age # Default reference age: 25, not the 50 used in plots
#> [1] 25
get_si_model_info("huang2026_climate")$input_constraints
#> # A tibble: 106 × 12
#>    model_id         operation condition_id arg   kind  selectors    values      
#>    <chr>            <chr>     <chr>        <chr> <chr> <list>       <list>      
#>  1 huang2026_clima… infer_si… age-study-r… age   cali… <list [0]>   <dbl [2]>   
#>  2 huang2026_clima… infer_si… positive-MAP MAP   math… <list [0]>   <named list>
#>  3 huang2026_clima… infer_si… positive-MW… MWMT  math… <list [0]>   <named list>
#>  4 huang2026_clima… infer_si… positive-MA… MAP_… math… <list [0]>   <named list>
#>  5 huang2026_clima… infer_si… positive-MW… MWMT… math… <list [0]>   <named list>
#>  6 huang2026_clima… infer_si… climate-obs… MAP   cali… <named list> <dbl [2]>   
#>  7 huang2026_clima… infer_si… climate-obs… MWMT  cali… <named list> <dbl [2]>   
#>  8 huang2026_clima… infer_si… climate-obs… MAP_… cali… <named list> <dbl [2]>   
#>  9 huang2026_clima… infer_si… climate-obs… MWMT… cali… <named list> <dbl [2]>   
#> 10 huang2026_clima… infer_si… climate-win… MAP   sema… <named list> <named list>
#> # ℹ 96 more rows
#> # ℹ 5 more variables: definition <chr>, engine_action <chr>,
#> #   evidence_kind <chr>, status <chr>, source_locator <chr>
```
