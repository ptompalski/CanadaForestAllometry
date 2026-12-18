# Find site-index models and check their input requirements

**\[experimental\]**

Lists models covering the requested species and jurisdictions without
calculating predictions or selecting a model. Models that do not match
the requested age, height or stand definitions remain in the results
with an explanation.

## Usage

``` r
find_si_models(
  jurisdiction = NULL,
  species = NULL,
  operation = NULL,
  available = character(),
  input_age_basis = NULL,
  reference_age = NULL,
  reference_age_basis = NULL,
  productivity_quantity = NULL,
  si_datum = NULL,
  height_datum = NULL,
  stand_origin = NULL
)
```

## Arguments

- jurisdiction:

  Optional character vector of province/territory codes. Coverage of any
  requested jurisdiction is sufficient. `NULL` does not restrict
  coverage. Listed coverage alone does not establish that a model is
  suitable for a particular stand.

- species:

  Optional character vector of NFI codes, including compact codes such
  as `"PICEMAR"`. Codes are standardized, then matched exactly; a
  genus-level model is not substituted automatically. Results have
  separate rows for each covered requested species.

- operation:

  Optional single operation: `"infer_si_from_height"`,
  `"predict_height_from_si"`, `"infer_si_from_gi"` or
  `"evaluate_ecological_curve"`. `NULL` lists each supported operation.
  With an explicit operation, unsupported models remain as exclusions.

- available:

  Character vector of case-sensitive model argument names you could
  supply, defaulting to none. A requested `species` also supplies that
  input name. Extra column names are allowed and do not mean those
  arguments will actually be passed to a model.

- input_age_basis, reference_age_basis:

  Optional requested age types: `"total_age"`, `"breast_height_age"` or
  `"corrected_age_above_1m"`. `"total_age"` includes years since
  planting for models defined that way. Input and SI-reference age types
  are independent.

- reference_age:

  Optional single positive finite SI reference age in years, compared
  with the selected model version's reference age. This does not change
  `base_age` or use the reference age chosen for plots.

- productivity_quantity:

  Optional requested quantity: `"site_index"`, `"height_index"`,
  `"inherent_height_index"` or `"ecological_iqs"`.

- si_datum, height_datum:

  Optional height definitions for SI and measured or predicted height:
  `"total_height"` (from the ground) or `"above_breast_height"` (above
  1.3 m). Heights are not converted.

- stand_origin:

  Optional stand type: `"natural"` or `"plantation"`. Models not
  identified as plantation or mixed-origin models are recorded as
  natural-stand models by assumption. This does not determine the stand
  type of a user's observations.

## Value

A tibble containing registry and species information, in registry order
(not ranked), with one row per model, calculation and covered requested
species (`query_species` is `NA` if species is unspecified). Additional
columns are:

- `operation`, `operation_supported`, `productivity_quantity`.

- `native_scientific_definitions`: age, height and SI definitions for
  the selected species and model version.

- `missing_predictors`: required input names absent from `available`.

- `conditional_requirements`: additional rules that may apply, depending
  on other settings and the requested species.

- `conditional_missing_predictors`: input names missing under those
  rules.

- `forbidden_predictors`: available names that must not be passed in
  this operation. Their presence does not make `inputs_available` false.

- `inputs_available`: `FALSE` for unsupported operations or missing
  required names; `NA` when additional inputs may be needed under a
  rule; otherwise `TRUE`. Even `TRUE` does not mean observations have
  been checked.

- `compatibility`: per-field comparison table with requested and actual
  values, status and reason.

- `scientific_compatibility`: `"incompatible"` if any requested
  comparison mismatches; otherwise `"unknown"` if any is unresolved;
  otherwise `"compatible"`, or `"not_requested"` when no scientific
  fields are set.

- `incompatibility_reasons`, `missing_information`: explanatory lists.

- `discovery_status`: `"incompatible"`, `"missing_inputs"`,
  `"needs_review"` or `"names_complete"`, in that order of priority.
  None guarantees that the model can be used for your observations.

- `eligibility`: always `"not_evaluated"`.

- `limitations`: usage limits and information that still needs review.

## Details

Comparisons use the default arguments for the selected model version.
The function does not change options such as `total_height` to make a
model match. Prégent models are checked using their default reference
age of 25, not the age of 50 used in article plots.

Only the requested definitions are compared. Missing or uncertain model
information can leave a comparison unknown. A match does not mean SI
values can be exchanged between models or that the model is suitable for
every stand. Published advice against using a model for a species is
reported even when its age and height definitions match. Age-related
limits are listed but not checked against observations.

`available` checks input names only, not their values, missing
observations, supported ages, ecological-code combinations or climate
histories. Requirements that depend on other settings remain listed for
review. Inputs not accepted for a calculation are reported as arguments
not to pass; having those columns in your data does not by itself rule
out the model.

## See also

[`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md),
[`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md)

## Examples

``` r
candidates <- find_si_models(
  jurisdiction = "ON", species = "PICE.MAR",
  operation = "infer_si_from_height", available = c("age", "height"),
  input_age_basis = "breast_height_age", stand_origin = "natural",
  si_datum = "total_height"
)
candidates[c("model_id", "discovery_status", "scientific_compatibility",
             "missing_predictors", "incompatibility_reasons")]
#> # A tibble: 12 × 5
#>    model_id           discovery_status scientific_compatibi…¹ missing_predictors
#>    <chr>              <chr>            <chr>                  <list>            
#>  1 carmean1996        names_complete   compatible             <chr [0]>         
#>  2 lundgrendolid1970… incompatible     incompatible           <chr [0]>         
#>  3 lundgrendolid1970… incompatible     incompatible           <chr [0]>         
#>  4 sharma2021         incompatible     incompatible           <chr [0]>         
#>  5 sharma2015         incompatible     incompatible           <chr [0]>         
#>  6 sharmareid2018     incompatible     incompatible           <chr [0]>         
#>  7 sharma2022         incompatible     incompatible           <chr [0]>         
#>  8 scottvoorhis1986_… incompatible     incompatible           <chr [0]>         
#>  9 scottvoorhis1986_… names_complete   compatible             <chr [0]>         
#> 10 carmean2006        names_complete   compatible             <chr [0]>         
#> 11 sharma2015_si25    incompatible     incompatible           <chr [0]>         
#> 12 sharma2015_si25_a… incompatible     incompatible           <chr [0]>         
#> # ℹ abbreviated name: ¹​scientific_compatibility
#> # ℹ 1 more variable: incompatibility_reasons <list>
find_si_models(species = "THUJ.PLI", jurisdiction = "BC",
               operation = "infer_si_from_gi", available = c("age", "gi"))
#> # A tibble: 3 × 54
#>   model_id   reference engine fixed_args plot_si_values age_basis age_domain_max
#>   <chr>      <chr>     <chr>  <list>     <list>         <chr>              <dbl>
#> 1 nigh2000   @Nigh2000 si_ni… <list [0]> <NULL>         breast_h…             NA
#> 2 nigh2000_… @Nigh2000 si_ni… <list [0]> <NULL>         breast_h…             50
#> 3 thrower19… @Thrower… si_th… <list [0]> <NULL>         breast_h…             NA
#> # ℹ 47 more variables: requires_species <lgl>, requires_gi <lgl>,
#> #   supports_predict_si <lgl>, supports_predict_height <lgl>, scope <chr>,
#> #   province_scope <list>, subregion_type <chr>, subregion_required <lgl>,
#> #   subregion_arg <chr>, subregion_scope <list>, subregion_desc <chr>,
#> #   description <chr>, rank <dbl>, params_key <chr>, species_manual <list>,
#> #   species_province_scope <list>, explicit_use_reason <chr>,
#> #   fixed_arg_roles <list>, scientific_definitions <list>, …
```
