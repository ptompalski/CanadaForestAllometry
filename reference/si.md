# Estimate site index or height with automatic model selection

**\[experimental\]**

Estimates site index from age and height, or height from age and site
index. Selects a suitable non-climate age-height model for each
observation using species, jurisdiction, stand type and age type. Does
not convert between age types, height definitions or site indices from
different models.

## Usage

``` r
si(
  age,
  height = NULL,
  si = NULL,
  species,
  jurisdiction,
  ...,
  input_age_basis,
  reference_age = NULL,
  reference_age_basis = NULL,
  productivity_quantity = NULL,
  si_datum = NULL,
  height_datum = "total_height",
  stand_origin = NA_character_,
  bec_zone = NA_character_,
  model_id = NULL,
  pick_best = TRUE,
  keep_model_id = TRUE
)
```

## Arguments

- age:

  Numeric vector of positive ages in years. Its type must be declared
  with `input_age_basis`. For Auger-Ward and Prégent models, use years
  since planting with `input_age_basis = "total_age"`; no nursery-age
  adjustment is applied.

- height, si:

  Supply exactly one positive numeric vector, in metres. Supply `height`
  to estimate site index, or `si` to predict height. When supplying
  `si`, the simplest option is to provide the `model_id` of the model
  used to estimate it. Alternatively, supply `reference_age`,
  `reference_age_basis`, `si_datum` and `productivity_quantity` to
  describe the value. Without a model ID, a warning is issued because
  models sharing these definitions can still predict different heights
  at other ages.

- species:

  Character vector of NFI species codes. Compact codes are accepted.
  Species must match a model's supported codes; a genus-level model is
  not substituted automatically.

- jurisdiction:

  Character vector of province/territory codes.

- ...:

  Named additional model inputs, currently `natural_subregion`. Optional
  inputs use the selected model's defaults when missing. To change
  settings such as `base_age`, `total_height` or `variant`, choose a
  registered model version or call the individual model function.

- input_age_basis:

  Character vector: `"total_age"`, `"breast_height_age"` or
  `"corrected_age_above_1m"`. Required: describes how the supplied age
  was measured. Breast-height age is years since reaching 1.3 m. Ages
  are used as supplied, not converted. `"total_age"` also covers years
  since planting for models defined that way.

- reference_age:

  Optional positive numeric vector of requested SI reference ages, in
  years. For example, `50` requests site index at age 50. `NULL` uses
  the selected model's reference age when estimating SI. This restricts
  model selection; it does not change a model's reference age.

- reference_age_basis:

  Optional character vector describing how the SI reference age is
  measured, with the same choices as `input_age_basis`. It can differ
  from the type of age supplied in `age`.

- productivity_quantity:

  Optional character vector: `"site_index"` or `"height_index"`,
  depending on the quantity used by the model. `NULL` allows either; the
  result identifies which was used.

- si_datum:

  Optional character vector: `"total_height"` or
  `"above_breast_height"`. Describes whether the height defining the
  requested or supplied SI is measured from the ground or above 1.3 m.

- height_datum:

  Character vector describing how measured or predicted height is
  expressed: `"total_height"` (from the ground, the default) or
  `"above_breast_height"` (above 1.3 m). This can differ from the height
  definition used for SI.

- stand_origin:

  Character vector: `"natural"`, `"plantation"` or `NA`. Specify whether
  the stand is natural or planted for automatic selection. Missing stand
  type is not inferred.

- bec_zone:

  Optional character vector of British Columbia biogeoclimatic zone
  codes. Helps select models for the appropriate region and is passed to
  model functions that use it. For Nigh (2009), this selects Model 3 in
  ICH, IDF and SBS or Model 2 otherwise if eligible.

- model_id:

  Optional character vector of model IDs from
  [`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md).
  Selects a specific model for each observation; `NA` uses automatic
  selection. The model must still match your inputs. Some models need an
  explicit ID and issue a warning when suitability cannot be fully
  checked. Keep the same model ID and regional settings when predicting
  heights at different ages.

- pick_best:

  Logical scalar. `TRUE` returns one row per observation; `FALSE`
  returns a list of candidate tibbles, one per observation, including
  exclusions and failures rather than only successful predictions.

- keep_model_id:

  Logical scalar. Include the top-level `model_id` column (default
  `TRUE`). Model IDs remain available in `diagnostics` and the
  `definition_id` column still identifies the model and its settings
  when this is `FALSE`.

## Value

With `pick_best = TRUE`, a tibble with `si` or `height`, optional
`model_id`, and information describing the model and the result:
`definition_id`, `input_age_basis`, `reference_age`,
`reference_age_basis`, `productivity_quantity`, `si_datum`,
`height_datum`, and `reference_age_role`. `status` and `reason` report
success, success with warnings, missing inputs, failed predictions or no
suitable model. For each observation, `diagnostics` lists the models
considered, why any were excluded, predictions attempted, model inputs
(`engine_args`), warnings and limitations.

With `pick_best = FALSE`, returns a list of these model-comparison
tibbles, one per observation, ordered by rank then model ID. An
observation with no models covering its species and jurisdiction has an
empty tibble. Single input values are repeated to match longer vectors;
incompatible vector lengths cause an error.

## Details

Compatible zero-length inputs return a typed zero-row tibble, or an
empty list in comparison mode. Categorical inputs accept factors and
bare `NA`. For the Ontario plantation Sharma models,
`reference_age = 25` selects a published SI25 variant. SI25 is always
above breast height; `height_datum` selects the datum of the measured or
predicted height.

Automatic selection first checks which models match the supplied
species, jurisdiction, stand type, age type and requested SI and height
definitions. It then chooses the matching model with the highest
registry `rank`. Ties are resolved alphabetically by model ID. Rank is a
selection preference, not a guarantee of better predictions. Use
[`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md)
to explore models and
[`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md)
to check an individual model's requirements. In Alberta, if both site
index (SI) and height index (HI) match a total-age observation, specify
`productivity_quantity`, another definition field that distinguishes the
candidates, or an explicit `model_id`. Comparison mode
(`pick_best = FALSE`) can show both scales without choosing between
them.

When estimating SI without a requested reference age, the result uses
the selected model's own definition. If a model returns an unusable SI
prediction, only models with the same SI quantity, reference age, age
type and height definitions can be tried instead. Supplied SI is never
passed to another model after an unsuccessful prediction. Site-index
values from different models should not be treated as interchangeable.

Warnings from individual models are shown and saved in `diagnostics`.
Missing inputs or no usable prediction produce missing values and a
warning; inspect `status`, `reason` and `diagnostics` for an
explanation. Known model-domain failures are reported per observation;
structural input errors and unexpected engine errors still stop the
calculation.

Growth-intercept models (using annual height growth), ecological-site
curves and climate-dependent models are not selected by `si()`. Call
their individual functions instead.

## See also

[`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md),
[`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md),
[`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md)

## Examples

``` r
si(age = c(20, 30), height = c(10, 15),
   species = "PICE.GLA", jurisdiction = "QC",
   input_age_basis = "total_age", stand_origin = "plantation")
#> # A tibble: 2 × 13
#>      si model_id definition_id input_age_basis reference_age reference_age_basis
#>   <dbl> <chr>    <chr>         <chr>                   <dbl> <chr>              
#> 1  12.7 pregent… pregent2010:… total_age                  25 total_age          
#> 2  12.5 pregent… pregent2010:… total_age                  25 total_age          
#> # ℹ 7 more variables: productivity_quantity <chr>, si_datum <chr>,
#> #   height_datum <chr>, reference_age_role <chr>, status <chr>, reason <chr>,
#> #   diagnostics <list>

# Use the model that defines SI as height at 25 years since planting.
si(age = c(20, 40), si = 18, species = "PICE.GLA", jurisdiction = "QC",
   input_age_basis = "total_age", stand_origin = "plantation",
   model_id = "pregent2010")
#> # A tibble: 2 × 13
#>   height model_id    definition_id         input_age_basis reference_age
#>    <dbl> <chr>       <chr>                 <chr>                   <dbl>
#> 1   14.7 pregent2010 pregent2010:native:NA total_age                  25
#> 2   25.3 pregent2010 pregent2010:native:NA total_age                  25
#> # ℹ 8 more variables: reference_age_basis <chr>, productivity_quantity <chr>,
#> #   si_datum <chr>, height_datum <chr>, reference_age_role <chr>, status <chr>,
#> #   reason <chr>, diagnostics <list>
```
