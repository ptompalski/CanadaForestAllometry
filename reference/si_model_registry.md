# Site-index model registry

**\[experimental\]**

Lists the available site-index models, their species and geographic
coverage, age and height definitions, and required inputs. Used by
[`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md),
[`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md)
and
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md).

## Usage

``` r
si_model_registry()
```

## Value

A tibble with one row per site-index model variant and metadata fields
used for model selection.

## Details

`age_basis` describes the input age type, not the SI reference age type.
`total_age` includes years since planting for Auger-Ward and Prégent
models; their supplied ages and equations are unchanged and no
nursery-age adjustment is applied. `corrected_age_above_1m` means the
source's corrected age above 1 m, adjusted to remove periods of
suppressed growth (not simply years since reaching 1 m).
`species_dependent` means the age type varies by species; `unresolved`
means it has not been established.

Several columns contain a separate table for each model:

- `scientific_definitions`: the input age type, SI reference age, and
  whether height and SI are measured from the ground or above breast
  height.

- `applicability`: information about where and for which stands a model
  can be used.

- `metadata_evidence`: references supporting the recorded information,
  including assumptions and points that remain uncertain.

- `age_constraints`: supported ages and age-related restrictions. An
  empty table means information is missing, not that there are no
  limits.

Models not identified as plantation or mixed-origin models are recorded
as natural-stand models by assumption. This is noted in
`metadata_evidence`; it does not determine the stand type of a user's
observations.

Input age and SI reference age can use different age types. Likewise,
the height definition used for SI can differ from that used for
predicted or measured height. For models with `total_height`, that
option changes height, not the definition of SI. Site indices from
different models should not be treated as interchangeable.

`fixed_args` and `fixed_arg_roles` distinguish settings that select a
model version (`variant`) from settings used only for plotting
(`plot_only`). The Prégent models use a reference age of 25 by default,
although their article plots use 50. `age_domain_max` is also used for
plotting; it does not decide whether a model can be selected.

`operation_inputs` lists the inputs needed for each calculation, with
roles `required`, `optional`, `fixed` or `forbidden`. For ordinary
age-height models, supply height to estimate SI or SI to predict height,
not both. Growth-intercept models estimate SI from early height growth;
ecological-site curves predict height from age, species and ecological
classification.

`input_constraints` records supported ages, ecological-code
combinations, additional requirements and climate-input ranges. A
`condition_id` links an input to the relevant rule. All named values in
a rule's `selectors` must match; a missing ecological subregion matches
a missing entry, not every subregion. `engine_action` describes how the
individual model handles that rule. These tables describe requirements;
they do not check observations.

`native_defaults` contains each function's default argument values.
`variant_args` contains settings selecting a model version; `plot_args`
also includes plotting settings. In
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md),
`nigh2009` selects the recommended zonal or general fit by BEC zone,
while `huang2026` selects the version without climate inputs.
`explicit_use_reason` explains when a model requires an explicit ID.
`species_province_scope` records species-specific restrictions within
the model's `province_scope`.
