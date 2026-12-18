# Changelog

## CanadaForestAllometry 0.8.8

### New features

- Added
  [`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md)
  for aboveground biomass of trembling aspen in four Alberta and Yukon
  study areas, with log-bias correction enabled by default.
- Added
  [`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md)
  for oven-dry and fresh aboveground biomass in central Nova Scotia.
- Added
  [`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md)
  for oven-dry and fresh aboveground biomass in Cumberland County, Nova
  Scotia.
- Added
  [`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md)
  for oven-dry and fresh whole-tree biomass in New Brunswick and Nova
  Scotia.
- Added
  [`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md)
  for aboveground biomass of interior Douglas-fir in British Columbia.
- Added
  [`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md)
  for total aboveground biomass of ten boreal tree species in
  west-central Canada.
- Added
  [`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md)
  for aboveground biomass of six boreal tree groups in northern
  Manitoba.
- Added
  [`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md)
  for individual-tree aboveground biomass of small peatland black
  spruce.
- Standardized ecozone inputs across biomass and volume models while
  preserving model-specific fit choices.
- Added
  [`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md)
  for aboveground biomass of boreal shrubs and short-stature trees in
  the Northwest Territories.
- Added
  [`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md)
  for individual-tree aboveground and belowground biomass in
  northwestern Alberta.
- Added
  [`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)
  for climate-adjusted estimates of total aboveground biomass.
- Added
  [`agb_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_model_registry.md)
  and
  [`find_agb_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_agb_models.md)
  to discover AGB fits by coverage, predictors, and weight basis without
  running predictions.
- Harmonized regional AGB factor inputs, height limits and variant
  selection, extrapolation warnings, and total biomass column order.
  Ecozone-aware functions accept two-letter abbreviations for all 15
  ecozones.
- Added
  [`hg_penner2010()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hg_penner2010.md)
  for annual small-tree height increment following FVS-ON coefficients,
  species mappings and numerical guards.
- Marked
  [`vol()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol.md),
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md),
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  and their public registry/discovery helpers as experimental with
  lifecycle documentation badges. Individual model functions and runtime
  behavior are unchanged.
- Added
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
  for conventional non-climate site-index/height-age dispatch with
  explicit input age bases, native SI-definition provenance,
  reproducible model IDs, conservative applicability checks and
  candidate diagnostics. No generic age/SI conversion or
  specialized-family selection is performed.
- Added
  [`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md)
  and
  [`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md)
  for operation-aware SI discovery and scientific metadata inspection,
  including missing inputs, conditional requirements, incompatible
  near-misses and unresolved evidence. Discovery itself does not
  execute/select models or validate row-level eligibility.
- Added
  [`si_huang2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang2026.md),
  the Huang et al. (2026) non-climate and climate-sensitive height-age
  and site-index models for eight Alberta tree species, with explicit
  species-specific climate averages and 1961-1990 normals for the
  climate variant.
- Exposed the four Ontario plantation Sharma SI25 fits in
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
  and model discovery for either total or above-breast-height tree
  height. SI25 is above breast height in both cases; existing engine
  defaults and registry IDs are unchanged
  ([\#83](https://github.com/ptompalski/CanadaForestAllometry/issues/83)).

### Site index metadata corrections

- Simplified SI age categories: Auger-Ward and Prégent models now use
  `total_age` instead of `plantation_age` for both input and reference
  ages. Continue supplying years since planting for these models;
  equations and age values are unchanged, with no nursery-age
  adjustment.
- Clarified the remaining conventional SI age bases and the evidence for
  age conversions, applied the disclosed non-plantation natural-origin
  default, and enforced Lundgren-Dolid automatic-use recommendations
  while preserving native equations and legacy IDs.
- Resolved Sharma-Reid (2018) height/SI datums from Figure 2, enabling
  native above-breast-height BHA50 dispatch and compatible
  natural-origin selection without changing equations.
- Corrected Payandeh (1974) input and site-index reference age bases to
  total age, retaining species-specific SI50/80/100 scales, documenting
  the age-basis assumptions for balsam fir and white spruce and the
  Douglas-fir edition caveat, and keeping the equations unchanged.
- Added operation-aware SI input contracts and internal registry
  consistency checks, including height/SI alternatives, GI support,
  exact ecological keys and conditional subregions, and climate
  requirements/aggregation semantics. Native, variant and plotting
  arguments remain separate; no engine behaviour, model IDs or rankings
  changed.
- Corrected plantation input ages for Auger-Ward/Prégent, the Laflèche
  potential curve’s corrected-age basis, cedar GI’s SI-only capability,
  and required-species flags for Huang (1994) and Batho (2014). The age
  basis for the observed Laflèche curve remains unresolved.
- Added focused scientific definitions, applicability, claim-level
  evidence, GI discrete-age support, and fixed-argument roles to
  [`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md).
  The registry distinguishes site-index reference age bases,
  species-specific Payandeh reference ages, height/SI datums, and
  inherent HI; disputed interpretations remain unresolved.
- Preserved Prégent’s SI50 plot overrides and labelled them as
  plot-only, separate from native SI25 defaults. Updated article
  age/height labels and scientific caveats without changing equations,
  model IDs, rankings or parameter data.

### Documentation and validation

- Documented Honer’s fixed merchantability limits: a 0.3048 m stump, a
  10 cm inside-bark top, and a 9 cm minimum DBH. Removed unused internal
  stump and tip calculations without changing the returned columns.
- Clarified that the 25 Sharma (2021) outside-bark fits remain available
  through
  [`get_volume_params()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_volume_params.md);
  [`vol_sharma2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_sharma2021.md)
  continues to predict inside-bark volumes. Verified all 75 fits against
  the published coefficient tables.
- Corrected the Fortin (2007) merchantable-volume citation and linked
  the Rijal (2012) climate site-index rasters from the model
  documentation.
- Expanded volume regression coverage using published coefficients and
  reference values, and checked a reference tree across 550 species and
  stratum combinations spanning all 12 registry entries.
- Clarified that Sharma (2022) uses metres above breast height and that
  Brisco (2002) only approximately returns the supplied SI at age 50
  ([\#78](https://github.com/ptompalski/CanadaForestAllometry/issues/78),
  [\#79](https://github.com/ptompalski/CanadaForestAllometry/issues/79)).
  Added independent published site-index benchmarks and repaired the
  Nigh (2009) comparison generator
  ([\#81](https://github.com/ptompalski/CanadaForestAllometry/issues/81)).
- Repaired the Auger (2025) benchmark generator, removed test helpers
  that shadowed
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md),
  and added tests for plausible heights and dispatcher warnings
  ([\#96](https://github.com/ptompalski/CanadaForestAllometry/issues/96)).
- Corrected the Eslamdoust (2026) tamarack figure reference and the
  Auger (2016) vignette’s minimum plotted DBH. Clarified how HD engines
  select variants, report coefficient groups, and use species-specific
  stand predictors
  ([\#97](https://github.com/ptompalski/CanadaForestAllometry/issues/97)).
- Corrected the merchantable-volume units in
  [`agb_component_proportions()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_component_proportions.md),
  documented
  [`Ung2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/Ung2009.md)’s
  inverse-age log-linear equation, and noted the current `variant`
  argument name in historical release notes
  ([\#106](https://github.com/ptompalski/CanadaForestAllometry/issues/106)).

### Bug fixes

- Corrected Boudewyn biomass proportions to use Table 7 values only
  outside the input range
  ([\#102](https://github.com/ptompalski/CanadaForestAllometry/issues/102))
  and prevented negative non-merchantable and sapling stemwood biomass
  ([\#100](https://github.com/ptompalski/CanadaForestAllometry/issues/100)).
  [`v2b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/v2b.md)
  and
  [`agb_component_proportions()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_component_proportions.md)
  now recycle scalar inputs, reject incompatible lengths, and return
  typed empty results for compatible zero-length inputs
  ([\#101](https://github.com/ptompalski/CanadaForestAllometry/issues/101)).
- Resolved Boudewyn CANFI aliases that mapped to the same NFI key, using
  the primary code when both fits are available
  ([\#99](https://github.com/ptompalski/CanadaForestAllometry/issues/99)).
  The Boudewyn functions validate numeric predictors, and
  [`vol_total_to_merchantable()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol_total_to_merchantable.md)
  rejects incompatible lengths and preserves empty inputs
  ([\#101](https://github.com/ptompalski/CanadaForestAllometry/issues/101)).
- [`find_agb_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_agb_models.md)
  now accepts registered pool names such as `"Hardwood"`
  ([\#104](https://github.com/ptompalski/CanadaForestAllometry/issues/104)).
  Lambert–Ung validates predictor vectors, accepts missing height and
  empty inputs, and caches coefficient lookups. Penner height increments
  now accept missing species and reject matrix selectors
  ([\#105](https://github.com/ptompalski/CanadaForestAllometry/issues/105)).
- [`Ung2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/Ung2009.md)
  now matches coefficients per stand, accepts compact species codes, and
  validates and recycles input vectors. The unchanged legacy maple fit
  warns because the species identity could not be verified from the
  published tables
  ([\#103](https://github.com/ptompalski/CanadaForestAllometry/issues/103)).
- Preserved BC Coast/Interior eligibility across all rows in
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
  and kept Nigh (2004) outside automatic selection above the juvenile
  age ranges. Direct Nigh calls warn when extrapolating
  ([\#58](https://github.com/ptompalski/CanadaForestAllometry/issues/58),
  [\#61](https://github.com/ptompalski/CanadaForestAllometry/issues/61)).
- Corrected mature-stand Huang (1994) inversion to select the increasing
  site-index branch and stabilized Alemdag (1991) inversion for tall
  trees
  ([\#59](https://github.com/ptompalski/CanadaForestAllometry/issues/59),
  [\#60](https://github.com/ptompalski/CanadaForestAllometry/issues/60)).
- Restored 142 pooled Lafleche (2013) curves and 25 ecological keys,
  repaired the `PINU.BAN` 6f/RE21 coefficients, and reconciled five
  equation labels with the published IQS values. Observed curves with
  unpublished asymptotes are reported as unavailable
  ([\#62](https://github.com/ptompalski/CanadaForestAllometry/issues/62)).
- Corrected Payandeh’s ponderosa pine height coefficient, added the
  Carmean (1989) northern white-cedar curve and age offsets, and kept
  the Atlantic white-cedar curve available only through the direct
  engines
  ([\#63](https://github.com/ptompalski/CanadaForestAllometry/issues/63),
  [\#64](https://github.com/ptompalski/CanadaForestAllometry/issues/64)).
- Prevented automatic use of six interior BC site-index models on the
  Coast or where `bec_zone` does not establish an interior site
  ([\#65](https://github.com/ptompalski/CanadaForestAllometry/issues/65)).
- Required an explicit model ID for the Parresol–Vissage New Hampshire
  proxy and the two mixedwood Sharma models. Restricted Canadian
  Scott–Voorhis coverage without changing its direct engine
  ([\#66](https://github.com/ptompalski/CanadaForestAllometry/issues/66)).
- Preferred eligible species-specific Ontario and interior BC curves
  over MIST and interim Thrower fits. Alberta total-age selection now
  requires a native definition or explicit model ID when both site index
  and height index are eligible
  ([\#67](https://github.com/ptompalski/CanadaForestAllometry/issues/67)).
- Routed Nigh (2009) paper birch to the recommended zonal or general
  curve and enabled base-model fallback for valid unsampled zones in
  Nigh (2002/2004)
  ([\#68](https://github.com/ptompalski/CanadaForestAllometry/issues/68),
  [\#69](https://github.com/ptompalski/CanadaForestAllometry/issues/69)).
- Accepted verified Alberta subregion aliases in Huang (1994) and used
  the provincial fit for species with no regional coefficients
  ([\#70](https://github.com/ptompalski/CanadaForestAllometry/issues/70)).
- Preserved valid
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
  predictions in batches containing `NaN` or recognized model-domain
  failures, and rejected Sharma heights and site indices at or above the
  native McDill–Amateis asymptote
  ([\#71](https://github.com/ptompalski/CanadaForestAllometry/issues/71),
  [\#72](https://github.com/ptompalski/CanadaForestAllometry/issues/72)).
- Enforced model-specific site-index and age domains in Carmean,
  Alemdag, and breast-height growth models
  ([\#73](https://github.com/ptompalski/CanadaForestAllometry/issues/73),
  [\#74](https://github.com/ptompalski/CanadaForestAllometry/issues/74),
  [\#75](https://github.com/ptompalski/CanadaForestAllometry/issues/75)).
  Constrained Nigh (2004) inversion to the increasing branch where the
  juvenile curve turns
  ([\#76](https://github.com/ptompalski/CanadaForestAllometry/issues/76))
  and enabled its documented juvenile Engelmann spruce coverage
  ([\#80](https://github.com/ptompalski/CanadaForestAllometry/issues/80)).
- Separated Scott–Voorhis mathematical limits from the published
  total-age and site-index recommendations, with a warning for
  extrapolation
  ([\#77](https://github.com/ptompalski/CanadaForestAllometry/issues/77)).
- Allowed factors, bare categorical `NA`, and typed empty inventory
  results in
  [`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
  without relaxing the direct model engines’ validation
  ([\#82](https://github.com/ptompalski/CanadaForestAllometry/issues/82)).
- Reported zero predictions and Huang (2009) inversion non-convergence
  as model-domain errors
  ([\#84](https://github.com/ptompalski/CanadaForestAllometry/issues/84)).
  The site-index vignette now uses registry plot settings, including the
  Prégent age-50 plotting overrides and the Nigh–Courtin SI50 variant
  ([\#85](https://github.com/ptompalski/CanadaForestAllometry/issues/85)).
- Corrected site-index calibration and citation notes for the Sharma
  fits, Buckman, Hu–García, and Chen–Klinka. Direct Lundgren–Dolid calls
  now note the published age-20 recommendation for the
  exponential-monomolecular balsam fir curve
  ([\#86](https://github.com/ptompalski/CanadaForestAllometry/issues/86)).
- Restored all 50 missing Nigh (2016) coefficient rows from Tables 9 and
  11: total and merchantable fits for 25 species × BEC zone
  combinations. Zone and region names now ignore case and surrounding
  whitespace.
- Corrected the fitted taper inflection points for Gal & Bella (1994) in
  Saskatchewan and Klos (2007) in Manitoba. Supported Manitoba ecozones
  now use their regional coefficients instead of the provincial
  fallback. The shared Kozak (1988) solver checks the full iteration
  step and warns on non-convergence.
- Corrected the BC Kozak (1994) coefficient transcriptions and restored
  the balsam fir fit for the IDF zone. Log-bias correction is applied
  only where recommended by the source, and stumps taller than 0.3 m no
  longer double-count volume above the cylindrical base.
- Corrected the Ontario Zakrzewski (2013) poplar fits, conifer shape
  equations, and reference height (1.37 m). Trees at or below that
  reference height are rejected before taper calculations.
- Capped Sharma and Nigh merchantable volume at total volume when the
  fitted equations cross. Sharma returns zero merchantable volume at or
  below 7 cm DBH. Corrected Honer’s black spruce merchantable
  coefficient `r1` from `0.9560` to `0.9526` (Table 6).
- [`vol()`](https://ptompalski.github.io/CanadaForestAllometry/reference/vol.md)
  validates dimensions and subregions before selecting models and only
  falls back when a fit is unavailable. It prefers models that estimate
  both volumes, while retaining the merchantable-only Fortin tariff as a
  Québec candidate. Yellow birch (`BETU.ALL`) is no longer treated as a
  birch wildcard. Newfoundland district IDs must be whole numbers rather
  than being silently truncated.
- Tree-volume functions now recycle scalars consistently, reject
  incompatible lengths and invalid dimensions, preserve missing rows,
  and return zero rows for compatible empty inputs. Ung uses its
  DBH-only variant for rows with missing height and returns `vol_total`
  before `vol_merchantable`, like the other engines.
- Ung (2013) total volume includes a fixed cylindrical base and the
  fractional tip and no longer varies by jurisdiction. Merchantable
  bolts must meet the top-diameter limit at the upper end.
- Boudewyn total-to-merchantable conversion clamps only the predictor
  when requested and never returns more than the input total volume.
- Restored Ung (2013) taper lookups for American basswood and BC
  merchantability rules for yellow-cedar. Volume requests for Nunavut
  now report that no default merchantability criteria are available.
- Merchantability lookups validate scalar inputs and recognize BWBS
  (interior-wet), SBPS (interior-dry), and BAFA (high-elevation). BAFA
  still falls back to conservative BC criteria when no high-elevation
  rule is available.
- Volume and merchantability lookups now try parent species before genus
  groups for variety codes. Volume parameter lookups apply jurisdiction
  and subregion filters before species fallback; `subregion = NULL`
  searches all strata and `"ALL"` or `"Province"` selects province-wide
  rows where available.
- Species-code validation rejects internal spaces and punctuation
  instead of turning free text into NFI codes. Translation handles empty
  inputs and ignores missing codes during inference, preserves unrelated
  jurisdiction matches, and recognizes six additional species used by
  published models.
- Flade shrub-volume fits now recycle compatible inputs and report
  unsupported ecozones. Voicu labels stem wood and bark separately. Xing
  and Xu handle compatible empty height and climate inputs,
  respectively, and accept logical missing values for those predictors.
- Renamed
  [`hd_huang2016b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_huang2016b.md)’s
  species-specific stand predictors from `HDOM` and `BA` to
  `HDOM_species` and `BA_species` in both the engine and
  [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md),
  preventing
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  from feeding all-species stand metrics into single-species equations
  ([\#92](https://github.com/ptompalski/CanadaForestAllometry/issues/92)).
- [`find_hd_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_hd_models.md)
  now reports species-specific predictor requirements and filters by
  stand origin and BC region;
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  reports extrapolation against original input rows and suppresses
  warnings from discarded predictions
  ([\#94](https://github.com/ptompalski/CanadaForestAllometry/issues/94),
  [\#95](https://github.com/ptompalski/CanadaForestAllometry/issues/95)).
- Updated
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  selection to respect the Lower Foothills fit, prefer better-supported
  Ontario tamarack and hemlock fits, warn for Temesgen extrapolation
  outside IDF and natural-stand plantation fallbacks, and require a
  direct call for uncalibrated Rijal NLME
  ([\#93](https://github.com/ptompalski/CanadaForestAllometry/issues/93)).
- [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  now validates predictor types, bounds, and region/ecological
  classification codes upfront and only falls back to lower-ranked
  models on typed model-domain errors or missing species-conditional
  optional predictors
  ([\#89](https://github.com/ptompalski/CanadaForestAllometry/issues/89)).
- All `hd_*()` engines and
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  now guard complete rows against `NaN`, non-finite values, non-positive
  asymptotes, and predicted heights below breast height (1.3 m, or 1.37
  m in
  [`hd_rijal2012()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_rijal2012.md))
  ([\#88](https://github.com/ptompalski/CanadaForestAllometry/issues/88)).
- Harmonized `DBH >= 0` across
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  and
  [`hd_auger2025()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_auger2025.md),
  missing-input propagation in
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md),
  and zero-length vector recycling across
  [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md)
  and all `hd_*()` engines
  ([\#90](https://github.com/ptompalski/CanadaForestAllometry/issues/90)).
- Ranked `sharmaparton2007` above `sharma2016_natural` in
  [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md)
  and documented the negative `HDOM` exponent (`delta = -0.0451`) and
  NLIN Figure 4 provenance for natural-stand black spruce in
  [`hd_sharma2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_sharma2016.md)
  ([\#91](https://github.com/ptompalski/CanadaForestAllometry/issues/91)).

## CanadaForestAllometry 0.8.7

### New features

- [`hd()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd.md):
  wrapper that predicts tree height by selecting, per tree, the best
  eligible DBH–height model (by jurisdiction, species, stand origin, BC
  coast/interior and the predictors supplied in `...`), with fallback to
  lower-ranked models; `pick_best = FALSE` returns all candidates.
  Plantation trees fall back to natural-stand models with a warning; in
  BC, `bec_zone` or `bc_region` restricts coastal/interior-only models.
  [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md)
  gains `rank` and `bc_region` columns.

### DBH–height models

- Added
  [`hd_eslamdoust2026b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_eslamdoust2026b.md),
  the Eslamdoust (2026; TR-79) population DBH-height model for Ontario
  white pine plantations.
- Added
  [`hd_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_model_registry.md),
  [`get_hd_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_hd_model_info.md)
  and
  [`find_hd_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_hd_models.md)
  as the discovery interface for the new DBH–height (`hd_*()`) model
  family.
- Added
  [`hd_huang2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_huang2016.md),
  the Huang, Yang & Aitkin (2016; T/609) population DBH–height models
  for major Alberta tree species, provincial or by natural-subregion
  group, replacing the superseded T/600 implementation
  (`hd_huang2013()`).
- Added
  [`hd_sharmaparton2007()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_sharmaparton2007.md),
  the Sharma & Parton (2007) population DBH–height models for eight
  northern Ontario boreal species using dominant height, basal area and
  stems/ha (no source benchmark; validated against Fig. 2).
- Added
  [`hd_sharma2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_sharma2016.md),
  the Sharma (2016) population DBH–height models for jack pine, red
  pine, black spruce and white spruce in Ontario plantations and natural
  stands (per-tree `variant`), using dominant height, basal area and
  stems/ha (no source benchmark; validated against Fig. 4).
- Added
  [`hd_sharmazhang2004()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_sharmazhang2004.md),
  the Sharma & Zhang (2004) DBH–height models for Ontario jack pine and
  black spruce, from DBH only or with basal area and stems/ha (no source
  benchmark).
- Added
  [`hd_eslamdoust2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_eslamdoust2026.md),
  the Eslamdoust et al. (2026) population DBH–height models for eight
  Ontario boreal and Great Lakes–St. Lawrence species (white pine,
  eastern white cedar, sugar maple, yellow birch, beech, tamarack,
  basswood, eastern hemlock): M4 from DBH only, or M5 with dominant
  height, basal area and stems/ha when supplied. The tamarack M5 rate
  coefficient uses a corrected value (0.09793; printed 0.9793). No
  source benchmark; M4 validated against Fig. 3a.
- Added
  [`hd_auger2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_auger2016.md),
  the Auger (2016; NRF 146) population DBH–height models for 27 Québec
  species with basal area and species-specific relative DBH, climate,
  altitude and ecological-classification effects (validated against the
  published worked example and effect sizes, and CFSForestTools for the
  10 species it implements as published).
- Added
  [`hd_fortin2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_fortin2009.md),
  the Fortin et al. (2009; MRF 153) population DBH–height model for 20
  Québec species with basal area, social status, mean annual
  temperature, drainage, ecological region and light disturbance, using
  the full-precision CFSForestTools coefficients (no source benchmark;
  validated against CFSForestTools to 1e-8 m and against Figure 5, whose
  panel (e) disagrees with the published coefficients).
- Added
  [`hd_auger2025()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_auger2025.md),
  the Auger, DeBlois & Lambert (2025; SSS-10) DBH–height models for
  black spruce and jack pine plantations in Québec, from DBH only, plot
  mean DBH, or dominant height and DBH (no source benchmark).
- Added
  [`hd_zhang2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_zhang2002.md),
  the Zhang et al. (2002) Ontario jack pine DBH–height models by
  ecoregion, forest region or province-wide (no source benchmark).
- Added
  [`hd_huang2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_huang2009.md),
  the Huang, Meng & Yang (2009) Alberta black spruce DBH–height models
  from DBH only, or with top height (`HTOP`) and basal area.
- Added
  [`hd_huang1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_huang1994.md),
  the Huang, Titus, Lakusta & Held (1994; T/291) ecologically based
  DBH–height models for major Alberta tree species, provincial or by
  natural-region group, including softwood (`"CONIF"`) and hardwood
  (`"DECID"`) group models (no source benchmark).
- Added
  [`hd_huang2016b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_huang2016b.md),
  the Huang & Yang (2016; T/610) expanded Alberta DBH–height models
  using species-specific basal area and dominant/co-dominant height
  (balsam fir excluded because of a source error).
- Added
  [`hd_temesgen2004()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_temesgen2004.md),
  the Temesgen & von Gadow (2004) DBH–height models for eight interior
  British Columbia species, from DBH only or with basal area in larger
  trees, stems/ha and basal area.
- Added
  [`hd_staudhammerlemay2000()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_staudhammerlemay2000.md),
  the Staudhammer & LeMay (2000) DBH–height models for four coastal
  British Columbia species, from DBH only or with stand density.
- Reimplemented
  [`hd_rijal2012()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_rijal2012.md),
  the Rijal, Weiskittel & Kershaw (2012) DBH–height models for 15
  Acadian Region species using climate site index, crown competition
  factor and basal area in larger trees.
- Added the “DBH–Height Models” article: registry overview, discovery
  helpers, predictor definitions, population-level vs calibrated
  prediction, and model curves.

## CanadaForestAllometry 0.8.6

### Site index updates

- Added
  [`si_huang2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang2009.md)
  for aspen (`POPU.TRE`), black spruce (`PICE.MAR`), lodgepole pine
  (`PINU.CON`), and white spruce (`PICE.GLA`) in Alberta, implementing
  the Huang, Meng & Yang (2009) GYPSY top-height / site-index models
  (total-age based, with breast-height-age site index via `index_age`).

- Added
  [`si_chenklinka2000()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_chenklinka2000.md)
  for subalpine fir (`ABIE.LAS`), Engelmann spruce (`PICE.ENG`), and
  lodgepole pine (`PINU.CON`) in the ESSF zone of British Columbia,
  implementing the conditioned Chapman–Richards height-age (site index)
  model of Chen and Klinka (2000).

- Added
  [`si_brisco2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_brisco2002.md)
  for western larch (`LARI.OCC`) in British Columbia, implementing the
  recommended Chapman–Richards height-age (site index) model of Brisco,
  Klinka and Nigh (2002) (no source benchmark).

- Added
  [`si_alemdag1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_alemdag1991.md)
  for white spruce (`PICE.GLA`), implementing the Alemdag (1991)
  national (Canada-wide) modified Chapman–Richards site-index and
  height-growth model for natural stands (no source benchmark).

- Added
  [`si_nigh1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1998.md)
  and
  [`si_nigh1998_gi()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1998_gi.md)
  for western hemlock (`TSUG.HET`) in the interior of British Columbia,
  implementing the Nigh (1998) log-logistic height-age and
  growth-intercept site-index models.

- Added
  [`si_batho2014()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_batho2014.md)
  for lodgepole pine (`PINU.CON`) in the Sub-Boreal Spruce zone of
  British Columbia, implementing the Batho and García (2014) polymorphic
  Bertalanffy–Richards height-age / site-index model (no source
  benchmark).

- Added
  [`si_nigh2017()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2017.md)
  for lodgepole pine (`PINU.CON`) in British Columbia, implementing the
  Nigh (2017) grounded-GADA (Chapman-Richards) height-age / site-index
  model.

- Added
  [`si_carmean2001()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2001.md)
  for jack pine (`PINU.BAN`) in northern Ontario, implementing the
  Carmean, Niznowski & Hazenberg (2001) constrained polymorphic
  (Newnham) height-age / site-index model.

- Added
  [`si_goelz1992()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_goelz1992.md)
  for jack pine (`PINU.BAN`) in north central Ontario, implementing the
  Goelz & Burk (1992) base-age invariant Chapman–Richards height-age /
  site-index model.

- Added
  [`si_carmean2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2006.md)
  for black spruce (`PICE.MAR`) and trembling aspen (`POPU.TRE`) in
  northwest Ontario, implementing the Carmean, Hazenberg &
  Deschamps (2006) constrained polymorphic height-age / site-index
  model.

- Added
  [`si_nigh2004()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2004.md)
  for lodgepole pine (`PINU.CON`) and interior spruce (`PICE.GLA`) in
  British Columbia, implementing the Nigh (2004) juvenile height-age /
  site-index model, with province-wide and biogeoclimatic-zone parameter
  sets selectable via `bec_zone`.

- Added
  [`si_nigh2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2009.md)
  for paper birch (`BETU.PAP`) in British Columbia, implementing the
  Nigh, Thomas, Yearsley & Wang (2009) log-logistic height-age /
  site-index model, with base, operational, and zonal variants
  selectable via `model` (now `variant`).

- Added
  [`si_goudie1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_goudie1984.md)
  for lodgepole pine (`PINU.CON`) and white spruce (`PICE.GLA`) in
  British Columbia, implementing the Goudie (1984) logistic height-age /
  site-index curves.

- Added
  [`si_cieszewski1993()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_cieszewski1993.md)
  for eleven Saskatchewan timber species, implementing the preliminary
  variable-age height-growth / site-index model of Cieszewski, Bella and
  Yeung (1993).

- Added
  [`si_hugarcia2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_hugarcia2009.md)
  for interior spruce (`PICE.GLA`, `PICE.ENG`) in the Sub-Boreal Spruce
  zone of British Columbia, implementing the polymorphic
  Bertalanffy–Richards model of Hu and García (2009).

- Added
  [`si_nigh1997()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1997.md)
  for Sitka spruce (`PICE.SIT`) in coastal British Columbia,
  implementing the Nigh (1997) logistic height-age / site-index model
  (no source benchmark).

- Added
  [`si_nigh2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2002.md)
  for trembling aspen (`POPU.TRE`) in British Columbia, implementing the
  logistic height-age / site-index model of Nigh, Krestov and Klinka
  (2002), with base and biogeoclimatic-zone-calibrated variants via
  `bec_zone`.

### Years-to-breast-height updates

- Added
  [`ytbh_nigh1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/ytbh_nigh1998.md)
  for western hemlock (`TSUG.HET`) in the interior of British Columbia,
  implementing the Nigh (1998) years-to-breast-height model (invertible
  for site index).
- Added
  [`ytbh_nigh2015()`](https://ptompalski.github.io/CanadaForestAllometry/reference/ytbh_nigh2015.md)
  for Engelmann spruce (`PICE.ENG`) in the ESSF biogeoclimatic zone of
  British Columbia, implementing the Nigh (2015) years-to-breast-height
  model (no source benchmark).

### Internal changes

- Moved the
  [`si_carmeanhahn1981()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmeanhahn1981.md),
  [`si_augerward2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_augerward2021.md),
  [`si_sharma2022()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2022.md),
  [`si_nigh1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1998.md),
  [`si_buckman2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_buckman2006.md),
  and
  [`si_batho2014()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_batho2014.md)
  model coefficients from inline tibbles/constant lists into the
  compiled internal parameter data, for consistency with the rest of the
  site-index family.
- Consolidated the shared Carmean constrained-polymorphic (Newnham)
  height and site-index solver used by
  [`si_carmean2001()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2001.md)
  and
  [`si_carmean2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2006.md)
  into common internal helpers; model outputs are unchanged.

## CanadaForestAllometry 0.8.5

### Bug fixes

- Corrected sugar maple species-code mappings from `ACER.SAC` to
  `ACER.SAH` in Fortin et al. (2007), Scott and Voorhis (1986), and
  Carmean et al. (1989) parameter data.
- Corrected Sharma (2021) sugar maple volume parameter mappings from
  `ACER.SAC` to `ACER.SAH`.
- Added regression tests to ensure sugar maple (`ACER.SAH`) and silver
  maple (`ACER.SAC`) remain distinct in affected model parameter tables.

## CanadaForestAllometry 0.8.4

### Site index updates

- Added Quebec plantation site-index implementations:
  - [`si_pregent2010()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_pregent2010.md)
    for white spruce plantations
  - [`si_pregent2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_pregent2016.md)
    for Norway spruce plantations
  - [`si_augerward2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_augerward2021.md)
    for jack pine and black spruce plantations

### Height-diameter updates

- Added `hd_huang2013()` for fixed/population-average height-diameter
  predictions for major Alberta tree species.
- Added
  [`hd_sharmaparton2007()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_sharmaparton2007.md)
  for fixed height-diameter predictions for eight Ontario boreal tree
  species using DBH and stand covariates.
- Added
  [`hd_rijal2012()`](https://ptompalski.github.io/CanadaForestAllometry/reference/hd_rijal2012.md)
  for fixed height-diameter predictions for 15 Acadian Region tree
  species using DBH, site, and competition covariates.

## CanadaForestAllometry 0.8.3

### Site index updates

- Added site index model implementations used in Ontario for:
  - [`si_parresolvissage1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_parresolvissage1998.md)
    for Parresol & Vissage (1998)
  - [`si_sharmaparton2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2019.md)
    for Sharma & Parton (2019)
  - [`si_buckman2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_buckman2006.md)
    for Buckman et al. (2006)
  - [`si_sharmaparton2018a()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2018a.md)
    for Sharma & Parton (2018a)
  - [`si_sharmareid2018()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmareid2018.md)
    for Sharma and Reid (2018)
  - [`si_sharma2015()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2015.md)
    for Sharma et al. (2015)
  - [`si_sharmaparton2018b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2018b.md)
    for Sharma & Parton (2018b)
  - [`si_sharma2022()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2022.md)
    for Sharma (2022)
  - [`si_carmean1996()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean1996.md)
    for Carmean (1996)
  - [`si_carmean1989()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean1989.md)
    for Carmean et al. (1989)

## CanadaForestAllometry 0.8.2

### New features

- Added
  [`translate_species_code()`](https://ptompalski.github.io/CanadaForestAllometry/reference/translate_species_code.md),
  a species translator for converting among NFI, CANFI, and
  jurisdiction-specific species codes, as well as English and French
  common names and scientific names.
- Added
  [`si_cieszewskibella1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_cieszewskibella1991.md),
  implementing the Cieszewski & Bella (1991) site index model.

## CanadaForestAllometry 0.8.1

### Site index updates

- Added
  [`si_huang1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang1994.md)
  (Huang et al. 1994) for Alberta species with support for:
  - predicting `height` from `si`, and
  - predicting `si` from `height`.
- Added species/subregion parameter handling for Huang 1994 SI
  coefficients in internal data.
- Improved `subregion` matching in
  [`si_huang1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang1994.md):
  - accepts `"All"` (and aliases `"provincial"` / `"province"`),
  - accepts exact grouped subregion strings, and
  - accepts single Alberta subregion codes (e.g., `"ALP"`) by mapping to
    grouped parameter sets.
- Improved error messages to report missing species/subregion
  combinations and allowed subregion groups.
- Added tests for Huang 1994 SI behavior, table validation, input
  checks, and subregion matching edge cases.

## CanadaForestAllometry 0.8.0

### New: Site index models

- Added a suite of site index models under a unified interface:
  - [`si_carmeanhahn1981()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmeanhahn1981.md)
  - [`si_kerbowling1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_kerbowling1991.md)
  - [`si_lundgrendolid1970()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_lundgrendolid1970.md)
  - [`si_nigh2000()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2000.md)
    and
    [`si_nigh2000_gi()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2000_gi.md)
  - [`si_nighcourtin1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nighcourtin1998.md)
  - [`si_payandeh1974()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_payandeh1974.md)
  - [`si_scottvoorhis1986()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_scottvoorhis1986.md)
  - [`si_thrower1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_thrower1994.md)
- Added support helpers used by selected SI models (`ytbh_*`).

### Documentation and website

- Added site index content to package documentation.
- Updated pkgdown reference sections to group SI and related functions.
- Updated README model overview to include site index functionality.

## CanadaForestAllometry 0.7.1

### New: Newfoundland and Labrador volume model (`vol_nl()`)

- Added a new regional volume model for Newfoundland and Labrador based
  on:
  - Ker (1974) — *N-X-122* (province-wide total volume)
  - Warren & Meades (1986) — *N-X-242* (district-level total, gross and
    net volume)
  - Honer (1967) — *N-X-67* (merchantable conversion factors)
- The implementation is based on the original OSM (C#) code (thank you
  Chris Hennigar):
  - District-specific equations are used only for districts 2 and 4–18
  - District 19 is intentionally excluded (unstable behaviour noted in
    original implementation)
  - All other districts (including 1, 3, 20–24) fall back to
    province-wide equations
  - Net merchantable volume (when available) is internally constrained
    to ≥95% of gross volume
- Default behavior:
  - `subregion = "Province"` uses province-wide parameters
  - Output includes `vol_total` and `vol_merchantable`, consistent with
    other volume models
  - Optional `keep_net = TRUE` exposes gross and net merchantable
    components

### Parameter storage refactor

- Model parameters are now stored as internal datasets

## CanadaForestAllometry 0.7.0

- **Renamed package**: *CTAE* is now **CanadaForestAllometry**.
- This is a naming change only
- All existing functions are available under the new package name.

## CanadaForestAllometry 0.6.0

### Boudewyn et al. (2007) volume-to-biomass refactor (`v2b()`)

The Boudewyn et al. (2007) volume-to-biomass implementation has been
fully refactored and standardized under a new high-level wrapper,
[`v2b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/v2b.md).

This refactor preserves the original model structure (Tables 3–7) while
improving correctness, transparency, and vectorization:

- Model components are now modularized and vectorized, making the
  functions safe to use inside
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html)
  workflows.
- Parameter selection is stricter and more explicit, with clear errors
  when parameters are missing or non-unique.
- Volume-based biomass proportion models (Table 6) now explicitly apply
  the proportion bounds (“caps”) reported in Table 7, as described in
  Boudewyn et al. (2007), to prevent unrealistic proportions when
  extrapolating.
- Optional renormalization ensures capped proportions sum to 1.
- Warnings are issued when volumes fall outside the calibration range
  (`x_min` / `x_max`) reported in Table 7.

### Boudewyn et al. (2007) total volume to merchantable volume (`vol_total_to_merchantable()`)

New implementation of the Boudewyn et al. (2007) *total volume →
merchantable volume* conversion based on Appendix 6 (Table 14).

- Fully vectorized and safe for use inside
  [`dplyr::mutate()`](https://dplyr.tidyverse.org/reference/mutate.html) +
  [`tidyr::unnest()`](https://tidyr.tidyverse.org/reference/unnest.html).
- Supports genus-level species matching using NFI species codes.
- Optional controls for:
  - returning the predicted merchantable proportion
    (`include_prop = TRUE`);
  - clamping predicted proportions to \[0, 1\];
  - warning on extrapolation below the calibration minimum (`volmin`);
  - clamping input volume to the calibration domain (`clamp_x = TRUE`).

This function is intended for workflows where total volume is available
but merchantable volume is required, e.g. prior to applying Boudewyn
volume-to-biomass conversions.

Results may represent extrapolations when total volume falls below the
calibration range reported in Boudewyn et al. (2007); warnings are
issued by default in such cases.

##### Important note on numerical differences

Results from
[`v2b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/v2b.md)
may differ from earlier implementations of the Boudewyn models,
particularly for high-volume stands.  
These differences arise because earlier code paths applied the Table 6
proportion equations directly, without enforcing the Table 7 bounds. The
new implementation follows the documented model behavior more closely by
applying these caps.

## CanadaForestAllometry 0.5.2

### Changes

- Refactored the Lambert & Ung aboveground biomass implementation into a
  single unified function,
  [`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md),
  replacing the previous DBH-only and DBH+height variants.
- The refactored function exposes the two Lambert & Ung equation sets
  (DBH-only and DBH + height) via the new `equation_set` argument (now
  `variant`) (`"dbh"`, `"dbh_height"`, or `"auto"`).
- When `equation_set = "auto"` (default), the function automatically
  selects the DBH + height equations when valid height is provided, and
  falls back to the DBH-only equations otherwise.
- The implementation is now fully vectorized across trees and species
  and uses cached coefficient lookup for substantially improved
  performance.

### Breaking changes

- The former DBH-only and DBH+height Lambert & Ung functions have been
  superseded by
  [`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
  and are no longer exported.
- The refactored implementation is vectorized and must be called on full
  vectors of inputs; row-wise usage (e.g., via
  [`dplyr::rowwise()`](https://dplyr.tidyverse.org/reference/rowwise.html))
  is no longer supported and may lead to incorrect results or poor
  performance.
- The equation set used can be included explicitly via
  `keep_model_id = TRUE`, in which case `model_id` is returned as the
  last column.

## CanadaForestAllometry 0.5.1

- Changed package license from GPL to LGPL-3.
- Added Nigh 2016 model for BC `vol_nigh2016`

## CanadaForestAllometry 0.5.0

### Major features

- Added a suite of tree volume models with:
  - consistent handling of species codes, jurisdictions, and subregions,
  - standardized outputs for total and merchantable volume,
  - shared internal helpers for parameter lookup and validation.
- Added a user-friendly model-selection wrapper that can evaluate
  multiple candidate volume models and optionally select the best
  available model, with explicit warnings when fallbacks are used.
- Added jurisdiction-specific merchantability criteria
- Added extensive internal parameter datasets for volume and taper
  models.

### Testing

- Added test coverage for volume-related functions.
- Improved error and warning messages .
