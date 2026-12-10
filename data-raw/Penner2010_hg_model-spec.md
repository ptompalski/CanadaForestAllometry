# Model spec: hg_penner2010

> Parameters, equations and proposed API approved by the maintainer.
> Maintainer direction: "implement. follow the FVS-ON behaviour".
> The FVS-ON source, not a reconstruction of the report, is authoritative.

## Source and review status

- **Publication:** Penner, M. 2010. Revised FVSOntario small tree model forms.
  Forest Analysis Ltd. Report prepared for the Ontario Ministry of Natural
  Resources, 9 numbered pages. Table 2 corrected March 2025.
- **Supporting document:** Robinson, D.C.E. 2025. Overview of the FVS-ON:
  Ontario variant of Forest Vegetation Simulator. ESSA Technologies Ltd.
  Penner's report is reference 2010a (p. 62); partial implementation is
  noted on p. 59.
- **Local documents:** `sources/Penner small tree 2010 (2025).pdf`;
  `sources/Robinson2025FVS-ONModelDocument.pdf`.
- **Authoritative implementation:** USDAForestService/ForestVegetationSimulator,
  commit `5d725206b9d5e01323080eab7fd2f66f8e6e3de4`.
- **Pinned source directory:**
  <https://github.com/USDAForestService/ForestVegetationSimulator/tree/5d725206b9d5e01323080eab7fd2f66f8e6e3de4/canada/on>.
- **Model source:** `canada/on/onsthg.f`, subroutine `ONSTHG`.
- **Species identities:** `canada/on/blkdat.f`, `JSP`, `PLNJSP`, and the
  numbered species comments. Use these source codes, not similarly named
  Ontario inventory codes or the partly different codes in Robinson's table.
- **Unit conversion constants:** `common/METRIC.F77`.
- **BibTeX key:** `Penner2010`.
- **Model family:** height-increment family, prefix `hg_`.
- **Function:** `hg_penner2010`.
- **Status:** parameters, equations and API approved; implementation follows FVS-ON.

## Implementation boundary

Implement the annual increment returned by `ONSTHG`, in metric units.
This is neither a site-index estimator nor a height-from-DBH equation.

Do not implement the rest of the FVS simulator: projection cycles, calibration
or user multipliers, stochastic adjustments, large-tree blending, competition
modifiers applied by callers, or DBH imputation. Those change the simulator's
final increment but are outside the standalone annual regression.

`ONSTHG` accepts `D` (diameter) but never uses it. Do not invent a DBH effect or
require an unused `DBH` predictor merely to reproduce that argument.

## Approved public API

```text
hg_penner2010(height, si, species, BAL, variant)

variant: "natural" or "plantation"; required, vectorized and recycled
return: tibble with height_increment (m/year)
```

- Follow the existing `hd_sharma2016()` origin-selector convention:
  `variant`, no implicit default to natural origin.
- For the five origin-specific species, select the exact natural or plantation
  FVS identifier. All other mapped species retain their FVS equation under
  either origin; do not apply another species' planting adjustment.
- Accept package NFI codes, including compact spelling normalized by existing
  helpers. Match only explicitly mapped species or source genus groups:
  no automatic genus, hardwood, or conifer fallback for an unknown species.
- Propagate missing values, recycle compatible vector lengths, reject
  incompatible lengths, and return a zero-row tibble for empty compatible
  inputs, following package conventions.
- Validate finite, nonnegative height, site index, and BAL, allowing `NA`.
  The height floor below is retained for zero and small positive heights.
- NFI/model-code scope: the nonblank entries of
  `Penner2010_hg_species_map.csv`. Preserve every raw FVS mapping in the file
  even where no unambiguous package taxon exists; see the review flags.
- No SI/HD/volume registry entry: this is a different response family.
  Do not introduce a new dispatcher or registry for a single model.

## Scope and input definitions

- **Jurisdiction:** Ontario. Some non-native or minor taxa receive surrogate
  equations because FVS contains those taxa, not because Penner fitted them
  independently.
- **Tree-size scope:** the source routine states DBH less than 12 cm.
  Penner's calibration threshold is 10 cm; Robinson describes 8-12 cm
  simulator blending. These do not imply that the standalone regression is
  validated for larger trees.
- **Ranges:** there is no complete source-code table of calibration ranges
  for height, SI, or BAL. Do not fabricate limits from the numerical guards.
- **Age:** not a predictor. Robinson's default red-pine SI is height at total
  age 50 (p. 4); this does not establish a universal age basis for Penner's
  calibration data. The implementation uses the numeric species SI supplied
  to `ONSTHG`, without converting between age bases.

| Argument / symbol | Meaning | Units |
|---|---|---|
| `height` / `HT` | Current total tree height | m in proposed API; ft at Fortran boundary |
| `si` / `SI` | Species site index passed to the source routine | m in proposed API; ft at Fortran boundary |
| `species` / `ISPC` | Target taxon; FVS uses a numeric species identifier | NFI code in proposed API |
| `BAL` | Basal area of trees larger in DBH than the target tree | m2/ha in proposed API; ft2/acre at Fortran boundary |
| `variant` | Origin selecting natural or plantation FVS species identifier | character |
| `HTG` | Annual height increment | m/year in proposed API; ft/year at Fortran boundary |

Penner defines BAL as "the stand basal area of trees larger in Dbh than the
target tree" (printed p. 6). No extra species filter or minimum inventory DBH
is specified. The caller computes BAL from stand BA and the target tree's
basal-area percentile; the standalone function takes BAL directly.

## Exact prediction rules

Source: `onsthg.f`, lines 104-125 at the pinned revision.
For metric inputs, the regression and guards are:

```text
h = max(0.05, height)
eta = b0 + b1 * log(h) + b2 * h + bsi * si + bbal * BAL
eta_bounded = min(max(eta, -5.0), 5.0)
increment = exp(eta_bounded)
height_increment = min(max(increment, 0.0001), ht95)
```

- `log` is the natural logarithm.
- Coefficients already carry their signs. Do not negate the intercept,
  height, SI or BAL coefficients as the printed equation would suggest.
- There is no residual-variance or lognormal bias adjustment.
- Planting is encoded in the selected intercept. Do not add a separate
  planting term after selecting the source parameter row.
- Preserve `0.0001` from executable code, not `0.001` from its adjacent comment.
  The lower log bound already implies increments at least `exp(-5)`, so the
  additional lower growth bound is redundant for finite valid inputs.
- Preserve the upper log bound even though the species growth caps are smaller
  than `exp(5)`.
- FVS uses default single-precision `REAL`; R uses double precision.
  Compare with an explicit numerical tolerance, not bitwise equality.

The original boundary conversions are:

```text
HM   = max(0.05, HT_ft * 0.3048)
SIM  = SI_ft * 0.3048
BALM = BAL_ft2_per_acre * 0.2295643
HTG_ft_per_year = bounded_increment_m_per_year * 3.28084
```

These are from `common/METRIC.F77`, not newly rounded unit conversions.
The R API should operate directly in metric units; tiny differences caused
by FVS input/output conversion round trips belong in benchmark tolerances,
not new biological terms.

## Extracted parameter and mapping files

- **Parameters:** `data-raw/Penner2010_hg_parameters.csv`, all 28 source rows.
- **Mapping:** `data-raw/Penner2010_hg_species_map.csv`, all 72 source identifiers.
- **Internal objects:** `parameters_hg_Penner2010` and
  `penner2010_hg_species_map`, built through `preprocess_data.R` and included
  in `internal_objs`.

Every coefficient's locator is the pinned `onsthg.f` path, its CSV
`equation_id` (the one-based Fortran array index), and the following array:

| CSV column | Source array | Source lines |
|---|---|---|
| `b0` | `B00` | 54-60 |
| `b1` | `B01` | 62-68 |
| `b2` | `B02` | 70-76 |
| `bbal` | `BBAL` | 78-84 |
| `bsi` | `BSI` | 86-92 |
| `ht95` | `B95` | 94-100 |

Mapping locators are `OSPMAP(fvs_species_id)` (`onsthg.f`, lines 44-52),
the corresponding `JSP`/`PLNJSP` entry (`blkdat.f`, lines 104-136), and the
numbered common-name comment (`blkdat.f`, lines 191-262).
Coefficient text, including trailing zeros and signs, is retained exactly.
Source row 20 is preserved although no `OSPMAP` entry selects it.

The authoritative parameters are plain-text Fortran arrays, not a PDF table
transcription. Penner's Table 4 was inspected as a rendered image during
triage to establish the disagreements; it is not substituted for source data.

## Deliberate departures from the printed report

These follow the maintainer's explicit choice of FVS-ON behaviour.

| Item | FVS-ON behaviour to retain |
|---|---|
| Signs | Add the signed stored coefficients in the exponent |
| Plantation effects | Use the separate source intercepts for five species |
| Growth caps | Use `B95`, not the report's `ht95` values |
| Yellow birch | Select individual equation 17, not pooled equation 26 |
| Red oak | Select individual equation 19, not pooled equation 26 |
| Norway spruce | Select plantation white-spruce equation 8 |
| Scots pine | Select natural jack-pine equation 5 |
| Minor species | Use the exact source `OSPMAP` assignment, not a reconstructed tolerance-class lookup |
| Numerical guards | Height floor, exponent clipping and increment bounds from executable source |

For example, the source cap is 0.7315 m/year for red pine (report: 0.3340)
and 0.3340 m/year for black spruce (report: 0.5300).

## Species-review flags

No coefficient digit or numeric FVS mapping is ambiguous. The reviewed
taxonomic handling is:

- **FVS 13, 44 and 49:** the upstream CanadianTreeSpecies table includes
  `GENC.SPP` (unidentified softwood, CANFI 1100, Ontario `OC`) and
  `GENH.SPP` (unidentified hardwood, CANFI 1500/1550, Ontario `OH`).
  Map other softwoods to `GENC.SPP` and both hardwood groups to `GENH.SPP`.
  The table does not distinguish commercial from non-commercial hardwood
  using separate NFI codes, but both source groups select equation 26.
  Deduplicate their shared NFI/origin key, as for the willow mapping.
  Source: <https://github.com/ptompalski/CanadianTreeSpecies/blob/main/data-raw/CanadianTreeSpeciesData.csv>.
- **FVS 38, pignut hickory:** use `CARY.GLA`, explicitly approved by the
  maintainer. The upstream CanadianTreeSpecies CSV also lacks this exact
  species-level entry; do not silently substitute its more specific
  `CARY.GLA.ODO`. This is a documented model-specific code, not a change to
  the package-wide species dictionary.
- **FVS 66, diamond willow:** use `SALI.SPP`, explicitly approved by the
  maintainer. FVS 64 and 66 both select equation 25, so the genus-level
  mapping preserves the same numerical prediction. Deduplicate their shared
  NFI/origin key when compiling internal data.
- **FVS 67, sassafras:** the numbered source comment and Robinson's species
  table say sassafras, but `PLNJSP` contains `SAAL5`, a conflicting botanical
  identifier. Use `SASS.ALB`: the source common name and the upstream
  CanadianTreeSpecies Ontario `SS` crosswalk agree on this identity.
  Retain the conflicting source botanical code in the audit CSV.
- **FVS 35, black oak:** use the source's `QUVE` / Quercus velutina
  (`QUER.VEL`), not the conflicting scientific name in Robinson's table.

Explicit source genus groups `CRAT.SPP`, `MALU.SPP`, `PRUN.SPP` and
`SALI.SPP` do not authorize fallback from an arbitrary member of those
genera.

## Benchmark plan

### Fidelity: execute the pinned Fortran routine

Use the original `ONSTHG` routine as the independent numerical reference,
compiled with `gfortran`; this is available on the development machine.
Only strip the FVS `COMMONS` preprocessing marker and include-file segment
markers, and supply the original `MAXSP = 72` and metric constants.
Do not rewrite the model equation in R to generate its own expected values.

Use `tmp/generate_hg_penner2010_comparison_values.R` and the committed fixture
`tests/testthat/fixtures/hg_penner2010_fvs.csv`. The fixture belongs in the
test suite because `tmp/` is excluded from built packages. Record the pinned revision, compiler
and exact source preparation in the generator. Exercise:

- All 72 raw species mappings, including the five plantation identities,
  surrogate species and the explicitly assigned genus groups.
- Heights at 0, below/at/above 0.05 m, ordinary heights, and large values
  that reach the lower exponent bound.
- Varying SI and BAL, zero-coefficient species, upper species caps,
  plantation contrasts, and the individual yellow-birch/red-oak equations.
- A metric-to-imperial source call followed by metric output conversion.
  Use tolerance 1e-6 m/year for single-precision discrepancies.

The source routine supplies a Tier 1 implementation-fidelity reference.
This does not validate the underlying biological model or resolve its
differences from the publication.

### Cross-model context, not a second fidelity reference

The package has no existing height-increment family to compare directly.
Compare Ontario jack-pine and black-spruce examples with one-year
dominant-height changes derived from `si_sharma2015()`, where domains overlap.
Report absolute/relative differences and explicitly distinguish dominant
site-curve growth from competition-sensitive individual-tree growth.
That function's SI is height above 1.3 m at a specified breast-height age;
do not treat its numeric SI as interchangeable with the FVS input. State both
SI conventions and any matching assumptions with each descriptive comparison.
Do not assert that these distinct responses should agree within a fixed
percentage. Penner's Figure 2 can illustrate curve shape but is not a
numerical authority for the chosen FVS caps.

### R behaviour and coverage (Stage 2)

Add focused tests for the Fortran comparisons, origin and species selection,
zero/small height handling, caps, clipping, zero coefficients, NA propagation,
empty input, recycling, unsupported species, invalid variants and invalid
numeric inputs. Target 100% line coverage of the new function/helpers.

## Verification results

- The parameter CSV's 168 coefficient tokens match the six source arrays
  digit-for-digit. All 72 numeric mappings, FVS codes and botanical codes
  match the pinned source.
- The reproducible generator compiled the unmodified model calculations with
  GNU Fortran 15.2.0 and produced 864 source predictions, including all 72 raw
  source identifiers, all with exposed NFI/model codes.
- Maximum absolute R/Fortran discrepancy across those 864 cases:
  `1.74083870041e-7` m/year; fidelity tolerance: `1e-6` m/year.
- New R model: 100% line coverage. Initial complete test suite (before the
  aggregate-code extension): 5359 passed, no failures or warnings, one
  unrelated existing skip. After the extension, all 39 focused assertions
  passed, including the independent reference grid and group-code checks.
- Initial package build/check (tests run separately): no errors or warnings; four
  existing notes concern hidden/top-level files, older NSE bindings and an
  unrelated documentation line width.
- All pre-existing objects in `sysdata.rda` were unchanged after the initial
  preprocessing rebuild; only the two new objects were added. The subsequent
  group-code extension changes only the new species-map object.

### Descriptive comparison with Ontario site curves

At current total height 5 m, plantation origin and nominal SI = 10, one-year
dominant-height changes from `si_sharma2015()` are 0.2210843 m for jack pine
and 0.2177705 m for black spruce. These correspond to approximately 17.9766
and 17.7488 years breast-height age on those curves, respectively.

| Species | BAL (m2/ha) | FVS individual increment (m/year) | Difference from site-curve increment (m/year) | Relative difference (%) |
|---|---|---|---|---|
| Jack pine | 0 | 0.3557654 | +0.1346811 | +60.92 |
| Jack pine | 20 | 0.1780869 | -0.0429974 | -19.45 |
| Black spruce | 0 | 0.2963076 | +0.0785371 | +36.06 |
| Black spruce | 20 | 0.1616443 | -0.0561262 | -25.77 |

These are not equivalent-SI or equivalent-response comparisons. Sharma's
SI is height above breast height at BHA50; the FVS SI convention is not
established as equivalent. The values illustrate competition sensitivity
and differences between individual-tree and dominant-height growth; they
are not a second fidelity benchmark or evidence of an implementation error.

## Maintainer approvals

- Approved the 28 parameter rows, 72 numeric mappings, prediction rules,
  `hg_` prefix and annual-only API before R implementation.
- Requested `CARY.GLA` for pignut hickory and `SALI.SPP` for diamond willow.
- Following the maintainer's request to recheck broad group codes, the public
  mapping has 65 distinct NFI/model codes, including `GENC.SPP` and `GENH.SPP`.
  These are explicit source-group mappings, not fallbacks for unknown taxa.
