# Scientific fidelity

Where relevant, independently compare the original source with the code and
parameter tables. The extracted model spec is a useful guide, not independent
proof. For coefficient tables, inspect rendered source pages where possible;
text extraction alone can corrupt digits or column alignment.

- Check equations term by term: signs, parentheses, powers, log bases, interactions,
  constants, transformations, inverse equations and piecewise conditions.
- Trace coefficient values and identifiers from the cited source through CSV,
  `data-raw/preprocess_data.R`, `R/sysdata.rda`, lookups and equation evaluation.
  Check signs, precision, scientific notation, column alignment, missing values,
  uniqueness of lookup keys and species/region/variant mappings.
- Confirm units at every boundary: cm vs m, kg vs Mg, m3 vs dm3, fractions vs
  percentages, tree vs stand level, total vs merchantable, dry vs fresh mass.
- Verify predictor definitions, calibration population and geographic/ecological
  applicability. For height-diameter models, check breast-height offset, stand
  predictor definitions, plantation vs natural stands, and conditional vs
  population prediction. For site index, check age basis, base age and inverses.
  For taper/volume, check stump height, top diameter, bark conventions and
  merchantability. For biomass, check component definitions and additivity only
  where required by the source. Check random effects and bias corrections where
  applicable; do not invent corrections not specified in the source.
- Check extrapolation, calibration ranges and how missing or ambiguous inputs
  are handled. Separate documented extrapolation from unintended application.
- Record source citation and page/table/equation for concrete discrepancies.
  If the source is inaccessible or ambiguous, say exactly what cannot be
  verified. Do not certify fidelity or guess missing coefficients.

Distinguish implementation defects from limitations of the published model.
Preserve source behavior even when another formulation appears preferable.
Suggest discussion with the maintainer for intentional scientific changes.
