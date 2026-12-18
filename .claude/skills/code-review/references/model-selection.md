# Model selection and integration

Trace relevant public wrappers (`vol()`, `hd()`, etc.) through registry eligibility,
ranking, predictor requirements, parameter lookup and actual model execution.

- Validate registry IDs, engine names, argument mapping, species/region coverage,
  rank and variant choices against actual models and documented policy.
- Check exact species matches, intended genus/group fallbacks (where supported),
  translation from accepted species-code formats, and unknown codes. Do not
  assume that `vol()` and `hd()` have identical fallback policies.
- Test missing predictors, partially available predictors within vectors, regional
  fallback, stand origin, BC coast/interior and failed model candidates where
  relevant. Check that fallback warnings and model IDs accurately report what
  happened and that returned values match the selected direct engine.
- Check that shared predictors have compatible definitions for dispatched models,
  or that incompatibilities are clearly communicated and handled according to
  documented policy. Verify `pick_best` and all-candidate output modes.
- Check API stability, argument names and ordering, tibble columns/types/units,
  vectorization, structured errors and backward compatibility. Distinguish a
  genuine breaking change from an explicitly approved API change.
- Verify data CSV schema, preprocessing integration and compiled data consistency.
  Check that generated objects are reproducible from tracked inputs; never edit
  `R/sysdata.rda` or `man/*.Rd` directly. Rebuild only in an isolated copy if needed.
- Verify documentation, model metadata, references, examples, vignettes and NEWS
  as applicable to the change. Generated docs/NAMESPACE must match roxygen source.
