#' Aboveground biomass of interior Douglas-fir
#'
#' Predicts individual-tree oven-dry biomass from the four equation sets in
#' sections 3.2–3.5 of Marshall and Wang (1995), fitted to uneven-aged
#' interior Douglas-fir near Williams Lake, British Columbia.
#'
#' @param DBH Numeric vector of outside-bark diameter at breast height (cm).
#'   Values must be positive and finite.
#' @param height Numeric vector of total tree height (m), at least 1.3 m.
#' @param species Character vector or factor of NFI species codes. Only interior
#'   Douglas-fir (`"PSEU.MEN.GLA"`, the default) is supported; compact
#'   `"PSEUMENGLA"` is also accepted.
#' @param crown_width Numeric vector of mean crown width (m), positive and
#'   finite. Required for the `"psp"` variant; otherwise leave `NULL`.
#' @param variant One of `"dbh_height"` (default; section 3.3), `"psp"`
#'   (permanent sample plot predictors; section 3.2), `"additive"` (section
#'   3.4), or `"no_intercept"` (small-tree equations; section 3.5).
#'
#' @return A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_branches`
#'   (living branches), `agb_foliage` (living needles), `agb_stump_wood`,
#'   `agb_stump_bark`, `agb_crown`, and `agb_total` (including the stump),
#'   all in kg of oven-dry biomass per tree.
#'
#' @details
#' Length-one tree inputs are recycled to the common length. The `"additive"`
#' fit sums component estimates for crown and total; the other variants use
#' separate crown and total equations. These are standalone fits: the
#' component-specific switching rules in the report's plot analysis are
#' not applied.
#'
#' Predictions outside the observed ranges (DBH 5.4–53.7 cm, height
#' 5.7–31.1 m, or crown width 1.55–7.95 m for `"psp"`) are extrapolated with
#' a warning. The authors recommend the `"no_intercept"` fit for small
#' trees, but did not sample trees below 5.4 cm DBH. Negative predictions
#' from the published equations are returned unchanged with a warning.
#'
#' @references
#' Marshall, P. L., and Wang, Y. (1995). Above Ground Tree Biomass of
#' Interior Uneven-Aged Douglas-Fir Stands. Working Paper WP-1.5-003.
#' Canada–British Columbia Partnership Agreement on Forest Resource
#' Development (FRDA II).
#' @seealso [agb_lambert_ung()] for national biomass equations.
#' @family aboveground biomass models
#' @examples
#' agb_marshallwang1995(c(20, 35), c(15, 25))
#' agb_marshallwang1995(20, 15, crown_width = 3, variant = "psp")
#' @export
agb_marshallwang1995 <- function(
    DBH,
    height,
    species = "PSEU.MEN.GLA",
    crown_width = NULL,
    variant = c("dbh_height", "psp", "additive", "no_intercept")
) {
  variant <- rlang::arg_match(variant)
  use_crown_width <- variant == "psp"
  if (any(vapply(list(DBH, height, species, crown_width), function(x) {
    !is.null(dim(x))
  }, logical(1)))) {
    cli::cli_abort("Tree inputs must be vectors.")
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  assert_numeric_vec(height, "height", gte = 1.3)
  if (!(is.character(species) || is.factor(species))) {
    cli::cli_abort("{.arg species} must be a character vector or factor.")
  }

  params <- .get_internal_data("parameters_MarshallWang1995")
  params <- params[params$variant == variant, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)

  inputs <- list(DBH = DBH, height = height, species = species)
  if (use_crown_width) {
    assert_numeric_vec(crown_width, "crown_width", gt = 0)
    inputs$crown_width <- crown_width
  } else if (!is.null(crown_width)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg crown_width}.")
  }
  n <- if (any(lengths(inputs) == 0L)) 0L else max(lengths(inputs))
  x <- do.call(assert_len_compat, c(inputs, list(.n = n)))
  rows <- seq_len(n)
  DBH <- x$DBH[rows]
  height <- x$height[rows]
  crown_width <- if (use_crown_width) x$crown_width[rows] else numeric(n)

  terms <- cbind(
    intercept = rep(1, n), dbh = DBH, totht = height,
    avcrnwd = crown_width, dbhsq = DBH^2, pddh = DBH * height,
    pddsqh = DBH^2 * height
  )
  coefficients <- as.matrix(params[paste0("b_", colnames(terms))])
  coefficients[is.na(coefficients)] <- 0
  biomass <- terms %*% t(coefficients)
  colnames(biomass) <- paste0("agb_", params$component)
  if (variant == "additive") {
    agb_crown <- biomass[, "agb_branches"] + biomass[, "agb_foliage"]
    agb_total <- rowSums(biomass)
    biomass <- cbind(biomass, agb_crown = agb_crown, agb_total = agb_total)
  }
  if (any(!is.finite(biomass))) {
    cli::cli_abort("The supplied inputs do not yield finite biomass.")
  }

  values <- list(DBH = DBH, height = height)
  lower <- list(DBH = 5.4, height = 5.7)
  upper <- list(DBH = 53.7, height = 31.1)
  if (use_crown_width) {
    values$crown_width <- crown_width
    lower$crown_width <- 1.55
    upper$crown_width <- 7.95
  }
  .agb_warn_out_of_range(values, lower, upper, fn = "agb_marshallwang1995")
  if (any(biomass < 0)) {
    cli::cli_warn(
      "The Marshall and Wang equations returned negative biomass for some inputs.",
      class = c(
        "CanadaForestAllometry_agb_nonphysical_prediction",
        "CanadaForestAllometry_agb_negative_prediction"
      )
    )
  }

  tibble::as_tibble(biomass)
}
