#' Tree biomass from Xing et al. (2019)
#'
#' Predicts oven-dry biomass for mature upland trees in the Lower Boreal
#' Highlands of northwestern Alberta using DBH alone or with total height.
#'
#' @param DBH Numeric stem diameter at breast height (cm), greater than zero.
#' @param height Optional numeric total tree height (m), at least 1.3 m
#'   when supplied. Rows with missing height use the DBH-only equation.
#' @param species NFI species codes: `PICE.GLA` (white spruce), `POPU.TRE`
#'   (trembling aspen), or `POPU.BAL` (balsam poplar). Compact codes are
#'   accepted. Balsam poplar is supported only by `variant = "separate"`.
#' @param variant One of `"separate"` (default; main Tables 1–2),
#'   `"additive_aboveground"` (Supplement B, Tables S2.1–S2.2), or
#'   `"additive_total"` (Supplement B, Tables S2.3–S2.4).
#'
#' @return A tibble with `agb_stem`, `agb_branches`, `agb_foliage`,
#'   `agb_total`, `belowground_biomass`, and `total_biomass` in kg per tree.
#'   `agb_total` sums the three aboveground components. `total_biomass` adds
#'   belowground biomass (stump and roots as sampled by the authors). The
#'   last two columns are `NA` for `"additive_aboveground"`.
#'
#' @details
#' Inputs must have a common length or length one (recycled). A zero-length
#' height vector returns zero rows when the other inputs are scalar or empty.
#' Each component is back-transformed without a log-bias correction, as in the
#' source.
#' The calibration samples occupied DBH classes spanning 10–40 cm for white
#' spruce, 15–40 cm for trembling aspen, and 20–45 cm for balsam poplar.
#' These are class bounds, not exact observed limits. Roots were sampled
#' within 1 m of the stem pith.
#'
#' @references
#' Xing, D., Bergeron, J. A. C., Solarik, K. A., Tomm, B., Macdonald, S. E.,
#' Spence, J. R., and He, F. (2019). Challenges in estimating forest biomass:
#' use of allometric equations for three boreal tree species. Canadian
#' Journal of Forest Research, 49(12), 1613–1622. \doi{10.1139/cjfr-2019-0258}.
#' @seealso [agb_lambert_ung()] for national aboveground biomass equations.
#' @family aboveground biomass models
#' @examples
#' agb_xing2019(
#'   DBH = c(25, 30),
#'   height = c(22, NA),
#'   species = c("PICE.GLA", "POPU.BAL")
#' )
#' agb_xing2019(25, 24, "POPU.TRE", variant = "additive_total")
#' @export
agb_xing2019 <- function(
    DBH,
    height = NULL,
    species,
    variant = c("separate", "additive_aboveground", "additive_total")
) {
  variant <- rlang::arg_match(variant)
  height <- height %||% NA_real_
  if (is.logical(height) && is.null(dim(height)) && all(is.na(height))) {
    height <- as.numeric(height)
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  assert_numeric_vec(height, "height", gte = 1.3, allow_na = TRUE)

  params <- .get_internal_data("parameters_Xing2019")
  params <- params[params$fit == variant, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)

  empty <- any(lengths(list(DBH, height, species)) == 0L)
  x <- assert_len_compat(DBH = DBH, height = height, species = species, .n = if (empty) 0L)
  if (empty) {
    x <- lapply(x, utils::head, n = 0L)
  }

  use_height <- !is.na(x$height)
  predictor_form <- ifelse(use_height, "dbh_height", "dbh")
  input_key <- paste(x$species, predictor_form)
  log_dbh <- log(x$DBH)
  log_height <- log(x$height)

  predict_component <- function(component) {
    p <- params[params$component == component, ]
    p <- p[match(input_key, paste(p$nfi_species, p$predictors)), ]
    height_term <- ifelse(use_height, p$c * log_height, 0)
    exp(p$log_a + p$b * log_dbh + height_term)
  }

  stem <- predict_component("stem")
  branches <- predict_component("branch")
  foliage <- predict_component("foliage")
  agb <- stem + branches + foliage
  has_belowground <- variant != "additive_aboveground"
  belowground <- if (has_belowground) {
    predict_component("belowground")
  } else {
    rep(NA_real_, length(agb))
  }
  total <- agb + belowground
  biomass <- c(stem, branches, foliage, agb, if (has_belowground) c(belowground, total))
  if (any(!is.finite(biomass) | biomass <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  tibble::tibble(
    agb_stem = stem,
    agb_branches = branches,
    agb_foliage = foliage,
    agb_total = agb,
    belowground_biomass = belowground,
    total_biomass = total
  )
}
