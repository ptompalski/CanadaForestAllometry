#' Aboveground biomass of trembling aspen in four western Canadian study areas
#'
#' Predicts total dry biomass from the DBH-only or DBH-plus-height equations
#' in Table 2 of Campbell et al. (1985).
#'
#' @param DBH Numeric vector of stem diameter at 1.3 m (cm), positive and finite.
#' @param height Numeric vector of finite total tree height (m), at least 1.3 m.
#'   Required for `"dbh_height"`; leave `NULL` for `"dbh"`.
#' @param species Character vector or factor of NFI species codes. Only trembling aspen
#'   (`"POPU.TRE"`, the default) is supported; compact `"POPUTRE"` is accepted.
#' @param study_area Character vector selecting the local fits:
#'   `"fort_mcmurray"`, `"yukon"` (near Dawson City), `"carbondale_river"`,
#'   or `"drywood_creek"`. The other three areas are in Alberta.
#' @param variant One of `"dbh"` (Table 2 set 1) or `"dbh_height"` (Table 2
#'   set 2). Defaults to `"dbh"` when `height` is `NULL` and to
#'   `"dbh_height"` otherwise.
#' @param bias_correct Scalar logical. The default (`TRUE`) estimates mean
#'   biomass by multiplying the back-transformed prediction by `exp(SEE^2 / 2)`,
#'   assuming normal errors with constant variance on the log scale. `SEE` is
#'   the fit's log-scale standard error of estimate. Use `FALSE` to directly
#'   exponentiate the fitted equation, which estimates the median under those
#'   assumptions.
#'
#' @return A tibble with `agb_total`, in kg of dry biomass per tree, excluding
#'   the 15 cm stump left at harvest.
#'
#' @details
#' Length-one tree inputs are recycled to the common length. These are local
#' fits, not province- or territory-wide equations. The paper does not tabulate
#' calibration limits for individual fits, so the function does not warn
#' about extrapolation. The authors cite log-bias correction for their
#' prediction comparisons but do not identify which Table 2 predictions
#' received it.
#'
#' @references
#' Campbell, J. S., Lieffers, V. J., and Pielou, E. C. (1985).
#' Regression equations for estimating single tree biomass of trembling aspen:
#' Assessing their applicability to more than one population.
#' Forest Ecology and Management, 11, 283–295.
#'
#' @seealso [agb_casehall2008()], [agb_lambert_ung()]
#' @family aboveground biomass models
#' @examples
#' agb_campbell1985(c(15, 20), study_area = "yukon")
#' agb_campbell1985(20, 15, study_area = "drywood_creek", variant = "dbh_height")
#' @export
agb_campbell1985 <- function(
    DBH,
    height = NULL,
    species = "POPU.TRE",
    study_area,
    variant = if (is.null(height)) "dbh" else "dbh_height",
    bias_correct = TRUE
) {
  variant <- rlang::arg_match(variant, c("dbh", "dbh_height"))
  use_height <- variant == "dbh_height"
  inputs <- list(DBH = DBH, species = species, study_area = study_area)
  if (any(vapply(c(inputs, list(height)), function(x) {
    !is.null(dim(x))
  }, logical(1)))) {
    cli::cli_abort("Tree inputs must be vectors.")
  }
  if (!rlang::is_bool(bias_correct) || !is.null(dim(bias_correct))) {
    cli::cli_abort("{.arg bias_correct} must be a single non-missing logical value.")
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  if (!(is.character(species) || is.factor(species))) {
    cli::cli_abort("{.arg species} must be a character vector or factor.")
  }
  if (use_height) {
    assert_numeric_vec(height, "height", gte = 1.3)
    inputs$height <- height
  } else if (!is.null(height)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg height}.")
  }

  params <- .get_internal_data("parameters_Campbell1985")
  params <- params[params$variant == variant, ]
  inputs$species <- standardize_species_code(species)
  assert_choice(inputs$species, "species", unique(params$nfi_species), multiple = TRUE)
  assert_choice(study_area, "study_area", params$study_area, multiple = TRUE)

  lens <- lengths(inputs)
  n <- if (any(lens == 0L)) 0L else max(lens)
  x <- do.call(assert_len_compat, c(inputs, list(.n = n)))
  rows <- seq_len(n)
  p <- params[match(x$study_area[rows], params$study_area), ]

  log_predictor <- log(x$DBH[rows])
  if (use_height) {
    log_predictor <- 2 * log_predictor + log(x$height[rows])
  }
  log_agb <- p$b0 + p$b1 * log_predictor
  if (bias_correct) {
    log_agb <- log_agb + p$see^2 / 2
  }
  agb_total <- exp(log_agb)
  if (any(!is.finite(agb_total) | agb_total <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  tibble::tibble(agb_total = agb_total)
}
