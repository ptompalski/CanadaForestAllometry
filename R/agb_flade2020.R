#' Aboveground biomass of boreal shrubs and short-stature trees
#'
#' Predicts total oven-dry aboveground biomass per plant using the Flade et
#' al. (2020) equations for the Northwest Territories.
#'
#' @param measurement Positive, finite numeric vector of measurements in the
#'   units given for `predictor`.
#' @param species Optional character vector or factor selecting a taxon or
#'   species pool.
#'   For shrubs: `ALNU.SPP`, `BETU.SPP`, `SALI.SPP`, `"Dasiphora fruticosa"`, or
#'   `"Shepherdia canadensis"`. For trees: `BETU.PAP`, `PICE.GLA`, `PICE.MAR`,
#'   `POPU.BAL`, `POPU.TRE`, `PICE.SPP` (pooled white and black spruce), or
#'   `"hardwood"` (pooled paper birch and the two poplars). Compact NFI codes
#'   are accepted. `NULL` selects the multispecies fit for `plant_group`,
#'   unless `ecozone` selects a regional shrub pool. Species not covered by a
#'   fit are not automatically assigned to another taxon or pool.
#' @param plant_group One of `"shrub"`, `"tree"`, or `"combined"` for the
#'   general shrub-and-tree fit. The combined fit does not accept `species`.
#' @param ecozone Optional vector selecting regional shrub-volume fits:
#'   Taiga Plains (4) or Taiga Shield (5). Accepts codes (numbers or
#'   strings), English or French names, or `"TP"` and `"TS"`, respectively.
#'   Must not be supplied with `species`.
#' @param predictor Scalar character selecting the measurement. Defaults to
#'   `"shrub_volume"` for shrubs, `"area_at_0_3m"` for trees, and
#'   `"cross_sectional_area"` for the combined fit.
#'   \describe{
#'     \item{`"shrub_volume"`}{Shrub volume in m³: maximum height times
#'       line-intercept cover times width, all in metres. Not stem volume.}
#'     \item{`"area_at_0_3m"`}{Tree stem cross-sectional area in cm² at 0.30 m
#'       along the stem from the average ground surface. Use `pi * (d / 2)^2`
#'       with stem diameter `d` in cm at that position, not DBH.}
#'     \item{`"cross_sectional_area"`}{For the combined fit, use summed shrub
#'       stem basal cross-sectional area or tree area at 0.30 m, in cm².}
#'     \item{`"max_basal_diameter"`}{Basal diameter in cm of the thickest
#'       shrub stem. Pooled shrub NLS fit only.}
#'     \item{`"basal_area"`}{Sum of cross-sectional areas of all stems at the
#'       base of one shrub, in cm². Pooled shrub NLS fit only.}
#'     \item{`"diameter_at_0_3m"`}{Tree stem diameter in cm at 0.30 m along
#'       the stem, not DBH. Pooled tree NLS fit only.}
#'     \item{`"stem_length"`}{Stem length in m: longest stem for shrubs and stem
#'       length for trees. Pooled NLS fits only.}
#'   }
#' @param variant One of `"llrc"` (default; log-linear fit with bias
#'   correction) or `"nls"` (nonlinear least squares).
#'
#' @return A tibble with `agb_total`, total oven-dry aboveground biomass in kg
#'   per plant. Measurements and species or ecozone selections must have a
#'   common length or length one (recycled).
#'
#' @details
#' Shrub fits were calibrated in the Taiga Plains and Taiga Shield. The tree
#' sample came from near Fort Liard in the Taiga Plains and was limited to
#' short-stature trees (sampling height at most 4.5 m). The combined fit
#' estimates one plant at a time, not total biomass for a plot. For use
#' outside the sampled sites the authors recommend the corrected log-linear
#' fits, where published. The alternative predictors have pooled NLS
#' coefficients only here; the paper does not tabulate their LLRC correction
#' factors.
#'
#' @references
#' Flade, L., Hopkinson, C., and Chasmer, L. (2020). Allometric equations for
#' shrub and short-stature tree aboveground biomass within boreal ecosystems
#' of northwestern Canada. Forests, 11(11), 1207. \doi{10.3390/f11111207}.
#'
#' @seealso [agb_voicu2026()] for small black spruce on treed peatlands.
#' @family aboveground biomass models
#' @examples
#' agb_flade2020(0.7, "SALI.SPP", plant_group = "shrub")
#' agb_flade2020(pi * (c(2, 3) / 2)^2, "PICE.MAR", plant_group = "tree")
#' agb_flade2020(c(3, 5), plant_group = "combined", variant = "nls")
#' @export
agb_flade2020 <- function(
  measurement,
  species = NULL,
  plant_group,
  ecozone = NULL,
  predictor = NULL,
  variant = c("llrc", "nls")
) {
  plant_group <- rlang::arg_match(plant_group, c("shrub", "tree", "combined"))
  variant <- rlang::arg_match(variant)
  assert_numeric_vec(measurement, "measurement", gt = 0)

  p <- .get_internal_data("parameters_Flade2020")
  p <- p[p$plant_group == plant_group, ]
  predictor <- predictor %||%
    switch(
      plant_group,
      shrub = "shrub_volume",
      tree = "area_at_0_3m",
      combined = "cross_sectional_area"
    )
  predictor <- rlang::arg_match(predictor, unique(p$predictor))
  p <- p[p$predictor == predictor & p$fit == toupper(variant), ]
  if (!nrow(p)) {
    cli::cli_abort(
      "{.arg predictor} {.val {predictor}} is available only with {.code variant = \"nls\"}."
    )
  }

  source_group <- tolower(p$source_group)
  pooled <- .flade_is_pooled(source_group)
  if (!is.null(ecozone)) {
    if (!is.null(species)) {
      cli::cli_abort(
        "Supply either {.arg species} or {.arg ecozone}, not both."
      )
    }
    if (plant_group != "shrub" || predictor != "shrub_volume") {
      cli::cli_abort("{.arg ecozone} is only supported for shrub volume fits.")
    }
    regional <- which(!is.na(p$ecozone))
    idx <- match(standardize_ecozone(ecozone), standardize_ecozone(p$ecozone[regional]))
    if (anyNA(idx)) {
      bad <- unique(ecozone[is.na(idx)])
      cli::cli_abort("No regional shrub-volume fit for {.arg ecozone} {.val {bad}}.")
    }
    row <- regional[idx]
  } else if (is.null(species)) {
    row <- which(pooled)
  } else {
    if (all(pooled)) {
      cli::cli_abort(
        "This predictor and plant group use a pooled fit; omit {.arg species}."
      )
    }
    if (!(is.character(species) || is.factor(species)) || !is.null(dim(species))) {
      cli::cli_abort("{.arg species} must be a character vector or factor.")
    }
    named <- !pooled & is.na(p$nfi_species) & is.na(p$ecozone)
    keys <- ifelse(named, source_group, p$nfi_species)
    species <- tolower(trimws(as.character(species)))
    nfi <- !species %in% keys[named]
    species[nfi] <- standardize_species_code(species[nfi])
    assert_choice(species, "species", keys[!is.na(keys)], multiple = TRUE)
    row <- match(species, keys)
  }

  empty <- !length(measurement) || !length(row)
  selector <- if (is.null(ecozone)) "species" else "ecozone"
  inputs <- list(measurement = measurement)
  inputs[[selector]] <- row
  x <- do.call(assert_len_compat, c(inputs, list(.n = if (empty) 0L)))
  if (empty) {
    return(tibble::tibble(agb_total = numeric()))
  }
  p <- p[x[[selector]], ]
  biomass <- p$beta * x$measurement^p$alpha
  if (variant == "llrc") {
    biomass <- biomass * p$cf
  }
  biomass <- biomass / 1000
  if (any(!is.finite(biomass) | biomass <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  tibble::tibble(agb_total = biomass)
}

.flade_is_pooled <- function(source_group) {
  gsub("-", "", tolower(source_group), fixed = TRUE) %in%
    c("multispecies shrubs", "multispecies trees", "general shrubs and trees")
}
