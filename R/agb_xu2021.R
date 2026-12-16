#' Climate-based aboveground biomass from Xu et al. (2021)
#'
#' Predicts total oven-dry aboveground biomass for trembling aspen and
#' tamarack using diameter at breast height and a species-specific site
#' climate predictor. Implements equations 13 and 14 of Xu et al. (2021).
#'
#' @param DBH Numeric stem diameter at breast height (cm), greater than zero.
#' @param species NFI species codes: `POPU.TRE` (trembling aspen) or `LARI.LAR`
#'   (tamarack). Compact codes such as `POPUTRE` are also accepted.
#' @param FFP Numeric site frost-free period (days). Required and nonnegative
#'   for trembling aspen rows; ignored for tamarack rows.
#' @param MAT Numeric site mean annual temperature (degrees Celsius), required
#'   for tamarack rows and ignored for trembling aspen rows.
#'
#' @return A tibble with one column, `agb_total`, giving total oven-dry
#'   aboveground biomass (kg per tree) in input order.
#'
#' @details
#' The model was calibrated using 1961--1990 site normals from ClimateNA 5.1.
#' The observed ranges were 1.5--47.2 cm DBH and 40--122 days FFP for trembling
#' aspen, and 1.9--44.5 cm DBH and -3.8 to 6.6 degrees Celsius MAT for tamarack.
#' Predictions outside these ranges are extrapolated with a warning.
#'
#' Inputs must have a common length or length one (recycled). A zero-length
#' climate vector returns zero rows when the other inputs are scalar or
#' empty. Use `NA` in the climate vector where that predictor is not used.
#' Height is not required, and biomass components are not estimated.
#'
#' @references
#' Xu, K., Jiang, J., and He, F. (2021). Climate-based allometric biomass
#' equations for five major Canadian timber species. Canadian Journal of Forest
#' Research, 51, 1633--1642. \doi{10.1139/cjfr-2020-0485}.
#' @seealso [agb_lambert_ung()] for estimates without climate inputs.
#' @family aboveground biomass models
#' @examples
#' agb_xu2021(20, "POPU.TRE", FFP = 80)
#' agb_xu2021(
#'   DBH = c(20, 30),
#'   species = c("POPU.TRE", "LARI.LAR"),
#'   FFP = c(80, NA),
#'   MAT = c(NA, 2)
#' )
#' @export
agb_xu2021 <- function(DBH, species, FFP = NULL, MAT = NULL) {
  FFP <- FFP %||% NA_real_
  MAT <- MAT %||% NA_real_
  if (is.logical(FFP) && is.null(dim(FFP)) && all(is.na(FFP))) {
    FFP <- as.numeric(FFP)
  }
  if (is.logical(MAT) && is.null(dim(MAT)) && all(is.na(MAT))) {
    MAT <- as.numeric(MAT)
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  assert_numeric_vec(FFP, "FFP", allow_na = TRUE, finite = FALSE)
  assert_numeric_vec(MAT, "MAT", allow_na = TRUE, finite = FALSE)

  species <- standardize_species_code(species)
  params <- .get_internal_data("parameters_Xu2021")
  assert_choice(species, "species", params$nfi_species, multiple = TRUE)

  n <- if (any(lengths(list(DBH, species, FFP, MAT)) == 0L)) 0L
  x <- assert_len_compat(DBH = DBH, species = species, FFP = FFP, MAT = MAT, .n = n)
  if (identical(n, 0L)) {
    return(tibble::tibble(agb_total = numeric()))
  }

  p <- params[match(x$species, params$nfi_species), ]
  use_ffp <- p$climate_predictor == "FFP"
  assert_numeric_vec(x$FFP[use_ffp], "FFP", gte = 0)
  assert_numeric_vec(x$MAT[!use_ffp], "MAT")
  climate <- ifelse(use_ffp, x$FFP, x$MAT)

  agb_total <- (p$a + p$b * climate) * x$DBH^p$d
  if (any(!is.finite(agb_total) | agb_total <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  .agb_warn_out_of_range(
    list(DBH = x$DBH, FFP = ifelse(use_ffp, x$FFP, NA_real_),
         MAT = ifelse(use_ffp, NA_real_, x$MAT)),
    lower = list(DBH = p$dbh_min, FFP = p$climate_min, MAT = p$climate_min),
    upper = list(DBH = p$dbh_max, FFP = p$climate_max, MAT = p$climate_max),
    fn = "agb_xu2021"
  )

  tibble::tibble(agb_total = agb_total)
}
