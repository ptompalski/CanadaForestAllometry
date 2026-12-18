#' Carmean et al. (1989) years-to-breast-height model
#'
#' Returns years to breast height (YTBH) for the species retained from
#' Carmean et al. (1989).
#'
#' \strong{Model scope (species coverage):} the Canadian Carmean (1989) species are
#' \code{ACER.SAH, BETU.ALL, FAGU.GRA, FRAX.AME, FRAX.NIG, PRUN.SER,
#' QUER.RUB, TILI.AME, ULMU.AME, THUJ.OCC, TSUG.CAN}. Atlantic white-cedar
#' (\code{CHAM.THY}) remains available for legacy direct calls.
#'
#' For most species, the source provides a fixed years-to-breast-height value
#' in the figure caption. For Atlantic white-cedar (Figure 57) and northern
#' white-cedar (Figure 126), the source instead provides SI in feet and
#' corresponding age offsets. This function interpolates between the tabulated
#' values and uses the nearest endpoint outside the range.
#'
#' @param si Numeric vector. Site index (m, base age 50 years at total age).
#' @param species Character vector of species codes (e.g., `"ACER.SAH"`).
#'
#' @return A tibble with one column:
#' \describe{
#'   \item{ytbh}{Predicted years to breast height (years).}
#' }
#'
#' @references
#' Carmean, W. H., Hahn, J. T., & Jacobs, R. D. (1989). Site index curves for
#' forest tree species in the eastern United States. U.S. Department of
#' Agriculture, Forest Service, Northern Research Station.
#'
#' @examples
#' ytbh_carmean1989(
#'   si = c(18, 20, 22),
#'   species = c("ACER.SAH", "CHAM.THY", "TSUG.CAN")
#' )
#'
#' @export
ytbh_carmean1989 <- function(si, species) {
  n <- max(length(si), length(species))
  if (n == 0L) {
    cli::cli_abort("{.arg si} must have length > 0.")
  }

  recycled <- assert_len_compat(
    si = si,
    species = species,
    .n = n,
    .recycle = TRUE
  )
  si <- recycled$si
  species <- recycled$species

  assert_numeric_vec(si, "si", finite = TRUE, gt = 0, allow_na = FALSE)
  species_std <- standardize_species_code(species)

  pars <- .get_internal_data("parameters_Carmean1989") |>
    dplyr::as_tibble() |>
    dplyr::distinct(.data$Species, .keep_all = TRUE) |>
    dplyr::mutate(.has_species = TRUE) |>
    dplyr::select("Species", "years_to_bh", ".has_species")

  assert_required_cols(pars, c("Species", "years_to_bh"), object = "parameters_Carmean1989")

  out <- dplyr::tibble(
    si = as.numeric(si),
    Species = species_std
  ) |>
    dplyr::left_join(pars, by = "Species")

  missing_species <- is.na(out$.has_species)
  if (any(missing_species)) {
    bad <- unique(out$Species[missing_species])
    cli::cli_abort(
      paste0(
        "No Carmean1989 YTBH parameters found for species: ",
        paste(bad, collapse = ", "),
        "."
      )
    )
  }

  offset_tables <- list(
    CHAM.THY = list(si = seq(20, 80, by = 10), offset = 11:5),
    THUJ.OCC = list(si = seq(20, 60, by = 10), offset = c(20, 15, 15, 10, 10))
  )
  missing_y2bh <- is.na(out$years_to_bh) & !(out$Species %in% names(offset_tables))
  if (any(missing_y2bh)) {
    bad <- unique(out$Species[missing_y2bh])
    cli::cli_abort(
      paste0(
        "No Carmean1989 YTBH value available for species: ",
        paste(bad, collapse = ", "),
        "."
      )
    )
  }

  ytbh <- out$years_to_bh
  for (sp in intersect(names(offset_tables), out$Species)) {
    matched <- out$Species == sp
    tbl <- offset_tables[[sp]]
    ytbh[matched] <- stats::approx(
      tbl$si, tbl$offset, xout = out$si[matched] * 3.28084, rule = 2
    )$y
  }

  # Missing fixed offsets are trapped above and tabulated offsets clamp to
  # the nearest endpoint.
  # nocov start
  if (anyNA(ytbh)) {
    bad <- unique(out$Species[is.na(ytbh)])
    cli::cli_abort(
      paste0(
        "No Carmean1989 YTBH value available for species: ",
        paste(bad, collapse = ", "),
        "."
      )
    )
  }
  # nocov end

  # nocov start
  if (any(!is.finite(ytbh))) {
    cli::cli_abort(c(
      "Non-finite years-to-breast-height prediction generated in {.fn ytbh_carmean1989}.",
      "i" = "Check inputs and species-specific parameters."
    ))
  }
  # nocov end
  if (any(ytbh < 0)) {
    cli::cli_abort(c(
      "Negative years-to-breast-height prediction generated in {.fn ytbh_carmean1989}.",
      "i" = "Check inputs and species-specific parameters."
    ))
  }

  dplyr::tibble(ytbh = ytbh)
}
