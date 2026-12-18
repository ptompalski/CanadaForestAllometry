#' Get volume-model parameters from the CanadaForestAllometry registry
#'
#' Retrieves the parameter table for a given volume model using
#' \code{\link{volume_model_registry}} and the parameter objects bundled with the
#' CanadaForestAllometry package (e.g., \code{parameters_NationalTaperModelsDBH}).
#'
#' The function then applies **context filters** (when relevant / available in the
#' parameter table), typically by \code{species}, and for regional models also by
#' \code{jurisdiction} and \code{subregion}.
#'
#' This function does **not** refactor or run any volume engines; it only returns
#' the parameter rows needed for a given model/context.
#' For Sharma (2021) it includes the published outside-bark total-volume
#' coefficients; [vol_sharma2021()] uses only the inside-bark fits.
#'
#' @param model_id A single model id from \code{volume_model_registry()$model_id},
#'   e.g. \code{"national_ung_dbh"} or \code{"regional_NL"}.
#' @param species Species code (e.g., \code{"POPU.TRE"}). Required for all current models.
#'   Within the selected context, lookups try the exact code, then the parent
#'   species for a variety, then the genus group (\code{GENUS.SPP}).
#' @param jurisdiction Province/jurisdiction code (e.g., \code{"BC"}, \code{"AB"}).
#'   Used for regional models when the parameter table includes a \code{Province} column.
#' @param subregion Subregion identifier (BEC zone in BC).
#'   Used for regional models when the parameter table includes a \code{Subregion}
#'   column. Omit it or use \code{NULL} or \code{NA} to search all subregions.
#'   Supply \code{"ALL"} or \code{"Province"} to select only province-wide
#'   rows, if the model has them. This does not substitute a broader regional fit.
#'   For Klos, accepts the same ecozone identifiers as [vol_klos2007()].
#' @param strict Logical. If \code{TRUE}, throw an error when no matching parameters
#'   are found. If \code{FALSE} (default), returns an empty tibble.
#'
#' @return A tibble containing the filtered parameter rows for the requested model.
#'   If no rows match and \code{strict = FALSE}, returns an empty tibble with the
#'   same columns as the underlying parameter table.
#'
#' @examples
#' # National DBH-only (Ung et al.)
#' get_volume_params("national_ung_dbh", species = "POPU.TRE")
#'
#' # Province-wide Newfoundland parameters
#' get_volume_params("regional_NL", species = "ABIE.BAL", subregion = "ALL")
#'
#' # BC Kozak 94 (BEC zone as subregion)
#' get_volume_params("regional_kozak94", species = "PSEU.MEN", subregion = "SBS")
#'
#' @export
get_volume_params <- function(
  model_id,
  species,
  jurisdiction = NA_character_,
  subregion = NULL,
  strict = FALSE
) {
  stopifnot(length(model_id) == 1, is.character(model_id), !is.na(model_id), nzchar(model_id))
  stopifnot(length(species) == 1, is.character(species), !is.na(species), nzchar(species))

  species_std <- standardize_species_code(species)
  candidates <- .species_lookup_candidates(species_std)
  has_jurisdiction <- !is.null(jurisdiction) && !is.na(jurisdiction) &&
    nzchar(trimws(jurisdiction))
  if (!is.null(subregion)) {
    subregion <- trimws(as.character(subregion))
  }
  has_subregion <- !is.null(subregion) && !is.na(subregion) && nzchar(subregion)
  if (has_jurisdiction) {
    jurisdiction <- standardize_jurisdiction_code(jurisdiction)
  }

  reg <- volume_model_registry()
  if (!model_id %in% reg$model_id) {
    cli::cli_abort(
      "Unknown `model_id`: '{model_id}'. Valid values are: {paste(reg$model_id, collapse = ', ')}",
      class = "ctae_unknown_volume_model"
    )
  }

  row <- reg[reg$model_id == model_id, , drop = FALSE]
  params_key <- row$params_key[[1]]

  params <- get_params_tbl(params_key)

  if (!is.data.frame(params)) {
    cli::cli_abort("Parameter object '{params_key}' is not a data.frame/tibble.")
  }

  if (!"Species" %in% names(params)) {
    cli::cli_abort(
      "Parameter object '{params_key}' must contain a `Species` column. Found: {paste(names(params), collapse = ', ')}"
    )
  }

  out <- params
  # Province filter (only if present & provided)
  if ("Province" %in% names(out) && has_jurisdiction) {
    out <- out[out$Province %in% jurisdiction, , drop = FALSE]
  }

  # Subregion filter (only if present & provided)
  if ("Subregion" %in% names(out) && has_subregion) {
    keep <- if (toupper(subregion) %in% c("ALL", "PROVINCE")) {
      toupper(out$Subregion) %in% c("ALL", "PROVINCE")
    } else if (model_id == "regional_klos2007") {
      no_match <- function(cnd) {
        if (isTRUE(strict)) {
          stop(cnd)
        }
        NULL
      }
      sub_key <- tryCatch(
        .ecozone_fit_key(subregion, "Province"),
        ctae_invalid_ecozone = no_match,
        ctae_unknown_ecozone = no_match
      )
      if (is.null(sub_key)) {
        rep(FALSE, nrow(out))
      } else {
        .ecozone_fit_key(out$Subregion, "Province") %in% sub_key
      }
    } else {
      toupper(out$Subregion) %in% toupper(subregion)
    }
    out <- out[keep, , drop = FALSE]
  }

  match_species <- candidates[candidates %in% out$Species]
  if (length(match_species)) {
    return(tibble::as_tibble(out[out$Species %in% match_species[[1]], , drop = FALSE]))
  }

  if (isTRUE(strict)) {
    msg <- paste0(
      "No parameters found for model_id='", model_id, "', species='", species_std, "'",
      if (has_jurisdiction) paste0(", jurisdiction='", jurisdiction, "'"),
      if (has_subregion) paste0(", subregion='", subregion, "'"),
      ". Tried species candidates: ", paste(candidates, collapse = ", "),
      ". (params_key='", params_key, "')"
    )
    cli::cli_abort("{msg}", class = "ctae_missing_volume_params")
  }

  tibble::as_tibble(params[0, , drop = FALSE])
}
