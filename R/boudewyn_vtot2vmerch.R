# ---- total -> merch (B14) ----------------------------------------------------

total_to_merch_build_keys <- function(species, jurisdiction, ecozone) {
  # species/jurisdiction/ecozone are assumed already recycled to same length
  n <- length(species)

  # Internal invariant: caller recycles all vectors to equal length before this
  # helper is called (see vol_total_to_merchantable()).
  # nocov start
  if (length(jurisdiction) != n || length(ecozone) != n) {
    rlang::abort(
      "Internal error: inputs to total_to_merch_build_keys() must have equal length.",
      class = "ctae_internal_recycling_error"
    )
  }
  # nocov end

  # Internal invariant: ecozone is standardized upstream, so non-NA values are
  # guaranteed to be integer codes in 1..15.
  # nocov start
  if (any(!is.na(ecozone) & !ecozone %in% 1:15)) {
    rlang::abort(
      "Invalid ecozone code detected. Valid ecozone codes are integers 1-15.",
      class = "ctae_invalid_ecozone"
    )
  }
  # nocov end

  juris_id <- standardize_jurisdiction_code(jurisdiction)
  species_nfi <- standardize_species_code(species, keep_all = FALSE)
  sp <- v2b_split_species_nfi(species_nfi)

  tibble::tibble(
    .row_id = seq_len(n),
    juris_id = juris_id,
    ecozone = ecozone,
    species_nfi = species_nfi,
    genus = sp$genus
  )
}


total_to_merch_fetch_params <- function(
  keys,
  params_tbl = parameters_v2b$B14
) {
  join_cols <- c("juris_id", "ecozone", "genus")

  out <- keys |>
    dplyr::left_join(
      params_tbl,
      by = join_cols,
      relationship = "many-to-many"
    ) |>
    dplyr::arrange(.data$.row_id)

  out <- assert_single_match(out, "B14")

  # Use 'a' as marker (must be non-NA if a row exists)
  missing <- out |>
    dplyr::filter(
      is.na(.data$a) | is.na(.data$b) | is.na(.data$c) | is.na(.data$k)
    )
  if (nrow(missing) > 0) {
    miss_rows <- missing |>
      dplyr::select(".row_id", "juris_id", "ecozone", "genus", "species_nfi") |>
      dplyr::distinct()

    rlang::abort(
      paste0(
        "total_to_merch_fetch_params(): no B14 parameters found for some rows.\n",
        paste(
          utils::capture.output(print(utils::head(miss_rows, 10))),
          collapse = "\n"
        )
      ),
      class = "ctae_missing_params_b14"
    )
  }

  out
}

total_to_merch_prop <- function(vol_total, k, a, b, c) {
  vol_total <- as.numeric(vol_total)
  k <- as.numeric(k)
  a <- as.numeric(a)
  b <- as.numeric(b)
  c <- as.numeric(c)

  dplyr::if_else(
    is.na(vol_total) | is.na(k) | is.na(a) | is.na(b) | is.na(c),
    NA_real_,
    k + a * (1 - exp(b * vol_total))^c
  )
}

#' Convert total volume to merchantable volume (Boudewyn et al. 2007; Appendix 6 / Table 14)
#'
#' Uses Boudewyn et al. (2007) Appendix 6 (Table 14) parameters
#' to convert total volume (all live trees) to merchantable volume via a genus-level model.
#'
#' The four vector inputs must have compatible lengths: length-one inputs
#' are recycled, and zero-length inputs are compatible only with lengths
#' zero or one and produce zero rows.
#'
#' @param vol_total Numeric vector. Nonnegative total volume per hectare (all live trees).
#' @param species Character vector. NFI species codes (e.g. \code{"PICE.MAR"}). Only genus is used.
#' @param jurisdiction Character vector. Jurisdiction code (e.g. \code{"AB"}).
#' @param ecozone Ecozone code (1–15, number or string), English or French
#'   name, or two-letter abbreviation (e.g. `"BP"` for Boreal Plains),
#'   matched without regard to case or accents.
#' @param include_props Logical. If TRUE, return the predicted merchantable proportion.
#' @param clamp_prop Logical. If TRUE (default), clamp the reported proportion to
#'   \code{[0, 1]}. Merchantable volume is bounded by zero and the input total
#'   volume regardless.
#' @param warn_outside Logical. If TRUE (default), warn when \code{vol_total < volmin}.
#' @param clamp_x Logical. If TRUE, raise values below a known calibration
#'   minimum (\code{volmin}) only when evaluating the proportion model.
#'   The resulting proportion is applied to the original total volume.
#'   Disabled by default.
#'
#' @return A tibble with one row per input and column \code{vol_merchantable}.
#'   Optionally includes \code{prop_merch} and \code{vol_total_used}.
#'@examples
#' # ---- single stand ----------------------------------------------------------
#' vol_total_to_merchantable(
#'   vol_total = 300,
#'   species = "PICE.MAR",
#'   jurisdiction = "AB",
#'   ecozone = "Taiga Plain"
#' )
#'
#' # ---- return predicted merchantable proportion ------------------------------
#' vol_total_to_merchantable(
#'   vol_total = 300,
#'   species = "PICE.MAR",
#'   jurisdiction = "AB",
#'   ecozone = 4,
#'   include_props = TRUE
#' )
#'
#' # ---- vectorized over volume ------------------------------------------------
#' vol_total_to_merchantable(
#'   vol_total = c(50, 100, 300, 600),
#'   species = "PICE.MAR",
#'   jurisdiction = "AB",
#'   ecozone = 4,
#'   include_props = TRUE
#' )
#'
#' # ---- tidyverse workflow ----------------------------------------------------
#' library(dplyr)
#' library(tidyr)
#'
#' stands <- tibble::tibble(
#'   stand_id = 1:4,
#'   vol_total = c(50, 150, 350, 600),
#'   species = c("PICE.MAR", "PICE.GLA", "ABIE.BAL", "PSEU.MEN"),
#'   jurisdiction = c("AB", "ON", "QC", "BC"),
#'   ecozone = c(6, 6, 8, 13)
#' )
#'
#' stands |>
#'   mutate(
#'     merch = vol_total_to_merchantable(
#'       vol_total = vol_total,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       ecozone = ecozone,
#'       include_props = TRUE
#'     )
#'   ) |>
#'   unnest(merch)
#'
#' # ---- chaining with Boudewyn v2b() ------------------------------------------
#' # Convert total volume -> merchantable volume -> biomass components
#' stands |>
#'   mutate(
#'     merch = vol_total_to_merchantable(
#'       vol_total = vol_total,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       ecozone = ecozone
#'     ),
#'     biomass = v2b(
#'       vol_merchantable = merch$vol_merchantable,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       ecozone = ecozone
#'     )
#'   ) |>
#'   unnest(biomass)
#' @export
vol_total_to_merchantable <- function(
  vol_total,
  species,
  jurisdiction,
  ecozone,
  include_props = FALSE,
  clamp_prop = TRUE,
  warn_outside = TRUE,
  clamp_x = FALSE
) {
  assert_numeric_vec(vol_total, "vol_total", gte = 0, allow_na = TRUE)

  inputs <- recycle_model_inputs(
    vol_total = vol_total,
    species = species,
    jurisdiction = jurisdiction,
    ecozone = ecozone
  )
  vol_total <- as.numeric(inputs$vol_total)
  ecozone <- as.integer(standardize_ecozone(inputs$ecozone))
  keys <- total_to_merch_build_keys(
    inputs$species,
    inputs$jurisdiction,
    ecozone
  )

  p14 <- total_to_merch_fetch_params(keys, params_tbl = parameters_v2b$B14)

  outside <- !is.na(vol_total) &
    !is.na(p14$volmin) &
    vol_total < p14$volmin

  if (isTRUE(warn_outside) && any(outside, na.rm = TRUE)) {
    rlang::warn(
      if (isTRUE(clamp_x)) {
        "Some vol_total values are below the Boudewyn Table 14 calibration minimum. The proportion is evaluated at the minimum."
      } else {
        "Some vol_total values are below the calibration minimum (volmin) for Boudewyn Table 14. Results are extrapolations."
      },
      class = "ctae_b14_extrapolation"
    )
  }

  vol_total_used <- if (isTRUE(clamp_x)) {
    dplyr::if_else(outside, p14$volmin, vol_total)
  } else {
    vol_total
  }

  prop <- total_to_merch_prop(
    vol_total = vol_total_used,
    k = p14$k,
    a = p14$a,
    b = p14$b,
    c = p14$c
  )

  if (isTRUE(clamp_prop)) {
    prop <- pmin(pmax(prop, 0), 1)
  }

  merch <- pmin(pmax(prop * vol_total, 0), vol_total)

  out <- tibble::tibble(vol_merchantable = merch)

  if (isTRUE(include_props)) {
    out <- dplyr::mutate(out, prop_merch = prop)
  }
  if (isTRUE(clamp_x)) {
    out <- dplyr::mutate(out, vol_total_used = vol_total_used)
  }

  out
}
