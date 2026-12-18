#' Canadian national taper volume model (Ung et al. 2013)
#'
#' Uses the national Ung et al. (2013) taper model to estimate total and merchantable
#' volume. The DBH+height variant is used where height is available; other rows
#' use the DBH-only variant.
#'
#' @param DBH Numeric vector of diameter at breast height (cm). Non-missing
#'   values must be finite and positive.
#' @param height Optional numeric vector of total height (m). Non-missing values
#'   must be finite and at least 1.3 m. If `NULL` (default), the DBH-only
#'   variant is used for all rows. At exactly 1.3 m the taper is undefined and
#'   both volumes are returned as zero.
#' @param species Character vector of species codes (e.g., "PICE.GLA").
#' @param jurisdiction Character vector of jurisdiction codes (e.g., "BC", "ON").
#'   Used to select merchantability criteria.
#'
#' @return A tibble with columns `vol_total` and `vol_merchantable` (m^3).
#'
#' @details Total volume includes a cylindrical 0.3 m base and Smalian
#'   sections to the exact tip, independent of local merchantability rules.
#'   Merchantable volume excludes wood below the local stump height and only
#'   includes sections whose upper-end diameter meets the local top limit.
#'
#' @inheritSection vol_honer83 Vector inputs
#'
#' @references
#' Ung, C.H., Guo, X.J., Fortin, M. (2013). Canadian national taper models.
#' Forestry Chronicle 89, 211–224. https://doi.org/10.5558/tfc2013-040
#'
#' @examples
#' # --- DBH-only model (height not provided) ---
#' vol_ung2013(
#'   DBH = c(20, 30, 40),
#'   species = c("PICE.GLA", "ABIE.BAL", "PICE.GLA"),
#'   jurisdiction = "ON"
#' )
#'
#' # --- DBH + height model ---
#' vol_ung2013(
#'   DBH = c(20, 30, 40),
#'   height = c(18, 24, 30),
#'   species = c("PICE.GLA", "ABIE.BAL", "PICE.GLA"),
#'   jurisdiction = "ON"
#' )
#'
#' # --- Vector recycling (common in dplyr pipelines) ---
#' vol_ung2013(
#'   DBH = c(25, 35),
#'   height = 22,
#'   species = "PICE.GLA",
#'   jurisdiction = "QC"
#' )
#'
#' # --- Using inside mutate(): DBH-only fallback ---
#' trees <- tibble::tibble(
#'   DBH = c(22, 30, 18),
#'   species = c("PICE.GLA", "PICE.GLA", "ABIE.BAL")
#' )
#'
#' trees |>
#'   dplyr::mutate(
#'     vol = vol_ung2013(DBH, species = species, jurisdiction = "NB")
#'   ) |>
#' tidyr::unnest(vol)
#'
#' @export
vol_ung2013 <- function(DBH, height = NULL, species, jurisdiction) {
  .volume_predict(
    .vol_ung2013, DBH = DBH, height = if (is.null(height)) NA_real_ else height,
    species = species, jurisdiction = jurisdiction, .optional = "height"
  )
}

.vol_ung2013 <- function(DBH, height, species, jurisdiction) {
  measured <- !is.na(height)
  out <- .volume_output(length(DBH))
  if (any(measured)) {
    out[measured, ] <- vol_national_dbh_ht_engine(
      DBH[measured], height[measured], species[measured], jurisdiction[measured]
    )
  }
  if (any(!measured)) {
    out[!measured, ] <- vol_national_dbh_engine(
      DBH[!measured], species[!measured], jurisdiction[!measured]
    )
  }
  out
}

# internal: standardize + join params + join merch criteria
.ung_prepare_df <- function(DBH, height, species, jurisdiction, model_id) {
  df <- tibble::tibble(
    dbh = DBH,
    Species = standardize_species_code(species),
    jurisdiction = standardize_jurisdiction_code(jurisdiction)
  )
  if (!is.null(height)) {
    df$ht <- height
  }

  # params per species (ensure 1 row per Species to avoid many-to-many surprises)
  params_tbl <- purrr::map_dfr(
    unique(df$Species),
    function(sp) {
      p <- get_volume_params(model_id, species = sp, strict = FALSE)
      p$Species <- rep(sp, nrow(p))
      dplyr::as_tibble(p)
    }
  ) |>
    dplyr::distinct(.data$Species, .keep_all = TRUE)

  df <- dplyr::left_join(df, params_tbl, by = "Species")

  # merch criteria per (jurisdiction, species)
  merch_tbl <- df |>
    dplyr::distinct(.data$jurisdiction, .data$Species) |>
    dplyr::mutate(
      merch = purrr::pmap(
        list(jurisdiction = .data$jurisdiction, species = .data$Species),
        ~ get_merch_criteria(..1, ..2) |>
          dplyr::select("stumpht_m", "topdbh_cm", "mindbh_cm")
      )
    ) |>
    tidyr::unnest("merch")

  dplyr::left_join(df, merch_tbl, by = c("jurisdiction", "Species"))
}


# internal
vol_national_dbh_engine <- function(DBH, species, jurisdiction) {
  df <- .ung_prepare_df(
    DBH = DBH,
    height = NULL,
    species = species,
    jurisdiction = jurisdiction,
    model_id = "national_ung_dbh"
  )

  vol_one <- function(
    dbh_i,
    stumpht_m,
    topdbh_cm,
    mindbh_cm,
    b0,
    b1,
    b2,
    Di1,
    Dij1,
    Di2,
    Dij2,
    Dijk
  ) {
    if (
      anyNA(c(
        dbh_i,
        stumpht_m,
        topdbh_cm,
        mindbh_cm,
        b0,
        b1,
        b2,
        Di1,
        Dij1,
        Di2,
        Dij2,
        Dijk
      ))
    ) {
      # nocov start
      # Defensive branch for incomplete joined rows.
      return(c(vol_total = NA_real_, vol_merch = NA_real_))
      # nocov end
    }
    V1 <- Di1^2 + Dij1^2
    V2 <- Di2^2 + Dij2^2 + Dijk^2

    Hd <- 1.3

    Htot <- b0 * dbh_i^b1
    if (!is.finite(Htot)) {
      cli::cli_abort("Ung DBH-only taper predicted a non-finite tree height.")
    }
    if (Htot <= Hd) {
      return(c(vol_total = 0, vol_merch = 0))
    }

    H <- .ung_section_heights(Htot)

    cee <- (Htot - H) / (Htot - Hd)
    cee[cee < 0] <- 0

    D2 <- dbh_i^2 * cee * (H / Hd)^(2 - b2)
    Der2 <- D2 * (log(H / Hd))^2

    const1 <- -1 *
      dbh_i^2 *
      (log(dbh_i))^2 *
      b0 *
      dbh_i^b1 *
      (b0 * dbh_i^b1 + Hd) /
      (b0 * dbh_i^b1 - Hd)^3

    Der1 <- const1 * (H / Hd)^(2 - b2) * (H - Hd)

    D2C <- D2 + 0.5 * V1 * Der1 + 0.5 * V2 * Der2

    .ung_integrate_profile(H, D2C, Htot, stumpht_m, topdbh_cm, mindbh_cm, dbh_i)
  }

  purrr::pmap_dfr(
    df |>
      dplyr::select(
        "dbh",
        "stumpht_m",
        "topdbh_cm",
        "mindbh_cm",
        "b0",
        "b1",
        "b2",
        "Di1",
        "Dij1",
        "Di2",
        "Dij2",
        "Dijk"
      ),
    ~ {
      v <- vol_one(
        ..1,
        ..2,
        ..3,
        ..4,
        ..5,
        ..6,
        ..7,
        ..8,
        ..9,
        ..10,
        ..11,
        ..12
      )
      tibble::tibble(
        vol_total = v[["vol_total"]],
        vol_merchantable = v[["vol_merch"]]
      )
    }
  )
}


# internal
vol_national_dbh_ht_engine <- function(DBH, height, species, jurisdiction) {
  df <- .ung_prepare_df(
    DBH = DBH,
    height = height,
    species = species,
    jurisdiction = jurisdiction,
    model_id = "national_ung_dbh_ht"
  )

  vol_one <- function(
    dbh_i,
    ht_i,
    stumpht_m,
    topdbh_cm,
    mindbh_cm,
    b2,
    Di2,
    Dij2,
    Dijk
  ) {
    if (
      anyNA(c(
        dbh_i,
        ht_i,
        stumpht_m,
        topdbh_cm,
        mindbh_cm,
        b2,
        Di2,
        Dij2,
        Dijk
      ))
    ) {
      # nocov start
      # Defensive branch for incomplete joined rows.
      return(c(vol_total = NA_real_, vol_merch = NA_real_))
      # nocov end
    }
    Hd <- 1.3
    V2 <- Di2^2 + Dij2^2 + Dijk^2

    Htot <- ht_i
    if (Htot <= Hd) {
      return(c(vol_total = 0, vol_merch = 0))
    }

    Hseq <- .ung_section_heights(Htot)

    cee <- (Htot - Hseq) / (Htot - Hd)
    cee[cee < 0] <- 0

    D2 <- dbh_i^2 * cee * (Hseq / Hd)^(2 - b2)
    Der2 <- D2 * (log(Hseq / Hd))^2
    D2C <- D2 + 0.5 * V2 * Der2

    .ung_integrate_profile(Hseq, D2C, Htot, stumpht_m, topdbh_cm, mindbh_cm, dbh_i)
  }

  purrr::pmap_dfr(
    df |>
      dplyr::select(
        "dbh",
        "ht",
        "stumpht_m",
        "topdbh_cm",
        "mindbh_cm",
        "b2",
        "Di2",
        "Dij2",
        "Dijk"
      ),
    ~ {
      v <- vol_one(..1, ..2, ..3, ..4, ..5, ..6, ..7, ..8, ..9)
      tibble::tibble(
        vol_total = v[["vol_total"]],
        vol_merchantable = v[["vol_merch"]]
      )
    }
  )
}

.ung_section_heights <- function(height) {
  h <- seq(0.3, height, by = 0.1)
  h[h < height]
}

.ung_integrate_profile <- function(h, d2, height, stump, topdbh, mindbh, dbh) {
  # Avoid evaluating the taper at its singular base; the tip has zero area.
  .ctae_vol_from_segments(
    c(0, h, height), c(d2[1L], d2, 0), stump, topdbh, mindbh, dbh
  )
}

.ctae_vol_from_segments <- function(H, D2C, stump, topdbh, mindbh, dbh_i) {
  if (any(!is.finite(D2C))) {
    cli::cli_abort("Ung taper predicted a non-finite stem diameter.")
  }
  D2C <- pmax(D2C, 0)
  H_lo <- H[-length(H)]
  H_hi <- H[-1L]
  len <- H_hi - H_lo
  D2_lo <- D2C[-length(D2C)]
  D2_hi <- D2C[-1L]
  factor <- pi / 80000

  volt <- factor * sum((D2_lo + D2_hi) * len)
  if (!is.finite(volt)) {
    cli::cli_abort("Ung taper predicted a non-finite total volume.")
  }

  volm <- 0
  if (dbh_i >= mindbh) {
    keep <- H_hi > stump & D2_hi >= topdbh^2
    # Interpolate area when the local stump cuts through an integration section.
    clip <- pmax(stump - H_lo[keep], 0)
    d2_clip <- D2_lo[keep] + (D2_hi[keep] - D2_lo[keep]) * (clip / len[keep])
    volm <- factor * sum((d2_clip + D2_hi[keep]) * (len[keep] - clip))
  }

  c(vol_total = volt, vol_merch = volm)
}
