#' Calculate tree total and merchantable volume using Nigh (2016) equations (BC)
#'
#' Implementation of the British Columbia volume equations developed by Nigh (2016).
#' The model calculates total stem volume and merchantable stem volume as a function of diameter at
#' breast height (DBH) and total tree height.
#'
#' Parameters are stratified either by region (\code{"Coast"}, \code{"Interior"})
#' or by BEC zone (e.g., \code{"CWH"}, \code{"ICH"}, \code{"BWBS"}), depending on
#' which parameter row is requested via \code{bec_zone}.
#'
#' Model form (Nigh 2016):
#' \deqn{V = \exp(b_0) \cdot DBH^{b_1} \cdot H^{b_2}}
#' where \eqn{V} is volume (m\eqn{^3}), \eqn{DBH} is in cm, and \eqn{H} is in m.
#'
#' Merchantable volume in Nigh (2016) is defined as total volume minus stump
#' (0.3 m) and top volume above a 4 cm inside-bark diameter threshold (fixed
#' definition in the original report). If the two fitted equations cross,
#' the merchantable estimate is capped at total volume.
#'
#' @param DBH Numeric vector of diameter at breast height (cm).
#' @param height Numeric vector of total tree height (m).
#' @param species Character vector of species codes
#' @param bec_zone Character scalar or vector defining the spatial stratum for
#'   the coefficients. Can be \code{"Coast"} / \code{"Interior"} or a BEC zone code
#'   (e.g., \code{"CWH"}, \code{"ICH"}, \code{"BWBS"}). Must have length 1 or the
#'   same length as \code{DBH}. Case and surrounding whitespace are ignored.
#'
#' @details
#' Nigh (2016) function parameters are available for the following species and
#' \code{bec_zone} combinations. When no BEC fit exists, supply \code{"Coast"}
#' or \code{"Interior"} explicitly if the appropriate regional fit is available;
#' the function does not choose a region automatically.
#'
#' \tabular{ll}{
#' Species \tab Supported \code{bec_zone} values\cr
#' \code{ABIE.LAS} \tab AT, BWBS, ESSF, ICH, IDF, Interior, MS, SBS, SWB\cr
#' \code{ABIE.SPP} \tab Coast, CWH, MH\cr
#' \code{ACER.MAC} \tab Coast, CWH\cr
#' \code{ALNU.RUB} \tab Coast, CWH\cr
#' \code{BETU.PAP} \tab BWBS, ICH, IDF, Interior, SBS\cr
#' \code{CHAM.NOO} \tab Coast, CWH\cr
#' \code{LARI.SPP} \tab BWBS, ESSF, ICH, IDF, Interior, MS\cr
#' \code{PICE.SIT} \tab Coast, CWH\cr
#' \code{PICE.SPP} \tab BWBS, ESSF, ICH, IDF, Interior, MS, SBPS, SBS, SWB\cr
#' \code{PINU.ALB} \tab ESSF, Interior\cr
#' \code{PINU.CON} \tab BWBS, Coast, CWH, ESSF, ICH, IDF, Interior, MS, SBPS, SBS, SWB\cr
#' \code{PINU.MON} \tab Coast, CWH, ICH, IDF, Interior\cr
#' \code{PINU.PON} \tab ICH, IDF, Interior, PP\cr
#' \code{POPU.TRE} \tab BWBS, ICH, IDF, Interior, SBS\cr
#' \code{POPU.TRI} \tab BWBS, Coast, CWH, ICH, IDF, Interior, SBS\cr
#' \code{PSEU.MEN} \tab CDF, Coast, CWH, ESSF, ICH, IDF, Interior, MS, PP, SBS\cr
#' \code{THUJ.PLI} \tab Coast, CWH, ESSF, ICH, IDF, Interior, MS\cr
#' \code{TSUG.HET} \tab Coast, CWH, ESSF, ICH, IDF, Interior, MH, SBS\cr
#' }
#'
#' @return A tibble with volumes (m\eqn{^3}):
#' \describe{
#'   \item{vol_total}{Numeric. Total stem volume (m\eqn{^3}), under bark.}
#'   \item{vol_merchantable}{Numeric. Merchantable stem volume (m\eqn{^3}), under bark.}
#' }
#'
#' @source
#' Nigh, G.D. (2016). \emph{Total and merchantable volume equations for common tree
#' species in British Columbia: by region and biogeoclimatic zone}. Province of
#' British Columbia, Technical Report 106.
#'
#'
#' @examples
#' # Single tree, region coefficients
#' vol_nigh2016(
#'   DBH = 35,
#'   height = 25,
#'   species = "POPU.TRI",
#'   bec_zone = "Interior"
#' )
#'
#' # Multiple trees, vectorized (mixed zones allowed)
#' vol_nigh2016(
#'   DBH = c(22, 30, 45),
#'   height = c(18, 24, 33),
#'   species = c("PSEU.MEN", "THUJ.PLI", "POPU.TRI"),
#'   bec_zone = c("Coast", "ICH", "Interior")
#' )
#'
#' @inheritSection vol_honer83 Vector inputs
#' @export
vol_nigh2016 <- function(DBH, height, species, bec_zone) {
  if (missing(bec_zone)) {
    rlang::abort(
      "bec_zone is required for vol_nigh2016() (e.g., 'Coast', 'Interior', or a BEC zone)."
    )
  }
  .volume_predict(
    .vol_nigh2016, DBH = DBH, height = height, species = species, bec_zone = bec_zone
  )
}

.vol_nigh2016 <- function(DBH, height, species, bec_zone, .rows) {
  n <- length(DBH)

  bec_zone <- toupper(trimws(bec_zone))
  bec_zone[bec_zone %in% "COAST"] <- "Coast"
  bec_zone[bec_zone %in% "INTERIOR"] <- "Interior"

  species_std <- standardize_species_code(species)

  # ---- internal: structured abort with context ----
  abort_i <- function(i, msg, class = NULL) {
    rlang::abort(paste0(
      "vol_nigh2016() failed for row ",
      .rows[i],
      " (species=",
      species_std[i],
      ", bec_zone=",
      bec_zone[i],
      ", DBH_cm=",
      DBH[i],
      ", ht_m=",
      height[i],
      "): ",
      msg
    ), class = class)
  }

  # ---- outputs ----
  vol_total <- numeric(n)
  vol_merch <- numeric(n)

  # ---- cache params once per (species, bec_zone) ----
  key_tbl <- dplyr::tibble(
    .species_key = species_std,
    .subregion_key = bec_zone
  ) |>
    dplyr::distinct()

  params_tbl <- purrr::pmap_dfr(
    list(key_tbl$.species_key, key_tbl$.subregion_key),
    function(sp, subr) {
      get_volume_params(
        model_id = "regional_nigh2016",
        species = sp,
        subregion = subr
      ) |>
        dplyr::mutate(.species_key = sp, .subregion_key = subr)
    }
  )

  if (nrow(params_tbl) == 0) {
    rlang::abort(
      "No parameters returned by get_volume_params(model_id='regional_nigh2016').",
      class = "ctae_missing_volume_params"
    )
  }

  need_p <- c(".species_key", ".subregion_key", "volume_type", "b0", "b1", "b2")
  miss_p <- setdiff(need_p, names(params_tbl))
  if (length(miss_p) > 0) {
    rlang::abort(paste0(
      "Nigh2016 parameter table is missing required columns: ",
      paste(miss_p, collapse = ", ")
    ))
  }

  for (i in seq_len(n)) {
    dbh <- DBH[i]
    ht <- height[i]

    p <- params_tbl |>
      dplyr::filter(
        .data$.species_key == species_std[i],
        .data$.subregion_key == bec_zone[i]
      )

    if (nrow(p) == 0) {
      abort_i(
        i,
        "No Nigh2016 parameters found for this species + bec_zone (regional_nigh2016).",
        class = "ctae_missing_volume_params"
      )
    }

    # Expect exactly one row per volume_type for the given key
    p_tot <- p |> dplyr::filter(.data$volume_type %in% c("total"))
    p_mer <- p |>
      dplyr::filter(.data$volume_type %in% c("merchantable", "merch"))

    if (nrow(p_tot) != 1) {
      abort_i(
        i,
        "Expected exactly one 'total' parameter row for this species + bec_zone."
      )
    }
    if (nrow(p_mer) != 1) {
      abort_i(
        i,
        "Expected exactly one 'merchantable' parameter row for this species + bec_zone."
      )
    }

    # validate finite params
    check_params <- function(row, label) {
      for (nm in c("b0", "b1", "b2")) {
        v <- row[[nm]][[1]]
        if (!is.finite(v)) {
          abort_i(
            i,
            paste0(
              "Parameter '",
              nm,
              "' for ",
              label,
              " volume is not finite (NA/Inf)."
            )
          )
        }
      }
    }
    check_params(p_tot, "total")
    check_params(p_mer, "merchantable")

    # predict volumes (m^3)
    pred_fun <- function(b0, b1, b2) {
      out <- exp(b0) * (dbh^b1) * (ht^b2)
      out
    }

    vt <- pred_fun(p_tot$b0[[1]], p_tot$b1[[1]], p_tot$b2[[1]])
    vm <- pred_fun(p_mer$b0[[1]], p_mer$b1[[1]], p_mer$b2[[1]])

    if (!is.finite(vt) || !is.finite(vm)) {
      abort_i(i, "Prediction is not finite.")
    }
    # Unreachable for valid inputs: exp(b0) * DBH^b1 * H^b2 is non-negative
    # when DBH > 0 and H > 0; negative predictions would imply data/engine corruption.
    # nocov start
    if (vt < 0 || vm < 0) {
      abort_i(i, "Prediction is negative (check inputs / parameters).")
    }
    # nocov end

    vol_total[i] <- vt
    vol_merch[i] <- min(vm, vt)
  }

  dplyr::tibble(
    vol_total = vol_total,
    vol_merchantable = vol_merch
  )
}
