.lu_standardize_species <- function(species) {
  if (!is.character(species)) {
    species <- as.character(species)
  }

  species[is.na(species)] <- "UNKN.SPP"
  standardize_species_code(species)
}


# ---- internal: cached coefficient map -----------------------------------

.lu_coef_map <- function() {
  params <- .get_internal_data("parameters_LambertUng") |>
    tibble::as_tibble()

  required <- c("species", "model", "parameter", "estimate")
  missing <- setdiff(required, names(params))
  # Defensive schema guard: unreachable with current bundled
  # parameters_LambertUng internal table.
  # nocov start
  if (length(missing) > 0) {
    rlang::abort(paste0(
      "`parameters_LambertUng` is missing required columns: ",
      paste(missing, collapse = ", ")
    ))
  }
  # nocov end

  params <- params |>
    dplyr::transmute(
      species = .data$species,
      model_id = .data$model, # "DBH" / "DBHHT"
      parameter = .data$parameter,
      estimate = as.numeric(.data$estimate)
    )

  tmp <- params |>
    dplyr::group_by(.data$model_id, .data$species) |>
    dplyr::summarise(
      coefs = list(stats::setNames(.data$estimate, .data$parameter)),
      .groups = "drop"
    ) |>
    tidyr::nest(data = c("species", "coefs")) |>
    dplyr::mutate(
      smap = purrr::map(.data$data, \(x) stats::setNames(x$coefs, x$species))
    )

  m <- stats::setNames(tmp$smap, tmp$model_id)
  m
}


.lu_get_coefs_cached <- local({
  coef_map <- NULL

  function(model_id, species) {
    if (is.null(coef_map)) {
      coef_map <<- .lu_coef_map()
    }

    if (!model_id %in% names(coef_map)) {
      cli::cli_abort("No coefficients found for model_id = {.val {model_id}}.")
    }
    smap <- coef_map[[model_id]]
    if (!species %in% names(smap)) {
      cli::cli_abort(
        "Unknown species {.val {species}} for model_id = {.val {model_id}}."
      )
    }
    smap[[species]]
  }
})


# ---- internal: compute AGB components -----------------------------------

.lu_agb_components_dbh <- function(DBH, coefs) {
  with(as.list(coefs), {
    Ywood <- bwood1 * DBH^bwood2
    Ybark <- bbark1 * DBH^bbark2
    Yfoliage <- bfoliage1 * DBH^bfoliage2
    Ybranches <- bbranches1 * DBH^bbranches2

    tibble::tibble(
      Bwood = Ywood,
      Bbark = Ybark,
      Bstem = Ywood + Ybark,
      Bfoliage = Yfoliage,
      Bbranches = Ybranches,
      Bcrown = Yfoliage + Ybranches,
      Btotal = Ywood + Ybark + Yfoliage + Ybranches
    )
  })
}

.lu_agb_components_dbhht <- function(DBH, height, coefs) {
  with(as.list(coefs), {
    Ywood <- bwood1 * DBH^bwood2 * height^bwood3
    Ybark <- bbark1 * DBH^bbark2 * height^bbark3
    Yfoliage <- bfoliage1 * DBH^bfoliage2 * height^bfoliage3
    Ybranches <- bbranches1 * DBH^bbranches2 * height^bbranches3

    tibble::tibble(
      Bwood = Ywood,
      Bbark = Ybark,
      Bstem = Ywood + Ybark,
      Bfoliage = Yfoliage,
      Bbranches = Ybranches,
      Bcrown = Yfoliage + Ybranches,
      Btotal = Ywood + Ybark + Yfoliage + Ybranches
    )
  })
}


# ---- public: agb_lambert_ung() ------------------------------------------

#' Calculate tree-level AGB using Lambert & Ung national biomass equations
#'
#' @description
#' Unified interface for the Lambert et al. (2005) and Ung et al. (2008) Canadian
#' national tree aboveground biomass equations. Two equation sets are available:
#' dbh-only and dbh+height. By default (`variant = "auto"`), the dbh+height
#' set is used when valid `height` is provided, otherwise the dbh-only set is used.
#'
#' The three vector inputs must have compatible lengths: length-one inputs
#' are recycled, and zero-length inputs are compatible only with lengths
#' zero or one and produce zero rows.
#'
#' @param DBH Tree DBH (cm). Numeric vector.
#' @param height Tree height (m). Numeric vector. Optional for the dbh-only equation set.
#' @param species Tree species code in the NFI standard (e.g. `"POPU.TRE"`).
#'   Model-specific pooled codes `"UNKN.HWD"` and `"UNKN.SWD"` select hardwood
#'   and softwood fits. Missing species use the combined pool `"UNKN.SPP"`.
#' @param variant Which Lambert & Ung equation set to use. One of `"auto"`, `"dbh"`,
#'   `"dbh_height"`. `"auto"` makes a per-tree choice based on whether `height` is valid.
#' @param keep_model_id Logical. If `TRUE`, include a `model_id` column indicating which
#'   equation set was used (`"DBH"` or `"DBHHT"`).
#'
#' @return A tibble with AGB components: `Bwood`, `Bbark`, `Bstem`, `Bfoliage`,
#'   `Bbranches`, `Bcrown`, `Btotal`. If `keep_model_id = TRUE`, includes `model_id`.
#'
#' @seealso [agb_model_registry()] to discover regional and other AGB models.
#' @family aboveground biomass models
#' @export
#' @examples
#'
#' # Auto-selection (variant = "auto" by default):
#' # height missing -> DBH-only equations
#' agb_lambert_ung(
#'   DBH = 20,
#'   species = "PICE.MAR"
#' )
#'
#' # height provided -> DBH + height equations
#' agb_lambert_ung(
#'   DBH = 20,
#'   height = 17,
#'   species = "PICE.MAR"
#' )
#'
#' # Show which equation set was used (model_id appended as the last column)
#' agb_lambert_ung(
#'   DBH = 20,
#'   species = "PICE.MAR",
#'   keep_model_id = TRUE
#' )
#'
#' # Force a specific equation set
#' agb_lambert_ung(
#'   DBH = 20,
#'   height = 17,
#'   species = "PICE.MAR",
#'   variant = "dbh"
#' )
#'
#' # Multiple rows
#' trees <- tibble::tibble(
#'  tree_id = 1:4,
#'  DBH = c(22, 30, 18, 35),
#'  height = c(18, 24, NA, 27),
#'  species = c("PICE.GLA", "PICE.GLA", "ABIE.BAL", "PINU.BAN")
#' )
#'
#'trees |>
#'  dplyr::mutate(
#'    agb = agb_lambert_ung(
#'      DBH = DBH,
#'      height = height,
#'      species = species,
#'      keep_model_id = TRUE
#'    )
#'  ) |>
#'  tidyr::unnest(agb)
agb_lambert_ung <- function(
  DBH,
  height = NA_real_,
  species = NA,
  variant = c("auto", "dbh", "dbh_height"),
  keep_model_id = FALSE
) {
  variant <- match.arg(variant)

  if (is.logical(height) && is.null(dim(height)) && all(is.na(height))) {
    height <- as.numeric(height)
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  assert_numeric_vec(height, "height", gt = 0, allow_na = TRUE)
  if (!is.null(dim(species))) {
    cli::cli_abort("{.arg species} must be a vector.")
  }

  inputs <- recycle_model_inputs(DBH = DBH, height = height, species = species)
  n <- length(inputs$DBH)
  if (n == 0L) {
    out <- tibble::tibble(
      Bwood = numeric(),
      Bbark = numeric(),
      Bstem = numeric(),
      Bfoliage = numeric(),
      Bbranches = numeric(),
      Bcrown = numeric(),
      Btotal = numeric()
    )
    if (isTRUE(keep_model_id)) {
      out$model_id <- character()
    }
    return(out)
  }
  DBH <- inputs$DBH
  height <- inputs$height
  species <- .lu_standardize_species(inputs$species)

  # Height is "usable" only if finite and > 0
  has_ht <- !is.na(height) & is.finite(height) & height > 0

  # Map user-facing variant to per-row model_id
  model_id <- switch(
    variant,
    "auto" = ifelse(has_ht, "DBHHT", "DBH"),
    "dbh" = rep("DBH", n),
    "dbh_height" = rep("DBHHT", n)
  )

  # If user forces height-based equations, require valid height for all rows
  if (identical(variant, "dbh_height") && any(!has_ht)) {
    rlang::abort(
      "`height` must be provided (>0 and finite) for variant = \"dbh_height\"."
    )
  }

  # Working tibble used for grouping; grouping ensures one coef lookup per (model_id, species)
  df <- tibble::tibble(
    .row_id = seq_len(n),
    DBH = DBH,
    height = height,
    species = species,
    model_id = model_id
  )

  out <- df |>
    dplyr::group_by(.data$model_id, .data$species) |>
    dplyr::group_modify(function(.x, .g) {
      mid <- .g$model_id[[1]]
      spp <- .g$species[[1]]

      coefs <- .lu_get_coefs_cached(model_id = mid, species = spp)

      comps <- if (identical(mid, "DBH")) {
        .lu_agb_components_dbh(DBH = .x$DBH, coefs = coefs)
      } else {
        .lu_agb_components_dbhht(
          DBH = .x$DBH,
          height = .x$height,
          coefs = coefs
        )
      }

      # keep row id so we can restore original order after grouping
      dplyr::bind_cols(.x[".row_id"], comps)
    }) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$.row_id)

  # Drop grouping keys added by group_modify (species always; model_id depends on keep_model_id)
  if (!isTRUE(keep_model_id)) {
    out <- out |>
      dplyr::select(-"model_id", -"species", -".row_id")
  } else {
    out <- out |>
      dplyr::select(-"species", -".row_id") |>
      dplyr::relocate("model_id", .after = dplyr::last_col())
  }

  out
}
