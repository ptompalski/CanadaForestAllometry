#' Calculate tree volume: choose best available model or run all candidate models
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `vol()` is the main convenience wrapper for estimating total and
#' merchantable stem volume from diameter and height. It automatically
#' selects and runs one (or more) of the volume models implemented in CanadaForestAllometry,
#' based on the model registry returned by [volume_model_registry()].
#'
#' @section Model selection logic:
#' Model selection is driven by the model registry and occurs per input tree:
#' \enumerate{
#'   \item Geographic applicability: models are filtered to those whose
#'     `province_scope` includes the provided `jurisdiction` (or `"ALL"`).
#'   \item Species coverage: models are filtered to those that include the
#'     provided `species` in their parameter tables. Some models may include
#'     parent species for variety codes, and genus/group codes (e.g., `"PICE.SPP"`)
#'     for matching species within that genus/group.
#'   \item Required inputs: models that require total height are excluded
#'     when `height` is missing. Models that require a subregion (e.g., BEC zone
#'     for certain provincial models) are excluded when `subregion` is missing.
#'   \item Model ranking: `pick_best = TRUE` prefers a model that estimates
#'     both total and merchantable volume, then uses `rank` to choose among
#'     models. If no model returns both estimates, the highest-ranked result
#'     is used. Partial results such as Fortin in Quebec remain available with
#'     `pick_best = FALSE`; estimates from different models are not combined.
#' }
#'
#' @section Fallback behavior:
#' Availability is evaluated at the species level, not only by jurisdiction.
#' This means a regional/provincial model may exist for a jurisdiction but may
#' not include coefficients for the provided species. In such cases, `vol()`
#' automatically falls back to another eligible model (e.g., a multi-province
#' regional model or a national model) that *does* cover the species and required
#' inputs. Invalid inputs and model execution errors are reported rather than
#' treated as missing fits.
#'
#' @section Important limitations and recommended use:
#' \itemize{
#'   \item This is an automatic wrapper. Because selection is registry-driven,
#'     `vol()` may use a model that is not the one you intended (e.g., a national
#'     model instead of a regional model, or a different regional model than you
#'     expected), especially when the preferred model is not available for the
#'     input species or missing required inputs.
#'   \item Model outputs differ. Different models will generally return
#'     slightly different volume estimates for the same DBH/height/species due to
#'     differences in model form, fitted data, geographic scope, and
#'     merchantability assumptions. These differences are expected.
#'   \item If you require a specific model, do not use `vol()`. Instead, call
#'     the relevant model function directly (e.g., `vol_huang94()`, `vol_kozak94()`,
#'     `vol_ung2013()`, etc.) to ensure full control and reproducibility.
#'   \item Investigate before operational use. It is strongly recommended to
#'     run `vol()` with `pick_best = FALSE` during exploratory analyses to inspect
#'     which models are eligible and how sensitive results are to model choice.
#'     When `pick_best = FALSE`, `vol()` returns a list-column (one element per
#'     tree) containing a tibble of candidate model outputs; this can be unnested
#'     to compare models.
#' }
#'
#' @param DBH Numeric vector. Finite, positive diameter at breast height (cm).
#' @param height Numeric vector. Finite total height (m), at least 1.3 m.
#'   Can be `NA` to use the DBH-only model. Individual engines may impose
#'   stricter limits.
#' @param species Character vector. Species codes (e.g., "PICE.GLA").
#' @param jurisdiction Character scalar or vector. Province/territory code (e.g., "BC", "QC").
#' @param subregion Optional vector. BEC zone or `"Coast"`/`"Interior"` in BC,
#'   natural subregion in Alberta, ecozone in Manitoba, or forest district in
#'   Newfoundland and Labrador. Use `NA` when not supplied.
#' @param pick_best Logical. If `TRUE` (default), pick one model per tree.
#'   If `FALSE`, compute all candidate model outputs per tree and return a list-column
#'   (one tibble per tree) that can be unnested for comparison.
#' @param keep_model_id Logical. If `TRUE`, include a `model_id` column with the
#'   volume model used (registry ID, see [volume_model_registry()]).
#'
#' @return
#' If `pick_best = TRUE`, a tibble with one row per tree and columns:
#' `vol_total`, `vol_merchantable`, and optionally `model_id`.
#'
#' If `pick_best = FALSE`, a list (suitable for use as a list-column in `dplyr::mutate()`)
#' with one element per tree. Each element is a tibble of candidate model outputs
#' (`vol_total`, `vol_merchantable`, and optionally `model_id`).
#'
#' @section Vector inputs:
#' Scalars are recycled; non-scalar inputs must share a length. Zero-length
#' inputs combined with scalars produce zero rows. Rows missing DBH, species, or
#' jurisdiction return missing estimates (or an empty candidate tibble).
#' A missing height can use a DBH-only model.
#' @examples
#' ## --- Basic usage: pick best available model (default) ---
#' vol(
#'   DBH = 20,
#'   height = 20,
#'   species = "PICE.MAR",
#'   jurisdiction = "ON"
#' )
#'
#' ## --- Return all applicable models (one row per engine) ---
#' ## Note: national Ung DBH-only and DBH+HT variants are collapsed
#' ## into a single result (preferring the height-based variant).
#' vol(
#'   DBH = 20,
#'   height = 20,
#'   species = "PICE.MAR",
#'   jurisdiction = "ON",
#'   pick_best = FALSE,
#'   keep_model_id = TRUE
#' )
#'
#' ## --- Missing height: height-dependent models are skipped ---
#' ## Falls back to DBH-only models where available (e.g. national Ung).
#' vol(
#'   DBH = 25,
#'   species = "BETU.PAP",
#'   jurisdiction = "QC"
#' )
#'
#' ## --- Regional model with required subregion (BC example) ---
#' ## Kozak (1994) requires a BEC zone; if provided, it is preferred.
#' vol(
#'   DBH = 30,
#'   height = 22,
#'   species = "THUJ.PLI",
#'   jurisdiction = "BC",
#'   subregion = "CWH"
#' )
#'
#' ## --- Automatic fallback when a regional model does not cover species ---
#' ## If no provincial model covers the species, a suitable national or
#' ## multi-province regional model is used instead.
#' vol(
#'   DBH = 18,
#'   height = 15,
#'   species = "ACER.SAC",
#'   jurisdiction = "MB"
#' )
#'
#' ## --- Vectorized input ---
#' vol(
#'   DBH = c(18, 25, 32),
#'   height = c(15, 20, 25),
#'   species = c("PICE.MAR", "BETU.PAP", "ACER.RUB"),
#'   jurisdiction = "ON",
#'   keep_model_id = TRUE
#' )
#'
#' #' ## --- Tidyverse workflow with multiple species and jurisdictions ---
#' library(dplyr)
#'
#' trees <- tibble::tibble(
#'   DBH = c(18, 22, 30, 26),
#'   height = c(15, 18, 22, 20),
#'   species = c("PICE.MAR", "BETU.PAP", "POPU.TRE", "PSEU.MEN"),
#'   jurisdiction =  c("AB", "ON", "QC", "BC"),
#'   subregion = c(NA, NA, NA, "CWH")
#' )
#'
#' trees |>
#'   dplyr::mutate(
#'     vol(
#'       DBH = DBH,
#'       height = height,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       subregion = subregion,
#'       keep_model_id = TRUE
#'     )
#'   )
#'
#' ## --- Same data, return all applicable volume models per tree ---
#' trees |>
#'   dplyr::mutate(
#'     vol(
#'       DBH = DBH,
#'       height = height,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       subregion = subregion,
#'       pick_best = FALSE,
#'       keep_model_id = TRUE
#'     )
#'   )
#'
#'
#'
#' @export
vol <- function(
  DBH,
  height = NA_real_,
  species,
  jurisdiction,
  subregion = NA_character_,
  pick_best = TRUE,
  keep_model_id = TRUE
) {
  inputs <- .volume_inputs(
    DBH = DBH, height = height, species = species,
    jurisdiction = jurisdiction, subregion = subregion
  )
  n <- length(inputs$DBH)
  rows <- which(stats::complete.cases(inputs[c("DBH", "species", "jurisdiction")]))
  empty <- .volume_output()
  if (isTRUE(keep_model_id)) {
    empty$model_id <- character()
  }
  if (!length(rows)) {
    if (isTRUE(pick_best)) {
      return(empty[rep(NA_integer_, n), ])
    }
    return(rep(list(empty), n))
  }

  # ---- standardize inputs ----
  jurisdiction_std <- standardize_jurisdiction_code(inputs$jurisdiction[rows])
  species_std <- standardize_species_code(inputs$species[rows])
  if ("NU" %in% jurisdiction_std) {
    .abort_missing_merch_criteria("NU")
  }
  subregion <- .vol_subregion_key(inputs$subregion[rows], jurisdiction_std, rows)

  x <- tibble::tibble(
    .row_id = rows,
    DBH = inputs$DBH[rows],
    height = inputs$height[rows],
    species_in = species_std,
    jurisdiction = jurisdiction_std,
    subregion = subregion
  )

  reg <- volume_model_registry_species() |>
    dplyr::mutate(
      species_cov = .data$species, # rename to avoid clash after crossing
      species = NULL
    )

  # ---- ensure operational subregion columns exist (backward compatible) ----
  if (!"subregion_required" %in% names(reg)) {
    reg <- reg |>
      dplyr::mutate(
        subregion_required = dplyr::if_else(
          "subregion_type" %in%
            names(reg) &
            !is.na(.data$subregion_type) &
            grepl("required", .data$subregion_type, ignore.case = TRUE),
          TRUE,
          FALSE
        )
      )
  }
  if (!"subregion_arg" %in% names(reg)) {
    reg <- reg |> dplyr::mutate(subregion_arg = NA_character_)
  }

  # ---- helpers ----
  species_is_covered <- function(sp, reg_species_vec) {
    any(.species_lookup_candidates(sp) %in% reg_species_vec)
  }

  province_is_covered <- function(juris, prov_scope) {
    if (length(prov_scope) == 0) {
      return(FALSE)
    }
    if ("ALL" %in% prov_scope) {
      return(TRUE)
    }
    juris %in% prov_scope
  }

  subregion_ok <- function(subregion_value, subregion_required) {
    if (!isTRUE(subregion_required)) {
      return(TRUE)
    }
    !is.na(subregion_value) && nzchar(subregion_value)
  }

  # Only pass subregion if user provided it; otherwise let engine defaults apply
  build_engine_args <- function(
    subregion_arg,
    DBH,
    height,
    species,
    jurisdiction,
    subregion
  ) {
    args <- list(
      DBH = DBH,
      height = height,
      species = species,
      jurisdiction = jurisdiction
    )

    if (
      !is.na(subregion_arg) &&
        nzchar(subregion_arg) &&
        !is.na(subregion) &&
        nzchar(subregion)
    ) {
      args[[subregion_arg]] <- subregion
    }

    args
  }

  call_engine_one <- function(engine, args) {
    fn <- get(engine, envir = parent.frame(), inherits = TRUE)

    keep <- intersect(names(args), names(formals(fn)))
    args2 <- args[keep]

    tryCatch(
      {
        out <- do.call(fn, args2)
        out <- dplyr::as_tibble(out)

        if (!all(c("vol_total", "vol_merchantable") %in% names(out))) {
          stop(sprintf("%s returned unexpected columns.", engine))
        }

        out
      },
      error = function(e) {
        # purrr or dplyr may wrap the original missing-fit condition.
        if (!rlang::cnd_inherits(e, "ctae_missing_volume_params")) {
          stop(e)
        }
        tibble::tibble(vol_total = numeric(), vol_merchantable = numeric())
      }
    )
  }

  # ---- candidates ----
  cand <- tidyr::crossing(x, reg) |>
    dplyr::rowwise() |>
    dplyr::mutate(
      .ok_prov = province_is_covered(.data$jurisdiction, .data$province_scope),
      .ok_sp = species_is_covered(.data$species_in, .data$species_cov),
      .ok_ht = !.data$requires_ht ||
        (!is.na(.data$height) & is.finite(.data$height)),
      .ok_sub = subregion_ok(.data$subregion, .data$subregion_required)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(.data$.ok_prov, .data$.ok_sp, .data$.ok_ht, .data$.ok_sub) |>
    dplyr::select(
      ".row_id",
      "DBH",
      "height",
      "species_in",
      "jurisdiction",
      "subregion",
      "model_id",
      "engine",
      "requires_ht",
      "rank",
      "subregion_arg"
    )

  ineligible <- setdiff(rows, cand$.row_id)
  if (length(ineligible)) {
    ineligible_species <- unique(x$species_in[match(ineligible, x$.row_id)])
    stop(
      "No eligible volume model found for input row(s) ",
      paste(ineligible, collapse = ", "), " (", paste(ineligible_species, collapse = ", "), ").\n",
      "Check: species coverage, jurisdiction/province scope, and whether height/subregion are required.",
      call. = FALSE
    )
  }

  # Collapse multiple registry variants mapping to the same engine
  cand <- cand |>
    dplyr::group_by(.data$.row_id, .data$engine) |>
    dplyr::arrange(dplyr::desc(.data$requires_ht), dplyr::desc(.data$rank)) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  # Build args + evaluate
  res <- cand |>
    dplyr::mutate(
      .args = purrr::pmap(
        list(
          .data$subregion_arg,
          .data$DBH,
          .data$height,
          .data$species_in,
          .data$jurisdiction,
          .data$subregion
        ),
        build_engine_args
      ),
      .out = purrr::map2(.data$engine, .data$.args, call_engine_one)
    ) |>
    tidyr::unnest(".out")

  if (isTRUE(pick_best)) {
    # Prefer estimates from one complete model over a higher-ranked partial tariff.
    best <- res |>
      dplyr::group_by(.data$.row_id) |>
      dplyr::arrange(
        dplyr::desc(is.finite(.data$vol_total) & is.finite(.data$vol_merchantable)),
        dplyr::desc(.data$rank)
      ) |>
      dplyr::slice_head(n = 1L) |>
      dplyr::ungroup() |>
      dplyr::transmute(
        .data$.row_id,
        vol_total = .data$vol_total,
        vol_merchantable = .data$vol_merchantable,
        model_id = if (isTRUE(keep_model_id)) .data$model_id else NULL
      )

    # Ensure every row has a successful model
    missing <- setdiff(x$.row_id, best$.row_id)
    if (length(missing) > 0) {
      stop(
        "No volume model succeeded for at least one input row. ",
        "Try providing `height` and any required `subregion` (e.g., BEC zone in BC).",
        call. = FALSE
      )
    }

    out <- tibble::tibble(.row_id = seq_len(n)) |>
      dplyr::left_join(best, by = ".row_id") |>
      dplyr::arrange(.data$.row_id) |>
      dplyr::select(-".row_id")

    return(out)
  }

  # ---- pick_best = FALSE: return list-column-ready output ----
  # one tibble per tree (row), containing all successful model results for that tree
  out_list <- vector("list", n)
  split_res <- split(res, res$.row_id)

  for (i in seq_len(n)) {
    df <- split_res[[as.character(i)]]
    if (is.null(df) || nrow(df) == 0) {
      out_list[[i]] <- empty
    } else {
      out_list[[i]] <- df |>
        dplyr::transmute(
          vol_total = .data$vol_total,
          vol_merchantable = .data$vol_merchantable,
          model_id = if (isTRUE(keep_model_id)) .data$model_id else NULL
        )
    }
  }

  out_list
}

.volume_inputs <- function(..., .height_gt = NULL) {
  args <- list(...)
  for (name in names(args)) {
    x <- args[[name]]
    if (!is.atomic(x) || !is.null(dim(x))) {
      cli::cli_abort("{.arg {name}} must be a vector.")
    }
    if (name %in% c("DBH", "height")) {
      if (is.logical(x) && all(is.na(x))) {
        x <- as.double(x)
      }
      if (is.numeric(x) && any(is.nan(x))) {
        cli::cli_abort("{.arg {name}} must contain only finite values or NA.")
      }
      if (name == "DBH") {
        assert_numeric_vec(x, name, gt = 0, allow_na = TRUE)
      } else {
        assert_numeric_vec(
          x, name, gt = .height_gt, gte = if (is.null(.height_gt)) 1.3, allow_na = TRUE
        )
      }
      args[[name]] <- x
    }
  }

  if (any(lengths(args) == 0L)) {
    do.call(assert_len_compat, c(args, list(.n = 0L, .recycle = FALSE)))
    return(lapply(args, `[`, integer()))
  }
  do.call(assert_len_compat, args)
}

.volume_output <- function(n = 0L) {
  tibble::tibble(
    vol_total = rep(NA_real_, n),
    vol_merchantable = rep(NA_real_, n)
  )
}

.volume_predict <- function(
  .engine, ..., .optional = character(), .height_gt = NULL, .empty = .volume_output()
) {
  inputs <- .volume_inputs(..., .height_gt = .height_gt)
  required <- inputs[setdiff(names(inputs), .optional)]
  rows <- which(stats::complete.cases(required))
  out <- if (length(rows)) {
    args <- lapply(inputs, `[`, rows)
    if (".rows" %in% names(formals(.engine))) {
      args$.rows <- rows
    }
    do.call(.engine, args)
  } else {
    .empty
  }
  out[match(seq_along(inputs$DBH), rows), ]
}

.vol_subregion_key <- function(subregion, jurisdiction, rows) {
  key <- trimws(as.character(subregion))
  key[!is.na(key) & !nzchar(key)] <- NA_character_
  for (i in which(!is.na(key))) {
    value <- key[i]
    invalid <- function(parent = NULL) {
      cli::cli_abort(
        "Invalid {.arg subregion} {.val {value}} for {.val {jurisdiction[i]}} (row {rows[i]}).",
        class = "ctae_invalid_volume_subregion",
        parent = parent
      )
    }

    key[i] <- switch(
      jurisdiction[i],
      BC = {
        zone <- toupper(value)
        if (!zone %in% c(names(.bc_bec_regions), "COAST", "INTERIOR")) {
          invalid()
        }
        zone
      },
      AB = {
        zone <- toupper(value)
        if (!zone %in% c("UB", toupper(parameters_Huang94$Subregion))) {
          invalid()
        }
        zone
      },
      MB = tryCatch(
        .ecozone_fit_key(value, "Province"),
        ctae_invalid_ecozone = invalid,
        ctae_unknown_ecozone = invalid
      ),
      NL = .nl_volume_district_key(value),
      invalid()
    )
  }
  key
}
