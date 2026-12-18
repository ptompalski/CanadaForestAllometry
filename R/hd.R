#' Predict tree height: choose best available DBH–height model or run all candidates
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `hd()` is a convenience wrapper that predicts total tree height (m) from DBH
#' by selecting, per tree, one (or more) of the DBH–height (`hd_*()`) models
#' listed in [hd_model_registry()]. It is the DBH–height counterpart of
#' [vol()].
#'
#' @section Model selection logic:
#' Selection is registry-driven and occurs per input tree:
#' \enumerate{
#'   \item Geographic applicability: the model's `province_scope` must include
#'     `jurisdiction`.
#'   \item Species coverage: the model must have coefficients for `species`
#'     (exact match; no genus-level fallback).
#'   \item Stand origin: plantation-only models are used only when
#'     `stand_origin = "plantation"`. For plantation trees, models fitted to
#'     plantations (or to both origins) are preferred; natural-stand models are
#'     used only as a fallback, with a warning.
#'   \item British Columbia coast vs interior: models fitted to coastal or
#'     interior BC only (see `bc_region` in [hd_model_registry()]) are
#'     restricted to trees in that region when `bec_zone` or `bc_region` is
#'     given. When neither is given, they remain eligible and a warning is
#'     issued if one is used.
#'   \item Required predictors: the tree must have all the model's required
#'     predictors, including those specific to its species (see
#'     [find_hd_models()]). Optional predictors (e.g. a region code) are passed
#'     on when non-missing.
#'   \item Ranking: among eligible models the highest adjusted `rank` is used.
#'     Alberta black spruce prefers Huang (2016) to Huang (2009) unless the
#'     Lower Foothills subregion is supplied. Ontario tamarack and eastern
#'     hemlock prefer Eslamdoust M4 to M5, because M5 uses an inferred
#'     coefficient for tamarack and had higher validation bias for hemlock.
#'     The uncalibrated Rijal NLME fit is available only through [hd_rijal2012()].
#'     If the model cannot predict a valid height for a tree (e.g. a class
#'     code is not covered for that species, or extrapolation yields a height
#'     below breast height), the next-ranked model is tried. Invalid
#'     predictor types, out-of-domain bounds or unrecognised region/class codes
#'     raise an error upfront.
#' }
#'
#' @section Important limitations and recommended use:
#' \itemize{
#'   \item Predictor definitions differ between sources. For example, basal
#'     area (`BA`) is all-species stand basal area (computed with different
#'     minimum DBH thresholds across sources), whereas species-specific stand
#'     predictors use dedicated names (`BA_species`, `HDOM_species`); dominant
#'     height (`HDOM`) is defined differently by each source. `hd()` passes
#'     each argument to every model that uses it, so check the definitions with
#'     [get_hd_model_info()] before supplying stand-level predictors.
#'   \item The ranking is a pragmatic default (more stand information, newer
#'     and more local models are preferred). If you require a specific model,
#'     call the `hd_*()` function directly.
#'   \item Run with `pick_best = FALSE` during exploratory analyses to inspect
#'     which models are eligible and how sensitive results are to model choice.
#'   \item Out-of-range warnings are reported for returned predictions; models'
#'     informational messages (e.g. which internal variant was used) are
#'     suppressed, since `model_id` reports the model used.
#' }
#'
#' @param DBH Numeric vector. Diameter at breast height (cm); must be `>= 0`.
#'   `NA` values return `NA` height.
#' @param species Character vector. NFI species codes (e.g. `"PICE.MAR"`).
#' @param jurisdiction Character vector. Province/territory code (e.g. `"ON"`).
#' @param ... Named predictors, using the `hd_*()` argument names (e.g.
#'   `BA`, `HDOM`, `TPH`, `natural_subregion`, `ecoregion`). Vectors are
#'   recycled to a common length with `DBH`, `species` and `jurisdiction`; `NA`
#'   marks the predictor as unavailable for that tree. See
#'   [hd_model_registry()] for the predictors each model uses.
#' @param bec_zone Optional character vector. BC biogeoclimatic zone code
#'   (e.g. `"CWH"`, `"IDF"`), used to infer `bc_region`: `CWH`, `CDF`, `MH`
#'   and `CMA` are coastal; `BG`, `BWBS`, `ESSF`, `ICH`, `IDF`, `IMA`, `MS`,
#'   `PP`, `SBPS`, `SBS`, `SWB` and `BAFA` are interior. Ignored outside BC.
#' @param bc_region Optional character vector, `"coastal"` or `"interior"`.
#'   Alternative to `bec_zone`; if both are given they must agree. Ignored
#'   outside BC.
#' @param stand_origin Character vector, `"natural"` (default) or
#'   `"plantation"`. `NA` is treated as `"natural"`.
#' @param pick_best Logical. If `TRUE` (default), use the single best model per
#'   tree. If `FALSE`, run all eligible models and return a list (one tibble per
#'   tree), suitable as a list-column.
#' @param keep_model_id Logical. If `TRUE` (default), include a `model_id`
#'   column with the registry model ID used.
#'
#' @return
#' If `pick_best = TRUE`, a tibble with one row per tree and column `height`
#' (m), plus `model_id` if requested. Rows with `NA` in `DBH`, `species` or
#' `jurisdiction` return `NA` height silently; non-missing trees for which no
#' model is eligible or succeeds get `NA` with a warning. Zero-length inputs
#' return a zero-row tibble (or `list()` when `pick_best = FALSE`). Warnings
#' are also issued when a plantation tree uses a natural-stand model, or when a
#' coastal- or interior-only BC model is used without `bec_zone`/`bc_region`.
#' Temesgen (2004) also warns when used in a supplied BEC zone outside `IDF`.
#' Extrapolation warnings refer to original input rows and only to predictions
#' that are returned.
#'
#' If `pick_best = FALSE`, a list with one tibble per tree containing the
#' outputs of every successful candidate model (`height`, and optionally
#' `model_id`), ordered from most to least preferred.
#'
#' @seealso [hd_model_registry()], [find_hd_models()], [get_hd_model_info()]
#' @examples
#' ## DBH only: best available DBH-only model
#' hd(DBH = c(12, 25), species = "PICE.MAR", jurisdiction = c("ON", "AB"))
#'
#' ## Stand predictors unlock stand-level models where available
#' hd(
#'   DBH = 20, species = "PICE.MAR", jurisdiction = "ON",
#'   HDOM = 18, BA = 25, TPH = 1200
#' )
#'
#' ## BC: the BEC zone (or bc_region) selects coastal vs interior models
#' hd(DBH = c(30, 30), species = "PSEU.MEN", jurisdiction = "BC", bec_zone = c("CWH", "IDF"))
#'
#' ## Compare all eligible models
#' hd(
#'   DBH = 20, species = "PICE.MAR", jurisdiction = "ON",
#'   HDOM = 18, BA = 25, TPH = 1200, pick_best = FALSE
#' )[[1]]
#'
#' ## Inside dplyr::mutate()
#' trees <- tibble::tibble(
#'   DBH = c(15, 22, 30),
#'   species = c("PINU.BAN", "PICE.GLA", "PICE.MAR"),
#'   jurisdiction = c("ON", "AB", "AB"),
#'   natural_subregion = c(NA, "CM", "LF")
#' )
#' trees |>
#'   dplyr::mutate(hd(DBH, species, jurisdiction,
#'     natural_subregion = natural_subregion
#'   ))
#' @export
hd <- function(
  DBH,
  species,
  jurisdiction,
  ...,
  bec_zone = NA_character_,
  bc_region = NA_character_,
  stand_origin = "natural",
  pick_best = TRUE,
  keep_model_id = TRUE
) {
  if (!is.logical(pick_best) || length(pick_best) != 1L || is.na(pick_best)) {
    cli::cli_abort("{.arg pick_best} must be TRUE or FALSE.")
  }
  if (!is.logical(keep_model_id) || length(keep_model_id) != 1L || is.na(keep_model_id)) {
    cli::cli_abort("{.arg keep_model_id} must be TRUE or FALSE.")
  }

  if (is.logical(DBH) && is.null(dim(DBH)) && length(DBH) && all(is.na(DBH))) {
    DBH <- as.numeric(DBH)
  }
  assert_numeric_vec(DBH, "DBH", gte = 0, allow_na = TRUE)
  if (is.logical(species) && all(is.na(species))) species <- as.character(species)
  if (!is.character(species) && !is.factor(species)) {
    cli::cli_abort("{.arg species} must be a character vector.")
  }
  species <- standardize_species_code(as.character(species), keep_all = FALSE)

  if (is.logical(jurisdiction) && all(is.na(jurisdiction))) {
    jurisdiction <- as.character(jurisdiction)
  }
  if (is.factor(jurisdiction)) jurisdiction <- as.character(jurisdiction)
  if (!is.character(jurisdiction)) {
    cli::cli_abort("{.arg jurisdiction} must be a character vector.")
  }
  ok_j <- !is.na(jurisdiction)
  jurisdiction[ok_j] <- standardize_jurisdiction_code(jurisdiction[ok_j])

  if (is.logical(stand_origin) && all(is.na(stand_origin))) {
    stand_origin <- as.character(stand_origin)
  }
  if (!is.character(stand_origin) && !is.factor(stand_origin)) {
    cli::cli_abort("{.arg stand_origin} must be {.val natural} or {.val plantation}.")
  }
  stand_origin <- as.character(stand_origin)
  stand_origin[is.na(stand_origin)] <- "natural"
  bad <- setdiff(unique(stand_origin), c("natural", "plantation"))
  if (length(bad)) {
    cli::cli_abort(c(
      "{.arg stand_origin} must be {.val natural} or {.val plantation}.",
      "x" = "Invalid value{?s}: {.val {bad}}."
    ))
  }

  preds <- .hd_model_predictors()
  dots <- list(...)
  .hd_check_dots(dots, valid = setdiff(unique(preds$arg), c("DBH", "bec_zone")))
  dots <- dots[!vapply(dots, is.null, logical(1))]
  dots <- .hd_coerce_na_dots(dots)
  .hd_validate_dots(dots)

  core <- list(
    DBH = DBH,
    species = species,
    jurisdiction = jurisdiction,
    stand_origin = stand_origin,
    bec_zone = bec_zone,
    bc_region = bc_region
  )
  recycled <- do.call(.hd_recycle, c(core, dots))
  DBH <- recycled$DBH
  species <- recycled$species
  jurisdiction <- recycled$jurisdiction
  stand_origin <- recycled$stand_origin
  bec_zone <- recycled$bec_zone
  bc_region <- recycled$bc_region
  dots <- recycled[names(dots)]
  n <- length(DBH)

  tree_bc_region <- .hd_tree_bc_region(bec_zone, bc_region, jurisdiction)
  .hd_validate_dots_context(dots, jurisdiction)

  proto <- tibble::tibble(height = numeric(0), model_id = character(0))
  if (!isTRUE(keep_model_id)) proto$model_id <- NULL
  if (n == 0L) {
    return(if (isTRUE(pick_best)) proto else list())
  }

  if (any(!is.na(bec_zone))) dots$bec_zone <- bec_zone

  reg <- .hd_candidate_registry()
  cand <- .hd_candidates(
    reg, DBH, species, jurisdiction, stand_origin, tree_bc_region, dots
  )

  if (isTRUE(pick_best)) {
    height <- rep(NA_real_, n)
    model_id <- rep(NA_character_, n)
    sel <- rep(NA_integer_, n)
    pending <- cand
    while (nrow(pending) > 0L) {
      # each unresolved tree tries its next-best candidate
      pending <- pending[order(pending$.row, -pending$.score), ]
      try_now <- pending[!duplicated(pending$.row), ]
      pending <- pending[duplicated(pending$.row), ]

      for (m in unique(try_now$.reg_i)) {
        rows <- try_now$.row[try_now$.reg_i == m]
        h <- .hd_run_model(reg[m, ], rows, DBH, species, dots)
        ok <- .hd_valid_height(h, reg$model_id[[m]])
        height[rows[ok]] <- h[ok]
        model_id[rows[ok]] <- reg$model_id[[m]]
        sel[rows[ok]] <- m
      }
      pending <- pending[is.na(height[pending$.row]), ]
    }

    sel_origin <- reg$stand_origin[sel]
    fallback <- which(!is.na(sel) & stand_origin == "plantation" & sel_origin == "natural")
    if (length(fallback)) {
      rows_txt <- .hd_fmt_rows(fallback)
      cli::cli_warn(c(
        "{.fn hd}: no plantation model was available for {length(fallback)} plantation tree{?s}; a natural-stand model was used.",
        "i" = "Rows: {rows_txt}."
      ))
    }

    sel_bc <- reg$bc_region[sel]
    bc_unknown <- which(!is.na(sel) & !is.na(sel_bc) & is.na(tree_bc_region))
    if (length(bc_unknown)) {
      rows_txt <- .hd_fmt_rows(bc_unknown)
      used <- unique(paste0(reg$model_id[sel[bc_unknown]], " (", sel_bc[bc_unknown], " BC)"))
      cli::cli_warn(c(
        "{.fn hd}: {length(bc_unknown)} BC tree{?s} used a model fitted to only part of BC: {used}.",
        "i" = "Rows: {rows_txt}.",
        "i" = "Supply {.arg bec_zone} or {.arg bc_region} to restrict models to the tree's region."
      ))
    }
    .hd_warn_temesgen_zone(which(startsWith(model_id, "temesgen2004_")), bec_zone)

    missing <- which(is.na(height) & !is.na(DBH) & !is.na(species) & !is.na(jurisdiction))
    if (length(missing)) {
      rows_txt <- .hd_fmt_rows(missing)
      cli::cli_warn(c(
        "{.fn hd}: no DBH\u2013height model was eligible or succeeded for {length(missing)} tree{?s}; height set to NA.",
        "i" = "Rows: {rows_txt}.",
        "i" = "Use {.fn find_hd_models} to see which models cover these species/jurisdictions and which predictors they need."
      ))
    }

    out <- tibble::tibble(height = height)
    if (isTRUE(keep_model_id)) out$model_id <- model_id
    return(out)
  }

  # ---- pick_best = FALSE: run every candidate ----
  if (!nrow(cand)) return(rep(list(proto), n))
  res <- vector("list", length(unique(cand$.reg_i)))
  for (k in seq_along(res)) {
    m <- unique(cand$.reg_i)[[k]]
    sub <- cand[cand$.reg_i == m, ]
    h <- .hd_run_model(reg[m, ], sub$.row, DBH, species, dots)
    sub$height <- ifelse(.hd_valid_height(h, reg$model_id[[m]]), h, NA_real_)
    sub$model_id <- reg$model_id[[m]]
    res[[k]] <- sub
  }
  res <- dplyr::bind_rows(res)
  res <- res[is.finite(res$height), ]
  res <- res[order(res$.row, -res$.score), ]
  temesgen <- res$model_id %in% c("temesgen2004_m2", "temesgen2004_m7")
  .hd_warn_temesgen_zone(res$.row[temesgen], bec_zone)

  out <- vector("list", n)
  split_res <- split(res, res$.row)
  for (i in seq_len(n)) {
    df <- split_res[[as.character(i)]]
    out[[i]] <- if (is.null(df)) {
      proto
    } else {
      tibble::tibble(height = df$height, model_id = df$model_id)[names(proto)]
    }
  }
  out
}

# internal
.hd_warn_temesgen_zone <- function(rows, bec_zone) {
  zones <- toupper(trimws(as.character(bec_zone[rows])))
  outside <- sort(unique(rows[!is.na(zones) & zones != "IDF"]))
  if (length(outside)) {
    rows_txt <- .hd_fmt_rows(outside)
    cli::cli_warn(
      c(
        "{.fn hd}: Temesgen (2004) predicted outside the IDF calibration zone for {length(outside)} tree{?s}.",
        "i" = "Rows: {rows_txt}."
      ),
      class = "CanadaForestAllometry_hd_temesgen_extrapolation"
    )
  }
}

# internal
.hd_valid_height <- function(h, model_id) {
  min_h <- if (startsWith(model_id, "rijal2012_")) 1.37 else 1.3
  is.finite(h) & h >= min_h
}

# internal
.hd_fmt_rows <- function(rows, max_rows = 10L) {
  paste0(
    paste(utils::head(rows, max_rows), collapse = ", "),
    if (length(rows) > max_rows) ", ..." else ""
  )
}

# internal
# Per-tree BC region ("coastal"/"interior"/NA) from `bec_zone` and/or
# `bc_region`; NA outside BC.
.hd_tree_bc_region <- function(bec_zone, bc_region, jurisdiction,
                               call = rlang::caller_env()) {
  inputs <- .hd_recycle(
    bec_zone = bec_zone, bc_region = bc_region, jurisdiction = jurisdiction
  )
  bec_zone <- inputs$bec_zone
  bc_region <- inputs$bc_region
  jurisdiction <- inputs$jurisdiction
  bec <- .normalize_bc_bec_zone(bec_zone, call = call)
  from_bec <- unname(.bc_bec_regions[bec])

  if (is.logical(bc_region) && all(is.na(bc_region))) {
    bc_region <- as.character(bc_region)
  }
  if (!is.character(bc_region) && !is.factor(bc_region)) {
    cli::cli_abort("{.arg bc_region} must be {.val coastal} or {.val interior}.", call = call)
  }
  region <- tolower(trimws(as.character(bc_region)))
  bad <- setdiff(unique(region[!is.na(region)]), c("coastal", "interior"))
  if (length(bad)) {
    cli::cli_abort(
      "{.arg bc_region} must be {.val coastal} or {.val interior}, not {.val {bad}}.",
      call = call
    )
  }

  clash <- which(!is.na(from_bec) & !is.na(region) & from_bec != region)
  if (length(clash)) {
    rows_txt <- .hd_fmt_rows(clash)
    cli::cli_abort(c(
      "{.arg bec_zone} and {.arg bc_region} disagree for {length(clash)} tree{?s}.",
      "i" = "Rows: {rows_txt}."
    ), call = call)
  }

  out <- ifelse(is.na(region), from_bec, region)
  out[is.na(jurisdiction) | jurisdiction != "BC"] <- NA_character_
  out
}

# internal
.hd_check_dots <- function(dots, valid, call = rlang::caller_env()) {
  if (length(dots) == 0L) return(invisible())
  nms <- names(dots)
  if (is.null(nms) || any(!nzchar(nms))) {
    cli::cli_abort("All predictors in {.arg ...} must be named.", call = call)
  }
  if (anyDuplicated(nms)) {
    cli::cli_abort("Duplicated predictor{?s} in {.arg ...}: {.arg {unique(nms[duplicated(nms)])}}.", call = call)
  }
  unknown <- setdiff(nms, valid)
  if (length(unknown)) {
    cli::cli_abort(c(
      "Unknown predictor{?s} in {.arg ...}: {.arg {unknown}}.",
      "i" = "Valid predictors (case-sensitive): {.arg {sort(valid)}}."
    ), call = call)
  }
  invisible()
}

# internal
# Coerces non-empty all-NA logical vectors in `dots` (from bare `NA` in R) to
# `NA_real_` or `NA_character_` according to the predictor type, while leaving
# `TRUE`/`FALSE` or `logical(0)` untouched so validation rejects them.
.hd_coerce_na_dots <- function(dots) {
  num_args <- c(
    "HDOM", "HDOM_species", "HTOP", "TPH", "QMD", "DMAX", "CSI",
    "BA", "BA_species", "DMEAN", "DDOM", "BAL", "CCF", "MAP",
    "MAT", "elevation"
  )
  for (nm in names(dots)) {
    x <- dots[[nm]]
    if (is.logical(x) && length(x) > 0L && all(is.na(x))) {
      dots[[nm]] <- if (nm %in% num_args) as.numeric(x) else as.character(x)
    }
  }
  dots
}

# internal
# Validates types, numeric bounds, and jurisdiction-independent categorical/
# region codes supplied in `...` upfront so bad inputs raise an error rather
# than silently falling back to a lower-ranked model.
.hd_validate_dots <- function(dots, call = rlang::caller_env()) {
  if (length(dots) == 0L) return(invisible())

  gt0 <- c("HDOM", "HDOM_species", "HTOP", "TPH", "QMD", "DMAX", "CSI")
  gte0 <- c("BA", "BA_species", "DMEAN", "DDOM", "BAL", "CCF", "MAP")
  any_num <- c("MAT", "elevation")

  for (nm in names(dots)) {
    x <- dots[[nm]]
    if (nm %in% gt0) {
      assert_numeric_vec(x, nm, gt = 0, allow_na = TRUE)
    } else if (nm %in% gte0) {
      assert_numeric_vec(x, nm, gte = 0, allow_na = TRUE)
    } else if (nm %in% any_num) {
      assert_numeric_vec(x, nm, allow_na = TRUE)
    } else if (nm == "natural_subregion") {
      .huang2016_std_subregion(x, call = call)
    } else if (nm == "forest_region") {
      .zhang2002_std_forest_region(x, call = call)
    } else if (nm == "drainage") {
      .fortin2009hd_codes(x, "drainage", call = call)
    } else if (nm == "disturbance") {
      .fortin2009hd_codes(x, "disturbance", call = call)
    } else if (nm %in% c("bioclim_subdomain", "physical_env", "potential_veg")) {
      .auger2016_codes(x, nm, call = call)
    } else if (nm == "ecoregion") {
      if (!is.character(x) && !is.factor(x) && !(is.logical(x) && all(is.na(x)))) {
        cli::cli_abort("{.arg ecoregion} must be a character vector.", call = call)
      }
    }
  }
  invisible()
}

# internal
# Jurisdiction-aware checks on recycled `dots` (after length recycling):
# - `BA == 0` is valid only in QC (merchantable stems >= 9.1 cm); all non-QC
#   BA models require strictly positive stand basal area (`BA > 0`).
# - `ecoregion` uses Ontario codes in ON (`zhang2002_*`) and Quebec ecological
#   region codes in QC (`fortin2009`); outside ON/QC it must match one of them.
.hd_validate_dots_context <- function(dots, jurisdiction, call = rlang::caller_env()) {
  if (length(dots) == 0L || length(jurisdiction) == 0L) return(invisible())

  if ("BA" %in% names(dots)) {
    ba <- dots$BA
    non_qc <- !is.na(jurisdiction) & jurisdiction != "QC"
    if (any(non_qc & !is.na(ba) & ba <= 0)) {
      cli::cli_abort("{.arg BA} must contain values > 0.", call = call)
    }
  }

  if ("ecoregion" %in% names(dots)) {
    eco <- dots$ecoregion
    on_rows <- which(!is.na(jurisdiction) & jurisdiction == "ON")
    qc_rows <- which(!is.na(jurisdiction) & jurisdiction == "QC")
    other_rows <- setdiff(seq_along(jurisdiction), c(on_rows, qc_rows))

    if (length(on_rows)) {
      .zhang2002_std_ecoregion(eco[on_rows], call = call)
    }
    if (length(qc_rows)) {
      .fortin2009hd_codes(eco[qc_rows], "ecoregion", call = call)
    }
    if (length(other_rows)) {
      sub <- as.character(eco[other_rows])
      given <- !is.na(sub) & nzchar(trimws(sub))
      if (any(given)) {
        on_valid <- c("3E", "3S", "3W", "4E", "4S", "4W", "5E")
        qc_valid <- .get_internal_data("hd_fortin2009_ecoregions")$ecoregion
        ok_on <- toupper(gsub("\\s+", "", sub)) %in% on_valid
        ok_qc <- tolower(stringi::stri_trans_general(trimws(sub), "Latin-ASCII")) %in% qc_valid
        bad <- unique(sub[given & !ok_on & !ok_qc])
        if (length(bad)) {
          cli::cli_abort(
            "Invalid {.arg ecoregion} value{?s}: {.val {bad}}.",
            call = call
          )
        }
      }
    }
  }
  invisible()
}

# internal
# One row per eligible (tree, registry row) pair with a preference score.
.hd_candidates <- function(reg, DBH, species, jurisdiction, stand_origin,
                           tree_bc_region, dots) {
  n <- length(DBH)
  avail <- function(arg) {
    v <- dots[[arg]]
    if (is.null(v)) rep(FALSE, n) else !is.na(v)
  }

  out <- vector("list", nrow(reg))
  subregion <- if (!is.null(dots$natural_subregion)) {
    .huang2016_std_subregion(dots$natural_subregion)
  }
  for (m in seq_len(nrow(reg))) {
    prov <- normalize_province_scope(reg$province_scope[[m]])
    origin <- reg$stand_origin[[m]]

    ok <- !is.na(DBH) &
      jurisdiction %in% prov &
      species %in% reg$species[[m]] &
      (origin != "plantation" | stand_origin == "plantation") &
      (is.na(reg$bc_region[[m]]) | is.na(tree_bc_region) |
        tree_bc_region == reg$bc_region[[m]])
    for (arg in setdiff(reg$required_predictors[[m]], "DBH")) {
      ok <- ok & avail(arg)
    }

    rows <- which(ok)
    if (length(rows) == 0L) next
    conditional <- .hd_conditional_predictors(reg$model_id[[m]], species[rows])
    for (arg in unique(unlist(conditional, use.names = FALSE))) {
      needed <- vapply(conditional, function(args) arg %in% args, logical(1))
      ok[rows] <- ok[rows] & (!needed | avail(arg)[rows])
    }
    rows <- rows[ok[rows]]
    if (length(rows) == 0L) next
    # plantation trees: prefer plantation/both models over natural-only ones
    origin_match <- origin == "both" | origin == stand_origin[rows]
    out[[m]] <- tibble::tibble(
      .row = rows,
      .reg_i = m,
      .score = origin_match * 1000 + .hd_adjust_rank(reg, m, species[rows], subregion[rows])
    )
  }
  dplyr::bind_rows(
    tibble::tibble(.row = integer(), .reg_i = integer(), .score = numeric()),
    out
  )
}

# internal
.hd_adjust_rank <- function(reg, m, species, subregion) {
  rank <- rep(reg$rank[[m]], length(species))
  rank_of <- function(id) reg$rank[match(id, reg$model_id)]
  id <- reg$model_id[[m]]
  if (id %in% c("huang2009_m10", "huang2009_m11")) {
    # Alberta 2006 natural subregion 11 is Lower Foothills.
    outside_lf <- if (is.null(subregion)) rep(TRUE, length(species)) else !subregion %in% 11L
    rank[outside_lf] <- rank[outside_lf] -
      (rank_of("huang2009_m11") - rank_of("huang2016") + 1)
  } else if (id == "eslamdoust2026_m5") {
    rank[species %in% c("LARI.LAR", "TSUG.CAN")] <- rank_of("eslamdoust2026_m4") - 1
  }
  rank
}

# internal
# Runs one registry model on the given rows. Returns heights (NA where the
# model failed). Rows are grouped by which optional predictors are available,
# so each engine call sees only the predictors it should use.
.hd_run_model <- function(reg_row, rows, DBH, species, dots) {
  fn <- get(reg_row$engine[[1]], envir = asNamespace("CanadaForestAllometry"))
  req <- setdiff(reg_row$required_predictors[[1]], "DBH")
  opt <- intersect(reg_row$optional_predictors[[1]], names(dots))

  pattern <- if (length(opt)) {
    do.call(paste, c(lapply(opt, function(a) !is.na(dots[[a]][rows])), sep = "|"))
  } else {
    rep("", length(rows))
  }

  range_rows <- list()
  range_warning <- NULL
  call_engine <- function(idx) {
    use_opt <- opt[vapply(opt, function(a) !is.na(dots[[a]][idx[[1]]]), logical(1))]
    args <- c(
      list(DBH = DBH[idx], species = species[idx]),
      lapply(dots[c(req, use_opt)], `[`, idx),
      reg_row$fixed_args[[1]]
    )
    warnings <- list()
    h <- tryCatch(
      withCallingHandlers(
        suppressMessages(do.call(fn, args))$height,
        warning = function(w) {
          warnings[[length(warnings) + 1L]] <<- w
          rlang::cnd_muffle(w)
        }
      ),
      ctae_hd_domain_error = function(e) NULL,
      ctae_hd_missing_predictor = function(e) NULL
    )
    if (is.null(h)) return(NULL)
    if (length(h) != length(idx)) {
      cli::cli_abort("Model {.val {reg_row$model_id[[1]]}} returned an unexpected number of heights.")
    }

    ok <- .hd_valid_height(h, reg_row$model_id[[1]])
    if (any(ok)) {
      for (w in warnings) {
        if (inherits(w, c("CanadaForestAllometry_hd_unused_predictor",
                          "CanadaForestAllometry_hd_uncovered_level"))) next
        if (inherits(w, "CanadaForestAllometry_hd_out_of_range")) {
          range_warning <<- w
          for (arg in names(w$by_arg)) {
            local <- w$by_arg[[arg]]
            range_rows[[arg]] <<- union(range_rows[[arg]], idx[local[ok[local]]])
          }
        } else {
          warning(w)
        }
      }
    }
    as.numeric(h)
  }

  height <- rep(NA_real_, length(rows))
  for (key in unique(pattern)) {
    pos <- which(pattern == key)
    h <- call_engine(rows[pos])
    if (is.null(h) && length(pos) > 1L) {
      # isolate trees that make the engine fail (e.g. species-specific predictors)
      h <- vapply(pos, function(p) call_engine(rows[p]) %||% NA_real_, numeric(1))
    }
    if (!is.null(h)) height[pos] <- h
  }
  if (!is.null(range_warning)) {
    .warn_range_rows(
      lapply(range_rows, sort), range_warning$fn, range_warning$range_desc,
      "CanadaForestAllometry_hd_out_of_range", range_warning$max_rows
    )
  }
  height
}
