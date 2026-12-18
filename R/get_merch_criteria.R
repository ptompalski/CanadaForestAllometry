#' Get merchantability criteria for a jurisdiction/species (BEC-aware for BC)
#'
#' Convenience helper to fetch CBM-style merchantability criteria (stump height,
#' top diameter, and minimum DBH) from the internal `merchcrit` lookup table.
#'
#' Before lookup, inputs are standardized using internal helpers:
#' * `standardize_jurisdiction_code()` for `jurisdiction`
#' * `standardize_species_code()` for `species` (keeps `"ALL"` as-is)
#'
#' Rules:
#' * For British Columbia (`"BC"`), `species` is OPTIONAL:
#'   - If `species` is missing, the function falls back to `Species == "ALL"` and warns.
#'   - If `bec_zone` is provided and can be mapped, criteria are looked up using
#'     (Province + Species + BEC_group).
#'   - BWBS uses the interior-wet utilization group, SBPS uses interior-dry,
#'     and BAFA uses the high-elevation group. If the group has no matching
#'     rule, the lookup falls back to the conservative BC layer.
#'   - If `bec_zone` is missing/unknown, criteria fall back to a conservative BC
#'     BEC-independent layer using `BEC_group == "UNKNOWN"` (species-specific if present,
#'     otherwise `Species == "ALL"`).
#' * For Ontario, species rules take precedence over the jurisdiction default.
#' * Within a lookup group, an exact variety can fall back to its parent species,
#'   then to a genus rule (e.g., `PICE.SPP`), then to `Species == "ALL"`.
#' * Other jurisdictions with criteria use jurisdiction-wide rules. No default
#'   merchantability criteria are available for Nunavut (`"NU"`).
#'
#' Stump height is returned in metres (converted from centimetres).
#'
#' @param jurisdiction Single Province/Territory code (e.g., `"BC"`, `"AB"`).
#' @param species Single species code or `NA`. If missing in `"BC"`, falls back to `"ALL"` with a warning.
#' @param bec_zone Single optional BEC zone code (e.g., `"CWH"`, `"ICH"`). If missing for `"BC"`,
#'   conservative criteria are taken from `BEC_group == "UNKNOWN"`.
#' @param verbose If TRUE, warns about fallback to conservative BC BEC criteria
#'   or fallback to `"ALL"` where species-specific rules are available.
#'
#' @return A one-row tibble with columns:
#'   `jurisdiction`, `species`, `stumpht_m`, `topdbh_cm`, `mindbh_cm`.
#'
#' @examples
#' get_merch_criteria("ON")
#' get_merch_criteria("PEI")                        # standardized to "PE"
#' get_merch_criteria("BC", "PSEU.MEN", "CWH")       # BEC-aware
#' get_merch_criteria("BC", "PICE.GLA", "CWH")       # genus fallback to PICE.SPP if present
#' get_merch_criteria("BC")                          # falls back to BC ALL + UNKNOWN (warns)
#'
#' @export
get_merch_criteria <- function(
  jurisdiction,
  species = NA_character_,
  bec_zone = NA_character_,
  verbose = TRUE
) {
  assert_chr_scalar(jurisdiction, "jurisdiction")
  if (identical(species, NA)) species <- NA_character_
  if (identical(bec_zone, NA)) bec_zone <- NA_character_
  assert_chr_scalar(species, "species", allow_na = TRUE, non_empty = FALSE)
  assert_chr_scalar(bec_zone, "bec_zone", allow_na = TRUE, non_empty = FALSE)
  species <- trimws(species)
  bec_zone <- trimws(bec_zone)

  jurisdiction_std <- standardize_jurisdiction_code(jurisdiction)

  species_std <- species
  if (!is.na(species_std) && nzchar(species_std)) {
    species_std <- standardize_species_code(species_std)
  }

  # ---- internal data ----
  merchcrit <- .get_merchcrit_tbl()

  required <- c(
    "Province",
    "Species",
    "BEC_group",
    "StumpHT",
    "TopDBH",
    "MinDBH"
  )
  missing_cols <- setdiff(required, names(merchcrit))
  if (length(missing_cols) > 0) {
    cli::cli_abort(
      "Internal dataset `merchcrit` is missing required columns: {paste(missing_cols, collapse = ', ')}"
    )
  }

  is_bc <- identical(jurisdiction_std, "BC")

  bec_to_group <- function(z) {
    if (is.na(z) || !nzchar(z)) {
      return(NA_character_)
    }
    z <- toupper(trimws(z))

    if (z %in% c("CWH", "MH")) {
      return("Coast_wet")
    }
    if (z %in% c("CDF")) {
      return("Coast_dry")
    }
    if (z %in% c("ICH", "SBS", "BWBS")) {
      return("Interior_wet")
    }
    if (z %in% c("IDF", "PP", "BG", "MS", "SBPS")) {
      return("Interior_dry")
    }
    if (z %in% c("ESSF", "AT", "SWB", "IMA", "CMA", "BAFA")) {
      return("High_elevation")
    }

    # unknown code -> NA; will trigger UNKNOWN fallback in BC logic
    NA_character_
  }

  # ---- Non-BC ----
  if (!is_bc) {
    has_species_rows <- any(
      merchcrit$Province == jurisdiction_std &
        !is.na(merchcrit$Species) &
        merchcrit$Species != "ALL",
      na.rm = TRUE
    )

    candidates <- if (has_species_rows) {
      unique(c(.species_lookup_candidates(species_std), "ALL"))
    } else "ALL"

    hits <- merchcrit[0, , drop = FALSE]
    hit_cand <- NA_character_

    for (cand in candidates) {
      tmp <- merchcrit[
        merchcrit$Province == jurisdiction_std & merchcrit$Species == cand,
        ,
        drop = FALSE
      ]
      if (nrow(tmp) > 0) {
        hits <- tmp
        hit_cand <- cand
        break
      }
    }

    # Legacy-friendly fallback
    if (nrow(hits) == 0) {
      hits <- merchcrit[merchcrit$Province == jurisdiction_std, , drop = FALSE]
      hit_cand <- NA_character_
    }

    if (nrow(hits) == 0) {
      .abort_missing_merch_criteria(jurisdiction_std)
    }

    if (nrow(hits) > 1) {
      match_label <- ifelse(is.na(hit_cand), "<province-only>", hit_cand)
      cli::cli_abort(
        "Multiple merchantability rows found for '{jurisdiction_std}' (match='{match_label}'). Make `merchcrit` unique."
      )
    }

    # Warnings (tuned): warn only if we fell back to ALL (not genus)
    if (
      isTRUE(verbose) &&
        has_species_rows &&
        !is.na(species_std) &&
        nzchar(species_std) &&
        identical(hit_cand, "ALL") && species_std != "ALL"
    ) {
      cli::cli_warn(
        "No species/genus match for '{species_std}' in {jurisdiction_std}; using fallback Species='ALL'.",
        class = "ctae_merch_criteria_fallback"
      )
    }

    hit <- hits[1, , drop = FALSE]

    return(tibble::tibble(
      jurisdiction = jurisdiction_std,
      species = if (!is.na(species_std) && nzchar(species_std)) {
        species_std
      } else {
        "ALL"
      },
      stumpht_m = as.numeric(hit$StumpHT) / 100,
      topdbh_cm = as.numeric(hit$TopDBH),
      mindbh_cm = as.numeric(hit$MinDBH)
    ))
  }

  # ---- BC ----
  bec_group <- bec_to_group(bec_zone)
  bec_group_eff <- if (!is.na(bec_group) && nzchar(bec_group)) {
    bec_group
  } else {
    "UNKNOWN"
  }

  # If species missing in BC, fall back to ALL (warn)
  if (is.na(species_std) || !nzchar(species_std)) {
    if (isTRUE(verbose)) {
      cli::cli_warn(
        "For jurisdiction 'BC', `species` was not provided; using BC fallback Species='ALL'.",
        class = "ctae_merch_criteria_fallback"
      )
    }
    species_std <- "ALL"
  }

  candidates <- unique(c(.species_lookup_candidates(species_std), "ALL"))

  lookup_once <- function(bg) {
    for (cand in candidates) {
      hit <- merchcrit[
        merchcrit$Province == "BC" &
          merchcrit$BEC_group == bg &
          merchcrit$Species == cand,
        ,
        drop = FALSE
      ]
      if (nrow(hit) > 0) return(list(hit = hit, bg = bg, cand = cand))
    }
    list(hit = merchcrit[0, , drop = FALSE], bg = bg, cand = NA_character_)
  }

  res <- lookup_once(bec_group_eff)

  # If mapped BEC group failed, try UNKNOWN last
  if (nrow(res$hit) == 0 && !identical(bec_group_eff, "UNKNOWN")) {
    res2 <- lookup_once("UNKNOWN")
    if (nrow(res2$hit) > 0) res <- res2
  }

  if (nrow(res$hit) == 0) {
    cli::cli_abort(
      c(
        "No merchantability criteria found for BC with species='{species_std}' and BEC_group='{bec_group_eff}'.",
        "i" = "Tried candidates: {paste(candidates, collapse = ', ')}. Ensure `merchcrit` includes at least ('BC','ALL','UNKNOWN')."
      ),
      class = "ctae_missing_merch_criteria"
    )
  }

  if (nrow(res$hit) > 1) {
    cli::cli_abort(
      "Multiple merchantability rows found for BC (BEC_group='{res$bg}', match='{res$cand}'). Make `merchcrit` unique."
    )
  }

  hit <- res$hit[1, , drop = FALSE]

  # Warnings (tuned): warn on UNKNOWN BEC, and on ALL fallback (not genus)
  if (isTRUE(verbose)) {
    msgs <- character(0)

    # BEC warnings: only when UNKNOWN is used
    if (identical(res$bg, "UNKNOWN")) {
      if (is.na(bec_zone) || !nzchar(bec_zone)) {
        msgs <- c(
          msgs,
          "bec_zone missing; using conservative BC 'UNKNOWN' utilization."
        )
      } else if (is.na(bec_group)) {
        msgs <- c(
          msgs,
          sprintf(
            "bec_zone '%s' could not be mapped; using conservative BC 'UNKNOWN' utilization.",
            bec_zone
          )
        )
      } else {
        msgs <- c(
          msgs,
          sprintf(
            "bec_zone '%s' has no matching utilization rule; using conservative BC 'UNKNOWN' utilization.",
            bec_zone
          )
        )
      }
    }

    # ALL fallback warning (genus fallback is intentionally silent)
    if (identical(res$cand, "ALL") && !identical(species_std, "ALL")) {
      msgs <- c(
        msgs,
        sprintf(
          "No species/genus match for '%s'; using BC fallback Species='ALL'.",
          species_std
        )
      )
    }

    if (length(msgs) > 0) {
      cli::cli_warn("{paste(msgs, collapse = ' ')}", class = "ctae_merch_criteria_fallback")
    }
  }

  tibble::tibble(
    jurisdiction = "BC",
    species = species_std,
    stumpht_m = as.numeric(hit$StumpHT) / 100,
    topdbh_cm = as.numeric(hit$TopDBH),
    mindbh_cm = as.numeric(hit$MinDBH)
  )
}

.abort_missing_merch_criteria <- function(jurisdiction) {
  cli::cli_abort(
    "No merchantability criteria found for jurisdiction '{jurisdiction}'.",
    class = "ctae_missing_merch_criteria"
  )
}

# Internal helper to access merch criteria table from namespace/data.
.get_merchcrit_tbl <- function() {
  ns <- asNamespace("CanadaForestAllometry")
  # nocov start
  # Runtime-path guard: depending on loading mode (e.g., covr/devtools), merch
  # data may be resolved from namespace or from exported package data.
  if (exists("merchcrit", envir = ns, inherits = FALSE)) {
    return(get("merchcrit", envir = ns, inherits = FALSE))
  }
  # nocov end
  # Environment-compatibility fallback for unusual namespace/data loading
  # states; normal package runtime resolves `merchcrit` in namespace.
  # nocov start
  CanadaForestAllometry::merchcrit # nocov
  # nocov end
}
