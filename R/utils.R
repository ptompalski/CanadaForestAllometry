prov_codes <- tibble::tribble(
  ~province                   , ~code ,
  "Alberta"                   , "AB"  ,
  "British Columbia"          , "BC"  ,
  "Manitoba"                  , "MB"  ,
  "New Brunswick"             , "NB"  ,
  "Newfoundland and Labrador" , "NL"  ,
  "Northwest Territories"     , "NT"  ,
  "Nova Scotia"               , "NS"  ,
  "Nunavut"                   , "NU"  ,
  "Ontario"                   , "ON"  ,
  "Prince Edward Island"      , "PE"  ,
  "Quebec"                    , "QC"  ,
  "Saskatchewan"              , "SK"  ,
  "Yukon"                     , "YT"
)

prov_aliases <- tibble::tribble(
  ~alias  , ~code ,
  "PEI"   , "PE"  ,
  "P.E.I" , "PE"  ,
  "NFLD"  , "NL"  ,
  "NF"    , "NL"  ,
  "PQ"    , "QC"  ,
  "QUE"   , "QC"  ,
  "YK"    , "YT"  ,
  "NWT"   , "NT"
)

# internal
supported_provinces <- function() {
  stopifnot(exists("prov_codes", inherits = TRUE))

  prov_codes |>
    dplyr::pull(.data$code) |>
    unique() |>
    sort()
}

#' Standardize jurisdiction (province and territorial) codes
#'
#'
#'
#' @keywords internal
standardize_jurisdiction_code <- function(x) {
  x_clean <- x |>
    stringr::str_trim() |>
    stringr::str_to_upper()

  aliases <- prov_aliases$code[match(x_clean, prov_aliases$alias)]
  x_fixed <- dplyr::coalesce(aliases, x_clean)

  unknown <- setdiff(
    unique(x_fixed),
    prov_codes$code
  )

  if (length(unknown) > 0) {
    cli::cli_abort(
      "Unknown province/territory codes found: {paste(unknown, collapse = ', ')}",
      class = "ctae_invalid_jurisdiction"
    )
  }

  x_fixed
}

normalize_province_scope <- function(x) {
  # x is a list element from province_scope
  if (length(x) == 1 && identical(x[[1]], "ALL")) {
    return(supported_provinces())
  }
  unique(unlist(x))
}

select_volume_models <- function(jurisdiction) {
  prov <- standardize_jurisdiction_code(jurisdiction)

  volume_model_registry() |>
    dplyr::mutate(
      prov_vec = purrr::map(.data$province_scope, normalize_province_scope),
      supported = purrr::map_lgl(.data$prov_vec, ~ prov %in% .x)
    ) |>
    dplyr::filter(.data$supported) |>
    dplyr::arrange(.data$rank)
}


#' Standardize NFI species codes
#'
#' Converts compact codes like "PICEGLA" to "PICE.GLA". Keeps "ALL" unchanged.
#'
#' @keywords internal
standardize_species_code <- function(x, keep_all = TRUE) {
  x <- stringr::str_trim(as.character(x))
  y <- chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x) |>
    stringr::str_replace("^([A-Z]{4})([A-Z]{3})$", "\\1.\\2") |>
    stringr::str_replace("^([A-Z]{4})([A-Z]{3})([A-Z]{3})$", "\\1.\\2.\\3")

  is_ok <- is.na(y) | (keep_all & y == "ALL") |
    stringr::str_detect(y, "^[A-Z]{4}\\.[A-Z]{3}(?:\\.[A-Z]{3})?$")

  bad <- unique(y[!is_ok])
  if (length(bad) > 0) {
    rlang::abort(
      paste0(
        "Unrecognized species codes (expected code like 'PICE.GLA', 'PICE.SPP', 'PICE.MAR.AAA', ",
        "or compact 'PICEGLA' / 'PICEMARAAA'): ",
        paste(bad, collapse = ", ")
      ),
      class = "ctae_invalid_species_code"
    )
  }

  y
}

.species_lookup_candidates <- function(species) {
  if (is.na(species) || !nzchar(species)) {
    return(character())
  }
  if (species == "ALL") {
    return(species)
  }
  unique(c(species, substr(species, 1L, 8L), paste0(substr(species, 1L, 4L), ".SPP")))
}


.ecozone_key <- function(x) {
  key <- stringi::stri_trans_general(tolower(stringr::str_squish(x)), "Latin-ASCII")
  gsub(" *\\+ *", "+", key)
}

.validate_ecozone_input <- function(ecozone) {
  if ((!is.numeric(ecozone) && !is.character(ecozone) && !is.factor(ecozone)) ||
      is.complex(ecozone) || !is.null(dim(ecozone))) {
    cli::cli_abort("{.arg ecozone} must be a numeric or character vector, or a factor.")
  }
  if (anyNA(ecozone)) {
    cli::cli_abort("{.arg ecozone} cannot contain NA values.")
  }
}

standardize_ecozone <- function(ecozone) {
  if (is.null(ecozone)) {
    return(NULL)
  }
  .validate_ecozone_input(ecozone)

  codes <- ecozones$ecozone
  keys <- .ecozone_key(as.character(ecozone))
  numbers <- if (is.numeric(ecozone)) ecozone else suppressWarnings(as.numeric(keys))
  numeric_input <- if (is.numeric(ecozone)) rep(TRUE, length(ecozone)) else !is.na(numbers)
  invalid <- numeric_input & !numbers %in% codes
  if (any(invalid)) {
    bad <- unique(ecozone[invalid])
    cli::cli_abort(
      "Invalid ecozone number(s): {.val {bad}}. Use whole numbers 1-15.",
      class = "ctae_invalid_ecozone"
    )
  }

  aliases <- c(
    ac = 1L, na = 2L, sa = 3L, tp = 4L, ts = 5L,
    bs = 6L, am = 7L, mp = 8L, bp = 9L, pr = 10L,
    tc = 11L, bc = 12L, pm = 13L, mc = 14L, hp = 15L,
    "taiga plains" = 4L, "mixedwood plains" = 8L,
    "boreal plains" = 9L, "hudson plains" = 15L
  )
  lookup <- c(
    stats::setNames(
      c(codes, codes),
      .ecozone_key(c(ecozones$ecozone_name_en, ecozones$ecozone_name_fr))
    ),
    aliases
  )
  out <- as.integer(numbers)
  out[!numeric_input] <- as.integer(lookup[keys[!numeric_input]])
  if (anyNA(out)) {
    bad <- unique(ecozone[is.na(out)])
    cli::cli_abort(
      "Unknown ecozone name(s): {.val {bad}}. Use numbers 1-15, official ecozone names, or two-letter abbreviations.",
      class = "ctae_unknown_ecozone"
    )
  }
  out
}

.ecozone_fit_key <- function(ecozone, special) {
  .validate_ecozone_input(ecozone)
  special_fit <- .ecozone_key(as.character(ecozone)) == .ecozone_key(special)
  out <- rep(special, length(ecozone))
  out[!special_fit] <- as.character(standardize_ecozone(ecozone[!special_fit]))
  out
}

# Legacy Alpine Tundra (AT) spans both regions.
.bc_bec_regions <- c(
  CWH = "coastal", CDF = "coastal", MH = "coastal", CMA = "coastal",
  BG = "interior", BWBS = "interior", ESSF = "interior", ICH = "interior",
  IDF = "interior", IMA = "interior", MS = "interior", PP = "interior",
  SBPS = "interior", SBS = "interior", SWB = "interior", BAFA = "interior",
  AT = NA_character_
)

.normalize_bc_bec_zone <- function(bec_zone, extra_codes = character(),
                                   call = rlang::caller_env()) {
  bec <- toupper(trimws(as.character(bec_zone)))
  valid <- c(names(.bc_bec_regions), extra_codes)
  bad <- setdiff(unique(bec[!is.na(bec)]), valid)
  if (length(bad)) {
    cli::cli_abort(c(
      "Unknown {.arg bec_zone} code{?s}: {.val {bad}}.",
      "i" = "Valid codes: {.val {valid}}."
    ), call = call)
  }
  bec
}

.agb_warn_out_of_range <- function(x, lower, upper, fn) {
  .warn_out_of_range(
    x, lower, upper, fn,
    range_desc = "the model's reported input ranges",
    class = "CanadaForestAllometry_agb_out_of_range"
  )
}

# Each named bound has length 1 or the common length of x. NA marks an
# absent bound. Count each affected row once, even if several inputs exceed it.
.warn_out_of_range <- function(x, lower, upper, fn, range_desc, class, max_rows = 10L) {
  if (!is.list(x) || length(x) == 0L || is.null(names(x))) {
    cli::cli_abort("{.arg x} must be a non-empty named list.")
  }
  extra <- setdiff(c(names(lower), names(upper)), names(x))
  if (length(extra)) {
    cli::cli_abort("Limits supplied for unknown input{?s}: {.arg {extra}}.")
  }

  by_arg <- list()
  for (nm in names(x)) {
    v <- x[[nm]]
    lo <- lower[[nm]] %||% NA_real_
    hi <- upper[[nm]] %||% NA_real_
    out <- !is.na(v) & ((!is.na(lo) & v < lo) | (!is.na(hi) & v > hi))
    by_arg[[nm]] <- which(out)
  }
  .warn_range_rows(by_arg, fn, range_desc, class, max_rows)
}

# internal
.warn_range_rows <- function(by_arg, fn, range_desc, class, max_rows) {
  by_arg <- by_arg[lengths(by_arg) > 0L]
  if (!length(by_arg)) return(invisible(integer()))

  bullets <- vapply(names(by_arg), function(nm) {
    rows <- by_arg[[nm]]
    shown <- rows[seq_len(min(length(rows), max_rows))]
    more <- if (length(rows) > max_rows) paste0(" and ", length(rows) - max_rows, " more") else ""
    paste0(
      "`", nm, "`: ", length(rows), " row", if (length(rows) > 1L) "s" else "",
      " (", paste(shown, collapse = ", "), more, ")"
    )
  }, character(1))

  rows_all <- sort(unique(unlist(by_arg, use.names = FALSE)))
  n_out <- length(rows_all)
  names(bullets) <- rep("*", length(bullets))
  cli::cli_warn(
    c(
      "{.fn {fn}}: {n_out} row{?s} outside {range_desc}; predictions are extrapolated.",
      bullets
    ),
    class = class, by_arg = by_arg, fn = fn, range_desc = range_desc,
    max_rows = max_rows
  )
  invisible(rows_all)
}

# internal
.get_internal_data <- function(name) {
  ns <- asNamespace("CanadaForestAllometry")
  if (!exists(name, envir = ns, inherits = FALSE)) {
    rlang::abort(paste0(
      "Internal data object `",
      name,
      "` not found in namespace.\n",
      "Expected it in R/sysdata.rda (created via usethis::use_data(..., internal = TRUE))."
    ))
  }
  get(name, envir = ns, inherits = FALSE)
}


# internal
.get_package_data <- function(name) {
  env <- new.env(parent = emptyenv())
  withCallingHandlers(
    utils::data(list = name, package = "CanadaForestAllometry", envir = env),
    warning = function(w) {
      if (grepl("^data set '.*' not found$", conditionMessage(w))) {
        rlang::cnd_muffle(w)
      }
    }
  )

  if (!exists(name, envir = env, inherits = FALSE)) {
    cli::cli_abort(
      c(
        "Package dataset could not be loaded.",
        "x" = paste0("Dataset `", name, "` is not available."),
        "i" = "Rebuild and reinstall package data first."
      )
    )
  }

  get(name, envir = env, inherits = FALSE)
}


# internal
.mcdill_amateis_height <- function(age, si, base_age, a0, a1) {
  .mcdill_amateis_check_bound(si, a0, "si")
  a0 / (1 - (1 - a0 / si) * (base_age / age)^a1)
}


# internal
.mcdill_amateis_si <- function(age, height, base_age, a0, a1) {
  .mcdill_amateis_check_bound(height, a0, "height")
  a0 / (1 - (1 - a0 / height) * (age / base_age)^a1)
}

.mcdill_amateis_check_bound <- function(x, asymptote, arg) {
  rows <- which(x >= asymptote)
  if (length(rows)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be strictly below the McDill-Amateis upper asymptote in the model's height datum.",
      "i" = "Rows: {.val {rows}}; upper limits (m): {.val {rep_len(asymptote, length(x))[rows]}}."
    ), class = "cfa_si_domain")
  }
}

.si_log1mexp <- function(x) {
  close <- which(x > log(0.5))
  out <- log1p(-exp(x))
  out[close] <- log(-expm1(x[close]))
  out
}

.si_check_zero_prediction <- function(x, quantity, engine) {
  rows <- which(x == 0)
  if (length(rows)) {
    cli::cli_abort(c(
      "Zero {quantity} prediction in {.fn {engine}}; the model requires a positive result.",
      "i" = "Rows: {.val {rows}}. The inputs may cause numerical underflow."
    ), class = "cfa_si_domain")
  }
}
