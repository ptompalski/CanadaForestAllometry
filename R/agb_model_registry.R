.agb_registry_row <- function(
    model, scope, jurisdictions, species, required_predictors,
    id = model, ecozones = integer(), fixed_args = list(),
    optional_predictors = character(), weight_basis = "oven_dry",
    components = "agb_total"
) {
  tibble::tibble(
    model_id = id,
    engine = paste0("agb_", model),
    scope = scope,
    jurisdictions = list(jurisdictions),
    ecozones = list(ecozones),
    species = list(sort(unique(species))),
    required_predictors = list(required_predictors),
    optional_predictors = list(optional_predictors),
    fixed_args = list(fixed_args),
    weight_basis = list(weight_basis),
    components = list(components)
  )
}

.agb_flade_registry <- function(p) {
  keys <- c("plant_group", "predictor", "fit")
  fits <- unique(p[keys])
  lapply(seq_len(nrow(fits)), function(i) {
    group <- fits$plant_group[i]
    predictor <- fits$predictor[i]
    fit <- fits$fit[i]
    variant <- tolower(fit)
    rows <- p[p$plant_group == group & p$predictor == predictor & p$fit == fit, ]
    id <- paste("flade2020", group, predictor, variant, sep = "_")
    fixed <- list(variant = variant, plant_group = group, predictor = predictor)

    regional <- !is.na(rows$ecozone)
    named <- is.na(rows$nfi_species) & !regional & !.flade_is_pooled(rows$source_group)
    base <- .agb_registry_row(
      "flade2020", "regional", "NT",
      c(stats::na.omit(rows$nfi_species), rows$source_group[named]),
      "measurement", id = id, fixed_args = fixed,
      ecozones = if (group == "tree") 4L else c(4L, 5L)
    )
    specific <- lapply(standardize_ecozone(unique(rows$ecozone[regional])), function(zone) {
      .agb_registry_row(
        "flade2020", "regional", "NT", character(), "measurement",
        id = paste(id, zone, sep = "_"), ecozones = zone,
        fixed_args = c(fixed, list(ecozone = zone))
      )
    })
    dplyr::bind_rows(c(list(base), specific))
  })
}

#' Registry of tree and shrub aboveground biomass models
#'
#' Lists the implemented allometric fits, their inputs and documented scope.
#' This is discovery metadata, not a prediction dispatcher.
#'
#' @return A tibble with a unique `model_id`, exported `engine` name, and
#'   `scope` (`"national"`, `"regional"`, or `"local"`). List columns contain
#'   `jurisdictions` (calibration areas or `"ALL"` for national fits),
#'   `ecozones` (numeric ecozone codes where the fit's scope is expressed by
#'   ecozone), `species` (taxon or named pool selectors, empty for an unnamed
#'   pooled fit), `required_predictors`, `optional_predictors`, `fixed_args`
#'   (arguments selecting the fit), `weight_basis`, and `components`
#'   (biomass output column names, some of which can be `NA`).
#'   Jurisdictions and ecozones describe scope, not blanket applicability
#'   within those areas. See each model's help for input units, calibration
#'   ranges, and component availability.
#'
#' @seealso [find_agb_models()] to filter the registry.
#' @examples
#' agb_model_registry()[c("model_id", "engine", "scope")]
#' @export
agb_model_registry <- function() {
  params <- function(model) .get_internal_data(paste0("parameters_", model))
  species <- function(model) unique(params(model)$nfi_species)
  agb <- function(x) paste0("agb_", x)
  stem_crown <- agb(c("stem_wood", "stem_bark", "stem", "branches", "foliage", "crown", "total"))
  dry_fresh <- c("oven_dry", "fresh")
  by_height <- c("dbh", "dbh_height")
  predictors <- function(variant) c("DBH", if (variant == "dbh_height") "height")
  campbell <- unique(params("Campbell1985")[c("study_area", "jurisdiction", "variant")])

  rows <- c(
    list(
      .agb_registry_row(
        "casehall2008", "regional", c("AB", "SK", "MB", "NT", "YT"),
        species("CaseHall2008"), "DBH", ecozones = c(4L, 6L, 9L, 12L)
      ),
      .agb_registry_row(
        "freedman1982", "regional", "NS", species("Freedman1982"), "DBH",
        weight_basis = dry_fresh, components = agb(c(
          "merch_stem_wood", "merch_stem_bark", "merch_stem", "stem_wood", "stem_bark",
          "stem", "dead_branches", "live_branches", "foliage", "crown_1", "crown_2", "total"
        ))
      ),
      .agb_registry_row(
        "ker1980", "regional", "NS", species("Ker1980b"), "DBH",
        weight_basis = dry_fresh, components = stem_crown
      )
    ),
    lapply(by_height, function(variant) {
      model <- if (variant == "dbh") "DBH" else "DBHHT"
      p <- params("LambertUng")
      .agb_registry_row(
        "lambert_ung", "national", "ALL", p$species[p$model == model], predictors(variant),
        id = paste0("lambert_ung_", variant), fixed_args = list(variant = variant),
        components = c("Bwood", "Bbark", "Bstem", "Bfoliage", "Bbranches", "Bcrown", "Btotal")
      )
    }),
    lapply(seq_len(nrow(campbell)), function(i) {
      area <- campbell$study_area[i]
      variant <- campbell$variant[i]
      .agb_registry_row(
        "campbell1985", "local", campbell$jurisdiction[i], species("Campbell1985"),
        predictors(variant), id = paste("campbell1985", area, variant, sep = "_"),
        fixed_args = list(study_area = area, variant = variant)
      )
    }),
    lapply(by_height, function(variant) {
      .agb_registry_row(
        "ker1984", "regional", c("NB", "NS"), species("Ker1984"), predictors(variant),
        id = paste0("ker1984_", variant), fixed_args = list(variant = variant),
        weight_basis = dry_fresh, components = stem_crown
      )
    }),
    lapply(unique(params("MarshallWang1995")$variant), function(variant) {
      .agb_registry_row(
        "marshallwang1995", "local", "BC", species("MarshallWang1995"),
        c("DBH", "height", if (variant == "psp") "crown_width"),
        id = paste0("marshallwang1995_", variant), fixed_args = list(variant = variant),
        components = agb(c("stem_wood", "stem_bark", "branches", "foliage",
                           "stump_wood", "stump_bark", "crown", "total"))
      )
    }),
    lapply(unique(params("BondLamberty2002")$variant), function(variant) {
      .agb_registry_row(
        "bondlamberty2002", "regional", "MB", species("BondLamberty2002"),
        c(if (variant == "dbh") "DBH" else "D0", "stand_age"),
        id = paste0("bondlamberty2002_", variant), fixed_args = list(variant = variant),
        components = agb(c("stem", "branches", "branches_new", "branches_old", "foliage",
                           "foliage_new", "foliage_old", "wood", "total"))
      )
    }),
    lapply(split(params("Xing2019"), params("Xing2019")$fit), function(p) {
      variant <- p$fit[[1L]]
      .agb_registry_row(
        "xing2019", "regional", "AB", p$nfi_species, "DBH",
        id = paste0("xing2019_", variant), fixed_args = list(variant = variant),
        optional_predictors = "height",
        components = c(agb(c("stem", "branches", "foliage", "total")),
                       "belowground_biomass", "total_biomass")
      )
    }),
    .agb_flade_registry(params("Flade2020")),
    lapply(split(params("Xu2021"), params("Xu2021")$climate_predictor), function(p) {
      climate <- p$climate_predictor[[1L]]
      .agb_registry_row(
        "xu2021", "national", "ALL", p$nfi_species, c("DBH", climate),
        id = paste0("xu2021_", tolower(climate))
      )
    }),
    .agb_voicu_registry(params("Voicu2026"))
  )
  dplyr::bind_rows(unname(rows))
}

.agb_voicu_registry <- function(p) {
  fits <- unique(p[c("model", "ecozone")])
  variants <- c(DBH = "dbh", BD = "bd", "DBH-H" = "dbh_height", "BD-H" = "bd_height")
  # Jurisdictions of sampled trees by ecozone in workbook v1.0.2_BSIT.
  jurisdictions <- list(BP = c("AB", "SK"), TP = "NT", "BP+TP" = c("AB", "SK", "NT"))
  lapply(seq_len(nrow(fits)), function(i) {
    variant <- variants[[fits$model[i]]]
    zone <- fits$ecozone[i]
    zones <- if (zone == "BP+TP") c(4L, 9L) else standardize_ecozone(zone)
    predictors <- c(if (startsWith(variant, "dbh")) "DBH" else "BD",
                    if (endsWith(variant, "_height")) "height")
    .agb_registry_row(
      "voicu2026", "regional", jurisdictions[[zone]], p$nfi_species, predictors,
      id = paste("voicu2026", variant, if (zone == "BP+TP") "pooled" else tolower(zone), sep = "_"),
      ecozones = zones, fixed_args = list(variant = variant, ecozone = zone),
      components = paste0("agb_", c("stem_wood", "stem_bark", "branches", "foliage", "total"))
    )
  })
}

#' Find aboveground biomass models
#'
#' Filters [agb_model_registry()] without running the models. Predicted-tree
#' eligibility, local calibration conditions, and input values are not checked.
#'
#' @param jurisdiction Optional single province or territory code. Includes
#'   national fits and fits listing that jurisdiction.
#' @param species Optional single NFI code or named species pool. Matches
#'   explicit species selectors only, ignoring case; unnamed pooled fits are
#'   not returned when a species is supplied.
#' @param available Optional vector of available predictor names. If supplied,
#'   every required predictor must be in this vector.
#' @param weight_basis Optional `"oven_dry"` or `"fresh"`.
#' @param ecozone Optional single ecozone code, name, or two-letter
#'   abbreviation. Matches only fits listing that ecozone in their scope;
#'   a pooled fit can list more than one ecozone. In code order (1–15),
#'   abbreviations are `AC`, `NA`, `SA`, `TP`, `TS`, `BS`, `AM`, `MP`, `BP`,
#'   `PR`, `TC`, `BC`, `PM`, `MC`, and `HP`.
#' @return A filtered tibble with the same columns as [agb_model_registry()].
#' @examples
#' find_agb_models(species = "LARI.LAR", available = c("DBH", "MAT"))
#' find_agb_models("NT", available = "measurement", ecozone = "TS")
#' @export
find_agb_models <- function(
    jurisdiction = NULL, species = NULL, available = NULL,
    weight_basis = NULL, ecozone = NULL
) {
  out <- agb_model_registry()
  if (!is.null(species)) {
    if (is.factor(species)) species <- as.character(species)
    assert_chr_scalar(species, "species")
    key <- tolower(trimws(species))
    selectors <- lapply(out$species, tolower)
    if (!key %in% unlist(selectors, use.names = FALSE)) {
      key <- tolower(standardize_species_code(species))
    }
    out <- out[vapply(selectors, function(x) key %in% x, logical(1)), ]
  }
  if (!is.null(jurisdiction)) {
    assert_chr_scalar(jurisdiction, "jurisdiction")
    jurisdiction <- standardize_jurisdiction_code(jurisdiction)
    out <- out[vapply(out$jurisdictions, function(x) any(c("ALL", jurisdiction) %in% x), logical(1)), ]
  }
  if (!is.null(available)) {
    if (!is.character(available) || !is.null(dim(available)) ||
        anyNA(available) || any(!nzchar(available))) {
      cli::cli_abort("{.arg available} must be a character vector of predictor names.")
    }
    out <- out[vapply(out$required_predictors, function(x) all(x %in% available), logical(1)), ]
  }
  if (!is.null(weight_basis)) {
    weight_basis <- rlang::arg_match(weight_basis, c("oven_dry", "fresh"))
    out <- out[vapply(out$weight_basis, function(x) weight_basis %in% x, logical(1)), ]
  }
  if (!is.null(ecozone)) {
    if (length(ecozone) != 1L) cli::cli_abort("{.arg ecozone} must be length one.")
    code <- standardize_ecozone(ecozone)
    out <- out[vapply(out$ecozones, function(x) code %in% x, logical(1)), ]
  }
  out
}
