assert_single_match <- function(x, component) {
  bad <- x |>
    dplyr::count(.data$.row_id, name = "n_match") |>
    dplyr::filter(.data$n_match != 1)

  if (nrow(bad) > 0) {
    rlang::abort(
      paste0(
        "v2b_fetch_params(): expected exactly 1 match per row for component '",
        component,
        "'. ",
        "Problem row_id(s): ",
        paste(bad$.row_id, collapse = ", ")
      ),
      class = "ctae_v2b_nonunique_params"
    )
  }

  x
}

v2b_component_keys <- function(component) {
  switch(
    component,
    B3 = c("juris_id", "ecozone", "genus", "species", "variety"),
    B4 = c("juris_id", "ecozone", "genus", "species", "variety"),
    B6_vol = c("juris_id", "ecozone", "genus", "species", "variety"),
    B6_tb = c("juris_id", "ecozone", "genus", "species", "variety"),
    B7_vol = c("juris_id", "ecozone", "genus", "species", "variety"),
    B7_tb = c("juris_id", "ecozone", "genus", "species", "variety"),
    # genus-level components
    B5 = c("juris_id", "ecozone", "genus"),
    B14 = c("juris_id", "ecozone", "genus"),
    rlang::abort(
      paste0("Unknown component '", component, "'."),
      class = "ctae_v2b_unknown_component"
    )
  )
}

# helper: determine which column indicates a successful join
v2b_match_marker <- function(out, p, join_cols) {
  marker <- intersect(c("source_table", "component"), names(out))
  if (length(marker) > 0) {
    return(marker[1])
  }

  candidates <- setdiff(names(p), join_cols)
  candidates <- intersect(candidates, names(out))

  if (length(candidates) == 0) {
    rlang::abort(
      "v2b_fetch_params(): could not determine match marker column (parameter table has no non-key columns).",
      class = "ctae_v2b_bad_param_table"
    )
  }

  candidates[1]
}

v2b_fetch_params <- function(
  component,
  keys,
  params_list = parameters_v2b,
  allow_variety_fallback = TRUE,
  allow_species_spp_fallback = FALSE
) {
  if (!component %in% names(params_list)) {
    rlang::abort(
      paste0(
        "v2b_fetch_params(): component '",
        component,
        "' not found in params_list."
      ),
      class = "ctae_v2b_missing_component"
    )
  }

  p <- params_list[[component]]
  join_cols <- v2b_component_keys(component)

  missing_in_keys <- setdiff(c(".row_id", join_cols), names(keys))
  if (length(missing_in_keys) > 0) {
    rlang::abort(
      paste0(
        "v2b_fetch_params(): keys missing required column(s): ",
        paste(missing_in_keys, collapse = ", ")
      ),
      class = "ctae_v2b_bad_keys"
    )
  }

  missing_in_p <- setdiff(join_cols, names(p))
  if (length(missing_in_p) > 0) {
    rlang::abort(
      paste0(
        "v2b_fetch_params(): parameter table '",
        component,
        "' missing required column(s): ",
        paste(missing_in_p, collapse = ", ")
      ),
      class = "ctae_v2b_bad_param_table"
    )
  }

  out1 <- keys |>
    dplyr::left_join(p, by = join_cols, relationship = "many-to-many")

  marker_col <- v2b_match_marker(out1, p, join_cols)
  has_match <- !is.na(out1[[marker_col]])

  if (all(has_match)) {
    out1 <- out1 |> dplyr::arrange(.data$.row_id) # keep input order
    return(assert_single_match(out1, component))
  }

  out <- out1

  # fallback 1: variety -> NA
  if (allow_variety_fallback && "variety" %in% join_cols) {
    need <- keys[!has_match, , drop = FALSE] |>
      dplyr::mutate(variety = NA_character_)

    out_fb <- need |>
      dplyr::left_join(p, by = join_cols, relationship = "many-to-many")

    out <- dplyr::bind_rows(out[has_match, , drop = FALSE], out_fb)
  }

  marker_col <- v2b_match_marker(out, p, join_cols)
  has_match2 <- !is.na(out[[marker_col]])

  if (all(has_match2)) {
    out <- out |> dplyr::arrange(.data$.row_id) # keep input order
    return(assert_single_match(out, component))
  }

  # fallback 2: species -> "SPP"
  if (allow_species_spp_fallback && all(c("species", "genus") %in% join_cols)) {
    need <- keys[!has_match2, , drop = FALSE] |>
      dplyr::mutate(species = "SPP", variety = NA_character_)

    out_fb <- need |>
      dplyr::left_join(p, by = join_cols, relationship = "many-to-many")

    out <- dplyr::bind_rows(out[has_match2, , drop = FALSE], out_fb)
    out <- out |> dplyr::arrange(.data$.row_id) # keep input order
    out <- assert_single_match(out, component)

    marker_col <- v2b_match_marker(out, p, join_cols)
    has_match3 <- !is.na(out[[marker_col]])

    if (all(has_match3)) return(out)
  }

  # improved missing rows: include species_nfi for user-friendly reporting
  missing_rows <- out |>
    dplyr::filter(!has_match2) |>
    dplyr::select(
      ".row_id",
      "juris_id",
      "ecozone",
      "species_nfi",
      "genus",
      dplyr::any_of(c("species", "variety"))
    ) |>
    dplyr::distinct()

  rlang::abort(
    paste0(
      "v2b_fetch_params(): no parameters found for component '",
      component,
      "' for some rows.\n",
      paste(
        utils::capture.output(print(utils::head(missing_rows, 10))),
        collapse = "\n"
      )
    ),
    class = "ctae_v2b_missing_params"
  )
}

v2b_split_species_nfi <- function(species_nfi) {
  parts <- stringr::str_split_fixed(species_nfi, "\\.", 3)

  genus <- parts[, 1]
  spp <- parts[, 2]
  var <- parts[, 3]
  spp[is.na(genus)] <- NA_character_
  var[var == ""] <- NA_character_

  tibble::tibble(
    genus = genus,
    species = spp,
    variety = var
  )
}

v2b_build_keys <- function(species, jurisdiction, ecozone) {
  ecozone <- as.integer(standardize_ecozone(ecozone))
  juris_id <- standardize_jurisdiction_code(jurisdiction)

  species_nfi <- standardize_species_code(species, keep_all = FALSE)
  sp <- v2b_split_species_nfi(species_nfi)

  tibble::tibble(
    .row_id = seq_along(species),
    juris_id = juris_id,
    ecozone = ecozone,
    species_nfi = species_nfi,
    genus = sp$genus,
    species = sp$species,
    variety = sp$variety
  )
}


# ---- math helpers ------------------------------------------------------------

v2b_stem_merch <- function(vol_merchantable, a, b) {
  vol_merchantable <- as.numeric(vol_merchantable)
  a <- as.numeric(a)
  b <- as.numeric(b)

  dplyr::if_else(
    is.na(vol_merchantable) | is.na(a) | is.na(b),
    NA_real_,
    a * (vol_merchantable^b)
  )
}

v2b_expansion_factor <- function(stem, a, b, k, cap) {
  stem <- as.numeric(stem)
  a <- as.numeric(a)
  b <- as.numeric(b)
  k <- as.numeric(k)
  cap <- as.numeric(cap)

  f <- dplyr::if_else(
    is.na(stem) | is.na(a) | is.na(b) | is.na(k),
    NA_real_,
    k + a * (stem^b)
  )

  pmax(1, pmin(f, dplyr::coalesce(cap, Inf)))
}

# ---- wrapper: volume -> stem biomass -----------------------------------------

v2b_stem_biomass <- function(vol_merchantable, keys) {
  # fetch required params
  p3 <- v2b_fetch_params("B3", keys, allow_variety_fallback = TRUE)
  p4 <- v2b_fetch_params("B4", keys, allow_variety_fallback = TRUE)

  # Eq1
  b_m <- v2b_stem_merch(vol_merchantable = vol_merchantable, a = p3$a, b = p3$b)

  # Eq2
  f_nm <- v2b_expansion_factor(
    stem = b_m,
    a = p4$a,
    b = p4$b,
    k = p4$k,
    cap = p4$cap
  )
  b_nm <- f_nm * b_m
  b_n <- b_nm - b_m

  # Sapling params (B5) are genus-level and may be missing -> left-join, compute where present
  p5_tbl <- parameters_v2b$B5

  # keep only needed columns to avoid collisions
  p5_tbl <- p5_tbl |>
    dplyr::select("juris_id", "ecozone", "genus", "a", "b", "k", "cap")

  k5 <- keys |>
    dplyr::select(".row_id", "juris_id", "ecozone", "genus") |>
    dplyr::left_join(
      p5_tbl,
      by = c("juris_id", "ecozone", "genus"),
      relationship = "many-to-many"
    ) |>
    dplyr::arrange(.data$.row_id)

  # If B5 has multiple matches, fail early (should not happen if table is clean)
  k5 <- assert_single_match(k5, "B5")

  has_sapling <- !is.na(k5$a) & !is.na(k5$b) & !is.na(k5$k)

  f_s <- v2b_expansion_factor(
    stem = b_nm,
    a = k5$a,
    b = k5$b,
    k = k5$k,
    cap = k5$cap
  )

  b_s <- dplyr::if_else(
    has_sapling,
    (f_s * b_nm) - b_nm,
    0
  )

  # Return computed columns ONLY (safe for unnest)
  tibble::tibble(
    b_m = b_m,
    b_n = b_n,
    b_nm = b_nm,
    b_s = b_s,
    f_nm = f_nm,
    f_s = f_s,
    has_sapling = has_sapling
  )
}

# ---- proportion helpers -----------------------------------------------------

v2b_props_from_table6 <- function(
  x,
  a1,
  a2,
  a3,
  b1,
  b2,
  b3,
  c1,
  c2,
  c3
) {
  offset <- 5

  # Boudewyn Eqs. 4–7 (Table 6): multinomial-logit-style proportions
  x <- as.numeric(x)
  lx <- log(x + offset)

  p_a <- exp(a1 + a2 * x + a3 * lx)
  p_b <- exp(b1 + b2 * x + b3 * lx)
  p_c <- exp(c1 + c2 * x + c3 * lx)

  den <- 1 + p_a + p_b + p_c

  tibble::tibble(
    p_sw = 1 / den,
    p_sb = p_a / den,
    p_br = p_b / den,
    p_fl = p_c / den
  )
}

#' Boudewyn biomass component proportions (Tables 6–7)
#'
#' Compute component proportions (stemwood, bark, branches, foliage) using the
#' multinomial-logit models (Table 6) and bounds (Table 7), either as a function
#' of merchantable volume ("vol") or total aboveground biomass ("agb").
#'
#' @param x Nonnegative finite numeric vector (or NA). Input to the proportion models:
#'   merchantable volume (m³/ha) when value_type = "vol", or total biomass (t/ha)
#'   when value_type = "agb".
#' @param value_type One of "vol" or "agb".
#' @param species Character vector. NFI species codes (e.g., "PICE.MAR").
#' @param jurisdiction Character vector. Jurisdiction code (e.g., "AB").
#' @param ecozone Ecozone code (1–15, number or string), English or French
#'   name, or two-letter abbreviation (e.g. `"BP"` for Boreal Plains),
#'   matched without regard to case or accents.
#' @param renormalize Logical. If TRUE (default), normalize proportions to sum
#'   to 1, removing any rounding error in the Table 7 values.
#' @param clamp_x Logical. If TRUE, return \code{x_used}, the input limited to
#'   the Table 7 calibration range, and suppress the out-of-range warning.
#'   This does not change the proportions.
#' @details
#' Table 6 is used within the calibration range (including its endpoints).
#' Below or above that range, the corresponding Table 7 boundary proportions
#' are used, regardless of \code{clamp_x}. When no bounds are supplied for a
#' fit, Table 6 is used without boundary substitution.
#' The four vector inputs must have compatible lengths: length-one inputs
#' are recycled, and zero-length inputs are compatible only with lengths
#' zero or one and produce zero rows.
#'
#' @return Tibble with p_sw, p_sb, p_br, p_fl and optional x_used.
#' \describe{
#'   \item{p_sw}{Proportion of total biomass in stem wood.}
#'   \item{p_sb}{Proportion of total biomass in bark.}
#'   \item{p_br}{Proportion of total biomass in branches.}
#'   \item{p_fl}{Proportion of total biomass in foliage.}
#' }
#' @seealso \code{\link{v2b}()}
#' @examples
#' # ---- Volume-based proportions (most common use) ---------------------------
#'
#' # Single stand
#' agb_component_proportions(
#'   x = 350,
#'   value_type = "vol",
#'   species = "PICE.MAR",
#'   jurisdiction = "AB",
#'   ecozone = 6
#' )
#'
#'
#' # ---- Biomass-based proportions --------------------------------------------
#'
#' agb_component_proportions(
#'   x = 120,
#'   value_type = "agb",
#'   species = "PICE.MAR",
#'   jurisdiction = "AB",
#'   ecozone = 6
#' )
#'
#'
#' # ---- Vectorized / tidyverse workflow --------------------------------------
#'
#' library(dplyr)
#' library(tidyr)
#'
#' stands <- tibble::tibble(
#'   stand_id = 1:3,
#'   vol_merchantable = c(120, 350, 300),
#'   species = c("PICE.MAR", "PSEU.MEN", "PINU.BAN"),
#'   jurisdiction = c("AB", "BC", "ON"),
#'   ecozone = c(5, 13, 6)
#' )
#'
#' stands |>
#'   mutate(
#'     props = agb_component_proportions(
#'       x = vol_merchantable,
#'       value_type = "vol",
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       ecozone = ecozone
#'     )
#'   ) |>
#'   unnest(props)
#' @export
agb_component_proportions <- function(
  x,
  value_type = c("vol", "agb"),
  species,
  jurisdiction,
  ecozone,
  renormalize = TRUE,
  clamp_x = FALSE
) {
  value_type <- match.arg(value_type)
  if (is.logical(x) && is.null(dim(x)) && all(is.na(x))) {
    x <- as.numeric(x)
  }
  assert_numeric_vec(x, "x", gte = 0, allow_na = TRUE, allow_nan = FALSE)
  inputs <- recycle_model_inputs(
    x = x,
    species = species,
    jurisdiction = jurisdiction,
    ecozone = ecozone
  )
  keys <- v2b_build_keys(inputs$species, inputs$jurisdiction, inputs$ecozone)

  v2b_proportions(inputs$x, keys, value_type, renormalize, clamp_x)
}

v2b_proportions <- function(x, keys, value_type, renormalize, clamp_x) {
  x <- as.numeric(x)
  comp6 <- if (value_type == "vol") "B6_vol" else "B6_tb"
  comp7 <- if (value_type == "vol") "B7_vol" else "B7_tb"

  p6 <- v2b_fetch_params(comp6, keys, allow_variety_fallback = TRUE)
  p7 <- v2b_fetch_params(comp7, keys, allow_variety_fallback = TRUE)

  below <- which(x < p7$x_min)
  above <- which(x > p7$x_max)
  outside <- c(below, above)

  if (!clamp_x && length(outside)) {
    rlang::warn(
      paste0(
        "Some inputs are outside the calibration range of the Boudewyn proportion models (Table 7). ",
        "Table 7 boundary proportions are used. Set clamp_x = TRUE to acknowledge this."
      ),
      class = "ctae_v2b_extrapolation"
    )
  }

  # Table 7 replaces predictions outside the domain, so do not extrapolate Table 6.
  x_eval <- x
  x_eval[outside] <- NA_real_
  props <- v2b_props_from_table6(
    x = x_eval,
    a1 = p6$a1,
    a2 = p6$a2,
    a3 = p6$a3,
    b1 = p6$b1,
    b2 = p6$b2,
    b3 = p6$b3,
    c1 = p6$c1,
    c2 = p6$c2,
    c3 = p6$c3
  )
  for (component in names(props)) {
    props[[component]][below] <- p7[[paste0(component, "_low")]][below]
    props[[component]][above] <- p7[[paste0(component, "_high")]][above]
  }
  if (renormalize) {
    totals <- rowSums(props)
    props <- dplyr::mutate(
      props,
      dplyr::across(dplyr::everything(), ~ .x / totals)
    )
  }
  if (clamp_x) {
    x[below] <- p7$x_min[below]
    x[above] <- p7$x_max[above]
    props$x_used <- x
  }
  props
}

v2b_biomass_components <- function(stem, props) {
  b_stem_total <- stem$b_nm + stem$b_s
  b_total <- b_stem_total / props$p_sw

  out <- tibble::tibble(
    b_total = b_total,
    b_bark = b_total * props$p_sb,
    b_branches = b_total * props$p_br,
    b_foliage = b_total * props$p_fl,
    p_sw = props$p_sw,
    p_sb = props$p_sb,
    p_br = props$p_br,
    p_fl = props$p_fl,
    b_stem_total = b_stem_total
  )

  if ("x_used" %in% names(props)) {
    out <- dplyr::mutate(out, volume_used = props$x_used)
  }

  out
}


#' Convert volume to aboveground biomass components (Boudewyn et al. 2007)
#'
#' High-level wrapper for the Boudewyn et al. (2007) model-based volume-to-biomass
#' conversion for live trees. Given gross merchantable volume per hectare, the
#' function:
#' \enumerate{
#'   \item converts volume to stem wood biomass components (Tables 3--5; Eqs. 1--3),
#'   \item computes biomass proportions using the volume-based multinomial-logit
#'         models (Table 6; Eqs. 4--7),
#'   \item substitutes the Table 7 boundary proportions outside the calibration
#'         range,
#'   \item returns total aboveground biomass and components (bark, branches, foliage).
#' }
#'
#' The four vector inputs must have compatible lengths: length-one inputs
#' are recycled, and zero-length inputs are compatible only with lengths
#' zero or one and produce zero rows. The function can be used inside
#' \code{dplyr::mutate()} (typically followed by \code{tidyr::unnest()}).
#'
#' @param vol_merchantable Nonnegative finite numeric vector (or NA). Gross
#'   merchantable volume (m³/ha).
#' @param species Character vector. NFI species codes (e.g., \code{"PICE.MAR"}).
#'   Genus-level codes (\code{"PICE.SPP"}) and variety-level codes
#'   (\code{"PICE.MAR.AAA"}) are supported.
#' @param jurisdiction Character vector. Jurisdiction code (e.g., \code{"AB"}).
#' @param ecozone Ecozone code (1–15, number or string), English or French
#'   name, or two-letter abbreviation (e.g. `"BP"` for Boreal Plains),
#'   matched without regard to case or accents.
#' @param include_props Logical. If TRUE, include biomass proportions
#'   (\code{p_sw}, \code{p_sb}, \code{p_br}, \code{p_fl}) in the output.
#' @param include_intermediates Logical. If TRUE, include intermediate stem-biomass
#'   quantities (\code{b_m}, \code{b_n}, \code{b_nm}, \code{b_s}) and factors
#'   (\code{f_nm}, \code{f_s}, \code{has_sapling}, \code{b_stem_total}).
#' @param renormalize Logical. If TRUE (default), normalize proportions to sum
#'   to 1, removing any rounding error in the Table 7 values.
#' @param clamp_x Logical. If TRUE, suppress the out-of-range proportion warning
#'   and include \code{volume_used} (the input limited to the Table 7 range)
#'   when \code{include_intermediates = TRUE}. This does not change predictions.
#'
#' @details
#' The stemwood expansion factors cannot be less than 1, since adding
#' non-merchantable or sapling stemwood cannot reduce stemwood biomass.
#'
#' Table 6 is used within the calibration range (including its endpoints).
#' Below or above that range, the corresponding Table 7 boundary proportions
#' are used, regardless of \code{clamp_x}. Stemwood biomass is always calculated
#' from the supplied volume, not \code{volume_used}.
#'
#' @return A tibble with one row per input observation. By default includes:
#' \describe{
#'   \item{b_total}{Total aboveground tree biomass (t/ha).}
#'   \item{b_bark}{Bark biomass (t/ha).}
#'   \item{b_branches}{Branch biomass (t/ha).}
#'   \item{b_foliage}{Foliage biomass (t/ha).}
#' }
#' Additional columns are included when \code{include_props} and/or
#' \code{include_intermediates} are TRUE.
#'
#' @references
#' Boudewyn, P. A., Song, X., Magnussen, S., and Gillis, M. D. (2007).
#' Model-based, volume-to-biomass conversion for forested and vegetated land
#' in Canada. Canadian Forest Service, Information Report BC-X-411, p. 12
#' (stemwood expansion limits) and Appendix 2, Table 7 (boundary proportions).
#' \url{https://ostrnrcan-dostrncan.canada.ca/handle/1845/221201}
#'
#' @examples
#' # Single case (one stand)
#' v2b(
#'   vol_merchantable = 350,
#'   species = "PSEU.MEN",
#'   jurisdiction = "BC",
#'   ecozone = 13
#' )
#'
#' # Include proportions and intermediate quantities used in the calculation
#' v2b(
#'   vol_merchantable = 350,
#'   species = "PSEU.MEN",
#'   jurisdiction = "BC",
#'   ecozone = 13,
#'   include_props = TRUE,
#'   include_intermediates = TRUE
#' )
#'
#' # Tidyverse workflow: compute biomass for multiple stands
#' # (one row per stand) and bind results as new columns.
#' library(dplyr)
#' library(tidyr)
#'
#' stands <- tibble::tibble(
#'   stand_id = 1:3,
#'   vol_merchantable = c(120, 350, 300),
#'   species = c("PICE.MAR", "PSEU.MEN", "PINU.BAN"),
#'   jurisdiction = c("AB", "BC", "ON"),
#'   ecozone = c(5, 13, 6)
#' )
#'
#' stands |>
#'   mutate(
#'     v2b = v2b(
#'       vol_merchantable = vol_merchantable,
#'       species = species,
#'       jurisdiction = jurisdiction,
#'       ecozone = ecozone,
#'       include_props = TRUE
#'     )
#'   ) |>
#'   unnest(v2b)
#'
#' @export
v2b <- function(
  vol_merchantable,
  species,
  jurisdiction,
  ecozone,
  include_props = FALSE,
  include_intermediates = FALSE,
  renormalize = TRUE,
  clamp_x = FALSE
) {
  if (
    is.logical(vol_merchantable) &&
      is.null(dim(vol_merchantable)) &&
      all(is.na(vol_merchantable))
  ) {
    vol_merchantable <- as.numeric(vol_merchantable)
  }
  assert_numeric_vec(
    vol_merchantable,
    "vol_merchantable",
    gte = 0,
    allow_na = TRUE,
    allow_nan = FALSE
  )
  inputs <- recycle_model_inputs(
    vol_merchantable = vol_merchantable,
    species = species,
    jurisdiction = jurisdiction,
    ecozone = ecozone
  )
  keys <- v2b_build_keys(inputs$species, inputs$jurisdiction, inputs$ecozone)

  stem <- v2b_stem_biomass(inputs$vol_merchantable, keys)
  props <- v2b_proportions(
    inputs$vol_merchantable,
    keys,
    "vol",
    renormalize,
    clamp_x
  )
  out <- dplyr::bind_cols(stem, v2b_biomass_components(stem, props))

  # minimal default output
  keep <- c("b_total", "b_bark", "b_branches", "b_foliage")

  if (isTRUE(include_props)) {
    keep <- c(keep, "p_sw", "p_sb", "p_br", "p_fl")
  }

  if (isTRUE(include_intermediates)) {
    keep <- c(
      keep,
      "b_m",
      "b_n",
      "b_nm",
      "b_s",
      "f_nm",
      "f_s",
      "has_sapling",
      "b_stem_total"
    )

    # optionally include volume_used if clamping is enabled and the column exists
    if ("volume_used" %in% names(out)) keep <- c(keep, "volume_used")
  }

  out |>
    dplyr::select(dplyr::all_of(unique(keep)))
}
