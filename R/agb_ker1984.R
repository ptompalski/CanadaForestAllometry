#' Aboveground tree biomass in New Brunswick and Nova Scotia
#'
#' Predicts fresh or oven-dry live aboveground biomass using the additive
#' system in Ker (1984), Table 2 and Appendix I.
#'
#' @param DBH Numeric vector of diameters outside bark at 1.30 m above ground,
#'   in cm. Values must be positive and finite.
#' @param height Numeric vector of finite total tree heights of at least
#'   1.30 m. Required for `"dbh_height"`; leave `NULL` for `"dbh"`.
#' @param species Character vector or factor of NFI species codes: `ABIE.BAL`, `PICE.GLA`,
#'   `PICE.RUB`, `PICE.MAR`, `PINU.BAN`, `ACER.RUB`, `BETU.PAP`, or `POPU.TRE`.
#'   Compact codes are accepted. Red and black spruce use the same fit.
#' @param variant One of `"dbh"` or `"dbh_height"`. Defaults to `"dbh"` when
#'   `height` is `NULL` and to `"dbh_height"` otherwise.
#' @param weight_basis One of `"oven_dry"` (default) or `"fresh"`.
#'
#' @return A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_stem`,
#'   `agb_branches`, `agb_foliage`, `agb_crown`, and `agb_total`, in kg per
#'   tree. Stem estimates include the stump and top.
#'
#' @details
#' Tree inputs must have a common length or length one (recycled). For crown
#' components without a DBH-and-height fit, the source uses the DBH-only
#' coefficients. Fresh crown weight is apportioned using the predicted
#' oven-dry branch and foliage proportions. Oven-dry total is the sum of
#' bole and crown, not the independently fitted total in Tables 10–16.
#'
#' Exact species-specific sample minima and maxima are not reported. The
#' function warns if a predicted component is negative or if its fresh weight
#' is below its oven-dry weight, and returns the predictions unchanged.
#'
#' @references
#' Ker, M. F. (1984). Biomass equations for seven major Maritimes tree
#' species. Information Report M-X-148. Canadian Forestry Service,
#' Maritimes Forest Research Centre, Fredericton, NB.
#' @seealso [agb_ker1980()] for Cumberland County, Nova Scotia, and
#'   [agb_lambert_ung()] for national biomass equations.
#' @family aboveground biomass models
#' @examples
#' agb_ker1984(c(12, 24), species = "ABIE.BAL")
#' agb_ker1984(20, 13, c("PICE.GLA", "ACER.RUB"), weight_basis = "fresh")
#' @export
agb_ker1984 <- function(
    DBH,
    height = NULL,
    species,
    variant = if (is.null(height)) "dbh" else "dbh_height",
    weight_basis = c("oven_dry", "fresh")
) {
  variant <- rlang::arg_match(variant, c("dbh", "dbh_height"))
  weight_basis <- rlang::arg_match(weight_basis)
  if (any(vapply(list(DBH, height, species), function(x) !is.null(dim(x)), logical(1)))) {
    cli::cli_abort("Tree inputs must be vectors.")
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  if (!(is.character(species) || is.factor(species))) {
    cli::cli_abort("{.arg species} must be a character vector or factor.")
  }
  inputs <- list(DBH = DBH, species = standardize_species_code(species))
  if (variant == "dbh_height") {
    assert_numeric_vec(height, "height", gte = 1.3)
    inputs$height <- height
  } else if (!is.null(height)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg height}.")
  }

  params <- .get_internal_data("parameters_Ker1984")
  assert_choice(inputs$species, "species", unique(params$nfi_species), multiple = TRUE)
  n <- if (any(lengths(inputs) == 0L)) 0L else max(lengths(inputs))
  x <- do.call(assert_len_compat, c(inputs, list(.n = n)))
  rows <- seq_len(n)
  DBH <- x$DBH[rows]

  used <- params[params$component_index != 14L, ]
  fits <- split(used, used$component_index)
  biomass <- lapply(fits, function(p) {
    p <- p[match(x$species[rows], p$nfi_species), ]
    if (variant == "dbh") {
      return(p$dbh_a * DBH^p$dbh_b)
    }
    dplyr::coalesce(p$dbh_height_a, p$dbh_a) *
      DBH^dplyr::coalesce(p$dbh_height_b, p$dbh_b) *
      x$height[rows]^dplyr::coalesce(p$dbh_height_c, 0)
  })

  dry_crown <- biomass[["25"]] + biomass[["26"]]
  dry_total <- biomass[["15"]] + dry_crown
  fitted <- c(unlist(biomass, use.names = FALSE), dry_total)
  if (any(!is.finite(fitted) | fitted <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite fitted biomass.")
  }

  dry <- tibble::tibble(
    agb_stem_wood = biomass[["16"]],
    agb_stem_bark = biomass[["15"]] - biomass[["16"]],
    agb_stem = biomass[["15"]],
    agb_branches = biomass[["25"]],
    agb_foliage = biomass[["26"]],
    agb_crown = dry_crown,
    agb_total = dry_total
  )
  fresh_crown <- biomass[["1"]] - biomass[["2"]]
  fresh_branches <- fresh_crown * (dry$agb_branches / dry_crown)
  fresh <- tibble::tibble(
    agb_stem_wood = biomass[["3"]],
    agb_stem_bark = biomass[["2"]] - biomass[["3"]],
    agb_stem = biomass[["2"]],
    agb_branches = fresh_branches,
    agb_foliage = fresh_crown - fresh_branches,
    agb_crown = fresh_crown,
    agb_total = biomass[["1"]]
  )
  if (any(dry < 0 | fresh < 0 | fresh < dry)) {
    cli::cli_warn(
      "The Ker equations predicted negative biomass or fresh biomass below oven-dry biomass.",
      class = "CanadaForestAllometry_agb_nonphysical_prediction"
    )
  }

  if (weight_basis == "oven_dry") dry else fresh
}
