#' Aboveground tree biomass in Cumberland County, Nova Scotia
#'
#' Predicts oven-dry or fresh aboveground weight using the corrected
#' DBH-only equations for ten tree species in Ker (1980), Tables 1–10.
#'
#' @param DBH Numeric vector of diameters outside bark at 1.3 m above ground,
#'   in cm. Values must be positive and finite.
#' @param species Character vector of NFI species codes. Supported codes are
#'   `ABIE.BAL`, `PICE.GLA`, `PICE.MAR`, `PINU.BAN`, `PINU.RES`, `LARI.LAR`,
#'   `ACER.RUB`, `BETU.PAP`, `POPU.TRE`, and `BETU.POP`. Compact codes such as
#'   `"ABIEBAL"` are also accepted.
#' @param weight_basis One of `"oven_dry"` (default) or `"fresh"`.
#'
#' @return A tibble with `agb_stem_wood`, `agb_stem_bark`, `agb_stem`,
#'   `agb_branches`, `agb_foliage`, `agb_crown`, and `agb_total`, in kg per
#'   tree on the requested weight basis. Fresh branch and foliage weights are
#'   `NA` because separate equations were not published for them.
#'
#' @details
#' The source's correction factor is applied after exponentiating the fitted
#' log weight. Whole-stem, whole-crown, and total weights are independently
#' fitted, so they need not equal sums of their components. Predictions
#' outside the species-specific DBH ranges reported in Tables 1–10 are
#' returned with an extrapolation warning. `DBH` and `species` must have a
#' common length or length one (recycled).
#'
#' @references
#' Ker, M. F. (1980). Tree biomass equations for ten major species in
#' Cumberland County, Nova Scotia. Information Report M-X-108. Canadian
#' Forestry Service, Maritimes Forest Research Centre, Fredericton, NB.
#' @seealso [agb_lambert_ung()] for national biomass equations.
#' @examples
#' agb_ker1980(c(10, 20), "ABIE.BAL")
#' agb_ker1980(15, c("PICE.GLA", "BETU.PAP"), weight_basis = "fresh")
#' @export
agb_ker1980 <- function(DBH, species, weight_basis = c("oven_dry", "fresh")) {
  weight_basis <- rlang::arg_match(weight_basis)
  assert_numeric_vec(DBH, "DBH", gt = 0)

  params <- .get_internal_data("parameters_Ker1980b")
  params <- params[params$weight_basis == weight_basis, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)

  n <- if (length(DBH) == 0L || length(species) == 0L) 0L else NULL
  x <- assert_len_compat(DBH = DBH, species = species, .n = n)
  rows <- seq_len(min(lengths(x)))
  species <- x$species[rows]
  DBH <- x$DBH[rows]

  fits <- lapply(split(params, params$component), function(p) {
    p[match(species, p$nfi_species), ]
  })
  log_dbh <- log(DBH)
  biomass <- lapply(fits, function(p) p$c * exp(p$b0 + p$b1 * log_dbh))
  values <- unlist(biomass, use.names = FALSE)
  if (any(!is.finite(values) | values <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  outside <- DBH < fits$total$dbh_min | DBH > fits$total$dbh_max
  if (any(outside)) {
    n_out <- sum(outside)
    cli::cli_warn(
      "{n_out} row{?s} outside the Ker observed DBH ranges; predictions are extrapolated.",
      class = "CanadaForestAllometry_agb_out_of_range"
    )
  }

  unavailable <- rep(NA_real_, length(DBH))
  tibble::tibble(
    agb_stem_wood = biomass$stem_wood,
    agb_stem_bark = biomass$stem_bark,
    agb_stem = biomass$stem,
    agb_branches = if (weight_basis == "fresh") unavailable else biomass$branches,
    agb_foliage = if (weight_basis == "fresh") unavailable else biomass$foliage,
    agb_crown = biomass$crown,
    agb_total = biomass$total
  )
}
