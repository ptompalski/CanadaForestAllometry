#' Aboveground tree biomass in central Nova Scotia
#'
#' Predicts oven-dry or fresh aboveground weight using the corrected
#' DBH-only equations for ten tree species in Freedman et al. (1982),
#' Tables 6a-15a.
#'
#' @param DBH Numeric vector of diameters at breast height in cm. Values
#'   must be positive and finite.
#' @param species Character vector of NFI species codes. Supported codes are
#'   `ABIE.BAL`, `PICE.GLA`, `PICE.MAR`, `PICE.RUB`, `ACER.RUB`, `ACER.SAH`,
#'   `BETU.ALL`, `BETU.PAP`, `POPU.GRA`, and `POPU.TRE`. Compact codes such
#'   as `"ABIEBAL"` are also accepted.
#' @param weight_basis One of `"oven_dry"` (default) or `"fresh"`.
#'
#' @return A tibble with weights in kg per tree: `agb_merch_stem_wood`,
#'   `agb_merch_stem_bark`, `agb_merch_stem`, `agb_stem_wood`, `agb_stem_bark`,
#'   `agb_stem`, `agb_dead_branches`, `agb_live_branches`, `agb_foliage`,
#'   `agb_crown_1`, `agb_crown_2`, and `agb_total`. Components without a
#'   published fit are `NA`. Fresh fits are available only for merchantable
#'   stem, unmerchantable crown, and total aboveground weight. Oven-dry
#'   whole-stem, dead-branch, and crown 2 fits are published only for softwoods.
#'
#' @details
#' The source's printed correction factor multiplies the exponentiated
#' log weight. Total biomass and components are fitted independently and
#' are not forced to add up.
#'
#' Softwood crown 1 is foliage plus all branches; softwood crown 2 also
#' includes the unmerchantable stem. Hardwood crown 1 is the unmerchantable
#' crown, and hardwood live-branch and crown estimates include
#' unmerchantable wood under 8 cm diameter. The source used an 8 cm
#' merchantable diameter limit; the function evaluates the published fits
#' without imposing a DBH cutoff or determining merchantability.
#'
#' Values outside the species-specific overall sample DBH ranges (Table 2)
#' return extrapolated predictions with a warning. Those ranges do not
#' describe the smaller merchantable-stem calibration subsets. `DBH` and
#' `species` must have a common length or length one (recycled).
#'
#' @references
#' Freedman, B., Duinker, P. N., Barclay, H., Morash, R., and Prager, U. (1982).
#' Forest Biomass and Nutrient Studies in Central Nova Scotia, Part 1.
#' Information Report M-X-134. Maritimes Forest Research Centre, Canadian
#' Forestry Service, Fredericton, New Brunswick.
#' @seealso [agb_ker1980()] for Cumberland County, Nova Scotia, and
#'   [agb_lambert_ung()] for national biomass equations.
#' @examples
#' agb_freedman1982(c(10, 20), "ACER.RUB")
#' agb_freedman1982(15, c("PICE.GLA", "BETU.PAP"), weight_basis = "fresh")
#' @export
agb_freedman1982 <- function(DBH, species, weight_basis = c("oven_dry", "fresh")) {
  weight_basis <- rlang::arg_match(weight_basis)
  assert_numeric_vec(DBH, "DBH", gt = 0)

  params <- .get_internal_data("parameters_Freedman1982")
  params <- params[params$weight_basis == weight_basis, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)

  n <- if (length(DBH) == 0L || length(species) == 0L) 0L else NULL
  x <- assert_len_compat(DBH = DBH, species = species, .n = n)
  rows <- seq_len(min(lengths(x)))
  species <- x$species[rows]
  DBH <- x$DBH[rows]
  log_dbh <- log(DBH)

  components <- c(
    "merch_stem_wood", "merch_stem_bark", "merch_stem",
    "stem_wood", "stem_bark", "stem", "dead_branches", "live_branches",
    "foliage", "crown_1", "crown_2", "total"
  )
  fits <- split(params, factor(params$component, levels = components))
  biomass <- lapply(fits, function(p) {
    idx <- match(species, p$nfi_species)
    available <- !is.na(idx)
    p <- p[idx[available], ]
    predicted <- p$c * exp(p$b0 + p$b1 * log_dbh[available])
    if (any(!is.finite(predicted) | predicted <= 0)) {
      cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
    }
    out <- rep(NA_real_, length(DBH))
    out[available] <- predicted
    out
  })

  limits <- fits$total[match(species, fits$total$nfi_species), ]
  outside <- DBH < limits$dbh_min | DBH > limits$dbh_max
  if (any(outside)) {
    n_out <- sum(outside)
    cli::cli_warn(
      "{n_out} row{?s} outside the Freedman observed DBH ranges; predictions are extrapolated.",
      class = "CanadaForestAllometry_agb_out_of_range"
    )
  }

  names(biomass) <- paste0("agb_", components)
  tibble::as_tibble(biomass)
}
