#' Regional aboveground biomass of west-central Canadian boreal trees
#'
#' Predicts total aboveground dry biomass using the pooled regional
#' equations in Table 2 of Case and Hall (2008).
#'
#' @param DBH Numeric vector of diameter at breast height (cm).
#'   Values must be positive and finite.
#' @param species Character vector of NFI species codes: `PICE.GLA`,
#'   `PICE.MAR`, `PINU.CON.LAT` (interior lodgepole pine), `PINU.BAN`,
#'   `LARI.LAR`, `ABIE.LAS`, `ABIE.BAL`, `POPU.TRE`, `POPU.BAL`, or
#'   `BETU.PAP`. Compact codes such as `PICEMAR` are accepted.
#'
#' @return A tibble with `agb_total`, in kg of dry biomass per tree.
#'
#' @details
#' Length-one inputs are recycled to the common length. DBH values outside
#' the species' observed range in Table 1 return extrapolated predictions
#' with a warning. The tabulated bias correction factor is applied once
#' as a multiplier after transforming predictions back to kg.
#'
#' @references
#' Case, B. S., and Hall, R. J. (2008). Assessing prediction errors of
#' generalized tree biomass and volume equations for the boreal forest region
#' of west-central Canada. Canadian Journal of Forest Research, 38, 878–889.
#' \doi{10.1139/X07-212}. Erratum (Figure 2 only): \doi{10.1139/X08-906}.
#'
#' @seealso [agb_lambert_ung()] for national biomass equations.
#' @examples
#' agb_casehall2008(c(15, 25), c("PICE.MAR", "PINU.CON.LAT"))
#' @export
agb_casehall2008 <- function(DBH, species) {
  if (!is.null(dim(DBH)) || !is.null(dim(species))) {
    cli::cli_abort("{.arg DBH} and {.arg species} must be vectors.")
  }
  assert_numeric_vec(DBH, "DBH", gt = 0)
  if (!is.character(species)) {
    cli::cli_abort("{.arg species} must be a character vector.")
  }

  params <- .get_internal_data("parameters_CaseHall2008")
  species <- standardize_species_code(species)
  assert_choice(species, "species", params$nfi_species, multiple = TRUE)

  n <- if (length(DBH) == 0L || length(species) == 0L) {
    0L
  } else {
    max(length(DBH), length(species))
  }
  x <- assert_len_compat(DBH = DBH, species = species, .n = n)
  rows <- seq_len(n)
  DBH <- x$DBH[rows]
  p <- params[match(x$species[rows], params$nfi_species), ]

  agb_total <- p$cf * exp(p$b0 + p$b1 * log(DBH))
  if (any(!is.finite(agb_total) | agb_total <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  n_out <- sum(DBH < p$DBH_min | DBH > p$DBH_max)
  if (n_out > 0L) {
    cli::cli_warn(
      "{n_out} row{?s} outside the Case and Hall observed DBH ranges; predictions are extrapolated.",
      class = "CanadaForestAllometry_agb_out_of_range"
    )
  }
  tibble::tibble(agb_total = agb_total)
}
