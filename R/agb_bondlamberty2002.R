#' Aboveground biomass of six boreal tree groups in northern Manitoba
#'
#' Predicts dry aboveground biomass using the pooled equations in Tables 2
#' and 3 of Bond-Lamberty et al. (2002).
#'
#' @param DBH Numeric stem diameter at 1.37 m above ground (cm).
#'   Required for `"dbh"`; otherwise leave `NULL`.
#' @param species NFI species codes: `POPU.TRE`, `BETU.PAP`, `PICE.MAR`,
#'   `PINU.BAN`, `LARI.LAR`, or `SALI.SPP` (pooled willow).
#'   Compact codes such as `PICEMAR` are accepted.
#' @param stand_age Numeric stand age (years since the stand-replacing
#'   wildfire), not individual tree age or breast-height age.
#' @param D0 Numeric stem diameter at the soil surface (cm), measured
#'   immediately above any root-collar swelling. Required for `"d0"`;
#'   otherwise leave `NULL`.
#' @param variant One of `"dbh"` (default; Table 3) or `"d0"` (Table 2).
#'
#' @return A tibble with `agb_stem`, `agb_branches`,
#'   `agb_branches_new`, `agb_branches_old`, `agb_foliage`, `agb_foliage_new`,
#'   `agb_foliage_old`, `agb_wood`, and `agb_total`, in kg of oven-dry
#'   biomass per tree.
#'   New and old foliage fits are available only for black spruce and jack pine;
#'   other species return `NA` for those two components. `agb_wood` is the
#'   paper's separate Wood fit, which is not assumed to be bark-free stem wood.
#'
#' @details
#' The total is fitted independently; it is not the sum of the predicted
#' components. Each equation uses its published back-transformation correction
#' factor. Diameter and stand age must be positive, and length-one inputs
#' are recycled to the common length. Diameters outside the reported range for
#' the selected species and variant, or stand ages outside the study-wide
#' range of 4 to 130 years, return extrapolated predictions with a warning.
#' The study-wide age range is not a calibration range for every individual fit.
#'
#' @references
#' Bond-Lamberty, B., Wang, C., and Gower, S.T. (2002).
#' Aboveground and belowground biomass and sapwood area allometric equations
#' for six boreal tree species of northern Manitoba. Canadian Journal of Forest
#' Research, 32, 1441–1450. \doi{10.1139/X02-063}.
#' @seealso [agb_lambert_ung()] for national biomass equations.
#' @family aboveground biomass models
#' @examples
#' agb_bondlamberty2002(DBH = c(4, 8), species = "PICE.MAR", stand_age = 32)
#' agb_bondlamberty2002(species = "SALI.SPP", stand_age = 10, D0 = 1, variant = "d0")
#' @export
agb_bondlamberty2002 <- function(
    DBH = NULL,
    species,
    stand_age,
    D0 = NULL,
    variant = c("dbh", "d0")
) {
  variant <- rlang::arg_match(variant)
  use_d0 <- variant == "d0"
  diameter_arg <- if (use_d0) "D0" else "DBH"
  unused_arg <- if (use_d0) "DBH" else "D0"
  unused_diameter <- if (use_d0) DBH else D0
  if (!is.null(unused_diameter)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg {unused_arg}}.")
  }
  diameter <- if (use_d0) D0 else DBH
  if (any(vapply(list(diameter, species, stand_age), function(x) !is.null(dim(x)), logical(1)))) {
    cli::cli_abort("{.arg {diameter_arg}}, {.arg species}, and {.arg stand_age} must be vectors.")
  }
  assert_numeric_vec(diameter, diameter_arg, gt = 0)
  assert_numeric_vec(stand_age, "stand_age", gt = 0)

  params <- .get_internal_data("parameters_BondLamberty2002")
  params <- params[params$variant == variant, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)

  inputs <- list(species = species, stand_age = stand_age)
  inputs[[diameter_arg]] <- diameter
  lens <- lengths(inputs)
  n <- if (any(lens == 0L)) 0L else max(lens)
  x <- do.call(assert_len_compat, c(inputs, list(.n = n)))
  rows <- seq_len(n)
  diameter <- x[[diameter_arg]][rows]
  species <- x$species[rows]
  stand_age <- x$stand_age[rows]
  log_diameter <- log10(diameter)

  components <- c(
    agb_stem = "Stem",
    agb_branches = "Total branch",
    agb_branches_new = "New branch",
    agb_branches_old = "Old branch",
    agb_foliage = "Total foliage",
    agb_foliage_new = "New foliage",
    agb_foliage_old = "Old foliage",
    agb_wood = "Wood",
    agb_total = "Total"
  )
  fits <- split(params, params$source_component)
  out <- lapply(components, function(component) {
    p <- fits[[component]]
    idx <- match(species, p$nfi_species)
    p <- p[idx, ]
    log_mass <- p$a + p$b * log_diameter + p$c * stand_age +
      p$d * (log_diameter * stand_age)
    biomass <- (p$cf / 1000) * 10^log_mass
    predicted <- biomass[!is.na(idx)]
    if (any(!is.finite(predicted) | predicted <= 0)) {
      cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
    }
    biomass
  })

  total <- fits$Total[match(species, fits$Total$nfi_species), ]
  predictors <- c(diameter_arg, "stand_age")
  .agb_warn_out_of_range(
    stats::setNames(list(diameter, stand_age), predictors),
    lower = stats::setNames(list(total$diameter_min, 4), predictors),
    upper = stats::setNames(list(total$diameter_max, 130), predictors),
    fn = "agb_bondlamberty2002"
  )
  tibble::as_tibble(out)
}
