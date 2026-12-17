#' Aboveground biomass of small peatland black spruce
#'
#' Predicts individual-tree oven-dry biomass with equations 1 and 2 and
#' the weighted fits in Table 1 of Voicu et al. (2026).
#'
#' @param DBH Numeric diameter at breast height (1.3 m), in cm. Required for
#'   the `dbh` and `dbh_height` variants; otherwise leave `NULL`.
#' @param height Numeric total tree height (m). Required for the `bd_height`
#'   and `dbh_height` variants; otherwise leave `NULL`.
#' @param species NFI species code. Only black spruce (`PICE.MAR`, the
#'   default) is supported; compact `PICEMAR` is also accepted.
#' @param ecozone Boreal Plains (9, `"BP"`), Taiga Plains (4, `"TP"`), or
#'   `"BP+TP"` (pooled, the default). Accepts numeric codes, numeric strings,
#'   and English or French names. The height-inclusive variants are only
#'   available for `"BP+TP"`.
#' @param BD Numeric basal diameter (cm), measured at the base of the tree.
#'   Required for the `bd` and `bd_height` variants; otherwise leave `NULL`.
#' @param variant One of `"dbh"`, `"bd"`, `"dbh_height"`, or `"bd_height"`.
#'   If omitted, uses the supplied diameter and includes height when it is
#'   not `NULL`. Supply only one diameter; use basal diameter when DBH cannot
#'   be measured.
#'
#' @return A tibble with `agb_stem_wood` (inside bark), `agb_stem_bark`,
#'   `agb_branches`, `agb_foliage`, and `agb_total` (the sum of the four
#'   components), in kg of oven-dry biomass per tree.
#'
#' @details
#' Diameters and height must be positive, and `dbh_height` requires height
#' of at least 1.3 m. Tree-level inputs must have a common length or length
#' one (recycled). Predictions outside the observed field ranges
#' (BD 0.6--12.3 cm, DBH 0.1--7.7 cm, or height 0.4--7.74 m) are returned
#' with an extrapolation warning. Both height-inclusive variants use metres,
#' as in Equation 2; the BD-H summary on page 4 lists centimetres, which
#' are inconsistent with the fitted coefficients and companion tree data.
#'
#' @references
#' Voicu, M., Metsaranta, J., Hararuk, O., Shaw, C., Rea, T., Groenewegen, K.,
#' Smith, L., Zhang, G., Fellows, M., Kurz, W., and Bona, K. (2026).
#' Revised allometric representations for small black spruce trees on treed
#' peatlands of Canada: individual-tree and plot-level models and their
#' implementation into the Canadian model for peatlands. Wetlands Ecology
#' and Management, 34, 76. \doi{10.1007/s11273-026-10146-8}.
#' @seealso [agb_lambert_ung()] for national biomass equations.
#' @family aboveground biomass models
#' @examples
#' agb_voicu2026(DBH = c(2, 4), ecozone = "TP")
#' agb_voicu2026(BD = c(1, 2), height = c(0.6, 1.2), variant = "bd_height")
#' @export
agb_voicu2026 <- function(
    DBH = NULL,
    height = NULL,
    species = "PICE.MAR",
    ecozone = "BP+TP",
    BD = NULL,
    variant = paste0(if (is.null(BD)) "dbh" else "bd", if (is.null(height)) "" else "_height")
) {
  if (!is.null(DBH) && !is.null(BD)) {
    cli::cli_abort("Supply either {.arg DBH} or {.arg BD}, not both.")
  }
  variant <- rlang::arg_match(variant, c("dbh", "bd", "dbh_height", "bd_height"))
  model <- switch(variant, dbh = "DBH", bd = "BD", dbh_height = "DBH-H", bd_height = "BD-H")
  use_bd <- variant %in% c("bd", "bd_height")
  use_height <- variant %in% c("dbh_height", "bd_height")
  diameter_arg <- if (use_bd) "BD" else "DBH"
  unused_arg <- if (use_bd) "DBH" else "BD"
  unused_diameter <- if (use_bd) DBH else BD
  if (!is.null(unused_diameter)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg {unused_arg}}.")
  }
  diameter <- if (use_bd) BD else DBH
  assert_numeric_vec(diameter, diameter_arg, gt = 0)

  if (use_height) {
    if (use_bd) {
      assert_numeric_vec(height, "height", gt = 0)
    } else {
      assert_numeric_vec(height, "height", gte = 1.3)
    }
  } else if (!is.null(height)) {
    cli::cli_abort("Variant {.val {variant}} does not use {.arg height}.")
  }

  params <- .get_internal_data("parameters_Voicu2026")
  params <- params[params$model == model, ]
  species <- standardize_species_code(species)
  assert_choice(species, "species", unique(params$nfi_species), multiple = TRUE)
  params$fit_key <- .ecozone_fit_key(params$ecozone, "BP+TP")
  fit <- .ecozone_fit_key(ecozone, "BP+TP")
  if (any(!fit %in% params$fit_key)) {
    valid <- unique(params$ecozone)
    cli::cli_abort("No fit for the requested {.arg ecozone}. Valid choices: {valid}.")
  }

  inputs <- list(species = species, ecozone = fit)
  inputs[[diameter_arg]] <- diameter
  if (use_height) {
    inputs$height <- height
  }
  n <- if (any(lengths(inputs) == 0L)) 0L else NULL
  x <- do.call(assert_len_compat, c(inputs, list(.n = n)))
  rows <- if (identical(n, 0L)) integer() else seq_along(x[[diameter_arg]])
  diameter <- x[[diameter_arg]][rows]
  ecozone <- x$ecozone[rows]
  height <- x$height[rows]

  out <- lapply(split(params, params$component), function(p) {
    p <- p[match(ecozone, p$fit_key), ]
    biomass <- p$a * diameter^p$b
    if (use_height) {
      biomass <- biomass * height^p$c
    }
    biomass
  })
  agb_total <- out$stemwood + out$bark + out$branches + out$foliage
  if (any(!is.finite(agb_total) | agb_total <= 0)) {
    cli::cli_abort("The supplied inputs do not yield positive, finite biomass.")
  }

  limits <- if (use_bd) c(0.6, 12.3) else c(0.1, 7.7)
  values <- stats::setNames(list(diameter), diameter_arg)
  lower <- stats::setNames(list(limits[1L]), diameter_arg)
  upper <- stats::setNames(list(limits[2L]), diameter_arg)
  if (use_height) {
    values$height <- height
    lower$height <- 0.4
    upper$height <- 7.74
  }
  .agb_warn_out_of_range(values, lower, upper, fn = "agb_voicu2026")

  tibble::tibble(
    agb_stem_wood = out$stemwood,
    agb_stem_bark = out$bark,
    agb_branches = out$branches,
    agb_foliage = out$foliage,
    agb_total = agb_total
  )
}
