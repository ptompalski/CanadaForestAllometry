#' Penner (2010) small-tree height increment
#'
#' Predicts annual height increment (m/year) for individual small trees in
#' Ontario from current total height, species site index, stand origin and
#' the basal area of trees larger in DBH than the target tree.
#'
#' @details
#' This implementation follows the
#' [FVS-ON implementation](https://github.com/USDAForestService/ForestVegetationSimulator),
#' including its species equations, planting effects and growth limits.
#'
#' \strong{Model scope:} use for Ontario small trees with DBH <12 cm.
#' The fitting data used a 10 cm DBH threshold. Each result is the predicted
#' height increase over one year.
#'
#' \strong{Species coverage and stand origin:} supports 65 species and group
#' codes. Jack pine, red pine, eastern white pine, white spruce and black spruce
#' have separate coefficients for natural stands and plantations. The remaining
#' codes use the same equation for both origins. Some minor species use the
#' equation of another species: Scots pine uses the natural jack-pine
#' equation; Norway spruce uses the plantation white-spruce equation.
#'
#' The group codes `GENC.SPP` (unidentified softwood) and `GENH.SPP`
#' (unidentified hardwood) are supported. Commercial and non-commercial hardwood
#' groups share the same equation. Choose the appropriate supported species or
#' group code.
#'
#' \strong{Model form:}
#' \deqn{\eta = b_0 + b_1 \log(h) + b_2 h + b_{SI} SI + b_{BAL} BAL,}
#' where \eqn{h = \max(0.05, height)} and coefficients depend on species and
#' stand origin. Values of \eqn{\eta} are limited to `[-5, 5]`. Annual height
#' increment is \eqn{\exp(\eta)}, limited to `[0.0001, ht95]`, where `ht95`
#' is the maximum annual increment for the species (m/year).
#'
#' \strong{Site index:} supply species-specific SI on the scale of the source
#' model. The function uses `si` as supplied, without converting reference ages
#' or height definitions. Check both for each species before use.
#'
#' Supply input vectors of matching lengths, or a single value to share across
#' trees. Inputs are validated before prediction: unsupported species and other
#' invalid values raise an error even in rows with missing inputs. After
#' validation, rows with `NA` in any input return an `NA` increment.
#'
#' @param height Numeric vector. Tree level. Current total height (m).
#'   Must be finite and `>= 0`; values below 0.05 m use 0.05 m.
#' @param si Numeric vector. Plot/species level. Species site index (m).
#'   Must be finite and `>= 0`; see Details for guidance on choosing SI.
#' @param species Character vector. Tree level. Supported NFI/model codes
#'   (e.g. `"PINU.STR"`; compact `"PINUSTR"` is accepted).
#'   Use `"CARY.GLA"` for pignut hickory.
#' @param BAL Numeric vector. Tree level. Stand basal area of trees larger
#'   in DBH than the target tree (m2/ha). Must be finite and `>= 0`.
#' @param variant Character vector. Plot level. Required stand origin:
#'   `"natural"` for naturally regenerated stands or `"plantation"` for
#'   planted stands.
#'
#' @return A tibble with one row per tree and column
#'   `height_increment`: predicted annual height increment (m/year).
#'
#' @references
#' Penner, M. (2010). Small-tree model report prepared for the Ontario Ministry
#' of Natural Resources. Forest Analysis Ltd. Table 2 corrected March 2025.
#'
#' @examples
#' # Annual height increment for a naturally regenerated black spruce
#' hg_penner2010(
#'   height = 5, si = 10, species = "PICE.MAR", BAL = 10,
#'   variant = "natural"
#' )
#'
#' # Compare natural and plantation trees with the same height, SI and BAL
#' hg_penner2010(
#'   height = 5, si = 10, species = "PINU.RES", BAL = 10,
#'   variant = c("natural", "plantation")
#' )
#'
#' # Inside dplyr::mutate() with tree and plot data
#' trees <- tibble::tibble(
#'   height = c(3, 5, 8),
#'   si = c(10, 10, 12),
#'   species = c("PINU.BAN", "PICE.MAR", "GENH.SPP"),
#'   BAL = c(0, 10, 20),
#'   origin = c("plantation", "natural", "natural")
#' )
#' trees |>
#'   dplyr::mutate(hg_penner2010(height, si, species, BAL, origin))
#'
#' @export
hg_penner2010 <- function(height, si, species, BAL, variant) {
  rlang::check_required(variant)
  assert_numeric_vec(height, "height", gte = 0, allow_na = TRUE)
  assert_numeric_vec(si, "si", gte = 0, allow_na = TRUE)
  assert_numeric_vec(BAL, "BAL", gte = 0, allow_na = TRUE)
  if (is.null(dim(species)) && is.logical(species) && all(is.na(species))) {
    species <- as.character(species)
  }
  if (!is.null(dim(species)) || (!is.character(species) && !is.factor(species))) {
    cli::cli_abort("{.arg species} must be a character vector.")
  }
  if (!is.null(dim(variant))) {
    cli::cli_abort("{.arg variant} must be a character vector.")
  }
  if (is.factor(variant)) variant <- as.character(variant)
  if (is.logical(variant) && all(is.na(variant))) variant <- as.character(variant)
  assert_choice(
    variant, "variant", c("natural", "plantation"),
    multiple = TRUE, allow_na = TRUE
  )

  n <- if (any(lengths(list(height, si, species, BAL, variant)) == 0L)) 0L else NULL
  v <- assert_len_compat(
    height = height, si = si, species = as.character(species),
    BAL = BAL, variant = variant, .n = n
  )
  if (identical(n, 0L)) {
    return(tibble::tibble(height_increment = numeric()))
  }

  sp <- standardize_species_code(v$species, keep_all = FALSE)
  mapping <- .get_internal_data("penner2010_hg_species_map")
  pars <- .get_internal_data("parameters_hg_Penner2010")
  bad <- unique(sp[!is.na(sp) & !sp %in% mapping$Species])
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "Species not covered by the Penner (2010) FVS-ON height-increment model: {.val {bad}}.",
      "i" = "Supported: {paste(sort(unique(mapping$Species)), collapse = ', ')}."
    ))
  }
  key <- ifelse(is.na(sp) | is.na(v$variant), NA_character_, paste(sp, v$variant))
  index <- match(key, paste(mapping$Species, mapping$variant))
  p <- pars[match(mapping$equation_id[index], pars$equation_id), ]
  h <- pmax(0.05, v$height)
  eta <- p$b0 + p$b1 * log(h) + p$b2 * h + p$bsi * v$si + p$bbal * v$BAL
  increment <- exp(pmin(pmax(eta, -5), 5))
  tibble::tibble(height_increment = pmin(pmax(increment, 0.0001), p$ht95))
}
