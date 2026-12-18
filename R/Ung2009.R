#' Ung2009 Growth and Yield Model
#'
#' This function implements the models described in Ung et al. (2009).
#' Two models (Nat1 and Nat2) are available:
#'   \itemize{
#'     \item{\strong{Nat1:} A multi-equation system predicting tree height (H), basal area (BA),
#'           and volume (V) based on stand age, growth degree days (GDD), annual precipitation (MAP),
#'           and species-specific parameters.}
#'     \item{\strong{Nat2:} A single equation that focuses on predicting stand volume (V)
#'           using age, GDD, and MAP.}
#'   }
#'
#' @details
#' Nat1 fits dominant stand height and merchantable basal area using an
#' inverse-age log-linear (Schumacher) form, \eqn{\log(Y) = b_1 + b_2/age},
#' described as a simplified Chapman-Richards equation in the article. Its
#' coefficients depend on GDD and MAP. It estimates merchantable
#' volume allometrically from the fitted log height and log basal area. Nat2
#' uses the inverse-age form to estimate merchantable volume directly.
#'
#' Inputs are recycled from length one to a common length. Compatible
#' zero-length inputs return zero rows. Rows with missing values return
#' missing predictions.
#'
#' Tables 4 and 5 report coefficients for black spruce, jack pine, and trembling
#' aspen. The taxonomic identity of the legacy \code{"ACER.SAC"} coefficient
#' row in the broader bundled table is not verified; using it raises a warning.
#'
#' @param age Numeric vector. Stand age in years. Nonmissing values must be finite and greater than 0.
#' @param species Character vector. Supported NFI species codes (compact codes are also accepted).
#' @param GDD Numeric vector. Growing degree days above 0 °C.
#' @param MAP Numeric vector. Annual precipitation (mm; source "PREC").
#' @param variant Character. Which model(s) to use. One of \code{"Nat1"}, \code{"Nat2"}, or
#'   \code{"both"}. Defaults to \code{"both"}.
#'
#' @return A tibble containing:
#' \itemize{
#'   \item{\code{age}}
#'   \item{\code{H}} (if \code{Nat1} is used): Predicted dominant stand height (m).
#'   \item{\code{BA}} (if \code{Nat1} is used): Predicted basal area (m²/ha).
#'   \item{\code{V}} (if \code{Nat1} is used): Predicted volume (m³/ha).
#'   \item{\code{V2}} (if \code{Nat2} is used): Predicted volume (m³/ha) based on the Nat2 model.
#' }
#'
#' @references
#' Ung, C.-H., Bernier, P.Y., Guo, X.J., Lambert, M.-C. (2009).
#' "A simple growth and yield model for assessing changes in standing volume across Canada’s forests."
#' The Forestry Chronicle, 85, 57–64. \doi{10.5558/tfc85057-1}.
#'
#' @examples
#' # Example 1: Use both models (default), returning columns: age, H, BA, V, V2
#' res_both <- Ung2009(
#'   species = "ABIE.BAL",
#'   age = 1:150,
#'   GDD = 1500,
#'   MAP = 800
#' )
#' res_both
#'
#' # Example 2: Use only the Nat1 model, returning columns: age, H, BA, V
#' res_nat1 <- Ung2009(
#'   species = "ABIE.BAL",
#'   age = 1:150,
#'   GDD = 1500,
#'   MAP = 800,
#'   variant = "Nat1"
#' )
#' res_nat1
#'
#' # Example 3: Use only the Nat2 model, returning columns: age, V2
#' res_nat2 <- Ung2009(
#'   species = "ABIE.BAL",
#'   age = 1:150,
#'   GDD = 1500,
#'   MAP = 800,
#'   variant = "Nat2"
#' )
#' res_nat2
#'
#' @export
Ung2009 <- function(
  age,
  species,
  GDD,
  MAP,
  variant = c("both", "Nat1", "Nat2")
) {
  variant <- match.arg(variant)

  if (
    !is.null(dim(species)) ||
      !(is.character(species) ||
        is.factor(species) ||
        (is.logical(species) && all(is.na(species))))
  ) {
    cli::cli_abort("{.arg species} must be a character vector.")
  }
  predictors <- list(age = age, GDD = GDD, MAP = MAP)
  for (arg in names(predictors)) {
    x <- predictors[[arg]]
    if (is.logical(x) && is.null(dim(x)) && all(is.na(x))) {
      x <- as.numeric(x)
    }
    assert_numeric_vec(
      x,
      arg,
      gt = if (arg == "age") 0,
      allow_na = TRUE,
      allow_nan = FALSE
    )
    predictors[[arg]] <- x
  }
  inputs <- recycle_model_inputs(
    age = predictors$age,
    species = species,
    GDD = predictors$GDD,
    MAP = predictors$MAP
  )
  age <- inputs$age
  GDD <- inputs$GDD
  MAP <- inputs$MAP
  species <- standardize_species_code(inputs$species, keep_all = FALSE)

  pars <- .get_internal_data("parameters_Ung2009")
  index <- match(species, pars$Nat1$Species)
  unsupported <- unique(species[!is.na(species) & is.na(index)])
  if (length(unsupported)) {
    cli::cli_abort("Species not covered by Ung (2009): {.val {unsupported}}.")
  }
  if ("ACER.SAC" %in% species) {
    cli::cli_warn(
      "The taxonomic identity of the legacy Ung (2009) {.val ACER.SAC} fit is unverified.",
      class = "ctae_ung2009_unverified_species"
    )
  }
  out <- tibble::tibble(age = age)

  #----------------
  #   Nat1 model
  #----------------
  if (variant %in% c("Nat1", "both")) {
    param <- pars$Nat1[index, ]
    lnH <- (param$h10 + (param$h11 * GDD) + (param$h12 * MAP)) +
      ((param$h20 + (param$h21 * GDD) + (param$h22 * MAP)) / age)
    H <- exp(lnH) * param$CDh

    lnBA <- (param$g10 + (param$g11 * GDD) + (param$g12 * MAP)) +
      ((param$g20 + (param$g21 * GDD) + (param$g22 * MAP)) / age)
    BA <- exp(lnBA) * param$CDg

    lnV <- param$v30 + param$v31 * lnH + param$v32 * lnBA
    V <- exp(lnV) * param$CDv

    out$H <- H
    out$BA <- BA
    out$V <- V
  }

  #----------------
  #   Nat2 model
  #----------------
  if (variant %in% c("Nat2", "both")) {
    param2 <- pars$Nat2[index, ]
    lnV2 <- (param2$v10 + (param2$v11 * GDD) + (param2$v12 * MAP)) +
      ((param2$v20 + (param2$v21 * GDD) + (param2$v22 * MAP)) / age)
    V2 <- exp(lnV2) * param2$Cd

    out$V2 <- V2
  }

  return(out)
}
