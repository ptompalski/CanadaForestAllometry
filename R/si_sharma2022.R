#' Sharma (2022) site index model for black spruce and trembling aspen
#'
#' Implementation of the McDill-Amateis stand-height model published by Sharma (2022)
#' for black spruce (\code{PICE.MAR}) and trembling aspen (\code{POPU.TRE})
#' growing in natural-origin mixed stands in Ontario.
#'
#' \strong{Species coverage:} \code{PICE.MAR}, \code{POPU.TRE}.
#'
#' \strong{Geographic use:} Ontario natural-origin mixed stands.
#'
#' \strong{Age definition note:} `age` is breast-height age (years).
#'
#' \strong{Height definition note:} both stand height and site index are
#' metres above breast height (1.3 m), as defined in the Methods (p. 3).
#' Subtract 1.3 m from total heights before calling this function; add it back
#' to predictions if total height is needed. No offset is applied internally.
#'
#' \strong{Base-age note:} the paper defines site index as stand height at
#' 50 years breast-height age, which is the function's default.
#' Other positive reference ages can be supplied through `base_age`.
#'
#' Provide exactly one of `height` or `si`:
#' \itemize{
#'   \item If `height` is provided, the function predicts `si`.
#'   \item If `si` is provided, the function predicts `height`.
#' }
#'
#' The function uses Equation 2 without climate inputs or adjustments based
#' on repeated measurements from an individual stand.
#'
#' @param age Numeric vector. Breast-height age (years), with `age > 0`.
#' @param height Optional numeric vector. Stand height (m above breast height). If provided, `si`
#'   is predicted.
#' @param si Optional numeric vector. Site index (m above breast height) at `base_age` years
#'   breast-height age. If provided, `height` is predicted.
#' @param species Character vector of species codes (e.g., `"PICE.MAR"` or
#'   `"POPU.TRE"`).
#' @param base_age Positive numeric scalar. Site-index base age (years at
#'   breast height). Defaults to `50`.
#'
#' @return A tibble with columns:
#' \describe{
#'   \item{height}{Predicted stand height (m above breast height), returned when input `si` is provided.}
#'   \item{si}{Predicted site index (m above breast height), returned when input `height` is provided.}
#' }
#'
#' @references
#' Sharma, M. (2022). Climate effects on black spruce and trembling aspen
#' productivity in natural origin mixed stands. Forests, 13(3), 430.
#' https://doi.org/10.3390/f13030430
#'
#' @examples
#' # Predict site index from a total height of 15 m at breast-height age 40
#' si_sharma2022(age = 40, height = 15 - 1.3, species = "PICE.MAR")
#'
#' # Predict site index from age + height above breast height
#' si_sharma2022(
#'   age = c(40, 60),
#'   height = c(13, 18),
#'   species = c("PICE.MAR", "POPU.TRE")
#' )
#'
#' # Predict height from age + site index
#' si_sharma2022(
#'   age = c(40, 60),
#'   si = c(15, 18),
#'   species = c("PICE.MAR", "POPU.TRE")
#' )
#'
#' @export
si_sharma2022 <- function(
  age,
  height = NULL,
  si = NULL,
  species,
  base_age = 50
) {
  if (xor(is.null(height), is.null(si)) == FALSE) {
    cli::cli_abort("Provide exactly one of {.arg height} or {.arg si}.")
  }
  if (
    !is.numeric(base_age) ||
      length(base_age) != 1L ||
      is.na(base_age) ||
      !is.finite(base_age) ||
      base_age <= 0
  ) {
    cli::cli_abort("{.arg base_age} must be a single finite numeric value > 0.")
  }

  mode <- if (is.null(height)) "predict_height" else "predict_si"
  x <- if (mode == "predict_height") si else height
  x_name <- if (mode == "predict_height") "si" else "height"

  df <- .sharma2022_prepare(
    age = age,
    x = x,
    x_name = x_name,
    species = species,
    base_age = as.numeric(base_age)
  )

  if (mode == "predict_height") {
    h <- .mcdill_amateis_height(
      age = df$age,
      si = df$si,
      base_age = df$base_age,
      a0 = df$a0,
      a1 = df$a1
    )

    if (any(!is.finite(h))) {
      cli::cli_abort(c(
        "Non-finite height prediction generated in {.fn si_sharma2022}.",
        "i" = "Check inputs and model domain."
      ))
    }
    if (any(h < 0)) {
      cli::cli_abort(c(
        "Negative height prediction generated in {.fn si_sharma2022}.",
        "i" = "Check inputs and model domain."
      ))
    }

    return(dplyr::tibble(height = h))
  }

  si_est <- .mcdill_amateis_si(
    age = df$age,
    height = df$height,
    base_age = df$base_age,
    a0 = df$a0,
    a1 = df$a1
  )

  if (any(!is.finite(si_est))) {
    cli::cli_abort(c(
      "Non-finite site index prediction generated in {.fn si_sharma2022}.",
      "i" = "Check inputs and model domain."
    ))
  }
  if (any(si_est < 0)) {
    cli::cli_abort(c(
      "Negative site index prediction generated in {.fn si_sharma2022}.",
      "i" = "Check inputs and model domain."
    ))
  }

  dplyr::tibble(si = si_est)
}


# internal
.sharma2022_prepare <- function(age, x, x_name, species, base_age) {
  n <- max(length(age), length(x), length(species))
  if (n == 0L) {
    cli::cli_abort("{.arg age} must have length > 0.")
  }

  recycled <- assert_len_compat(
    age = age,
    x = x,
    species = species,
    .n = n,
    .recycle = TRUE
  )
  age <- recycled$age
  x <- recycled$x
  species <- recycled$species

  assert_numeric_vec(age, "age", finite = TRUE, gt = 0, allow_na = FALSE)
  assert_numeric_vec(x, x_name, finite = TRUE, gt = 0, allow_na = FALSE)
  species_std <- standardize_species_code(species)

  pars <- .sharma2022_parameters()

  out <- dplyr::tibble(
    age = as.numeric(age),
    x = as.numeric(x),
    Species = species_std,
    base_age = base_age
  ) |>
    dplyr::left_join(pars, by = "Species")

  if (anyNA(out$a0) || anyNA(out$a1)) {
    bad <- unique(out$Species[is.na(out$a0) | is.na(out$a1)])
    cli::cli_abort(
      paste0(
        "No Sharma2022 parameters found for species: ",
        paste(bad, collapse = ", "),
        "."
      )
    )
  }

  if (identical(x_name, "height")) {
    out$height <- out$x
  } else {
    out$si <- out$x
  }

  out
}


# internal
.sharma2022_parameters <- function() {
  pars <- .get_internal_data("parameters_Sharma2022") |>
    dplyr::as_tibble()

  req <- c("Species", "a0", "a1")
  assert_required_cols(pars, req, object = "parameters_Sharma2022")

  pars
}
