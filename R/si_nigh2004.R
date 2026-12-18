#' Nigh (2004) juvenile height-age (site index) model for British Columbia
#'
#' Unified, vectorized implementation of the juvenile height-age (site index)
#' models in Nigh (2004) for lodgepole pine (\emph{Pinus contorta} var.
#' \emph{latifolia}) and interior spruce (\emph{Picea glauca}, \emph{P.
#' engelmannii}, and their hybrid) in British Columbia.
#'
#' \strong{Model scope (species coverage):} lodgepole pine (NFI code
#' \code{PINU.CON}) and interior spruce. White spruce (\code{PICE.GLA}) and
#' Engelmann spruce (\code{PICE.ENG}) use the same coefficients, following
#' the source publication.
#'
#' \strong{Age definition note:} `age` is \emph{total} age (years), not
#' breast-height age. The juvenile curve approaches zero at total age zero;
#' the function requires strictly positive ages.
#'
#' \strong{SI definition note:} SI is total site height at 50 years
#' breast-height age, although the supplied `age` is total age.
#' This model is for young trees; it should not be used to predict height
#' at mature ages or assumed to return `height = si` at input age 50.
#' The package uses conservative total-age limits of 15 years for lodgepole
#' pine and 20 years for interior spruce based on the juvenile ranges
#' discussed in the report. Direct calls warn above these ages; [si()] excludes
#' them from automatic selection.
#'
#' \strong{Model form:} the base model (eq. 3) is
#' \deqn{H = a_1 \times SI \times A^{a_2 + a_3 SI} \times a_4^{A}}
#' where \eqn{H} is height (m), \eqn{SI} is site index (m), \eqn{A} is total age
#' (years), and \eqn{a_1, a_2, a_3, a_4} are fitted parameters. The parameters
#' are available for the whole province or for individual biogeoclimatic zones.
#'
#' \strong{Zone selection:} supply `bec_zone` to use a zone-specific parameter
#' set (one of `"BWBS"`, `"ESSF"`, `"ICH"`, `"IDF"`, `"MS"`, `"SBS"`, `"SBPS"`).
#' When `bec_zone` is `NULL` (the default), `NA`, or a valid unsampled zone, the province-wide average parameters
#' are used, as recommended by the author when the zone is unknown or was not
#' sampled.
#'
#' To estimate site index, the function finds the \eqn{SI} value that
#' reproduces the supplied height at the given age, using the increasing
#' branch if the curve turns. The numerical search ceiling of 60 m is not a
#' published applicability limit or an endorsement of extrapolation.
#'
#' Provide exactly one of `height` or `si`:
#' \itemize{
#'   \item If `si` is provided, the function predicts `height`.
#'   \item If `height` is provided, the function predicts `si`.
#' }
#'
#' @param age Numeric vector. Total age (years).
#' @param height Optional numeric vector. Site height (m). If provided, `si` is
#'   predicted.
#' @param si Optional numeric vector. Site index (m total height at 50 years
#'   breast-height age). If provided, `height` is predicted.
#' @param species Character vector of NFI species codes: `"PINU.CON"`
#'   (lodgepole pine), `"PICE.GLA"` or `"PICE.ENG"` (shared interior spruce
#'   coefficients). Recycled to a common
#'   length with the other inputs.
#' @param bec_zone Optional character vector selecting zone-specific
#'   coefficients. One of `"BWBS"`, `"ESSF"`, `"ICH"`, `"IDF"`, `"MS"`, `"SBS"`,
#'   `"SBPS"`. `NULL` (default), `NA` and valid unsampled zones use the
#'   province-wide parameters.
#'
#' @return A tibble with a single column:
#' \describe{
#'   \item{height}{Predicted site height (m), returned when `si` is provided.}
#'   \item{si}{Predicted site index (m), returned when `height` is provided.}
#' }
#'
#' @references
#' Nigh, G.D. 2004. Juvenile height models for lodgepole pine and interior
#' spruce: validation of existing models and development of new models. Res.
#' Rep. 25. B.C. Ministry of Forests, Forest Science Program, Victoria, B.C.
#'
#' @examples
#' # Province-wide: predict height from age + site index
#' si_nigh2004(age = c(5, 10, 15), species = "PINU.CON", si = 20)
#'
#' # Zone-specific interior spruce
#' si_nigh2004(age = 12, species = "PICE.GLA", si = 18, bec_zone = "SBS")
#'
#' # Predict site index from age + height
#' si_nigh2004(age = 10, species = "PINU.CON", height = 2.5)
#'
#' @export
si_nigh2004 <- function(
  age,
  height = NULL,
  si = NULL,
  species,
  bec_zone = NULL
) {
  if (xor(is.null(height), is.null(si)) == FALSE) {
    cli::cli_abort("Provide exactly one of {.arg height} or {.arg si}.")
  }

  mode <- if (is.null(height)) "predict_height" else "predict_si"
  x <- if (mode == "predict_height") si else height
  x_name <- if (mode == "predict_height") "si" else "height"

  df <- .nigh2004_prepare(
    age = age,
    species = species,
    x = x,
    bec_zone = bec_zone,
    x_name = x_name
  )
  limits <- .nigh2004_juvenile_ages()
  extrapolated <- which(df$age > limits[df$Species])
  if (length(extrapolated)) {
    cli::cli_warn(
      c(
        "{.fn si_nigh2004}: total age exceeds the juvenile range (15 years for lodgepole pine, 20 for interior spruce).",
        "i" = "Rows: {.val {extrapolated}}."
      ),
      class = "cfa_nigh2004_age_extrapolation"
    )
  }

  if (mode == "predict_height") {
    out <- .nigh2004_height(age = df$age, si = df$si, pars = df)
    if (any(!is.finite(out))) {
      # nocov start
      # Defensive: for finite positive age and si the base model (eq. 3) is a
      # product of finite positive terms, so height is always finite. Kept as a
      # guard against pathological coefficients.
      cli::cli_abort(c(
        "Non-finite height prediction generated in {.fn si_nigh2004}.",
        "i" = "Check inputs and model coefficients."
      ))
      # nocov end
    }
    return(dplyr::tibble(height = out))
  }

  si_est <- vapply(
    seq_len(nrow(df)),
    function(i) {
      .nigh2004_si_from_height_one(
        age = df$age[[i]],
        height = df$height[[i]],
        pars = df[i, , drop = FALSE]
      )
    },
    numeric(1)
  )

  if (any(!is.finite(si_est))) {
    cli::cli_abort(c(
      "Non-finite site index prediction generated in {.fn si_nigh2004}.",
      "i" = "Check inputs and model coefficients."
    ))
  }

  dplyr::tibble(si = si_est)
}


# internal
.nigh2004_juvenile_ages <- function() {
  c(PINU.CON = 15, PICE.GLA = 20, PICE.ENG = 20)
}


# internal
.nigh2004_prepare <- function(age, species, x, bec_zone, x_name) {
  n <- max(
    length(age),
    length(species),
    length(x),
    length(bec_zone %||% character(0))
  )
  if (n == 0L) {
    # nocov start
    # Defensive: unreachable via the public API, which requires `age`, `species`,
    # and one of `height`/`si` (all length > 0).
    cli::cli_abort("{.arg age} must have length > 0.")
    # nocov end
  }

  # NULL bec_zone means the province-wide parameter set.
  zone <- .normalize_bc_bec_zone(bec_zone %||% "PROV", extra_codes = "PROV")
  species <- standardize_species_code(as.character(species))
  species[species %in% "PICE.ENG"] <- "PICE.GLA"

  recycled <- assert_len_compat(
    age = age,
    species = species,
    x = x,
    zone = zone,
    .n = n,
    .recycle = TRUE
  )
  age <- recycled$age
  species <- recycled$species
  x <- recycled$x
  zone <- recycled$zone

  assert_numeric_vec(age, "age", finite = TRUE, gt = 0, allow_na = FALSE)
  assert_numeric_vec(x, x_name, finite = TRUE, gt = 0, allow_na = FALSE)

  pars <- .nigh2004_parameters()

  bad_sp <- setdiff(unique(species), unique(pars$Species))
  if (length(bad_sp) > 0) {
    cli::cli_abort(c(
      "Unknown {.arg species}: {paste(bad_sp, collapse = ', ')}.",
      "i" = "Supported species: {.val {sort(names(.nigh2004_juvenile_ages()))}}."
    ))
  }

  zone[!zone %in% pars$bec_zone] <- "PROV"

  out <- dplyr::tibble(
    age = as.numeric(age),
    Species = species,
    bec_zone = zone,
    x = as.numeric(x)
  ) |>
    dplyr::left_join(
      pars[, c("Species", "bec_zone", "a1", "a2", "a3", "a4")],
      by = c("Species", "bec_zone")
    )

  if (identical(x_name, "height")) {
    out$height <- out$x
  } else {
    out$si <- out$x
  }

  out
}


# internal
# Juvenile height at total age given site index (eq. 3). Vectorized over inputs
# sharing a common length; `pars` supplies a1/a2/a3/a4 columns.
.nigh2004_height <- function(age, si, pars) {
  pars$a1 * si * age^(pars$a2 + pars$a3 * si) * pars$a4^age
}


# internal
# Solve site index from an observed (age, height) pair by root-finding on
# height(age, si) - height = 0.
.nigh2004_si_from_height_one <- function(age, height, pars) {
  if (!is.finite(age) || !is.finite(height) || age <= 0 || height <= 0) {
    # nocov start
    # Defensive: valid inputs are screened as finite and positive in
    # `.nigh2004_prepare()`, so this guard is not reached via the public API.
    return(NaN)
    # nocov end
  }
  f <- function(s) .nigh2004_height(age = age, si = s, pars = pars) - height
  # d(log H)/d(SI) = 1/SI + a3 * log(age).
  rate <- pars$a3[[1]] * log(age)
  hi <- if (rate < 0) min(60, -1 / rate) else 60
  f_hi <- f(hi)
  if (!is.finite(f_hi) || f_hi < 0) {
    cli::cli_abort("No site-index solution on the increasing branch within the Nigh (2004) search range.",
                   class = "cfa_si_domain")
  }
  stats::uniroot(f, c(0, hi), f.lower = -height, f.upper = f_hi, tol = 1e-10)$root
}


# internal
.nigh2004_parameters <- function() {
  pars <- .get_internal_data("parameters_Nigh2004") |>
    dplyr::as_tibble()

  req <- c("Species", "bec_zone", "a1", "a2", "a3", "a4")
  assert_required_cols(pars, req, object = "parameters_Nigh2004")

  pars
}
