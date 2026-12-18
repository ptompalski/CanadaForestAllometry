#' Scott and Voorhis (1986) site index model
#'
#' Unified, vectorized implementation of the Scott and Voorhis (1986)
#' site-index equation for northeastern species.
#'
#' \strong{Model scope (species coverage):} this implementation includes
#' parameter sets for 19 species:
#' \code{ABIE.BAL, PICE.GLA, PICE.MAR, PICE.RUB, PINU.BAN, PINU.ECH,
#' PINU.RES, PINU.STR, PINU.TAE, PINU.VIR, THUJ.OCC, ACER.SAH, BETU.ALL,
#' BETU.PAP, FRAX.AME, LIQU.STY, LIRI.TUL, POPU.GRA, QUER.ALB}.
#'
#' \strong{Geographic use (Canada):} the model is intended for northeastern
#' U.S. forest conditions. The white pine curve uses the same Frothingham
#' (1914) New Hampshire data as Parresol and Vissage (1998); it does not
#' provide independent geographic validation for Canada. Canadian model
#' discovery and [si()] omit shortleaf pine, loblolly pine, Virginia pine
#' and sweetgum, and list yellow-poplar only for Ontario. Direct calls retain
#' all 19 parameter sets.
#'
#' \strong{Age definition note:} `age` is total age by default
#' (`convert_to_total_age = FALSE`). With `convert_to_total_age = TRUE`,
#' supply breast-height age; the model adds its source-specific estimated
#' years to breast height internally. Both modes use SI50 at total age.
#'
#' \strong{Base-age note:} site index in this model is referenced to base age
#' 50 total years, but the fitted equations were not constrained to pass exactly
#' through SI at base age for every species.
#'
#' Provide exactly one of `height` or `si`:
#' \itemize{
#'   \item If `height` is provided, the function predicts `si`.
#'   \item If `si` is provided, the function predicts `height`.
#' }
#'
#' In the conversion mode, total age is breast-height age plus the estimated
#' years needed to reach breast height. The function calculates site index
#' by finding the value that reproduces the supplied height.
#'
#' Inputs/outputs are metric; the original equations are in imperial units, so
#' the function converts internally.
#'
#' @details
#' When using [si()], note that the existing model IDs do not describe the
#' required input age type: `scottvoorhis1986_bh_age` takes total age, while
#' `scottvoorhis1986_total_age` takes breast-height age.
#'
#' Table 4 (p. 146) gives species-specific total-age and site-index limits.
#' Predictions outside them warn, even if the equations are mathematically
#' defined. With breast-height age inputs, the limits apply to the calculated
#' total age. When the total-age height curve turns with respect to site index,
#' inversion uses the increasing branch.
#'
#' @param age Numeric vector. Total age (years) when `convert_to_total_age`
#'   is `FALSE`; breast-height age when it is `TRUE`.
#' @param height Optional numeric vector. Total tree height (m). If provided,
#'   `si` is predicted.
#' @param si Optional numeric vector. Site index (m, total height at
#'   50 years total age). If provided, `height` is predicted.
#' @param species Character vector of species codes (e.g., `"ABIE.BAL"`).
#' @param convert_to_total_age Logical scalar. If `TRUE`, converts
#'   breast-height age to total age internally using the Scott and Voorhis
#'   age-to-breast-height relation (source-consistent behavior). If `FALSE`
#'   (default), takes total `age` directly in the height equation.
#'
#' @return A tibble with columns:
#' \describe{
#'   \item{height}{Predicted height (m), returned when input `si` is provided.}
#'   \item{si}{Predicted site index (m), returned when input `height` is provided.}
#' }
#'
#' @references
#' Scott, C. T., & Voorhis, N. G. (1986). Northeastern forest survey site
#' index equations and site productivity classes. \emph{Northern Journal of
#' Applied Forestry}, 3(4), 144-148.
#'
#' @examples
#' # Predict site index from age + height
#' si_scottvoorhis1986(
#'   age = c(25, 40, 60),
#'   height = c(5, 8, 20),
#'   species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN")
#' )
#'
#' # Predict height from age + site index
#' si_scottvoorhis1986(
#'   age = c(25, 40, 60),
#'   si = c(11, 10, 16),
#'   species = c("ABIE.BAL", "PICE.MAR", "PINU.BAN"),
#'   convert_to_total_age = TRUE
#' )
#'
#' @export
si_scottvoorhis1986 <- function(
  age,
  height = NULL,
  si = NULL,
  species,
  convert_to_total_age = FALSE
) {
  if (xor(is.null(height), is.null(si)) == FALSE) {
    cli::cli_abort("Provide exactly one of {.arg height} or {.arg si}.")
  }
  if (
    !is.logical(convert_to_total_age) ||
      length(convert_to_total_age) != 1L ||
      is.na(convert_to_total_age)
  ) {
    cli::cli_abort("{.arg convert_to_total_age} must be TRUE or FALSE.")
  }

  mode <- if (is.null(height)) "predict_height" else "predict_si"
  x <- if (mode == "predict_height") si else height
  x_name <- if (mode == "predict_height") "si" else "height"

  df <- .scottvoorhis1986_prepare(
    age = age,
    x = x,
    species = species,
    x_name = x_name
  )

  if (mode == "predict_height") {
    if (any(df$b1 + df$b2 * df$si_ft <= 0)) {
      cli::cli_abort("The Scott-Voorhis height multiplier must be positive.",
                     class = "cfa_si_domain")
    }
    h_ft <- with(
      df,
      .scottvoorhis1986_height(age, si_ft, b1, b2, b3, b4, b5, convert_to_total_age)
    )

    if (any(!is.finite(h_ft))) {
      cli::cli_abort(c(
        "Non-finite height prediction generated in {.fn si_scottvoorhis1986}.",
        "i" = "Check inputs and species-specific parameters."
      ))
    }
    if (any(h_ft < 0)) {
      cli::cli_abort(c(
        "Negative height prediction generated in {.fn si_scottvoorhis1986}.",
        "i" = "Check inputs and species-specific parameters."
      ))
    }

    h <- h_ft / 3.28084
    .si_check_zero_prediction(h, "height", "si_scottvoorhis1986")
    .scottvoorhis1986_check_range(df, df$si_ft, convert_to_total_age)
    return(dplyr::tibble(height = h))
  }

  si_ft_est <- vapply(
    seq_len(nrow(df)),
    function(i) {
      .scottvoorhis1986_solve_si_one(
        age = df$age[[i]],
        height_ft = df$height_ft[[i]],
        b1 = df$b1[[i]],
        b2 = df$b2[[i]],
        b3 = df$b3[[i]],
        b4 = df$b4[[i]],
        b5 = df$b5[[i]],
        convert_to_total_age = convert_to_total_age,
        recommended_si = .scottvoorhis1986_limits[df$Species[[i]], c("si_min", "si_max")]
      )
    },
    numeric(1)
  )

  # nocov start
  # Unreachable in normal flow: solver returns a finite root or aborts during
  # bracketing failure before returning to this caller.
  if (any(!is.finite(si_ft_est))) {
    cli::cli_abort(c(
      "Non-finite site index prediction generated in {.fn si_scottvoorhis1986}.",
      "i" = "Check inputs and species-specific parameters."
    ))
  }
  if (any(si_ft_est < 0)) {
    cli::cli_abort(c(
      "Negative site index prediction generated in {.fn si_scottvoorhis1986}.",
      "i" = "Check inputs and species-specific parameters."
    ))
  }
  # nocov end

  si_est <- si_ft_est / 3.28084
  .si_check_zero_prediction(si_est, "site index", "si_scottvoorhis1986")
  .scottvoorhis1986_check_range(df, si_ft_est, convert_to_total_age)
  dplyr::tibble(si = si_est)
}

.scottvoorhis1986_limits <- as.matrix(utils::read.table(text = "
species age_min age_max si_min si_max
ABIE.BAL 20 90 26 60
PICE.GLA 20 90 26 58
PICE.MAR 20 150 26 36
PICE.RUB 20 90 17 36
PINU.BAN 20 100 41 60
PINU.ECH 20 80 40 90
PINU.RES 20 90 40 60
PINU.STR 20 80 40 90
PINU.TAE 20 80 60 120
PINU.VIR 15 70 40 90
THUJ.OCC 20 160 14 41
ACER.SAH 37 97 32 71
BETU.ALL 30 90 36 81
BETU.PAP 23 83 39 88
FRAX.AME 23 83 39 87
LIQU.STY 20 80 70 120
LIRI.TUL 20 100 50 130
POPU.GRA 20 100 52 77
QUER.ALB 20 90 40 80
", header = TRUE, row.names = 1))

.scottvoorhis1986_check_range <- function(df, si_ft, convert_to_total_age) {
  total_age <- df$age
  if (convert_to_total_age) {
    total_age <- total_age + with(df, .scottvoorhis1986_bhage(si_ft, b1, b2, b3, b4, b5))
  }
  limits <- .scottvoorhis1986_limits[df$Species, , drop = FALSE]
  tol <- 1e-8
  outside <- which(total_age < limits[, "age_min"] - tol |
    total_age > limits[, "age_max"] + tol | si_ft < limits[, "si_min"] - tol |
    si_ft > limits[, "si_max"] + tol)
  if (length(outside)) {
    cli::cli_warn(
      "Scott-Voorhis (1986) total age or site index is outside the Table 4 recommended range (rows {.val {outside}}).",
      class = "cfa_si_scottvoorhis_extrapolation"
    )
  }
}

# internal
.scottvoorhis1986_prepare <- function(age, x, species, x_name) {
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

  pars <- .get_internal_data("parameters_ScottVoorhis1986") |>
    dplyr::as_tibble() |>
    dplyr::distinct(.data$Species, .keep_all = TRUE)

  req <- c("Species", "b1", "b2", "b3", "b4", "b5")
  assert_required_cols(pars, req, object = "parameters_ScottVoorhis1986")

  out <- dplyr::tibble(
    age = as.numeric(age),
    x = as.numeric(x),
    Species = species_std
  ) |>
    dplyr::left_join(pars, by = "Species")

  if (
    anyNA(out$b1) ||
      anyNA(out$b2) ||
      anyNA(out$b3) ||
      anyNA(out$b4) ||
      anyNA(out$b5)
  ) {
    bad <- unique(out$Species[
      is.na(out$b1) |
        is.na(out$b2) |
        is.na(out$b3) |
        is.na(out$b4) |
        is.na(out$b5)
    ])
    cli::cli_abort(
      "No ScottVoorhis1986 parameters found for species: {paste(bad, collapse = ', ')}."
    )
  }

  if (identical(x_name, "height")) {
    out$height_ft <- out$x * 3.28084
  } else {
    out$si_ft <- out$x * 3.28084
  }

  out
}


# internal
.scottvoorhis1986_bh_log_u <- function(den, p) {
  if (any(den <= 4.5)) {
    cli::cli_abort("Breast-height age conversion requires a Scott-Voorhis height multiplier greater than 4.5 ft.",
                   class = "cfa_si_domain")
  }
  -log1p((den - 4.5) / 4.5) / p
}

.scottvoorhis1986_bhage <- function(si_ft, b1, b2, b3, b4, b5) {
  log_u <- .scottvoorhis1986_bh_log_u(b1 + b2 * si_ft, b4 * si_ft^b5)
  bh_age <- -.si_log1mexp(log_u) / b3
  if (any(!is.finite(bh_age))) {
    cli::cli_abort("Scott-Voorhis breast-height conversion has no finite age.",
                   class = "cfa_si_domain")
  }
  bh_age
}

.scottvoorhis1986_height <- function(age, si_ft, b1, b2, b3, b4, b5, convert) {
  den <- b1 + b2 * si_ft
  p <- b4 * si_ft^b5
  log_u <- -b3 * age
  # For converted ages, exp(-b3 * YTBH) is 1 minus the conversion's u.
  if (convert) log_u <- log_u + .si_log1mexp(.scottvoorhis1986_bh_log_u(den, p))
  den * exp(p * .si_log1mexp(log_u))
}


# internal
.scottvoorhis1986_solve_si_one <- function(
  age,
  height_ft,
  b1,
  b2,
  b3,
  b4,
  b5,
  convert_to_total_age,
  recommended_si
) {
  fail <- function() {
    cli::cli_abort("Failed to bracket a site-index solution in {.fn si_scottvoorhis1986}.",
                   class = "cfa_si_domain")
  }
  if (b3 <= 0) fail()
  f <- function(si_ft) {
    .scottvoorhis1986_height(age, si_ft, b1, b2, b3, b4, b5, convert_to_total_age) - height_ft
  }

  min_den <- if (convert_to_total_age) 4.5 else 0
  lower <- max(0, (min_den - b1) / b2)
  limit <- if (convert_to_total_age && b1 > 4.5) {
    b1 * exp(-log(b1 / 4.5) * exp(-b3 * age))
  } else {
    min_den
  }
  f_lower <- limit - height_ft
  if (f_lower >= 0) fail()
  upper <- max(recommended_si)
  peak <- Inf
  if (!convert_to_total_age && b5 > 0) {
    # All positive-b5 fits have b1 < 0, so the scaled derivative decreases
    # from +Inf at the lower SI boundary to -Inf at large SI.
    curvature <- -log(-expm1(-b3 * age)) * b4 * b5
    if (curvature > 0) {
      derivative <- function(s) b2 * s / (b1 + b2 * s) - curvature * s^b5
      hi <- upper
      for (i in seq_len(30L)) {
        if (derivative(hi) <= 0) break
        hi <- hi * 2
      }
      if (derivative(hi) <= 0) {
        peak <- stats::uniroot(derivative, c(lower, hi), f.lower = .Machine$double.xmax,
                               tol = 1e-10)$root
      }
    }
  }

  upper <- min(upper, peak)
  f_upper <- f(upper)
  for (i in seq_len(30L)) {
    if (!is.finite(f_upper) || f_upper >= 0 || upper == peak) break
    upper <- min(upper * 2, peak)
    f_upper <- f(upper)
  }
  if (!is.finite(f_upper) || f_upper < 0) fail()
  root <- stats::uniroot(f, c(lower, upper), f.lower = f_lower, f.upper = f_upper,
                         tol = 1e-10)$root
  if (root <= lower) fail()
  root
}
