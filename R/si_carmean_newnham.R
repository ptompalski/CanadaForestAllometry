# The constrained Newnham form uses k > 0 exactly when SI is below this limit.
.carmean_newnham_upper <- function(pars, offset) {
  offset + pars$b1[[1]]^(1 / (1 - pars$b2[[1]]))
}

.carmean_newnham_height_one <- function(age, si, pars, fn, offset = 1.3) {
  upper <- .carmean_newnham_upper(pars, offset)
  if (si <= offset || si >= upper) {
    cli::cli_abort(
      "{.arg si} must be > {offset} and < {format(upper, digits = 8)} in {.fn {fn}}.",
      class = "cfa_si_domain"
    )
  }
  base_age <- pars$base_age[[1]]
  if (age == base_age) return(si)
  s <- si - offset
  p <- pars$b3[[1]] * s^pars$b4[[1]]
  log_s_ratio <- if (si - upper > -(upper - offset) / 2) {
    log1p((si - upper) / (upper - offset))
  } else {
    log(s / (upper - offset))
  }
  log_u <- (1 - pars$b2[[1]]) * log_s_ratio / p
  log_k <- .si_log1mexp(log_u)
  offset + pars$b1[[1]] * s^pars$b2[[1]] * (-expm1(log_k * (age / base_age)))^p
}

.carmean_newnham_si_one <- function(age, height, pars, fn, offset = 1.3) {
  # At the two open SI boundaries, predicted height tends to the same bounds.
  assert_numeric_vec(height, "height", gt = offset, bounds_class = "cfa_si_domain")
  upper <- .carmean_newnham_upper(pars, offset)
  if (height >= upper) {
    cli::cli_abort(
      "{.arg height} must be > {offset} and < {format(upper, digits = 8)} in {.fn {fn}}.",
      class = "cfa_si_domain"
    )
  }
  if (age == pars$base_age[[1]]) return(height)
  f <- function(s) {
    if (s == offset || s == upper) return(s - height)
    .carmean_newnham_height_one(age, s, pars, fn, offset) - height
  }
  root <- stats::uniroot(
    f, c(offset, upper), f.lower = offset - height, f.upper = upper - height,
    tol = .Machine$double.eps * upper
  )$root
  if (root <= offset || root >= upper) {
    cli::cli_abort("No representable interior site-index solution in {.fn {fn}}.",
                   class = "cfa_si_domain")
  }
  root
}
