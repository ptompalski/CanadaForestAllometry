# Shared internal helpers for DBH–height (hd_) models.

# internal
# All-or-none check for a group of optional predictors that together enable a
# model variant (e.g. HDOM + BA + TPH). Returns TRUE if every member is
# supplied (non-NULL), FALSE if none is, and aborts on partial supply.
.hd_check_predictor_group <- function(args, variant = NULL, call = rlang::caller_env()) {
  if (!is.list(args) || length(args) == 0L || is.null(names(args)) ||
    any(!nzchar(names(args)))) {
    cli::cli_abort("{.arg args} must be a non-empty named list.")
  }

  supplied <- !vapply(args, is.null, logical(1))
  if (all(supplied)) {
    return(TRUE)
  }
  if (!any(supplied)) {
    return(FALSE)
  }

  grp <- names(args)
  what <- if (is.null(variant)) "" else paste0(" (", variant, ")")
  cli::cli_abort(
    c(
      "{.arg {grp}} must be supplied together{what}, or not at all.",
      "v" = "Supplied: {.arg {grp[supplied]}}.",
      "x" = "Missing: {.arg {grp[!supplied]}}."
    ),
    call = call
  )
}

# internal
.hd_warn_out_of_range <- function(x, lower = list(), upper = list(), fn, max_rows = 10L) {
  .warn_out_of_range(
    x, lower, upper, fn, max_rows = max_rows,
    range_desc = "the source's published applicability range",
    class = "CanadaForestAllometry_hd_out_of_range"
  )
}

# internal
# Chapman-Richards height-diameter form with stand-level predictors (Sharma &
# Parton 2007, eqs. 6/8 with u = 0; same form used by later Ontario hd models):
#   H = 1.3 + a0 * HDOM^a1 * (1 - exp(-a2 * (TPH / BA)^a3 * DBH))^a4
# Inputs are assumed validated and of common length. NA in -> NA out.
.hd_cr_stand <- function(DBH, HDOM, BA, TPH, a0, a1, a2, a3, a4) {
  1.3 + a0 * HDOM^a1 * (1 - exp(-a2 * (TPH / BA)^a3 * DBH))^a4
}
