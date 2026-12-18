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
# Recycles vectors to a common length with vol()/si() zero-length semantics:
# if any input has length 0, all inputs must have length 0 or 1 and are sliced
# to length 0; otherwise all inputs must have length 1 or max(lengths).
.hd_recycle <- function(...) {
  args <- list(...)
  if (any(lengths(args) == 0L)) {
    do.call(assert_len_compat, c(args, list(.n = 0L, .recycle = FALSE)))
    return(lapply(args, `[`, integer()))
  }
  do.call(assert_len_compat, args)
}

# internal
# Checks that every row with complete inputs/parameters produced a finite
# height at or above breast height (`min_height`, default 1.3 m; 1.37 m in
# hd_rijal2012()). Note: `is.na(NaN)` is TRUE in R, so `complete` must be
# derived from inputs/parameters rather than `!is.na(height)`.
.hd_assert_heights <- function(height, complete, fn, min_height = 1.3,
                               hint = NULL, call = rlang::caller_env()) {
  bad <- which(complete & (!is.finite(height) | height < min_height))
  if (length(bad) > 0L) {
    rows_txt <- paste0(
      paste(utils::head(bad, 10L), collapse = ", "),
      if (length(bad) > 10L) ", ..." else ""
    )
    msg <- "{.fn {fn}} produced non-finite heights or heights below {min_height} m for {length(bad)} row{?s} ({rows_txt})."
    if (!is.null(hint)) msg <- c(msg, "i" = hint)
    cli::cli_abort(msg, class = "ctae_hd_domain_error", call = call)
  }
  invisible(height)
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
# Inputs are assumed validated and of common length. NA in -> NA out; non-finite
# or sub-breast-height results on complete rows abort.
.hd_cr_stand <- function(DBH, HDOM, BA, TPH, a0, a1, a2, a3, a4,
                         fn = ".hd_cr_stand", call = rlang::caller_env()) {
  h <- 1.3 + a0 * HDOM^a1 * (1 - exp(-a2 * (TPH / BA)^a3 * DBH))^a4
  complete <- !is.na(DBH) & !is.na(HDOM) & !is.na(BA) & !is.na(TPH) &
    !is.na(a0) & !is.na(a1) & !is.na(a2) & !is.na(a3) & !is.na(a4)
  .hd_assert_heights(h, complete, fn = fn, min_height = 1.3, call = call)
  h[!complete] <- NA_real_
  h
}
