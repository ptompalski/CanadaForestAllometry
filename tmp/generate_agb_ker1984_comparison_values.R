# From the package root, pass the path to a local fixed-form transcription of
# Ker (1984), Appendix I (WEIGHT and BLOCK DATA; printed pp. 21–28).
# The transcription is not distributed with the package.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, file.exists(args))
gfortran <- Sys.which("gfortran")
if (!nzchar(gfortran)) stop("gfortran is required to run Appendix I.")

local({
  work <- tempfile("ker1984-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE))
  driver <- file.path(work, "driver.f90")
  exe <- file.path(work, "ker1984")
  writeLines(c(
    "program compare",
    "  implicit none",
    "  real :: d, h, w(26)",
    "  integer :: model, species, status, ios",
    "  do",
    "    read (*, *, iostat=ios) d, h, model, species",
    "    if (ios < 0) exit",
    "    if (ios > 0) stop 1",
    "    call weight(d, h, model, species, 0.15, 7.0, 100.0, 0.0, w, status)",
    "    write (*, '(*(g0,:,\",\"))') status, w",
    "  end do",
    "end program compare"
  ), driver)
  build <- system2(gfortran, c("-std=legacy", shQuote(driver), shQuote(args), "-o", shQuote(exe)))
  if (build != 0L) stop("Could not compile the Appendix I transcription.")

  groups <- c(ABIE.BAL = 1, PICE.GLA = 2, PICE.RUB = 3, PICE.MAR = 3,
              PINU.BAN = 4, ACER.RUB = 10, BETU.PAP = 11, POPU.TRE = 12)
  sizes <- tibble::tibble(DBH = c(8, 20, 32), height = c(7, 13, 19))
  grid <- tidyr::crossing(species = names(groups), model = 1:2, sizes)
  raw <- system2(exe, stdout = TRUE, input = with(
    grid, paste(DBH, height, model, unname(groups[species]))
  ))
  if (!is.null(attr(raw, "status"))) stop("Appendix I did not run successfully.")
  raw <- utils::read.csv(text = raw, header = FALSE)
  if (nrow(raw) != nrow(grid) || ncol(raw) != 27L || any(raw[[1]] != 0L)) {
    stop("Appendix I returned unexpected output or nonzero return codes.")
  }

  columns <- paste0("agb_", c(
    "stem_wood", "stem_bark", "stem", "branches", "foliage", "crown", "total"
  ))
  indices <- list(oven_dry = c(16, 20, 15, 25, 26, 24, 14),
                  fresh = c(3, 7, 2, 12, 13, 11, 1))
  grid$variant <- c("dbh", "dbh_height")[grid$model]
  grid$model <- NULL
  grid$height[grid$variant == "dbh"] <- NA_real_
  reference <- dplyr::bind_rows(lapply(names(indices), function(basis) {
    values <- raw[indices[[basis]] + 1L]
    names(values) <- columns
    dplyr::bind_cols(grid, weight_basis = basis, values)
  }))
  utils::write.csv(
    reference, "tests/testthat/fixtures/ker1984-appendix-i.csv",
    row.names = FALSE, na = ""
  )

  pkgload::load_all(quiet = TRUE)
  limits <- utils::read.csv("data-raw/Ker1980b_agb_parameters.csv") |>
    dplyr::filter(weight_basis == "oven_dry", component == "total")
  national_cols <- columns[c(1, 2, 3, 5, 4, 6, 7)]
  comparison <- dplyr::bind_rows(lapply(names(indices), function(basis) {
    dplyr::bind_rows(lapply(c("dbh", "dbh_height"), function(variant) {
      trees <- grid[grid$variant == variant, ]
      h <- if (variant == "dbh_height") trees$height
      ker <- agb_ker1984(trees$DBH, h, trees$species, variant, basis)
      compare <- function(other, other_name, rows) {
        dplyr::bind_cols(
          trees[rows, ], weight_basis = basis, comparator = other_name,
          stats::setNames(ker[rows, ], paste0(columns, "_ker_kg")),
          stats::setNames(other[columns], paste0(columns, "_comparator_kg"))
        )
      }
      result <- NULL
      if (basis == "oven_dry") {
        national <- agb_lambert_ung(
          trees$DBH, height = if (is.null(h)) NA_real_ else h,
          species = trees$species, variant = variant
        )
        names(national) <- national_cols
        result <- compare(national, "Lambert-Ung", seq_len(nrow(trees)))
      }
      if (variant == "dbh") {
        match_limit <- match(trees$species, limits$nfi_species)
        rows <- which(
          trees$DBH >= limits$dbh_min[match_limit] &
            trees$DBH <= limits$dbh_max[match_limit]
        )
        old <- agb_ker1980(trees$DBH[rows], trees$species[rows], weight_basis = basis)
        result <- dplyr::bind_rows(result, compare(old, "Ker 1980", rows))
      }
      result
    }))
  }))
  utils::write.csv(
    comparison, "tmp/agb_ker1984_comparison_values.csv", row.names = FALSE, na = ""
  )
})
