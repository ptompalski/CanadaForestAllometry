# Independent reference: compile the original FVS-ON ONSTHG routine.
# Run from the repository root with Rscript; requires gfortran and internet.
# Source REAL arithmetic is retained, including the original unit constants.

generate_penner2010_reference <- function() {
  commit <- "5d725206b9d5e01323080eab7fd2f66f8e6e3de4"
  compiler <- Sys.which("gfortran")
  if (!nzchar(compiler)) stop("gfortran is required.")

  work <- tempfile("penner2010-fortran-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  fetch <- function(path) {
    dest <- file.path(work, basename(path))
    utils::download.file(
      paste0(
        "https://raw.githubusercontent.com/USDAForestService/",
        "ForestVegetationSimulator/", commit, "/", path
      ),
      dest, quiet = TRUE
    )
    readLines(dest, warn = FALSE)
  }

  routine <- fetch("canada/on/onsthg.f")
  writeLines(routine[!grepl("^COMMONS\\s*$", routine)], file.path(work, "onsthg.f"))
  metric <- fetch("common/METRIC.F77")
  writeLines(
    metric[!grepl("^CODE SEGMENT ", metric)],
    file.path(work, "METRIC.F77")
  )
  writeLines(
    c("      INTEGER MAXSP", "      PARAMETER (MAXSP=72)"),
    file.path(work, "PRGPRM.F77")
  )
  writeLines(c(
    "program reference",
    "  implicit none",
    "  integer :: species, status",
    "  real :: height, si, bal, growth",
    "  do",
    "    read(*, *, iostat=status) species, height, si, bal",
    "    if (status < 0) exit",
    "    if (status /= 0) stop 1",
    "    call onsthg(growth, species, 0.0, height, si, bal)",
    "    write(*, '(ES24.16)') growth",
    "  end do",
    "end program reference"
  ), file.path(work, "reference.f90"))

  exe <- file.path(work, "reference")
  compile <- system2(
    compiler,
    c(
      "-std=legacy", "-ffixed-line-length-none",
      paste0("-I", shQuote(work)),
      shQuote(file.path(work, c("onsthg.f", "reference.f90"))),
      "-o", shQuote(exe)
    ),
    stdout = TRUE, stderr = TRUE
  )
  if (!is.null(attr(compile, "status"))) stop(paste(compile, collapse = "\n"))

  cases <- data.frame(
    height = c(0, 0.01, 0.049, 0.05, 0.051, 1, 5, 5, 5, 10, 10, 100),
    si = c(rep(10, 7), 30, 10, 10, 100, 0),
    BAL = c(rep(0, 8), 30, 0, 0, 100)
  )
  mapping <- utils::read.csv(
    "data-raw/Penner2010_hg_species_map.csv",
    na.strings = c("", "NA")
  )
  ref <- merge(mapping, cases, by = NULL, sort = FALSE)
  ref <- ref[order(ref$fvs_species_id, ref$height, ref$si, ref$BAL), ]
  inputs <- file.path(work, "input.txt")
  write.table(
    data.frame(
      ref$fvs_species_id, ref$height / 0.3048,
      ref$si / 0.3048, ref$BAL / 0.2295643
    ),
    inputs, row.names = FALSE, col.names = FALSE, quote = FALSE
  )
  result <- system2(exe, stdin = inputs, stdout = TRUE)
  if (!is.null(attr(result, "status"))) stop("Fortran reference execution failed.")
  expected <- as.numeric(result) * 0.3048
  stopifnot(length(expected) == nrow(ref), all(is.finite(expected)))
  out <- data.frame(
    fvs_species_id = ref$fvs_species_id,
    species = ref$nfi_species,
    variant = ifelse(ref$variant == "shared", "natural", ref$variant),
    equation_id = ref$equation_id,
    height = ref$height, si = ref$si, BAL = ref$BAL,
    expected = expected
  )
  dest <- file.path("tests", "testthat", "fixtures", "hg_penner2010_fvs.csv")
  dir.create(dirname(dest), showWarnings = FALSE)
  utils::write.csv(out, dest, row.names = FALSE, na = "")
  message(
    nrow(out), " reference predictions from FVS ", commit, "\n",
    system2(compiler, "--version", stdout = TRUE)[1], "\n",
    "Wrote ", dest
  )
  invisible(out)
}

generate_penner2010_reference()
