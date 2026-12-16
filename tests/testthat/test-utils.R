testthat::test_that("supported_provinces returns sorted unique province codes", {
  out <- CanadaForestAllometry:::supported_provinces()
  testthat::expect_true(is.character(out))
  testthat::expect_identical(out, sort(unique(out)))
  testthat::expect_true(all(c("AB", "BC", "ON", "QC") %in% out))
})

testthat::test_that("standardize_jurisdiction_code maps aliases and errors on unknown codes", {
  mapped <- CanadaForestAllometry:::standardize_jurisdiction_code(c(" pei ", "nwt", "pq"))
  testthat::expect_identical(mapped, c("PE", "NT", "QC"))

  testthat::expect_error(
    CanadaForestAllometry:::standardize_jurisdiction_code(c("ON", "NOTREAL")),
    "Unknown province/territory codes found",
    fixed = FALSE
  )
})

testthat::test_that("normalize_province_scope handles ALL and explicit vectors", {
  all_scope <- CanadaForestAllometry:::normalize_province_scope(list("ALL"))
  testthat::expect_identical(
    all_scope,
    CanadaForestAllometry:::supported_provinces()
  )

  explicit <- CanadaForestAllometry:::normalize_province_scope(list(c("AB", "AB", "BC")))
  testthat::expect_identical(explicit, c("AB", "BC"))
})

testthat::test_that("select_volume_models filters registry by jurisdiction and sorts by rank", {
  out <- CanadaForestAllometry:::select_volume_models("AB")
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true(nrow(out) > 0)
  testthat::expect_true(all(diff(out$rank) >= 0))
  testthat::expect_true(all(vapply(out$supported, isTRUE, logical(1))))
})

testthat::test_that("standardize_ecozone returns NULL for NULL input", {
  testthat::expect_null(CanadaForestAllometry:::standardize_ecozone(NULL))
})

test_that("ecozone spelling, codes, and aliases resolve to the same zone", {
  expect_identical(
    standardize_ecozone(c(4, " taiga   PLAINS ", "Taïga des plaines", "tp",
                          "Boreal Plain", "Boreal Plains", "BP", "Taiga Shield")),
    c(4L, 4L, 4L, 4L, 9L, 9L, 9L, 5L)
  )
  expect_identical(standardize_ecozone(c(4, 9)), c(4L, 9L))
  expect_identical(standardize_ecozone(factor(c("TP", "Boreal Plains"))), c(4L, 9L))
  expect_identical(
    standardize_ecozone(c("AC", "NA", "SA", " TP ", "ts", "BS", "AM", "MP", "BP",
                          "PR", "TC", "BC", "PM", "MC", "HP")),
    1:15
  )
  expect_error(standardize_ecozone(c(4, 4.9)), "Invalid ecozone number")
  expect_error(standardize_ecozone("4.9"), "Invalid ecozone number")
  expect_error(standardize_ecozone(TRUE), "must be")
  expect_error(standardize_ecozone(NA_character_), "cannot contain NA")
  expect_error(standardize_ecozone("BP+TP"), class = "ctae_unknown_ecozone")
})

testthat::test_that(".get_internal_data errors clearly for missing internal object", {
  testthat::expect_error(
    CanadaForestAllometry:::.get_internal_data("definitely_not_an_internal_dataset"),
    "Internal data object `definitely_not_an_internal_dataset` not found in namespace",
    fixed = TRUE
  )
})


testthat::test_that(".get_package_data loads shipped package datasets", {
  out <- CanadaForestAllometry:::.get_package_data("species_dictionary")
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_true("NFI_code" %in% names(out))
  testthat::expect_true(nrow(out) > 0)
})


testthat::test_that(".get_package_data errors clearly when dataset is unavailable", {
  testthat::expect_error(
    CanadaForestAllometry:::.get_package_data("definitely_not_a_dataset"),
    "Dataset `definitely_not_a_dataset` is not available.",
    fixed = TRUE
  )
})
