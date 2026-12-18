# tests/testthat/test-v2b.R

# ---- helpers for tests -------------------------------------------------------

make_mock_params_v2b <- function() {
  # Minimal tables to exercise fetch/join logic + computations.
  # One species row: juris_id="AB", ecozone=4, genus="PICE", species="MAR"
  # One variety-specific row too, so we can test variety fallback.
  list(
    B3 = tibble::tibble(
      juris_id = c("AB", "AB"),
      ecozone = c(4, 4),
      genus = c("PICE", "PICE"),
      species = c("MAR", "MAR"),
      variety = c("AAA", NA_character_),
      a = c(2, 2),
      b = c(0.7, 0.7),
      source_table = c("B3", "B3")
    ),
    B4 = tibble::tibble(
      juris_id = c("AB"),
      ecozone = c(4),
      genus = c("PICE"),
      species = c("MAR"),
      variety = c(NA_character_),
      k = c(1.0),
      a = c(0.10),
      b = c(0.50),
      cap = c(1.20),
      source_table = c("B4")
    ),
    B5 = tibble::tibble(
      juris_id = c("AB"),
      ecozone = c(4),
      genus = c("PICE"),
      k = c(1.0),
      a = c(0.05),
      b = c(0.80),
      cap = c(1.10)
    ),
    B6_vol = tibble::tibble(
      juris_id = c("AB"),
      ecozone = c(4),
      genus = c("PICE"),
      species = c("MAR"),
      variety = c(NA_character_),
      a1 = -1.0,
      a2 = 0.0,
      a3 = 0.0,
      b1 = -2.0,
      b2 = 0.0,
      b3 = 0.0,
      c1 = 1.0,
      c2 = 0.0,
      c3 = 0.0,
      source_table = "B6_vol"
    ),
    B7_vol = tibble::tibble(
      juris_id = c("AB"),
      ecozone = c(4),
      genus = c("PICE"),
      species = c("MAR"),
      variety = c(NA_character_),
      x_min = 10,
      x_max = 50,
      p_sw_low = 0.60,
      p_sb_low = 0.05,
      p_br_low = 0.05,
      p_fl_low = 0.05,
      p_sw_high = 0.80,
      p_sb_high = 0.20,
      p_br_high = 0.20,
      p_fl_high = 0.20,
      source_table = "B7_vol"
    ),
    # Not used in "vol path" tests below but required by v2b_component_keys()
    B6_tb = tibble::tibble(
      juris_id = "AB",
      ecozone = 4,
      genus = "PICE",
      species = "MAR",
      variety = NA_character_,
      a1 = 0,
      a2 = 0,
      a3 = 0,
      b1 = 0,
      b2 = 0,
      b3 = 0,
      c1 = 0,
      c2 = 0,
      c3 = 0
    ),
    B7_tb = tibble::tibble(
      juris_id = "AB",
      ecozone = 4,
      genus = "PICE",
      species = "MAR",
      variety = NA_character_,
      x_min = 0,
      x_max = 1,
      p_sw_low = 0,
      p_sb_low = 0,
      p_br_low = 0,
      p_fl_low = 0,
      p_sw_high = 1,
      p_sb_high = 1,
      p_br_high = 1,
      p_fl_high = 1
    ),
    B14 = tibble::tibble(
      juris_id = "AB",
      ecozone = 4,
      genus = "PICE",
      a = NA_real_,
      b = NA_real_,
      k = NA_real_,
      cap = NA_real_
    )
  )
}

make_mock_keys <- function(
  species = c("PICE.MAR", "PICE.MAR.AAA"),
  jurisdiction = "AB",
  ecozone = 4
) {
  # small helper for unit tests: bypass standardize_* by building keys directly
  sp <- v2b_split_species_nfi(species)
  tibble::tibble(
    .row_id = seq_along(species),
    juris_id = rep(jurisdiction, length(species)),
    ecozone = rep(ecozone, length(species)),
    species_nfi = species,
    genus = sp$genus,
    species = sp$species,
    variety = sp$variety
  )
}

# ---- unit tests: pure logic with mock params ---------------------------------

testthat::test_that("v2b_split_species_nfi splits genus/species/variety", {
  x <- c("PICE.MAR", "PICE.MAR.AAA", "PICE.MAR.")
  out <- v2b_split_species_nfi(x)

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_equal(out$genus, c("PICE", "PICE", "PICE"))
  testthat::expect_equal(out$species, c("MAR", "MAR", "MAR"))
  testthat::expect_equal(out$variety, c(NA_character_, "AAA", NA_character_))
})

testthat::test_that("v2b_component_keys returns expected join keys", {
  testthat::expect_equal(
    v2b_component_keys("B3"),
    c("juris_id", "ecozone", "genus", "species", "variety")
  )
  testthat::expect_equal(
    v2b_component_keys("B5"),
    c("juris_id", "ecozone", "genus")
  )
  testthat::expect_equal(
    v2b_component_keys("B14"),
    c("juris_id", "ecozone", "genus")
  )
  testthat::expect_equal(
    v2b_component_keys("B6_tb"),
    c("juris_id", "ecozone", "genus", "species", "variety")
  )
  testthat::expect_equal(
    v2b_component_keys("B7_tb"),
    c("juris_id", "ecozone", "genus", "species", "variety")
  )
  testthat::expect_error(
    v2b_component_keys("NOPE"),
    class = "ctae_v2b_unknown_component"
  )
})

testthat::test_that("v2b_match_marker picks expected marker and errors when unavailable", {
  out1 <- tibble::tibble(.row_id = 1L, source_table = "B3", a = 1)
  p1 <- tibble::tibble(
    juris_id = "AB",
    ecozone = 4,
    genus = "PICE",
    species = "MAR",
    variety = NA_character_,
    a = 1
  )
  join1 <- c("juris_id", "ecozone", "genus", "species", "variety")
  testthat::expect_identical(v2b_match_marker(out1, p1, join1), "source_table")

  out2 <- tibble::tibble(.row_id = 1L, a = 1)
  p2 <- tibble::tibble(juris_id = "AB", ecozone = 4, genus = "PICE", a = 1)
  join2 <- c("juris_id", "ecozone", "genus")
  testthat::expect_identical(v2b_match_marker(out2, p2, join2), "a")

  out3 <- tibble::tibble(
    .row_id = 1L,
    juris_id = "AB",
    ecozone = 4,
    genus = "PICE"
  )
  p3 <- tibble::tibble(juris_id = "AB", ecozone = 4, genus = "PICE")
  testthat::expect_error(
    v2b_match_marker(out3, p3, join2),
    class = "ctae_v2b_bad_param_table"
  )
})

testthat::test_that("v2b_fetch_params matches and preserves input order", {
  params <- make_mock_params_v2b()
  keys <- make_mock_keys(species = c("PICE.MAR", "PICE.MAR.AAA"))

  # For B3: one key has variety NA, other has AAA
  p3 <- v2b_fetch_params(
    "B3",
    keys,
    params_list = params,
    allow_variety_fallback = TRUE
  )

  testthat::expect_equal(p3$.row_id, c(1L, 2L))
  testthat::expect_equal(p3$a, c(2, 2))
  testthat::expect_equal(p3$b, c(0.7, 0.7))
})

testthat::test_that("v2b_fetch_params variety fallback works (variety -> NA)", {
  params <- make_mock_params_v2b()
  keys <- make_mock_keys(species = c("PICE.MAR.BBB")) # BBB not in params

  p3 <- v2b_fetch_params(
    "B3",
    keys,
    params_list = params,
    allow_variety_fallback = TRUE
  )

  # should fall back to variety = NA row
  testthat::expect_equal(p3$variety, NA_character_)
  testthat::expect_equal(p3$a, 2)
})

testthat::test_that("v2b_fetch_params errors when missing params", {
  params <- make_mock_params_v2b()
  keys <- make_mock_keys(species = c("ABIE.BAL")) # not present

  testthat::expect_error(
    v2b_fetch_params("B3", keys, params_list = params),
    class = "ctae_v2b_missing_params"
  )
})

testthat::test_that("v2b_fetch_params validates component/keys/param-table schema", {
  params <- make_mock_params_v2b()
  keys <- make_mock_keys(species = c("PICE.MAR"))

  testthat::expect_error(
    v2b_fetch_params("NOPE", keys, params_list = params),
    class = "ctae_v2b_missing_component"
  )

  bad_keys <- dplyr::select(keys, -variety)
  testthat::expect_error(
    v2b_fetch_params("B3", bad_keys, params_list = params),
    class = "ctae_v2b_bad_keys"
  )

  params_bad <- params
  params_bad$B3 <- dplyr::select(params_bad$B3, -species)
  testthat::expect_error(
    v2b_fetch_params("B3", keys, params_list = params_bad),
    class = "ctae_v2b_bad_param_table"
  )
})

testthat::test_that("v2b_fetch_params species->SPP fallback works when enabled", {
  params <- make_mock_params_v2b()
  params$B3 <- tibble::tibble(
    juris_id = "AB",
    ecozone = 4,
    genus = "PICE",
    species = "SPP",
    variety = NA_character_,
    a = 3,
    b = 0.8,
    source_table = "B3"
  )

  keys <- make_mock_keys(species = c("PICE.GLA"))

  out <- v2b_fetch_params(
    "B3",
    keys,
    params_list = params,
    allow_variety_fallback = TRUE,
    allow_species_spp_fallback = TRUE
  )

  testthat::expect_equal(out$.row_id, 1L)
  testthat::expect_equal(out$species, "SPP")
  testthat::expect_equal(out$a, 3)
})

testthat::test_that("stemwood expansion retains the upper cap and handles missing inputs", {
  testthat::expect_equal(v2b_stem_merch(100, a = 2, b = 0.7), 2 * (100^0.7))

  f <- v2b_expansion_factor(
    stem = c(100, 100, NA_real_),
    a = 1,
    b = 1,
    k = 0,
    cap = c(50, NA_real_, 50)
  )
  testthat::expect_equal(f, c(50, 100, NA_real_))
})

testthat::test_that("v2b_props_from_table6 returns proportions summing to 1", {
  props <- v2b_props_from_table6(
    x = 100,
    a1 = -1,
    a2 = 0,
    a3 = 0,
    b1 = -2,
    b2 = 0,
    b3 = 0,
    c1 = 1,
    c2 = 0,
    c3 = 0
  )
  testthat::expect_s3_class(props, "tbl_df")
  s <- props$p_sw + props$p_sb + props$p_br + props$p_fl
  testthat::expect_equal(as.numeric(s), 1, tolerance = 1e-12)
})

# ---- integration tests: run against real package tables if available ---------

testthat::test_that("v2b_build_keys validates and standardizes inputs", {
  testthat::skip_if_not(exists("v2b_build_keys", mode = "function"))
  testthat::skip_if_not(exists(
    "standardize_jurisdiction_code",
    mode = "function"
  ))
  testthat::skip_if_not(exists("standardize_species_code", mode = "function"))

  keys <- v2b_build_keys(
    species = c("PICE.MAR", "PICE.MAR.AAA"),
    jurisdiction = c("AB", "AB"),
    ecozone = c(4, 4)
  )

  testthat::expect_s3_class(keys, "tbl_df")
  testthat::expect_named(
    keys,
    c(
      ".row_id",
      "juris_id",
      "ecozone",
      "species_nfi",
      "genus",
      "species",
      "variety"
    )
  )
  testthat::expect_equal(keys$.row_id, 1:2)
  testthat::expect_true(all(keys$juris_id == "AB"))
  testthat::expect_true(all(keys$ecozone == 4))
})

testthat::test_that("v2b_stem_biomass returns expected shape and non-negative components", {
  testthat::skip_if_not(exists("parameters_v2b", inherits = TRUE))
  testthat::skip_if_not(exists("v2b_stem_biomass", mode = "function"))

  out <- v2b_stem_biomass(
    vol_merchantable = 100,
    keys = v2b_build_keys("PICE.MAR", "AB", 4)
  )

  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_named(
    out,
    c("b_m", "b_n", "b_nm", "b_s", "f_nm", "f_s", "has_sapling")
  )

  # b_m should be finite and >= 0 for positive volume in most models
  testthat::expect_true(is.finite(out$b_m))
  testthat::expect_true(out$b_m >= 0)
  testthat::expect_true(is.finite(out$b_nm))
  testthat::expect_true(out$b_nm >= 0)
  testthat::expect_true(is.finite(out$b_s))
  testthat::expect_true(out$b_s >= 0)
})

testthat::test_that("v2b reports components consistent with stem and aboveground totals", {
  out <- v2b(
    400,
    species = "PSEU.MEN",
    jurisdiction = "BC",
    ecozone = 13,
    include_props = TRUE,
    include_intermediates = TRUE
  )

  testthat::expect_equal(out$p_sw + out$p_sb + out$p_br + out$p_fl, 1)
  testthat::expect_equal(out$b_stem_total, out$b_nm + out$b_s)
  testthat::expect_equal(
    out$b_total,
    out$b_stem_total + out$b_bark + out$b_branches + out$b_foliage
  )
})

testthat::test_that("v2b output columns respect include_props/include_intermediates flags", {
  testthat::skip_if_not(exists("parameters_v2b", inherits = TRUE))
  testthat::skip_if_not(exists("v2b", mode = "function"))

  base <- v2b(
    vol_merchantable = 400,
    species = "PSEU.MEN",
    jurisdiction = "BC",
    ecozone = 13
  )
  testthat::expect_named(
    base,
    c("b_total", "b_bark", "b_branches", "b_foliage")
  )

  with_props <- v2b(
    vol_merchantable = 400,
    species = "PSEU.MEN",
    jurisdiction = "BC",
    ecozone = 13,
    include_props = TRUE
  )
  testthat::expect_true(all(
    c("p_sw", "p_sb", "p_br", "p_fl") %in% names(with_props)
  ))

  with_int <- v2b(
    vol_merchantable = 400,
    species = "PSEU.MEN",
    jurisdiction = "BC",
    ecozone = 13,
    include_intermediates = TRUE
  )
  testthat::expect_true(all(
    c(
      "b_m",
      "b_n",
      "b_nm",
      "b_s",
      "f_nm",
      "f_s",
      "has_sapling",
      "b_stem_total"
    ) %in%
      names(with_int)
  ))

  with_int_clamped <- v2b(
    vol_merchantable = 400,
    species = "PSEU.MEN",
    jurisdiction = "BC",
    ecozone = 13,
    include_intermediates = TRUE,
    clamp_x = TRUE
  )
  testthat::expect_true("volume_used" %in% names(with_int_clamped))
})

testthat::test_that("v2b_build_keys rejects invalid ecozone code", {
  testthat::expect_error(
    v2b_build_keys(
      species = "PICE.MAR",
      jurisdiction = "AB",
      ecozone = 99
    ),
    class = "ctae_invalid_ecozone"
  )
})

testthat::test_that("v2b matches Boudewyn Tables 3-7 below, inside and above the volume range", {
  # Independent calculations from the Appendix 2 CSVs for BC/13/CANFI 500.
  expected <- tibble::tribble(
    ~b_total      , ~b_bark      , ~b_branches  , ~b_foliage  , ~p_sw        , ~p_sb        , ~p_br        , ~p_fl        ,
      10.10511433 ,   0.98231926 ,   2.52331437 ,  2.64528206 , 0.3913066698 , 0.0972101087 , 0.2497066626 , 0.2617765590 ,
     287.33673759 ,  33.20885774 ,  47.89210988 , 28.12489753 , 0.6198680821 , 0.1155747017 , 0.1666759019 , 0.0978813143 ,
    2126.71104987 , 250.17368672 , 177.68735027 , 44.66725604 , 0.7778126497 , 0.1176340748 , 0.0835503019 , 0.0210029736
  )
  vol <- c(1, 350, 4000)
  testthat::expect_warning(
    got <- v2b(vol, "PSEU.MEN", "BC", 13, include_props = TRUE),
    "boundary proportions",
    class = "ctae_v2b_extrapolation"
  )
  testthat::expect_equal(got, expected)

  clamped <- v2b(
    vol,
    "PSEU.MEN",
    "BC",
    13,
    include_props = TRUE,
    include_intermediates = TRUE,
    renormalize = FALSE,
    clamp_x = TRUE
  )
  testthat::expect_equal(clamped[names(expected)], expected)
  testthat::expect_equal(clamped$volume_used, c(2.587423538, 350, 3057.8851584))
})

testthat::test_that("biomass-based proportions use Table 7 only outside the input domain", {
  # Appendix 2 biomass Tables 6 and 7 for AB/6/CANFI 101.
  x <- c(0, 0.7115, 120, 263.50511875, 300, NA_real_)
  expected <- tibble::tribble(
    ~p_sw        , ~p_sb        , ~p_br        , ~p_fl        ,
    0.6134983398 , 0.1017742562 , 0.1784404225 , 0.1062869815 ,
    0.6134983398 , 0.1017742562 , 0.1784404225 , 0.1062869815 ,
    0.6408476085 , 0.1052320079 , 0.1209031938 , 0.1330171898 ,
    0.7474020190 , 0.0912317952 , 0.0944609434 , 0.0669052424 ,
    0.7474020190 , 0.0912317952 , 0.0944609434 , 0.0669052424 ,
    NA_real_     , NA_real_     , NA_real_     , NA_real_
  )
  got <- agb_component_proportions(
    x,
    "agb",
    "PICE.MAR",
    "AB",
    6,
    clamp_x = TRUE
  )
  testthat::expect_equal(got[names(expected)], expected)
  testthat::expect_equal(got$x_used, x[c(2, 2, 3, 4, 4, 6)])
})

testthat::test_that("Boudewyn expansion factors do not subtract stemwood biomass", {
  # Within the Table 7 ranges, B4 falls below 1 for ABIE.LAS and B5 for PSEU.MEN.
  got <- v2b(
    c(260, 1000),
    c("ABIE.LAS", "PSEU.MEN"),
    "BC",
    c(4, 13),
    include_intermediates = TRUE
  )
  testthat::expect_equal(got$f_nm[1], 1)
  testthat::expect_equal(got$f_s[2], 1)
  testthat::expect_true(all(got$b_n >= 0 & got$b_s >= 0 & got$b_nm >= got$b_m))
})

test_that("Boudewyn uses the primary CANFI fit when two rows share an NFI key", {
  # Table 4 predictions from the distinct primary rows in Nova Scotia and Quebec.
  out <- v2b(
    100, c("GENH.SPP", "FRAX.PEN"), c("NS", "QC"), c(7, 8),
    include_intermediates = TRUE, clamp_x = TRUE
  )
  expect_equal(out$f_nm, c(1.213032146041, 1.109485751909))
  for (component in c("B3", "B4", "B6_vol", "B6_tb", "B7_vol", "B7_tb")) {
    p <- parameters_v2b[[component]]
    expect_identical(anyDuplicated(p[v2b_component_keys(component)]), 0L)
  }
  expect_true(is.finite(v2b(100, "GENH.SPP", "PE", 7, clamp_x = TRUE)$b_total))
})

test_that("the Saskatchewan ash fit uses Table 6 when Table 7 gives no bounds", {
  vol <- v2b(100, "FRAX.SPP", "SK", 6, include_props = TRUE)
  agb <- agb_component_proportions(100, "agb", "FRAX.SPP", "SK", 6, clamp_x = TRUE)
  expect_equal(vol$p_sw, 0.72057428081753)
  expect_equal(agb$p_sw, 0.7308787247628)
  expect_identical(agb$x_used, 100)
})

test_that("Boudewyn inputs must be finite nonnegative numeric vectors or NA", {
  expect_error(v2b(-10, "PICE.MAR", "AB", 6), "vol_merchantable")
  expect_error(v2b(Inf, "PICE.MAR", "AB", 6), "finite")
  expect_error(v2b(matrix(100), "PICE.MAR", "AB", 6), "numeric vector")
  expect_error(agb_component_proportions("100", "vol", "PICE.MAR", "AB", 6), "numeric")
  expect_error(agb_component_proportions(NaN, "agb", "PICE.MAR", "AB", 6), "finite")
  expect_identical(v2b(NA, "PICE.MAR", "AB", 6), v2b(NA_real_, "PICE.MAR", "AB", 6))
  expect_identical(
    agb_component_proportions(NA, "vol", "PICE.MAR", "AB", 6),
    agb_component_proportions(NA_real_, "vol", "PICE.MAR", "AB", 6)
  )
})

testthat::test_that("Boudewyn batch inputs recycle scalars and reject incompatible lengths", {
  x <- c(100, 200, 300)
  expected <- dplyr::bind_rows(lapply(
    x,
    v2b,
    species = "PICE.MAR",
    jurisdiction = "AB",
    ecozone = 9
  ))
  testthat::expect_equal(v2b(x, "PICE.MAR", "AB", 9), expected)
  testthat::expect_equal(
    v2b(100, c("PICE.MAR", "PICE.GLA"), "AB", 9),
    dplyr::bind_rows(
      v2b(100, "PICE.MAR", "AB", 9),
      v2b(100, "PICE.GLA", "AB", 9)
    )
  )
  testthat::expect_error(
    v2b(x, c("PICE.MAR", "PICE.GLA"), "AB", 9),
    "Incompatible input lengths"
  )
  testthat::expect_error(
    agb_component_proportions(x, "agb", "PICE.MAR", c("AB", "BC"), 6),
    "Incompatible input lengths"
  )
})

testthat::test_that("Boudewyn functions return typed empty output for compatible empty inputs", {
  for (clamp_x in c(FALSE, TRUE)) {
    one <- v2b(100, "PICE.MAR", "AB", 9, TRUE, TRUE, clamp_x = clamp_x)
    testthat::expect_identical(
      v2b(
        numeric(),
        character(),
        character(),
        integer(),
        TRUE,
        TRUE,
        clamp_x = clamp_x
      ),
      one[0, ]
    )
    one <- agb_component_proportions(
      120,
      "agb",
      "PICE.MAR",
      "AB",
      6,
      clamp_x = clamp_x
    )
    testthat::expect_identical(
      agb_component_proportions(
        120,
        "agb",
        character(),
        "AB",
        6,
        clamp_x = clamp_x
      ),
      one[0, ]
    )
  }
  testthat::expect_error(
    v2b(numeric(), c("PICE.MAR", "PICE.GLA"), "AB", 9),
    "Incompatible input lengths"
  )
})


test_that("Boudewyn functions accept ecozone as number, EN name, and FR name", {
  # pick some simple, valid inputs (adjust if your functions require more args)
  vol_total <- c(100, 100, 100)
  ecozone_num <- c(5, 10, 6)

  ecozone_en <- c("Taiga Shield", "Prairie", "Boreal Shield")
  ecozone_fr <- c("Taïga du Bouclier", "Prairies", "Bouclier boréal")

  # ---- v2b() ----
  out_num_v2b <- v2b(
    vol_merchantable = vol_total,
    ecozone = ecozone_num,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )
  out_en_v2b <- v2b(
    vol_merchantable = vol_total,
    ecozone = ecozone_en,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )
  out_fr_v2b <- v2b(
    vol_merchantable = vol_total,
    ecozone = ecozone_fr,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )

  expect_equal(out_en_v2b, out_num_v2b)
  expect_equal(out_fr_v2b, out_num_v2b)

  # ---- vol_total_to_merchantable() ----
  out_num_m <- vol_total_to_merchantable(
    vol_total = vol_total,
    ecozone = ecozone_num,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )
  out_en_m <- vol_total_to_merchantable(
    vol_total = vol_total,
    ecozone = ecozone_en,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )
  out_fr_m <- vol_total_to_merchantable(
    vol_total = vol_total,
    ecozone = ecozone_fr,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )

  expect_equal(out_en_m, out_num_m)
  expect_equal(out_fr_m, out_num_m)
})

test_that("Boudewyn functions accept mixed ecozone vectors (name + number)", {
  vol_total <- c(100, 100)
  ecozone_mixed <- c("BP", 6)

  out_v2b <- v2b(
    vol_merchantable = vol_total,
    ecozone = ecozone_mixed,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )
  out_ref <- v2b(
    vol_merchantable = vol_total,
    ecozone = c(9, 6),
    species = "PICE.MAR",
    jurisdiction = "AB"
  )

  expect_equal(out_v2b, out_ref)

  out_m <- vol_total_to_merchantable(
    vol_total = vol_total,
    ecozone = ecozone_mixed,
    species = "PICE.MAR",
    jurisdiction = "AB"
  )

  out_ref_m <- vol_total_to_merchantable(
    vol_total = vol_total,
    ecozone = c(9, 6),
    species = "PICE.MAR",
    jurisdiction = "AB"
  )

  expect_equal(out_m, out_ref_m)
})

test_that("Boudewyn functions error clearly on unknown ecozone names", {
  vol_total <- 100

  expect_error(
    v2b(
      vol_total,
      ecozone = "Not a real ecozone",
      species = "PICE.MAR",
      jurisdiction = "AB"
    ),
    "Unknown ecozone name",
    fixed = FALSE
  )

  expect_error(
    vol_total_to_merchantable(
      vol_total = vol_total,
      ecozone = "Not a real ecozone",
      species = "PICE.MAR",
      jurisdiction = "AB"
    ),
    "Unknown ecozone name",
    fixed = FALSE
  )
})

test_that("Boudewyn functions error clearly on invalid ecozone numbers", {
  vol_total <- 100

  expect_error(
    v2b(vol_total, ecozone = 99, species = "PICE.MAR", jurisdiction = "AB"),
    "Invalid ecozone number",
    fixed = FALSE
  )

  expect_error(
    vol_total_to_merchantable(
      vol_total = vol_total,
      ecozone = 0,
      species = "PICE.MAR",
      jurisdiction = "AB"
    ),
    "Invalid ecozone number",
    fixed = FALSE
  )
})
