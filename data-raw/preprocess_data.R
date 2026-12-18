# code to prepare the package data files containing model parameters

library(tidyverse)
source("R/utils.R")

# data - merchantability  criteria ####

merchcrit <- tibble::tribble(
  ~Province , ~Species    , ~BEC_group     , ~StumpHT , ~TopDBH , ~MinDBH ,
  # --- Non-BC stays as-is, BEC_group = NA ---
  "NL"      , "ALL"       , NA_character_  ,       15 ,  7.6    ,  9.0    ,
  "NS"      , "ALL"       , NA_character_  ,       15 ,  7.0    ,  9.0    ,
  "PE"      , "ALL"       , NA_character_  ,       15 ,  8.0    ,  9.0    ,
  "NB"      , "ALL"       , NA_character_  ,       15 ,  8.0    ,  9.1    ,
  "QC"      , "ALL"       , NA_character_  ,       15 ,  9.0    ,  9.0    ,

  "MB"      , "ALL"       , NA_character_  ,       30 ,  7.6    ,  9.1    ,
  "SK"      , "ALL"       , NA_character_  ,       30 ,  7.0    ,  7.0    ,
  "AB"      , "ALL"       , NA_character_  ,       30 ,  7.0    , 13.0    ,
  "YT"      , "ALL"       , NA_character_  ,       30 , 10.0    , 15.0    ,
  "NT"      , "ALL"       , NA_character_  ,       30 , 10.2    , 10.2    ,

  # --- Ontario (ON): ----
  "ON"      , "ALL"       , NA_character_  ,       30 , 13.1    ,  9.0    , #conservative for unknown species,
  # Ontario (ON): species-group upper diameter limits (DOB) from Scaling Manual Table 3
  # Note: these values map to TopDBH (minimum top diameter outside bark)
  "ON"      , "POPU.SPP"  , NA_character_  ,       30 , 13.1    ,  9.0    , # Poplar group
  "ON"      , "BETU.PAP"  , NA_character_  ,       30 , 13.1    ,  9.0    , # White birch (explicit exception)
  "ON"      , "PINU.STR"  , NA_character_  ,       30 , 13.1    ,  9.0    , # White pine
  "ON"      , "PINU.RES"  , NA_character_  ,       30 , 13.1    ,  9.0    , # Red pine
  "ON"      , "TSUG.CAN"  , NA_character_  ,       30 , 13.1    ,  9.0    , # Hemlock (eastern hemlock)

  # Conifers (except white/red pine + hemlock): use genus-level conifer fallbacks
  "ON"      , "PICE.SPP"  , NA_character_  ,       30 ,  9.1    ,  9.0    ,
  "ON"      , "ABIE.SPP"  , NA_character_  ,       30 ,  9.1    ,  9.0    ,
  "ON"      , "LARI.SPP"  , NA_character_  ,       30 ,  9.1    ,  9.0    ,
  "ON"      , "THUJ.SPP"  , NA_character_  ,       30 ,  9.1    ,  9.0    ,
  "ON"      , "PINU.SPP"  , NA_character_  ,       30 ,  9.1    ,  9.0    ,

  # Hardwoods (except poplar/white birch): genus-level hardwood fallbacks
  "ON"      , "ACER.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    ,
  "ON"      , "FAGU.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    ,
  "ON"      , "QUER.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    ,
  "ON"      , "FRAX.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    ,
  "ON"      , "ULMU.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    ,
  "ON"      , "BETU.SPP"  , NA_character_  ,       30 , 17.1    ,  9.0    , # overrides for birches EXCEPT BETU.PAP (handled above)

  # --- BC: BEC-specific. BEC zones are grouped ---
  # Coast wet (e.g., CWH/MH typical mature coastal utilization)
  "BC"      , "THUJ.PLI"  , "Coast_wet"    ,       30 , 15.0    , 17.5    ,
  "BC"      , "TSUG.HET"  , "Coast_wet"    ,       30 , 15.0    , 17.5    ,
  "BC"      , "PSEU.MEN"  , "Coast_wet"    ,       30 , 15.0    , 17.5    ,
  "BC"      , "ABIE.AMA"  , "Coast_wet"    ,       30 , 15.0    , 17.5    ,
  "BC"      , "PICE.SPP"  , "Coast_wet"    ,       30 , 15.0    , 17.5    ,

  # Coast dry / transition (CDF etc.)
  "BC"      , "ALNU.RUB"  , "Coast_dry"    ,       30 , 10.0    , 12.5    ,
  "BC"      , "PICE.SPP"  , "Coast_dry"    ,       30 , 10.0    , 17.5    ,
  "BC"      , "TSUG.HET"  , "Coast_dry"    ,       30 , 10.0    , 17.5    ,
  "BC"      , "PSEU.MEN"  , "Coast_dry"    ,       30 , 10.0    , 17.5    ,
  "BC"      , "ABIE.AMA"  , "Coast_dry"    ,       30 , 10.0    , 17.5    ,

  # Interior (default interior conifer)
  "BC"      , "PICE.SPP"  , "Interior_wet" ,       30 , 10.0    , 17.5    ,
  "BC"      , "PICE.SPP"  , "Interior_dry" ,       30 , 10.0    , 17.5    ,
  "BC"      , "PINU.CON"  , "Interior_dry" ,       30 , 10.0    , 12.5    ,

  # --- BC: BEC-independent conservative fallback layer ---
  # Use when BEC_zone is missing/unknown (conservative: TopDBH=15, MinDBH=17.5)
  "BC"      , "THUJ.PLI"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    ,
  "BC"      , "TSUG.HET"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    ,
  "BC"      , "PSEU.MEN"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    ,
  "BC"      , "ABIE.AMA"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    ,
  "BC"      , "PICE.SPP"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    ,
  # Broadleaf already in table; keep MinDBH as you had, but apply conservative TopDBH
  "BC"      , "ALNU.RUB"  , "UNKNOWN"      ,       30 , 15.0    , 12.5    ,

  # --- BC: additional conifers, BEC-independent conservative ---
  "BC"      , "ABIE.LAS"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    , # Subalpine fir
  "BC"      , "LARI.OCC"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    , # Western larch
  "BC"      , "PINU.PON"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    , # Ponderosa pine
  "BC"      , "PINU.MON"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    , # Western white pine
  "BC"      , "CHAM.NOO"  , "UNKNOWN"      ,       30 , 15.0    , 17.5    , # Yellow cedar

  # Catch-all: species unknown AND BEC unknown
  "BC"      , "ALL"       , "UNKNOWN"      ,       30 , 15.0    , 17.5
)

usethis::use_data(merchcrit, overwrite = T)


# data - national agb parameters (Lambert/Ung) ####
parameters_LambertUng <- read.csv("data-raw/parameters_LambertUng.csv")

# data - national growth and yield (Ung et al. 2009) ####
# Preserve the legacy 25-species tables. The article reports estimates for
# three species and does not establish the identity of the legacy maple row.
parameters_Ung2009 <- list(
  Nat1 = read.csv("data-raw/ung2009_nat1.csv"),
  Nat2 = read.csv("data-raw/ung2009_nat2.csv")
)
stopifnot(
  !anyNA(parameters_Ung2009$Nat1),
  !anyNA(parameters_Ung2009$Nat2),
  !anyDuplicated(parameters_Ung2009$Nat1$Species),
  identical(parameters_Ung2009$Nat1$Species, parameters_Ung2009$Nat2$Species)
)

# data - climate-based agb parameters (Xu et al. 2021) ####
parameters_Xu2021 <- readr::read_csv(
  "data-raw/Xu2021_parameters.csv",
  show_col_types = FALSE
)

# data - tree biomass parameters (Xing et al. 2019) ####
parameters_Xing2019 <- readr::read_csv(
  "data-raw/Xing2019_parameters.csv",
  show_col_types = FALSE
)

# data - shrub and short-stature tree biomass parameters (Flade et al. 2020) ####
parameters_Flade2020 <- readr::read_csv(
  "data-raw/Flade2020_parameters.csv",
  show_col_types = FALSE
)

# data - small peatland black spruce biomass parameters (Voicu et al. 2026) ####
parameters_Voicu2026 <- readr::read_csv(
  "data-raw/Voicu2026_parameters.csv",
  show_col_types = FALSE
)

# data - boreal tree biomass parameters (Bond-Lamberty et al. 2002) ####
parameters_BondLamberty2002 <- readr::read_csv(
  "data-raw/BondLamberty2002_parameters.csv",
  show_col_types = FALSE
)

# data - west-central Canadian boreal tree biomass parameters (Case and Hall 2008) ####
parameters_CaseHall2008 <- readr::read_csv(
  "data-raw/CaseHall2008_parameters.csv",
  show_col_types = FALSE
)

parameters_Campbell1985 <- readr::read_csv(
  "data-raw/Campbell1985_agb_parameters.csv",
  show_col_types = FALSE
)

parameters_MarshallWang1995 <- readr::read_csv(
  "data-raw/MarshallWang1995_agb_parameters.csv",
  show_col_types = FALSE
)

parameters_Ker1980b <- readr::read_csv(
  "data-raw/Ker1980b_agb_parameters.csv",
  show_col_types = FALSE
)

parameters_Ker1984 <- readr::read_csv(
  "data-raw/Ker1984_agb_parameters.csv",
  show_col_types = FALSE
) |>
  tidyr::separate_longer_delim(nfi_species, delim = "|")

parameters_Freedman1982 <- readr::read_csv(
  "data-raw/Freedman1982_agb_parameters.csv",
  show_col_types = FALSE
) |>
  dplyr::left_join(
    readr::read_csv("data-raw/Freedman1982_agb_dbh_limits.csv", show_col_types = FALSE) |>
      dplyr::select(nfi_species, dbh_min, dbh_max),
    by = "nfi_species",
    relationship = "many-to-one"
  )
stopifnot(!anyNA(parameters_Freedman1982[c("dbh_min", "dbh_max")]))

# data - model parameters for the Canadian national taper models (Ung et al 2013) ####
# original csv files with model parameters provided by Juha Metsaranta.

natdbh = read.csv("data-raw/NationalDBH.csv") # Canadian national taper models, DBH
parameters_NationalTaperModelsDBH <- natdbh %>%
  select(-me_eng) %>%
  mutate(Species = standardize_species_code(Species))
# usethis::use_data(
#   parameters_NationalTaperModelsDBH,
#   overwrite = T,
#   internal = T
# )

natdbhht = read.csv("data-raw/NationalDBHHT.csv") #Canadian national taper models, DBH + H
parameters_NationalTaperModelsDBHHT <- natdbhht %>%
  select(-name_eng) %>%
  mutate(Species = standardize_species_code(Species))
# usethis::use_data(
#   parameters_NationalTaperModelsDBHHT,
#   overwrite = T,
#   internal = T
# )

# data for the Honer model
# Entered manually from Honer et al 1983 paper.
parameters_Honer <- readxl::read_excel("data-raw/Honer1983_parameters.xlsx")
# usethis::use_data(parameters_Honer, overwrite = T, internal = T)

# data - Kozak 1994 models for BC ####
parameters_Kozak94 <- readxl::read_excel("data-raw/kozak1994_parameters.xlsx")
parameters_Kozak94 <-
  parameters_Kozak94 %>%
  mutate(
    bec_zone = bec_zone %>%
      str_remove_all("\\s*\\([^)]*\\)")
  ) %>%
  select(-source_page, -species_name, -species_code_bc, -n_sample) %>%
  rename(Species = species, Subregion = bec_zone)

kozak94_coefficients <- select(parameters_Kozak94, a0:bias_signf)
stopifnot(
  all(is.finite(as.matrix(kozak94_coefficients))),
  all(parameters_Kozak94$a0 > 0),
  all(parameters_Kozak94$a2 > 0),
  all(abs(parameters_Kozak94$b5) < 5),
  all(abs(parameters_Kozak94$b6) < 0.1),
  all(parameters_Kozak94$bias_signf %in% c(0, 1)),
  !anyDuplicated(select(parameters_Kozak94, Species, Subregion))
)

# data - Zakrzewski 2013 model for ON ####

# translating species to NFI codes
ON_species_dict <- read.csv("data-raw/ON_species_dict.csv")

CanadianTreeSpecies <- readr::read_csv(
  "data-raw/CanadianTreeSpeciesData.csv",
  na = c("", "NA"),
  show_col_types = FALSE
)
# 'https://raw.githubusercontent.com/ptompalski/CanadianTreeSpecies/refs/heads/main/data-raw/CanadianTreeSpeciesData.csv'
# )

# These identifiers are used by Penner (2010), Carmean et al. (1989), and Scott
# and Voorhis (1986). No inventory code crosswalk is established here.
model_species <- tibble::tribble(
  ~NFI_code, ~CommonNameEnglish, ~ScientificName,
  "CARY.GLA", "pignut hickory", "Carya glabra",
  "CHAM.THY", "Atlantic white-cedar", "Chamaecyparis thyoides",
  "LIQU.STY", "sweetgum", "Liquidambar styraciflua",
  "PINU.ECH", "shortleaf pine", "Pinus echinata",
  "PINU.TAE", "loblolly pine", "Pinus taeda",
  "PINU.VIR", "Virginia pine", "Pinus virginiana"
) |>
  dplyr::mutate(Genus = substr(NFI_code, 1L, 4L), Species = substr(NFI_code, 6L, 8L))

species_dictionary <- CanadianTreeSpecies %>%
  transmute(
    NFI_code,
    CommonNameEnglish,
    CommonNameFrench,
    ScientificName,
    Genus,
    Species,
    Var
  ) %>%
  bind_rows(model_species) %>%
  distinct() %>%
  group_by(NFI_code) %>%
  summarise(
    CommonNameEnglish = str_c(
      sort(unique(na.omit(CommonNameEnglish))),
      collapse = " / "
    ),
    CommonNameFrench = str_c(
      sort(unique(na.omit(CommonNameFrench))),
      collapse = " / "
    ),
    ScientificName = str_c(
      sort(unique(na.omit(ScientificName))),
      collapse = " / "
    ),
    Genus = str_c(sort(unique(na.omit(Genus))), collapse = " / "),
    Species = str_c(sort(unique(na.omit(Species))), collapse = " / "),
    Var = str_c(sort(unique(na.omit(Var))), collapse = " / "),
    .groups = "drop"
  ) %>%
  arrange(NFI_code)

jurisdiction_code_cols <- c(
  "ab_code",
  "bc_code",
  "nb_code",
  "nt_code",
  "on_code",
  "ns_code",
  "sk_code",
  "yt_code",
  "pe_code",
  "qc_code",
  "mb_code",
  "nl_code"
)

species_code_lookup <- CanadianTreeSpecies %>%
  transmute(
    NFI_code,
    canfi_code,
    ab_code,
    bc_code,
    nb_code,
    nt_code,
    on_code,
    ns_code,
    sk_code,
    yt_code,
    pe_code,
    qc_code,
    mb_code,
    nl_code
  ) %>%
  mutate(
    canfi_code = as.character(canfi_code)
  ) %>%
  select(
    NFI_code,
    canfi_code,
    all_of(jurisdiction_code_cols)
  ) %>%
  pivot_longer(
    cols = c(canfi_code, all_of(jurisdiction_code_cols)),
    names_to = "source_column",
    values_to = "code",
    values_drop_na = TRUE
  ) %>%
  mutate(
    code = as.character(code),
    code_system = case_when(
      source_column == "canfi_code" ~ "canfi",
      TRUE ~ "jurisdiction"
    ),
    jurisdiction = case_when(
      code_system == "jurisdiction" ~ str_remove(source_column, "_code$"),
      TRUE ~ NA_character_
    )
  ) %>%
  select(code_system, jurisdiction, code, NFI_code) %>%
  distinct() %>%
  arrange(code_system, jurisdiction, code, NFI_code)

CanadianTreeSpecies_ON <- species_code_lookup %>%
  filter(code_system == "jurisdiction", jurisdiction == "on") %>%
  transmute(on_code = code, NFI_code) %>%
  distinct()

usethis::use_data(species_dictionary, species_code_lookup, overwrite = TRUE)
# CanadianTreeSpecies_ON

ON_vol_coef <- read_csv(
  "data-raw/ON_Vol_Coef.csv",
  show_col_types = FALSE,
  trim_ws = TRUE
)

parameters_Zakrzewski2013 <-
  ON_vol_coef %>%
  mutate(
    # Table 2 shape equations follow the donor fit for tamarack (25) and hemlock (19).
    s_form = case_when(
      tree_spec %in% c(20L, 3L, 2L, 13L, 25L) ~ "log",
      tree_spec == 22L ~ "linear",
      tree_spec == 1L ~ "exp",
      tree_spec %in% c(12L, 19L) ~ "power",
      chi > 0 ~ "constant"
    )
  ) %>%
  left_join(ON_species_dict, by = join_by(tree_spec == Spp_num)) %>%
  relocate(Spp_alpha) %>%
  mutate(Spp_alpha = toupper(Spp_alpha)) %>%
  left_join(CanadianTreeSpecies_ON, by = join_by(Spp_alpha == on_code)) %>%

  # two codes missing, entering them manually
  mutate(
    NFI_code = case_when(
      is.na(NFI_code) & Spp_alpha == "YB" ~ "BETU.ALL",
      is.na(NFI_code) & is.na(Spp_alpha) ~ "UNKN.SPP",
      TRUE ~ NFI_code
    )
  ) %>%

  relocate(NFI_code) %>%
  rename(Species = NFI_code) %>%
  select(-Spp_alpha, -tree_spec)

stopifnot(!anyNA(parameters_Zakrzewski2013$s_form))

# ------------------------------------------------------------------------------
# NOTE: The three datasets imported below (Huang, GalBella, Klos) contain parameters for the same model - Kozak88 taper equation.

# data - Huang 1994 models for AB ####
# parameters_HuangV <- parameters_HuangV %>% rename(Species = species)
# parameters_HuangV <- parameters_HuangV %>% mutate(Subregion = NaturalSubregionCode)
# write.csv(parameters_HuangV, "data-raw/parameters_HuangV.csv", row.names=F)
parameters_HuangV <- read.csv("data-raw/parameters_HuangV.csv")

# select column, change to wide
parameters_Huang94 <-
  parameters_HuangV %>%
  select(Species, parameter, estimate, Subregion) %>%
  pivot_wider(names_from = parameter, values_from = estimate) %>%
  mutate(p = 0.225) # Huang (1994), Alberta taper equations

# usethis::use_data(parameters_Huang94, overwrite = T, internal = T)

# data - Gal & Bella 1994 parameters for SK ####
# Equation 6 (Table 5) and species-specific p values (p. 2).
parameters_GalBella94 <- read.csv(
  "data-raw/GalBella1994_Table5_K2_params_with_NFI_species.csv"
)

parameters_GalBella94 <- parameters_GalBella94 %>%
  rename(Species = Species_NFI) %>%
  select(-Species_common)

# usethis::use_data(parameters_GalBella94, overwrite = T, internal = T)

# data - Klos et al 2007 (previously Klos 2004 Master Thesis) - parameters for MN ####
parameters_Klos2007 <- readxl::read_excel("data-raw/Klos2007_parameters.xlsx") %>%
  mutate(p = 0.25) # Klos (2004), Appendix V
# usethis::use_data(parameters_Klos2007, overwrite = T, internal = T)

# parameters_Klos2004 <- read_csv("data-raw/klos_manitoba_parameters.csv")
# parameters_Klos2004 <-
#   parameters_Klos2004 %>%
#   filter(model_component == "taper_eq1") %>%
#   arrange(region_type, region, parameter) %>%
#   select(-jurisdiction, -species_original, -table_id, -model_component) %>%
#   rename(Species = species_nfi)

# param_wide <- parameters_Klos2004 %>%
#   filter(parameter %in% c("a0","a1","a2","b1","b2","b3","b4","b5")) %>%
#   filter(region_type !="site_type") %>%
#   pivot_wider(names_from = parameter, values_from = value)
# write.csv(param_wide, file="data-raw/params_Klos.csv", row.names=T)

# parameters_Klos2004 %>%
#   filter(parameter %in% c("a0","a1","a2","b1","b2","b3","b4","b5")) %>%
#   filter(region_type !="site_type") %>%
#  dplyr::summarise(n = dplyr::n(), .by = c(Species, region_type, region, parameter)) |>
#   dplyr::filter(n > 1L)

# data - Sharma 2021 model for central and eastern Canada ####

path_tbl2 <- "data-raw/Sharma2021_Table2.csv" # inside bark, total
path_tbl3 <- "data-raw/Sharma2021_Table3.csv" # outside bark, total
path_tbl4 <- "data-raw/Sharma2021_Table4.csv" # merchantable (inside bark)

# ---- read tables ----
tbl_inside_total <- read_csv(path_tbl2, show_col_types = FALSE) |>
  mutate(
    volume_type = "total_inside_bark"
  )

tbl_outside_total <- read_csv(path_tbl3, show_col_types = FALSE) |>
  mutate(
    volume_type = "total_outside_bark"
  )

tbl_merchantable <- read_csv(path_tbl4, show_col_types = FALSE) |>
  mutate(
    volume_type = "merchantable_inside_bark"
  )

parameters_Sharma2021 <- bind_rows(
  tbl_inside_total,
  tbl_outside_total,
  tbl_merchantable
) |>
  dplyr::select(
    Species = species,
    volume_type,
    alpha,
    beta,
    gamma
  ) |>
  arrange(volume_type, Species)

# Sharma 2021 includes to models for Cedar (genus): one species-specific for THUJ.OCC (eastern white-cedar),
# second for "Cedar species". He does not specify what that group consist of.
# Because there are only two cedar species occuring in eastern/central Canada, and one is already included as a
# separate entry, the "Cedar species" is converted to Eastern red cedar (JUNI.VIR)

parameters_Sharma2021 <- parameters_Sharma2021 |>
  mutate(
    Species = if_else(Species == "CEDA.SPP", "JUNI.VIR", Species)
  )
# usethis::use_data(parameters_Sharma2021, overwrite = T, internal = T)

# data - parameters for the QC merch volume model (Fortin et al 2007)

parameters_fortin2007 <- read_csv("data-raw/fortin2007_qc_merch_params.csv")

# select column, change to wide
parameters_fortin2007 <-
  parameters_fortin2007 %>%
  select(
    Species = nfi_species_code,
    b1 = beta1_ht_over_dbh,
    b2 = beta2_cyl,
    b3 = beta3_conif_cyl_dbh
  )
# usethis::use_data(parameters_fortin2007, overwrite = T, internal = T)

# data - parameters for the BC total and merch volume model (Nigh 2016) ####

parameters_Nigh2016 <- bind_rows(
  readxl::read_excel("data-raw/Nigh2016_parameters.xlsx"),
  # Final pages omitted from the original workbook (pp. 17 and 22).
  read_csv("data-raw/Nigh2016_bec_tables_9_11.csv", show_col_types = FALSE)
)
parameters_Nigh2016 <-
  parameters_Nigh2016 %>%
  select(Species = species_nfi, Subregion = region, volume_type, b0, b1, b2) %>%
  mutate(
    subregion_type = if_else(
      Subregion %in% c("Coast", "Interior"),
      "region",
      "bec"
    )
  )

stopifnot(
  !anyDuplicated(select(parameters_Nigh2016, Species, Subregion, volume_type)),
  all(count(parameters_Nigh2016, Species, Subregion)$n == 2),
  setequal(parameters_Nigh2016$volume_type, c("total", "merchantable"))
)

# data - Boudewyn et al 2007 #####

CodesEcozones <- tribble(
  ~ecozone , ~ecozone_name_en     , ~ecozone_name_fr           ,
         1 , "Arctic Cordillera"  , "Cordillère arctique"      ,
         2 , "Northern Arctic"    , "Haut-Arctique"            ,
         3 , "Southern Arctic"    , "Bas-Arctique"             ,
         4 , "Taiga Plain"        , "Taïga des plaines"        ,
         5 , "Taiga Shield"       , "Taïga du Bouclier"        ,
         6 , "Boreal Shield"      , "Bouclier boréal"          ,
         7 , "Atlantic Maritime"  , "Maritime de l'Atlantique" ,
         8 , "MixedWood Plain"    , "Plaines à foréts mixtes"  ,
         9 , "Boreal Plain"       , "Plaines boréales"         ,
        10 , "Prairie"            , "Prairies"                 ,
        11 , "Taiga Cordillera"   , "Taïga de la Cordillère"   ,
        12 , "Boreal Cordillera"  , "Cordillère borèale"       ,
        13 , "Pacific Maritime"   , "Maritime du Pacifique"    ,
        14 , "Montane Cordillera" , "Cordillère montagnarde"   ,
        15 , "Hudson Plain"       , "Plaines hudsonniennes"
)

canfi_genus_codes <-
  tibble::tribble(
    ~canfi_genus , ~genus        ,
               1 , "PICE"        ,
               2 , "PINU"        ,
               3 , "ABIE"        ,
               5 , "PSEU"        ,
               6 , "LARI"        ,
               9 , "POPU"        ,
              10 , "BETU"        ,
              11 , "ACER"        ,
              12 , "GENH"        ,
             121 , "CARY"        ,
             122 , "JUGL"        ,
             123 , "ALNU"        ,
             124 , "OSTR"        ,
             125 , "CARP"        ,
             126 , "FAGU"        ,
             127 , "QUER"        ,
             128 , "ULMU"        ,
             129 , "MORU"        ,
             130 , "LIRI"        ,
             131 , "MAGN"        ,
             132 , "SASS"        ,
             133 , "PLAT"        ,
             134 , "PRUN"        ,
             135 , "GLED"        ,
             136 , "ROBI"        ,
             137 , "TILI"        ,
             138 , "NYSS"        ,
             139 , "CORN"        ,
             140 , "ARBU"        ,
             141 , "FRAX"        ,
             142 , "SALI"        ,
             143 , "GYMN"        ,
             144 , "CELT"        ,
             145 , "AMEL"        ,
             146 , "CORY"        ,
             147 , "CRAT"        ,
             148 , "ILEX"        ,
             149 , "MALU"        ,
             150 , "NEMO"        ,
             151 , "RHUS"        ,
             152 , "SORB"        ,
             153 , "VIBU"        ,
             154 , "CAST"        ,
             155 , "ASIM"        ,
               8 , "GENC"        ,
               4 , "TSUG"        ,
               7 , "THUJ"        ,
              71 , "JUNI"        ,
              72 , "TAXU"        ,
              73 , "CHAM"        ,
              81 , NA_character_
  )

resolve_v2b_canfi_aliases <- function(df, source_table) {
  keys <- c("juris_id", "ecozone", "genus", "species", "variety")
  # Prefer the general spruce, hardwood and red ash CANFI groups over their
  # alternate codes when both have the same NFI key. The alder pair has
  # identical fits; retain 1804 for its shared key. Keep alternate-only fits.
  primary <- c(`109` = 100, `1550` = 1500, `1805` = 1804, `3405` = 3403)
  out <- df |>
    dplyr::mutate(primary_code = unname(primary[as.character(.data$canfi_species)])) |>
    dplyr::filter(
      is.na(.data$primary_code) | !.data$primary_code %in% .data$canfi_species,
      .by = dplyr::all_of(keys)
    ) |>
    dplyr::select(-"primary_code")
  if (anyDuplicated(out[keys])) {
    stop("Unresolved Boudewyn species-key collision in ", source_table, ".", call. = FALSE)
  }
  out
}

add_ecozone_names <- function(df, ecozone_tbl = CodesEcozones) {
  df %>%
    left_join(ecozone_tbl, by = "ecozone") %>%
    relocate(ecozone_name_en, ecozone_name_fr, .after = ecozone)
}

# CANFI genus -> NFI genus code mapping (your object)
# canfi_genus_codes <- tibble::tribble(...)

## --- helpers ---------------------------------------------------------

make_species_nfi <- function(
  genus,
  species = NA_character_,
  variety = NA_character_
) {
  genus <- as.character(genus)
  species <- as.character(species)
  variety <- as.character(variety)

  out <- ifelse(
    !is.na(species) & nzchar(species),
    paste(genus, species, sep = "."),
    paste(genus, "SPP", sep = ".")
  )

  ifelse(!is.na(variety) & nzchar(variety), paste(out, variety, sep = "."), out)
}

prep_species_level <- function(
  df,
  component,
  source_table,
  ecozones = CodesEcozones
) {
  df %>%
    dplyr::rename(
      canfi_species = dplyr::any_of("canfi_spec")
    ) %>%
    resolve_v2b_canfi_aliases(source_table) %>%
    dplyr::mutate(
      component = component,
      source_table = source_table
      # species_nfi = make_species_nfi(genus, species, variety)
    ) %>%
    add_ecozone_names(ecozones) %>%
    dplyr::relocate(
      component,
      source_table,
      juris_id,
      ecozone,
      ecozone_name_en,
      ecozone_name_fr,
      # species_nfi,
      dplyr::any_of("canfi_species"),
      genus,
      species,
      variety
    )
}


# For tables that are genus-level (no species/variety columns)
prep_genus_level <- function(
  df,
  component,
  source_table,
  ecozones = CodesEcozones
) {
  df %>%
    mutate(
      component = component,
      source_table = source_table,
      species = NA_character_,
      variety = NA_character_,
      canfi_species = NA_character_
      # species_nfi = paste0(genus, ".SPP")
    ) %>%
    add_ecozone_names(ecozones) %>%
    relocate(
      component,
      source_table,
      juris_id,
      ecozone,
      ecozone_name_en,
      ecozone_name_fr,
      # species_nfi,
      canfi_genus,
      genus,
      species,
      variety
    )
}

# Table 14: has canfi_genus numeric only; join to get genus code
prep_table14 <- function(
  df,
  component,
  source_table,
  ecozones = CodesEcozones,
  canfi_genus_codes
) {
  df %>%
    left_join(canfi_genus_codes, by = "canfi_genus") %>%
    mutate(
      component = component,
      source_table = source_table,
      species = NA_character_,
      variety = NA_character_,
      canfi_species = NA_character_
      # species_nfi = paste0(genus, ".SPP")
    ) %>%
    add_ecozone_names(ecozones) %>%
    relocate(
      component,
      source_table,
      juris_id,
      ecozone,
      ecozone_name_en,
      ecozone_name_fr,
      # species_nfi,
      canfi_genus,
      genus,
      species,
      variety
    )
}

prep_caps_species_level <- function(
  df,
  component,
  source_table,
  ecozones = CodesEcozones
) {
  df %>%
    # standardize CANFI column name
    dplyr::rename(canfi_species = dplyr::any_of("canfi_spec")) %>%
    resolve_v2b_canfi_aliases(source_table) %>%
    # standardize min/max column names to a common pair
    dplyr::rename(
      x_min = dplyr::any_of(c("vol_min", "biom_min", "tb_min")),
      x_max = dplyr::any_of(c("vol_max", "biom_max", "tb_max"))
    ) %>%
    dplyr::mutate(
      component = component,
      source_table = source_table
      # species_nfi = make_species_nfi(genus, species, variety)
    ) %>%
    add_ecozone_names(ecozones) %>%
    dplyr::relocate(
      component,
      source_table,
      juris_id,
      ecozone,
      ecozone_name_en,
      ecozone_name_fr,
      # species_nfi,
      dplyr::any_of("canfi_species"),
      genus,
      species,
      variety,
      x_min,
      x_max,
      p_sw_low,
      p_sb_low,
      p_br_low,
      p_fl_low,
      p_sw_high,
      p_sb_high,
      p_br_high,
      p_fl_high
    )
}


## --- import ----------------------------------------------------------

# Adjust these filenames to match your local copies
files <- list(
  B3 = "appendix2_table3.csv",
  B3a = "appendix2_table3a.csv",
  B4 = "appendix2_table4.csv",
  B5 = "appendix2_table5.csv",
  B6_vol = "appendix2_table6.csv",
  B6_tb = "appendix2_table6_tb.csv",
  B7_vol = "appendix2_table7.csv",
  B7_tb = "appendix2_table7_tb.csv",
  B14 = "appendix6_table14.csv"
)

parameters_v2b <- list(
  B3 = read_csv(file.path("data-raw", files$B3), show_col_types = FALSE) %>%
    prep_species_level("B3", "Appendix 2 - Table 3"),

  # B3a = read_csv(file.path("data-raw", files$B3a), show_col_types = FALSE) %>%
  #   prep_species_level("B3a", "Appendix 2 - Table 3a (dead tree biomass)"),

  B4 = read_csv(file.path("data-raw", files$B4), show_col_types = FALSE) %>%
    prep_species_level("B4", "Appendix 2 - Table 4"),

  B5 = read_csv(file.path("data-raw", files$B5), show_col_types = FALSE) %>%
    # Table 5 is genus-level and already includes genus as a code in your version
    prep_genus_level("B5", "Appendix 2 - Table 5"),

  B6_vol = read_csv(
    file.path("data-raw", files$B6_vol),
    show_col_types = FALSE
  ) %>%
    prep_species_level(
      "B6_vol",
      "Appendix 2 - Table 6 (volm-based proportions)"
    ),

  B6_tb = read_csv(
    file.path("data-raw", files$B6_tb),
    show_col_types = FALSE
  ) %>%
    prep_species_level(
      "B6_tb",
      "Appendix 2 - Table 6 tb (tb-based proportions)"
    ),

  B7_vol = read_csv(
    file.path("data-raw", files$B7_vol),
    show_col_types = FALSE
  ) %>%
    prep_caps_species_level(
      "B7_vol",
      "Appendix 2 - Table 7 (caps for Table 6 volm)"
    ),

  B7_tb = read_csv(
    file.path("data-raw", files$B7_tb),
    show_col_types = FALSE
  ) %>%
    prep_caps_species_level(
      "B7_tb",
      "Appendix 2 - Table 7 tb (caps for Table 6 tb)"
    ),

  B14 = read_csv(file.path("data-raw", files$B14), show_col_types = FALSE) %>%
    prep_table14(
      "B14",
      "Appendix 6 - Table 14",
      canfi_genus_codes = canfi_genus_codes
    )
)

## --- save ------------------------------------------------------------
# usethis::use_data(parameters_v2b, overwrite = T, internal = TRUE)

# ecozone - internal dataset

ecozones <- CodesEcozones

# usethis::use_data(ecozones, overwrite = T, internal = TRUE)

# Newfoundland - parameters from C. Hennigar implemantation in OSM ####
# https://github.com/OSM-Contributors/OSM/blob/main/OSM.NewfoundlandModels/Volume/HonerVolume_N_X_242_122.cs

# PlantCodes (OSM/USDA) -> NFI species codes
plant_to_nfi <- tibble::tribble(
  ~plant_code , ~Species   ,
  "ABBA"      , "ABIE.BAL" , # balsam fir
  "PIMA"      , "PICE.MAR" , # black spruce
  "PIGL"      , "PICE.GLA" , # white spruce
  "PIST"      , "PINU.STR" , # eastern white pine
  "PIRE"      , "PINU.RES" , # red pine
  "PIBA2"     , "PINU.BAN" , # jack pine
  "LALA"      , "LARI.LAR" , # tamarack
  "POTR5"     , "POPU.TRE" , # trembling aspen
  "BEPA"      , "BETU.PAP" , # paper birch
  "BEAL2"     , "BETU.ALL" , # yellow birch
  "ACRU"      , "ACER.RUB" , # red maple
  "BEPO"      , "BETU.POP" # gray birch
)

## read csvs ----------------------------------------------------------------

bf <- read_csv(
  file.path("data-raw/nx242_bf_district_original.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    param_set = "NX242_BF_DISTRICT",
    plant_code = "ABBA",
    Species = "ABIE.BAL"
  )

bs <- read_csv(
  file.path("data-raw/nx242_bs_district_original.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    param_set = "NX242_BS_DISTRICT",
    plant_code = "PIMA",
    Species = "PICE.MAR"
  )

sp <- read_csv(
  file.path("data-raw/nx122_nx67_species_original.csv"),
  show_col_types = FALSE
) %>%
  mutate(param_set = "NX122_NX67_SPECIES") %>%
  left_join(plant_to_nfi, by = "plant_code")

## ---- combine to one tidy table ------------------------------------------------

parameters_volNL <-
  bind_rows(
    bf %>% mutate(district = as.integer(district)),
    bs %>% mutate(district = as.integer(district)),
    sp %>% mutate(district = NA_integer_)
  ) %>%
  # keep a consistent column order
  select(
    param_set,
    district,
    plant_code,
    Species,
    t,
    a,
    b,
    c,
    d,
    e,
    nv_a,
    nv_b,
    nv_c
  ) %>%
  arrange(param_set, district, plant_code) %>%
  # rename district to "Subregion"
  mutate(Subregion = as.character(district)) %>%

  # province-wide parameters get Subregion="ALL"
  mutate(Subregion = if_else(is.na(Subregion), "ALL", Subregion))


# usethis::use_data(parameters_volNL, overwrite = T, internal = TRUE)

# site index datasets ####

## Payandeh 1974 ####
parameters_Payandeh1974 <- read.csv("data-raw/Payandeh_1974_parameters.csv")

## Lundgren & Dolid 1970 ####
# Lundgren, Allen L.; Dolid, William A. 1970. Biological growth functions describe published site index curves for Lake States timber species. Research Paper NC-36. St. Paul, MN: U.S. Dept. of Agriculture, Forest Service, North Central Forest Experiment Station

parameters_LungrenDolid1970 <- read.csv(
  "data-raw/DolidLundgren1970_parameters.csv"
)
parameters_LungrenDolid1970 <- parameters_LungrenDolid1970 %>%
  select(Species = nfi_species, model:b3)

## Ker & Bowling 1991 ####
parameters_KerBowling1991 <- read.csv(
  "data-raw/KerBowling1991_parameters.csv"
)
parameters_KerBowling1991 <-
  parameters_KerBowling1991 %>%
  select(Species = nfi_species, b0:b4)

## Cieszewski & Bella 1991 ####
parameters_CieszewskiBella1991 <- read.csv(
  "data-raw/CieszewskiBella1991_parameters.csv"
)
parameters_CieszewskiBella1991 <-
  parameters_CieszewskiBella1991 %>%
  select(
    Species = nfi_species,
    a,
    b,
    base_age_bh
  )

## Scott & Voorhis ####
parameters_ScottVoorhis1986 <- read.csv(
  "data-raw/ScottVoorhis1986_parameters.csv"
)
parameters_ScottVoorhis1986 <-
  parameters_ScottVoorhis1986 %>%
  select(Species = nfi_species, b1:b5)

##  Nigh 2000 growth intercept (site index model is for a single species and can be hardcoded) ####
parameters_Nigh2000_gi <- read.csv("data-raw/nigh_2000_gi.csv")

## Thrower 1994 #####
parameters_Thrower1994 <- read.csv("data-raw/Thrower1994_parameters.csv")
parameters_Thrower1994 <- parameters_Thrower1994 %>%
  select(Species = nfi_species, model_form:source_short)

## Huang, Meng & Yang 2009 (GYPSY Alberta top-height / site index) ####
parameters_Huang2009 <- read.csv("data-raw/Huang2009_parameters.csv")
parameters_Huang2009 <- parameters_Huang2009 %>%
  select(Species, source_label, model_form, age_squared, lnS_power, b1:b4)

## Huang et al. 2026 (non-climate Alberta height-age / site index) ####
parameters_Huang2026 <- read.csv("data-raw/Huang2026_parameters.csv") |>
  dplyr::select(Species, source_label, model_form, b0:b4)
stopifnot(
  nrow(parameters_Huang2026) == 8L,
  !anyDuplicated(parameters_Huang2026$Species),
  sum(!is.na(parameters_Huang2026[paste0("b", 0:4)])) == 29L
)

## Huang et al. 2026 (climate Alberta height-age / inherent height index) ####
parameters_Huang2026_climate <- read.csv("data-raw/Huang2026_climate_parameters.csv") |>
  dplyr::select(
    Species, source_label, model_form, climate_window, climate_years, map_power,
    b0:c2, MAP_min:MWMT_normal_max
  )
stopifnot(
  nrow(parameters_Huang2026_climate) == 8L,
  !anyDuplicated(parameters_Huang2026_climate$Species),
  sum(!is.na(parameters_Huang2026_climate[c(paste0("b", 0:4), "c1", "c2")])) == 41L,
  all(parameters_Huang2026_climate$map_power %in% c("c1", "1/b0", "1/b1"))
)

## Chen & Klinka 2000 (ESSF height growth / site index) ####
parameters_ChenKlinka1998 <- read.csv("data-raw/ChenKlinka1998_parameters.csv")
parameters_ChenKlinka1998 <- parameters_ChenKlinka1998 %>%
  select(Species = nfi_species, b1, b2, b3)

## Hu & Garcia 2009 (interior spruce site index) ####
parameters_HuGarcia2009 <- read.csv("data-raw/HuGarcia2009_parameters.csv")
parameters_HuGarcia2009 <- parameters_HuGarcia2009 %>%
  select(
    Species = nfi_species,
    a_coef,
    a_exp,
    c,
    h0,
    t0,
    base_age,
    source_short
  )

## Alemdag 1991 (national white spruce site index / height growth) ####
parameters_Alemdag1991 <- read.csv("data-raw/Alemdag1991_parameters.csv")
parameters_Alemdag1991 <- parameters_Alemdag1991 %>%
  select(
    Species = nfi_species,
    c1,
    c2,
    c4,
    c5,
    b1,
    b2,
    b4,
    b5,
    base_age,
    source_short
  )

## Nigh et al. 2002 (trembling aspen height-age / site index, BC) ####
parameters_Nigh2002 <- read.csv("data-raw/Nigh2002_parameters.csv")
parameters_Nigh2002 <- parameters_Nigh2002 %>%
  transmute(
    Species = nfi_species,
    model,
    bec_zone = dplyr::na_if(as.character(bec_zone), ""),
    a0 = as.numeric(a0),
    a1 = as.numeric(a1),
    a2 = as.numeric(a2),
    source_short
  )

## Nigh 1997 (Sitka spruce height-age / site index, coastal BC) ####
parameters_Nigh1997 <- read.csv("data-raw/Nigh1997_parameters.csv")
parameters_Nigh1997 <- parameters_Nigh1997 %>%
  transmute(
    Species = nfi_species,
    model,
    a0 = as.numeric(a0),
    a1 = as.numeric(a1),
    a2 = as.numeric(a2),
    source_short
  )

## Nigh 1998 growth intercept (interior western hemlock, single species) ####
# eq. 4: SI = 1.3 + exp(b1_log) * GI^b2, with per-BHA coefficients (Table 3).
# b1 was fitted on the log scale (Ratkowsky transformation) and stored as b1_log.
parameters_Nigh1998_gi <- read.csv(
  "data-raw/Nigh1998_growthintercept_parameters.csv"
)
parameters_Nigh1998_gi <- parameters_Nigh1998_gi %>%
  transmute(
    bha = as.integer(bha),
    b1_log = as.numeric(b1_log),
    b2 = as.numeric(b2)
  )

## Carmean et al. 2006 (black spruce & trembling aspen, NW Ontario) ####
# Newnham (1988) constrained polymorphic SI model. Aspen coefficients confirmed
# against an independent SAS implementation; black spruce b2 is a best reading
# of a degraded exponent in the published PDF (no independent implementation).
parameters_Carmean2006 <- read.csv("data-raw/Carmean2006_parameters.csv")
parameters_Carmean2006 <- parameters_Carmean2006 %>%
  transmute(
    Species = nfi_species,
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3),
    b4 = as.numeric(b4),
    base_age = as.numeric(base_age),
    source_short
  )

# Carmean, Niznowski & Hazenberg (2001) jack pine SI model, northern Ontario.
# Newnham (1988) constrained polymorphic form; the recommended all-region
# equation (<=100 yr BH age, 383 plots) matches the NRCan SAS macro
# %SI/HT_Carmean_2001 digit-for-digit.
parameters_Carmean2001 <- read.csv("data-raw/Carmean2001_parameters.csv")
parameters_Carmean2001 <- parameters_Carmean2001 %>%
  transmute(
    Species = nfi_species,
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3),
    b4 = as.numeric(b4),
    base_age = as.numeric(base_age),
    source_short
  )

## Goelz & Burk 1992 (base-age invariant jack pine SI, north central Ontario) ####
# Chapman-Richards difference equation (eq. 16); parameters b1-b4 from Table 2.
parameters_Goelz1992 <- read.csv("data-raw/Goelz1992_parameters.csv")
parameters_Goelz1992 <- parameters_Goelz1992 %>%
  transmute(
    Species = nfi_species,
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3),
    b4 = as.numeric(b4),
    base_age = as.numeric(base_age),
    source_short
  )

## Nigh et al. 2009 (paper birch height-age / site index, BC) ####
# Model 1 (base) reproduces the SAS reference (SI_Nigh_2009 / HT_Nigh_2009);
# Models 2 (operational) and 3 (zonal) are additional published variants.
parameters_Nigh2009 <- read.csv("data-raw/Nigh2009_parameters.csv")
parameters_Nigh2009 <- parameters_Nigh2009 %>%
  transmute(
    Species = nfi_species,
    model,
    bec_zone = dplyr::na_if(as.character(bec_zone), ""),
    a0 = as.numeric(a0),
    a1 = as.numeric(a1),
    a2 = as.numeric(a2),
    source_short
  )

## Nigh 2004 (juvenile height-age / site index, BC lodgepole pine + interior spruce) ####
# Two species (lodgepole pine PINU.CON, interior spruce modelled as white spruce
# PICE.GLA). Province-wide row (bec_zone = "PROV", model 3, Table 2) plus seven
# BC biogeoclimatic zones whose a1-a4 are resolved from eqs. 5/6 (Table 3).
parameters_Nigh2004 <- read.csv("data-raw/Nigh2004_parameters.csv")
parameters_Nigh2004 <- parameters_Nigh2004 %>%
  transmute(
    Species = nfi_species,
    bec_zone = as.character(bec_zone),
    a1 = as.numeric(a1),
    a2 = as.numeric(a2),
    a3 = as.numeric(a3),
    a4 = as.numeric(a4),
    source_short
  )

## Nigh 2017 (lodgepole pine g-GADA height-age / site index, BC) ####
# Single species (lodgepole pine, PINU.CON). One global parameter set (Table 2,
# g-GADA block) plus the SI->beta0 cubic (Discussion, p. 18) for base age 50.
parameters_Nigh2017 <- read.csv("data-raw/Nigh2017_parameters.csv")
parameters_Nigh2017 <- parameters_Nigh2017 %>%
  transmute(
    Species = nfi_species,
    b10 = as.numeric(b10),
    b11 = as.numeric(b11),
    b20 = as.numeric(b20),
    b21 = as.numeric(b21),
    si_b0_c0 = as.numeric(si_b0_c0),
    si_b0_c1 = as.numeric(si_b0_c1),
    si_b0_c2 = as.numeric(si_b0_c2),
    si_b0_c3 = as.numeric(si_b0_c3),
    source_short
  )

## Brisco, Klinka & Nigh 2002 (western larch height-age / site index, BC) ####
# Recommended final model (eq. 6): the unconstrained Chapman-Richards form (eq. 3)
# refit to the complete data set.
parameters_Brisco2002 <- read.csv("data-raw/Brisco2002_parameters.csv")
parameters_Brisco2002 <- parameters_Brisco2002 %>%
  transmute(
    Species = nfi_species,
    source_species,
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3),
    b4 = as.numeric(b4),
    b5 = as.numeric(b5),
    source_short
  )

## Goudie 1984 (lodgepole pine / white spruce height-age, BC) ####
# Coefficients follow the SAS reference implementation
# (SK_SiteIndex_SAS_macros_with_BHAge_20220409.sas); pine uses the dry-site set.
parameters_Goudie1984 <- read.csv("data-raw/Goudie1984_parameters.csv")
parameters_Goudie1984 <- parameters_Goudie1984 %>%
  transmute(
    Species,
    index_age = as.numeric(index_age),
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3)
  )

## Cieszewski, Bella & Yeung 1993 (Saskatchewan variable-age site index) ####
parameters_Cieszewski1993 <- read.csv("data-raw/Cieszewski1993_parameters.csv")
parameters_Cieszewski1993 <- parameters_Cieszewski1993 %>%
  transmute(
    Species = nfi_species,
    a = as.numeric(a),
    b = as.numeric(b),
    base_age = 50,
    source_short
  )

## Huang et al 1994 (site index) ####
parameters_Huang1994_si <- read.csv("data-raw/Huang1994_parameters.csv")

## Carmean et al. 1989 (site index) ####
parameters_Carmean1989 <- readr::read_csv(
  "data-raw/Carmean1989_parameters.csv",
  show_col_types = FALSE
) %>%
  mutate(
    figure_no = as.integer(figure_no),
    years_to_bh = suppressWarnings(as.numeric(years_to_bh))
  ) %>%
  filter(figure_no %in% c(3, 6, 11, 13, 14, 34, 48, 51, 53, 57, 126, 127)) %>%
  mutate(
    Species = case_when(
      figure_no == 3 ~ "ACER.SAH",
      figure_no == 6 ~ "BETU.ALL",
      figure_no == 11 ~ "FAGU.GRA",
      figure_no == 13 ~ "FRAX.AME",
      figure_no == 14 ~ "FRAX.NIG",
      figure_no == 34 ~ "PRUN.SER",
      figure_no == 48 ~ "QUER.RUB",
      figure_no == 51 ~ "TILI.AME",
      figure_no == 53 ~ "ULMU.AME",
      figure_no == 57 ~ "CHAM.THY",
      figure_no == 126 ~ "THUJ.OCC",
      figure_no == 127 ~ "TSUG.CAN",
      TRUE ~ NA_character_
    )
  ) %>%
  select(
    Species,
    figure_no,
    height_b1:si_b5,
    years_to_bh,
    source
  )

## Carmean 1996 (site index) ####
parameters_Carmean1996 <- readr::read_csv(
  "data-raw/Carmean1996_parameters.csv",
  show_col_types = FALSE
) %>%
  transmute(
    Species = nfi_species,
    species_code,
    species_common,
    figure_no = suppressWarnings(as.integer(figure_no)),
    model_family,
    si_base_age_bh = as.numeric(si_base_age_bh),
    age_basis,
    predict_si_method,
    height_offset_m = as.numeric(height_offset_m),
    source_length_factor = as.numeric(source_length_factor),
    source_height_offset = as.numeric(source_height_offset),
    source_si_offset = as.numeric(source_si_offset),
    k_index_age = as.numeric(k_index_age),
    h_a = as.numeric(h_a),
    h_b = as.numeric(h_b),
    h_c = as.numeric(h_c),
    h_d = as.numeric(h_d),
    h_e = as.numeric(h_e),
    h_f = as.numeric(h_f),
    si_a = as.numeric(si_a),
    si_b = as.numeric(si_b),
    si_c = as.numeric(si_c),
    si_d = as.numeric(si_d),
    si_e = as.numeric(si_e),
    si_f = as.numeric(si_f),
    source_short,
    notes
  )

## Quebec ecological-site IQS parameters (Lafleche et al. 2013) ####
parameters_QC_IQS2013 <- readr::read_csv(
  "data-raw/qc_iqs_parameters_2013.csv",
  show_col_types = FALSE
) %>%
  transmute(
    curve_set,
    species_qc,
    Species = nfi_species,
    region_ecologique,
    subregion_ecologique = dplyr::na_if(subregion_ecologique, ""),
    type_ecologique,
    n_trees = as.integer(n_trees),
    n_observations = as.integer(n_observations),
    b1 = as.numeric(b1),
    b2 = as.numeric(b2),
    b3 = as.numeric(b3),
    pseudo_r2 = as.numeric(pseudo_r2),
    equation_used,
    raw_pdf_row
  )

stopifnot(
  all(parameters_QC_IQS2013$pseudo_r2 <= 1, na.rm = TRUE),
  !anyDuplicated(select(
    parameters_QC_IQS2013, curve_set, Species,
    region_ecologique, subregion_ecologique, type_ecologique
  ))
)

qc_iqs_ecological_keys_2013 <- readr::read_csv(
  "data-raw/qc_iqs_ecological_keys_2013.csv",
  show_col_types = FALSE
) %>%
  transmute(
    region_ecologique,
    region_description,
    subregion_ecologique = dplyr::na_if(subregion_ecologique, ""),
    type_ecologique
  )

qc_type_ecologique_definitions_2013 <- readr::read_csv(
  "data-raw/qc_type_ecologique_definitions_2013.csv",
  show_col_types = FALSE
) %>%
  transmute(
    type_ecologique,
    type_ecologique_description_fr,
    type_ecologique_description_en
  )

qc_iqs_ecological_keys_2013 <- qc_iqs_ecological_keys_2013 %>%
  left_join(
    qc_type_ecologique_definitions_2013,
    by = "type_ecologique"
  )

# Convert Huang SI natural-region groups from numeric IDs to Alberta letter codes
# using the crosswalk embedded in parameters_HuangV (NaturalSubregionNum -> Code).
huang_subregion_xwalk <- parameters_HuangV %>%
  select(
    NaturalSubregionNum = NaturalSubregionNum,
    NaturalSubregionCode = NaturalSubregionCode
  ) %>%
  distinct() %>%
  mutate(
    NaturalSubregionNum = as.character(NaturalSubregionNum),
    NaturalSubregionCode = as.character(NaturalSubregionCode)
  )

translate_huang_regions_to_codes <- function(x, xwalk) {
  x_chr <- as.character(x)
  x_trim <- stringr::str_squish(x_chr)

  vapply(
    x_trim,
    FUN.VALUE = character(1),
    FUN = function(one_region) {
      if (toupper(one_region) == "ALL") {
        return("All")
      }

      parts <- strsplit(one_region, "\\s*,\\s*")[[1]]
      codes <- xwalk$NaturalSubregionCode[match(
        parts,
        xwalk$NaturalSubregionNum
      )]
      if (any(is.na(codes))) {
        stop(
          "Unmapped Huang natural region ID(s): ",
          paste(parts[is.na(codes)], collapse = ", ")
        )
      }
      paste(codes, collapse = ", ")
    }
  )
}

parameters_Huang1994_si <- parameters_Huang1994_si %>%
  select(Species = nfi_species, natural_regions:b5) %>%
  mutate(
    natural_regions = translate_huang_regions_to_codes(
      natural_regions,
      xwalk = huang_subregion_xwalk
    )
  )

## Carmean & Hahn 1981 (balsam fir & white spruce, Lake States) ####
parameters_CarmeanHahn1981 <- read.csv(
  "data-raw/CarmeanHahn1981_parameters.csv"
)
parameters_CarmeanHahn1981 <- parameters_CarmeanHahn1981 %>%
  transmute(
    Species = nfi_species,
    height_b1 = as.numeric(height_b1),
    height_b2 = as.numeric(height_b2),
    height_b3 = as.numeric(height_b3),
    height_b4 = as.numeric(height_b4),
    height_b5 = as.numeric(height_b5),
    si_b1 = as.numeric(si_b1),
    si_b2 = as.numeric(si_b2),
    si_b3 = as.numeric(si_b3),
    si_b4 = as.numeric(si_b4),
    si_b5 = as.numeric(si_b5)
  )

## Auger & Ward 2021 (QC black spruce & jack pine plantations) ####
parameters_AugerWard2021 <- read.csv("data-raw/AugerWard2021_parameters.csv")
parameters_AugerWard2021 <- parameters_AugerWard2021 %>%
  transmute(
    Species = nfi_species,
    beta0 = as.numeric(beta0),
    beta2 = as.numeric(beta2),
    form = as.character(form)
  )

## Sharma 2022 (ON black spruce & trembling aspen, McDill-Amateis) ####
parameters_Sharma2022 <- read.csv("data-raw/Sharma2022_parameters.csv")
parameters_Sharma2022 <- parameters_Sharma2022 %>%
  transmute(
    Species = nfi_species,
    a0 = as.numeric(a0),
    a1 = as.numeric(a1)
  )

## Nigh 1998 (interior western hemlock height-bha, single global coef set) ####
# eq. 6 log-logistic height-age model; one coefficient row (Table 2).
parameters_Nigh1998_ht <- read.csv(
  "data-raw/Nigh1998_heightbha_parameters.csv"
)
parameters_Nigh1998_ht <- parameters_Nigh1998_ht %>%
  transmute(
    b0 = as.numeric(b0),
    b1 = as.numeric(b1),
    b2 = as.numeric(b2)
  )

## Buckman et al 2006 (red pine, single global constant set) ####
# Constrained Buckman refit (A,B,C) plus younger-age polynomial (k,m).
parameters_Buckman2006 <- read.csv("data-raw/Buckman2006_parameters.csv")
parameters_Buckman2006 <- parameters_Buckman2006 %>%
  transmute(
    k = as.numeric(k),
    m = as.numeric(m),
    A = as.numeric(A),
    B = as.numeric(B),
    C = as.numeric(C)
  )

## Batho & Garcia 2014 (lodgepole pine, single global constant set) ####
# Bertalanffy-Richards "Power combined" fit constants (Eqs. 3-6).
parameters_Batho2014 <- read.csv("data-raw/Batho2014_parameters.csv")
parameters_Batho2014 <- parameters_Batho2014 %>%
  transmute(
    a_coef = as.numeric(a_coef),
    a_exp = as.numeric(a_exp),
    c = as.numeric(c),
    h0 = as.numeric(h0),
    t0 = as.numeric(t0),
    base_age = as.numeric(base_age)
  )

## Huang, Yang & Aitkin 2016 (T/609) DBH-height models, Alberta ####
# Base (population) models: Table 4; mixed-model fixed effects + variance
# components (Table 5) kept for future calibration only; ranges from Table 3.
# Expanded to one row per NFI species x natural subregion (1-21); provincial
# rows have natural_subregion = NA. Species mapped per Table 1 (e.g. PW -> PL).
# Combined groups (Decid/Conif/All) have Species = NA and are selected through
# species_key = "DECID"/"CONIF"/"ALL".
hd_huang2016_natural_subregions <- read.csv(
  "data-raw/Huang2016_hd_natural_subregions.csv"
) %>%
  transmute(
    code_numeric = as.integer(code_numeric),
    code_character = as.character(code_character),
    natural_subregion = as.character(natural_subregion),
    natural_region = as.character(natural_region)
  ) %>%
  arrange(code_numeric)

huang2016_hd_species_map <- read.csv("data-raw/Huang2016_hd_species_map.csv") %>%
  transmute(
    Species = nfi_species,
    species_key = nfi_species,
    source_species = species_code_src,
    species_group = species_group_src
  ) %>%
  bind_rows(tibble(
    Species = NA_character_,
    species_key = c("DECID", "CONIF", "ALL"),
    source_species = c("Decid", "Conif", "All"),
    species_group = c("Decid", "Conif", "All")
  ))

parameters_hd_Huang2016 <- read.csv("data-raw/Huang2016_hd_parameters.csv") %>%
  as_tibble() %>%
  mutate(
    subregion_group = if_else(
      subregion_group_src == "Provincial",
      "provincial",
      str_replace_all(
        str_replace_all(subregion_group_src, " to ", "-"),
        ",\\s*",
        ","
      )
    ),
    natural_subregion = if_else(
      natural_subregion_codes == "ALL",
      NA_character_,
      natural_subregion_codes
    )
  ) %>%
  separate_longer_delim(natural_subregion, delim = ";") %>%
  mutate(natural_subregion = as.integer(natural_subregion)) %>%
  rename(species_group = species_src) %>%
  inner_join(
    huang2016_hd_species_map,
    by = "species_group",
    relationship = "many-to-many"
  ) %>%
  transmute(
    Species, species_key, source_species, species_group,
    model_eq = as.integer(model_eq),
    subregion_group, natural_subregion,
    b1, b2, b3,
    DBH_min, DBH_max, height_min, height_max,
    n_trees = as.integer(n_trees), n_plots = as.integer(n_plots),
    mixed_b1, mixed_b2, mixed_b3, var_u1, cov_u1_u2, var_u2, sigma2
  ) %>%
  arrange(species_key, is.na(natural_subregion), natural_subregion)

stopifnot(
  # every subregion-group species covers all 21 subregions exactly once
  parameters_hd_Huang2016 %>%
    filter(!is.na(natural_subregion)) %>%
    count(species_key) %>%
    pull(n) %>%
    unique() == 21L,
  !anyDuplicated(parameters_hd_Huang2016[c("species_key", "natural_subregion")]),
  setequal(
    na.omit(parameters_hd_Huang2016$natural_subregion),
    hd_huang2016_natural_subregions$code_numeric
  ),
  all(huang2016_hd_species_map$species_key %in% parameters_hd_Huang2016$species_key)
)

## Huang, Titus, Lakusta & Held 1994 (T/291) DBH-height models, Alberta ####
# Weighted-NLS Chapman-Richards fits: provincial (Table 2 = Table 6) and by
# natural-region group (Table 1 = Table 5); ranges from Table 3 (provincial,
# by species; repeated on regional rows). Expanded to one row per NFI species
# x natural subregion; provincial rows have natural_subregion = NA. The 1994
# natural regions 1-20 share the 2006 subregion codes in
# hd_huang2016_natural_subregions, except that 1994 region 6 (Boreal
# Highlands) is now split into 6 (LBH) and 21 (UBH); code 21 inherits the
# region-6 rows. Regions 17-20 (grassland) have no regional rows. Fb and Fa
# share one set; the Softwood/Hardwood groups (regional only) have
# Species = NA and species_key = "CONIF"/"DECID".
huang1994_hd_species_map <- read.csv("data-raw/Huang1994_hd_species_map.csv") %>%
  transmute(
    Species = nfi_species,
    species_key = nfi_species,
    source_species = species_code_src,
    species_group = species_group_src
  ) %>%
  bind_rows(tibble(
    Species = NA_character_,
    species_key = c("CONIF", "DECID"),
    source_species = c("Softwood group", "Hardwood group"),
    species_group = c("SOFTWOOD", "HARDWOOD")
  ))

parameters_hd_Huang1994 <- read.csv("data-raw/Huang1994_hd_parameters.csv") %>%
  as_tibble() %>%
  mutate(
    subregion_group = if_else(
      variant == "provincial",
      "provincial",
      str_replace_all(
        str_replace_all(region_group_src, " to ", "-"),
        ",\\s*",
        ","
      )
    ),
    natural_subregion = if_else(
      natural_subregion_codes == "ALL",
      NA_character_,
      natural_subregion_codes
    )
  ) %>%
  separate_longer_delim(natural_subregion, delim = ";") %>%
  mutate(natural_subregion = as.integer(natural_subregion))

parameters_hd_Huang1994 <- parameters_hd_Huang1994 %>%
  bind_rows(
    parameters_hd_Huang1994 %>%
      filter(natural_subregion == 6L) %>%
      mutate(natural_subregion = 21L)
  ) %>%
  rename(species_group = species_group_src) %>%
  select(-species_src) %>%
  inner_join(
    huang1994_hd_species_map,
    by = "species_group",
    relationship = "many-to-many"
  ) %>%
  transmute(
    Species, species_key, source_species, species_group,
    subregion_group, natural_subregion,
    a, b, c,
    DBH_min, DBH_max, height_min, height_max,
    n = as.integer(n), r2, mse
  ) %>%
  arrange(species_key, is.na(natural_subregion), natural_subregion)

stopifnot(
  # every regional species covers subregions 1-16 and 21 exactly once
  parameters_hd_Huang1994 %>%
    filter(!is.na(natural_subregion)) %>%
    count(species_key) %>%
    pull(n) %>%
    unique() == 17L,
  setequal(
    na.omit(parameters_hd_Huang1994$natural_subregion),
    c(1:16, 21L)
  ),
  !anyDuplicated(parameters_hd_Huang1994[c("species_key", "natural_subregion")]),
  all(huang1994_hd_species_map$species_key %in% parameters_hd_Huang1994$species_key),
  sum(is.na(parameters_hd_Huang1994$natural_subregion)) == 12L, # 11 sets, Fb/Fa x2
  !anyNA(parameters_hd_Huang1994[c("a", "b", "c")])
)

## Huang & Yang 2016 (T/610) expanded DBH-height models, Alberta ####
# Base (population) models [1]-[2] with species-specific BA and HDC (Table A1);
# mixed-model fixed effects + variance components kept for future calibration
# only; ranges from Table 2. Species mapped per Table 1 (same as T/609, so the
# T/609 species map is reused). The FB base column of Table A1 duplicates SB
# (source error; Table 5 shows FB fit statistics differ), so FB rows
# (base_status = "excluded_source_error") and FA (mapped to FB) are dropped.
parameters_hd_Huang2016b <- read.csv("data-raw/Huang2016b_hd_parameters.csv") %>%
  as_tibble() %>%
  filter(base_status == "ok") %>%
  rename(species_group = species_src) %>%
  inner_join(
    huang2016_hd_species_map,
    by = "species_group",
    relationship = "one-to-many"
  ) %>%
  transmute(
    Species, species_key, source_species, species_group,
    model_eq = as.integer(model_eq),
    b1, b2, b3, b4, b5,
    DBH_min, DBH_max, height_min, height_max,
    BA_min, BA_max, HDOM_min, HDOM_max,
    n_trees = as.integer(n_trees), n_plots = as.integer(n_plots),
    mixed_eq = as.integer(mixed_eq), re_params,
    mixed_b1, mixed_b2, mixed_b3, mixed_b4, mixed_b5,
    var_u1, cov_u1_u2, var_u2, cov_u1_u3, cov_u2_u3, var_u3, sigma2
  ) %>%
  arrange(species_key)

stopifnot(
  !anyDuplicated(parameters_hd_Huang2016b$species_key),
  nrow(parameters_hd_Huang2016b) == 17L, # 16 mapped species - FB/FA + 3 groups
  !any(c("ABIE.BAL", "ABIE.LAS") %in% parameters_hd_Huang2016b$Species),
  !anyNA(parameters_hd_Huang2016b[c("b1", "b2", "b3", "b4", "b5")])
)

## Sharma & Parton 2007 DBH-height models, Ontario boreal ####
# Eq. 6/8 coefficients for Method 1 (fixed-effects) and Method 2 (mixed,
# plot-x-species random asymptote; used for population prediction with u = 0),
# Table 6. Per-species DBH ranges from Table 1 (model set); pooled plot ranges
# (BA, N/ha, SHT) from p. 188. sigma2_u is NA for Method 1.
parameters_hd_SharmaParton2007 <- read.csv(
  "data-raw/SharmaParton2007_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    method = as.integer(method),
    theta, delta, beta, phi, gamma, sigma2_e, sigma2_u,
    DBH_min, DBH_max, height_min, height_max,
    BA_min, BA_max, TPH_min, TPH_max, HDOM_min, HDOM_max,
    n_trees = as.integer(n_trees_fit)
  ) %>%
  arrange(Species, method)

stopifnot(
  nrow(parameters_hd_SharmaParton2007) == 16L,
  !anyDuplicated(parameters_hd_SharmaParton2007[c("Species", "method")]),
  all(table(parameters_hd_SharmaParton2007$method) == 8L),
  !anyNA(parameters_hd_SharmaParton2007$sigma2_u[
    parameters_hd_SharmaParton2007$method == 2L
  ])
)

## Sharma 2016 DBH-height models, Ontario plantations vs natural stands ####
# Eq. 4 fixed effects (u = 0), Table 3 p. 74, per species x stand origin
# (variant = "natural" / "plantation"). Same form as Sharma & Parton (2007).
# White spruce plantation phi is blank in Table 3 ("not significant", p. 75)
# and set to 0 by maintainer decision. Per-species x origin ranges: Table 1
# (BA, TPH, SHT) and Table 2 (DBH, height), p. 72.
parameters_hd_Sharma2016 <- read.csv(
  "data-raw/Sharma2016_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    theta, delta, beta, phi, gamma, sigma2_e, sigma2_u,
    DBH_min, DBH_max, height_min, height_max,
    BA_min, BA_max, TPH_min, TPH_max, HDOM_min, HDOM_max,
    n_plots = as.integer(n_plots), n_trees = as.integer(n_trees_fit)
  ) %>%
  arrange(Species, variant)

stopifnot(
  nrow(parameters_hd_Sharma2016) == 8L,
  !anyDuplicated(parameters_hd_Sharma2016[c("Species", "variant")]),
  setequal(parameters_hd_Sharma2016$variant, c("natural", "plantation")),
  all(table(parameters_hd_Sharma2016$variant) == 4L),
  !anyNA(parameters_hd_Sharma2016)
)

## Sharma & Zhang 2004 DBH-height models, Ontario jack pine / black spruce ####
# OLS NLS fits, Table 3 (jack pine) and Table 4 (black spruce), p. 445. Only
# eq. (2) (BA + stems/ha) and eq. (5) (DBH only) are implemented; eqs. (3)/(4)
# are kept in the CSV for provenance but dropped here (degenerate as printed:
# height is constant in DBH; see SharmaZhang2004_hd_model-spec.md). Ranges
# cover model + validation data: Table 1 p. 443 (plots), Table 2 p. 444 (trees).
parameters_hd_SharmaZhang2004 <- read.csv(
  "data-raw/SharmaZhang2004_hd_parameters.csv"
) %>%
  as_tibble() %>%
  filter(variant %in% c("eq2", "eq5")) %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    alpha, beta, gamma, delta, phi, mse, r2,
    DBH_min, DBH_max, height_min, height_max,
    BA_min, BA_max, TPH_min, TPH_max,
    n_trees = as.integer(n_trees_fit)
  ) %>%
  arrange(Species, variant)

stopifnot(
  nrow(parameters_hd_SharmaZhang2004) == 4L,
  !anyDuplicated(parameters_hd_SharmaZhang2004[c("Species", "variant")]),
  all(table(parameters_hd_SharmaZhang2004$variant) == 2L),
  with(
    parameters_hd_SharmaZhang2004,
    all(!is.na(delta) & !is.na(phi) & is.na(gamma) | variant != "eq2") &&
      all(!is.na(gamma) & is.na(delta) & is.na(phi) | variant != "eq5")
  )
)

## Eslamdoust et al. 2026 DBH-height models, Ontario GLSL / hardwoods ####
# Mixed-model fixed effects (u = 0) for M4 (Eq. 4, Table 4) and M5 (Eq. 5,
# Table 5), p. 225; a0-a4 keep the source symbols per variant (M4: a1 rate,
# a2 shape; M5: a2 rate, a3 TPH/BA exponent, a4 shape). a3 = 0 "ns" for
# LARI.LAR and TILI.AME (M5). LARI.LAR M5 a2 is a maintainer correction of a
# suspected misprint (printed 0.9793 -> 0.09793; see
# data-raw/Eslamdoust2026_model-spec.md). Per-species ranges from Table 1
# (stand ranges on M5 rows only).
parameters_hd_Eslamdoust2026 <- read.csv(
  "data-raw/Eslamdoust2026_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    a0, a1, a2, a3, a4, a3_ns = as.logical(a3_ns), sigma2_e, sigma2_u,
    DBH_min, DBH_max, height_min, height_max,
    HDOM_min, HDOM_max, BA_min, BA_max, TPH_min, TPH_max,
    n_plots = as.integer(n_plots), n_trees = as.integer(n_trees)
  ) %>%
  arrange(Species, variant)

stopifnot(
  nrow(parameters_hd_Eslamdoust2026) == 16L,
  !anyDuplicated(parameters_hd_Eslamdoust2026[c("Species", "variant")]),
  all(table(parameters_hd_Eslamdoust2026$variant) == 8L),
  with(
    parameters_hd_Eslamdoust2026,
    !anyNA(cbind(a0, a1, a2, DBH_min, DBH_max)) &&
      !anyNA(cbind(a3, a4, HDOM_min, BA_min, TPH_min)[variant == "m5", ]) &&
      all(is.na(cbind(a3, a4))[variant == "m4", ])
  )
)

## Eslamdoust 2026 TR-79 DBH-height model, Ontario white pine plantations ####
parameters_hd_Eslamdoust2026b <- read.csv(
  "data-raw/Eslamdoust2026b_hd_parameters.csv"
) |>
  as_tibble() |>
  rename(Species = nfi_species, source_species = species_src)

stopifnot(
  nrow(parameters_hd_Eslamdoust2026b) == 1L,
  identical(parameters_hd_Eslamdoust2026b$Species, "PINU.STR"),
  with(
    parameters_hd_Eslamdoust2026b,
    !anyNA(cbind(a0, a1, a2, a3, a4, sigma2_e, sigma2_u,
                DBH_min, DBH_max, HDOM_min, HDOM_max,
                BA_min, BA_max, TPH_min, TPH_max))
  )
)

## Huang, Meng & Yang 2009 DBH-height models, Alberta black spruce ####
# NLMM (FO) fixed effects (b = 0) for eqs. (9)-(11), Table 2 p.13; variance
# components transcribed but unused. HTOP = top height (100 largest-DBH
# trees/ha). Ranges from Table 1 p.12 (fitting data). See
# data-raw/Huang2009_hd_model-spec.md.
parameters_hd_Huang2009 <- read.csv(
  "data-raw/Huang2009_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    beta1, beta2, beta3, beta4, beta5,
    var_b1, cov_b1_b2, var_b2, sigma2,
    DBH_min, DBH_max, height_min, height_max,
    HTOP_min, HTOP_max, BA_min, BA_max,
    n_plots = as.integer(n_plots), n_trees = as.integer(n_trees_fit)
  ) %>%
  arrange(variant)

stopifnot(
  nrow(parameters_hd_Huang2009) == 3L,
  identical(parameters_hd_Huang2009$variant, c("m10", "m11", "m9")),
  with(
    parameters_hd_Huang2009,
    !anyNA(cbind(beta1, beta2, beta3, DBH_min, DBH_max, sigma2)) &&
      identical(is.na(beta4), variant == "m9") &&
      identical(is.na(beta5), variant != "m11")
  )
)

## Auger 2016 DBH-height model, Quebec (NRF 146) ####
# Eq. [1] fixed effects (b_is = 0). Continuous effects and variance components
# from Annexe 1 (pp. 22-23); empty = term absent for the species (BOG has no
# LDHP^2 term). Ranges from Tableau 1 (p. 3) and Tableau 2 (p. 4). Class
# effects (all interacting with ln(DBH + 1)) from Annexes 2-4 (MP, PERT pp.
# 24-25; SDOM pp. 26-27; VP pp. 28-31), long format; a class absent for a
# species was not represented in its fitting data. See
# data-raw/Auger2016_model-spec.md.
parameters_hd_Auger2016 <- read.csv(
  "data-raw/Auger2016_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    b_ldhp, b_ldhp2, b_st, b_rdhp, b_alt, b_ptot, b_tmoy,
    uses_SDOM = as.logical(uses_sdom), uses_MP = as.logical(uses_mp),
    uses_VP = as.logical(uses_vp), uses_PERT = as.logical(uses_pert),
    sd_plot, rho_plot, sd_resid,
    DBH_min, DBH_max, height_min, height_max, RDHP_min, RDHP_max,
    BA_min, BA_max, altitude_min, altitude_max,
    TMOY_min, TMOY_max, PTOT_min, PTOT_max,
    n_trees = as.integer(n_trees), n_plots = as.integer(n_plots)
  ) %>%
  arrange(Species)

parameters_hd_Auger2016_classes <- read.csv(
  "data-raw/Auger2016_hd_class_effects.csv",
  colClasses = c(class = "character")
) %>%
  as_tibble() %>%
  transmute(Species = nfi_species, variable, class, estimate) %>%
  arrange(Species, variable, class)

stopifnot(
  nrow(parameters_hd_Auger2016) == 27L,
  !anyDuplicated(parameters_hd_Auger2016$Species),
  with(parameters_hd_Auger2016, !anyNA(cbind(b_ldhp, b_st, DBH_min, DBH_max, BA_min, BA_max))),
  sum(is.na(parameters_hd_Auger2016$b_ldhp2)) == 1L,
  nrow(parameters_hd_Auger2016_classes) == 585L,
  !anyDuplicated(parameters_hd_Auger2016_classes[c("Species", "variable", "class")]),
  all(parameters_hd_Auger2016_classes$variable %in% c("SDOM", "MP", "VP", "PERT")),
  # class tables present exactly for the species flagged as using them
  all(vapply(c("SDOM", "MP", "VP", "PERT"), function(v) {
    setequal(
      unique(parameters_hd_Auger2016_classes$Species[parameters_hd_Auger2016_classes$variable == v]),
      parameters_hd_Auger2016$Species[parameters_hd_Auger2016[[paste0("uses_", v)]]]
    )
  }, logical(1)))
)

## Fortin et al. 2009 DBH-height model, Quebec (MRF 153) ####
# Eq. (6) fixed effects (b_is = 0). Coefficients at full precision from
# CFSForestTools (0_HDRelationBeta.csv, same fit; LGPL-3); the printed values
# of Tableau 4 (p. 11) and Tableau 5 (p. 12) are kept as *_published. Ranges
# from Tableau 2 (p. 4) and Tableau 1 (p. 3). Ecological region ->
# subdivision lookup from CFSForestTools (cf. Figure 2, p. 8). See
# data-raw/Fortin2009_model-spec.md.
parameters_hd_Fortin2009 <- read.csv(
  "data-raw/Fortin2009_hd_parameters.csv",
  encoding = "UTF-8"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    species_group,
    b1, b2, b8, b9, G_s,
    DBH_min, DBH_max, height_min, height_max,
    BA_min, BA_max, MAT_min, MAT_max,
    n_obs = as.integer(n_obs)
  ) %>%
  arrange(Species)

parameters_hd_Fortin2009_effects <- read.csv(
  "data-raw/Fortin2009_hd_effects.csv",
  encoding = "UTF-8"
) %>%
  as_tibble() %>%
  filter(component == "fixed") %>%
  transmute(parameter, variable, class = dplyr::coalesce(class, ""), estimate)

hd_fortin2009_ecoregions <- read.csv(
  "data-raw/Fortin2009_hd_ecoregions.csv",
  encoding = "UTF-8"
) %>%
  as_tibble() %>%
  transmute(ecoregion, ecological_subdivision) %>%
  arrange(ecoregion)

stopifnot(
  nrow(parameters_hd_Fortin2009) == 20L,
  !anyDuplicated(parameters_hd_Fortin2009$Species),
  !anyNA(parameters_hd_Fortin2009[c("b1", "b2", "b8", "b9", "DBH_min", "DBH_max")]),
  nrow(parameters_hd_Fortin2009_effects) == 14L,
  !anyDuplicated(parameters_hd_Fortin2009_effects[c("parameter", "class")]),
  nrow(hd_fortin2009_ecoregions) == 48L,
  !anyDuplicated(hd_fortin2009_ecoregions$ecoregion),
  setequal(
    hd_fortin2009_ecoregions$ecological_subdivision,
    parameters_hd_Fortin2009_effects$class[parameters_hd_Fortin2009_effects$parameter == "b5"]
  )
)

## Auger, DeBlois & Lambert 2025 DBH-height models, Quebec plantations ####
# SSS-10 (MRNF Quebec). Jack pine (PIG) and black spruce (EPN) plantations.
# Variant "dbh": Korf, eq. 10 (Tableau 3, p. 11). Variant "plot_mean_dbh":
# eq. 11 (PIG, Chapman-Richards) / eq. 12 (EPN, Hossfeld II) on mean plot DBH
# (Tableau 7, p. 14). Variant "dominant": eq. 13 (PIG) / eq. 14 (EPN) on
# dominant height and dominant DBH (Tableau 9, p. 17). Empty coefficient =
# term absent. Ranges from Tableau 1 (p. 4, calibration data). See
# data-raw/Auger2025_model-spec.md.
parameters_hd_Auger2025 <- read.csv(
  "data-raw/Auger2025_hd_parameters.csv"
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant, equation,
    a1, a2, a3, a10, a11, a20, a21, a22,
    DBH_min, DBH_max, height_min, height_max,
    mean_DBH_min, mean_DBH_max, dominant_DBH_min, dominant_DBH_max,
    HDOM_min, HDOM_max
  ) %>%
  arrange(Species, variant)

stopifnot(
  nrow(parameters_hd_Auger2025) == 6L,
  !anyDuplicated(parameters_hd_Auger2025[c("Species", "variant")]),
  setequal(parameters_hd_Auger2025$Species, c("PICE.MAR", "PINU.BAN")),
  all(table(parameters_hd_Auger2025$variant) == 2L),
  all(parameters_hd_Auger2025$equation %in% c("korf", "chapman_richards", "hossfeld_ii")),
  with(
    parameters_hd_Auger2025,
    !anyNA(cbind(a3, DBH_min, DBH_max)) &&
      !anyNA(cbind(a1, a2)[variant == "dbh", ]) &&
      !anyNA(cbind(a10, a11, a20, a21, mean_DBH_min, mean_DBH_max)[variant == "plot_mean_dbh", ]) &&
      !anyNA(cbind(a10, a11, a20, a22, HDOM_min, HDOM_max, dominant_DBH_min, dominant_DBH_max)[variant == "dominant", ])
  )
)

## Zhang, Peng, Huang & Zhou 2002 jack pine DBH-height models, Ontario ####
# Chapman-Richards eq. [1], H = 1.3 + a * (1 - exp(-b * DBH))^c, fitted by
# NLS separately to 7 ELC ecoregions, the Boreal and Central forest regions,
# and all data (Overall). Coefficients and MSE from Table 2 (p. 533); ranges
# from Table 1 (p. 532). `parameter_set` is the ecoregion code, the forest
# region, or "overall". See data-raw/Zhang2002_model-spec.md.
parameters_hd_Zhang2002 <- read.csv(
  "data-raw/Zhang2002_hd_parameters.csv",
  na.strings = c("", "NA")
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant, ecoregion, forest_region,
    parameter_set = dplyr::coalesce(ecoregion, forest_region, "overall"),
    a, b, c, mse,
    DBH_min, DBH_max, height_min, height_max,
    n_trees = as.integer(n_trees)
  )

stopifnot(
  nrow(parameters_hd_Zhang2002) == 10L,
  all(parameters_hd_Zhang2002$Species == "PINU.BAN"),
  !anyDuplicated(parameters_hd_Zhang2002$parameter_set),
  identical(
    as.vector(table(parameters_hd_Zhang2002$variant)[c("ecoregion", "regional", "overall")]),
    c(7L, 2L, 1L)
  ),
  with(
    parameters_hd_Zhang2002,
    !anyNA(cbind(a, b, c, DBH_min, DBH_max)) &&
      all(a > 0 & b > 0 & c > 0) &&
      !anyNA(forest_region[variant != "overall"]) &&
      all(forest_region %in% c("boreal", "central", NA))
  )
)

## Temesgen & von Gadow 2004 DBH-height models, BC interior (IDF) ####
# H = 1.3 + a * (1 - exp(-b * DBH^c)); Model 2 (Table 5, p. 51): a = a1,
# c = a5. Model 7 (Table 4, p. 50): a = a1 + a2*BAL + a3*SPH + a4*BA,
# c = a5 + a6*BAL. NA = term dropped as non-significant (0 in code). Exponent
# sign corrected (printed exp(+b*D^c)). "Spruce" mapped to PICE.ENG, PICE.GLA
# and PICE.ENG.GLA. Per-species ranges from Table 1 (p. 50). See
# data-raw/Temesgen2004_model-spec.md.
parameters_hd_Temesgen2004 <- read.csv(
  "data-raw/Temesgen2004_hd_parameters.csv",
  na.strings = c("", "NA")
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    a1, a2, a3, a4, b, a5, a6, rmse,
    DBH_min, DBH_max, height_min, height_max,
    n_trees = as.integer(n_trees)
  ) %>%
  arrange(variant, Species)

stopifnot(
  nrow(parameters_hd_Temesgen2004) == 20L,
  !anyDuplicated(parameters_hd_Temesgen2004[c("Species", "variant")]),
  all(table(parameters_hd_Temesgen2004$variant)[c("m2", "m7")] == 10L),
  with(
    parameters_hd_Temesgen2004,
    !anyNA(cbind(a1, b, a5, DBH_min, DBH_max)) &&
      all(a1 > 0 & b > 0 & a5 > 0) &&
      all(is.na(cbind(a2, a3, a4, a6)[variant == "m2", ]))
  )
)

## Rijal, Weiskittel & Kershaw 2012 DBH-height models, Acadian Region ####
# HT = 1.37 + (c0 + CSI^c3) * (1 - exp(-c1*DBH))^(c2 + c4*ln(CCF+1) + c5*BAL)
# (eq. 4, p. 381). Variant "gnls" = Table 5 (p. 387; recommended without
# local calibration); "nlme" = Table 6 fixed effects (p. 387) with Table 7
# variance components (p. 388, not used for prediction). NLME c5 for GB and
# RO printed "-" (not significant): NA, 0 in code. Ranges from Table 1
# (p. 381). See data-raw/Rijal2012_model-spec.md.
parameters_hd_Rijal2012 <- read.csv(
  "data-raw/Rijal2012_hd_parameters.csv",
  na.strings = c("", "NA")
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    c0, c1, c2, c3, c4, c5,
    var_power, res_std, r2,
    var_source, var_stand, var_year,
    DBH_min, DBH_max, height_min, height_max,
    n_obs = as.integer(n_obs)
  ) %>%
  arrange(variant, Species)

stopifnot(
  nrow(parameters_hd_Rijal2012) == 30L,
  !anyDuplicated(parameters_hd_Rijal2012[c("Species", "variant")]),
  all(table(parameters_hd_Rijal2012$variant)[c("gnls", "nlme")] == 15L),
  with(
    parameters_hd_Rijal2012,
    !anyNA(cbind(c0, c1, c2, c3, c4, DBH_min, DBH_max)) &&
      all(c0 > 0 & c1 > 0 & c2 > 0 & c3 > 0) &&
      sum(is.na(c5)) == 2L &&
      all(is.na(c5) == (variant == "nlme" & source_species %in% c("GB", "RO")))
  )
)

## Staudhammer & LeMay 2000 DBH-height models, BC coast (UBC MKRF) ####
# H = 1.3 + E1 * (1 - exp(E2 * DBH^E3)). Variant "dbh" = eq 2 (Table 5,
# p. 308): Ek = ek_0. Variant "density" = parameter prediction, Ek = ek_0 +
# ek_TPH*TSTEMSHA + ek_BA*TBAHA (eq 2a, alder) or ek_0 + ek_rel*REL_dbh +
# ek_rel2*REL_dbh^2 (eq 2b, cedar, Douglas-fir, hemlock). NA = term not in
# the model (0 in code). CW eq 2b e2_rel2 = 0.01551 is a correction of the
# printed 0.1551 (which gives negative heights). Source "D" (Alnus rubra +
# A. tenuifolia) mapped to ALNU.RUB only. Ranges from Table 1 (p. 304). See
# data-raw/StaudhammerLeMay2000_model-spec.md.
parameters_hd_StaudhammerLeMay2000 <- read.csv(
  "data-raw/StaudhammerLeMay2000_hd_parameters.csv",
  na.strings = c("", "NA")
) %>%
  as_tibble() %>%
  transmute(
    Species = nfi_species,
    source_species = species_src,
    variant,
    e1_0, e1_TPH, e1_BA, e1_rel, e1_rel2,
    e2_0, e2_TPH, e2_BA, e2_rel, e2_rel2,
    e3_0, e3_TPH, e3_BA, e3_rel, e3_rel2,
    rmse,
    DBH_min, DBH_max, height_min, height_max,
    TPH_min, TPH_max, BA_min, BA_max, rel_DBH_min, rel_DBH_max,
    n_trees = as.integer(n_trees)
  ) %>%
  arrange(variant, Species)

stopifnot(
  nrow(parameters_hd_StaudhammerLeMay2000) == 8L,
  !anyDuplicated(parameters_hd_StaudhammerLeMay2000[c("Species", "variant")]),
  all(table(parameters_hd_StaudhammerLeMay2000$variant)[c("dbh", "density")] == 4L),
  with(
    parameters_hd_StaudhammerLeMay2000,
    !anyNA(cbind(e1_0, e2_0, e3_0, DBH_min, DBH_max)) &&
      all(e1_0[variant == "dbh"] > 0 & e2_0[variant == "dbh"] < 0) &&
      all(is.na(cbind(e1_TPH, e1_rel, e2_TPH, e2_rel, e3_TPH, e3_rel)[variant == "dbh", ])) &&
      identical(!is.na(e1_TPH), variant == "density" & Species == "ALNU.RUB") &&
      identical(!is.na(e1_rel), variant == "density" & Species != "ALNU.RUB")
  )
)

## Penner 2010 FVS-ON annual small-tree height increment ####
parameters_hg_Penner2010 <- read.csv(
  "data-raw/Penner2010_hg_parameters.csv"
) |>
  as_tibble() |>
  select(equation_id, b0, b1, b2, bsi, bbal, ht95)

penner2010_hg_species_map <- read.csv(
  "data-raw/Penner2010_hg_species_map.csv",
  na.strings = c("", "NA")
) |>
  as_tibble() |>
  filter(!is.na(nfi_species)) |>
  transmute(
    Species = nfi_species,
    variant = if_else(variant == "shared", "natural;plantation", variant),
    equation_id
  ) |>
  separate_longer_delim(variant, delim = ";") |>
  distinct() |>
  arrange(Species, variant)

stopifnot(
  nrow(parameters_hg_Penner2010) == 28L,
  !anyNA(parameters_hg_Penner2010),
  !anyDuplicated(parameters_hg_Penner2010$equation_id),
  nrow(penner2010_hg_species_map) == 130L,
  !anyNA(penner2010_hg_species_map),
  !anyDuplicated(penner2010_hg_species_map[c("Species", "variant")]),
  all(penner2010_hg_species_map$equation_id %in% parameters_hg_Penner2010$equation_id)
)

# combine all into one ####

internal_objs <- c(
  "parameters_LambertUng",
  "parameters_Ung2009",
  "parameters_Xu2021",
  "parameters_Xing2019",
  "parameters_Flade2020",
  "parameters_Voicu2026",
  "parameters_BondLamberty2002",
  "parameters_CaseHall2008",
  "parameters_Campbell1985",
  "parameters_MarshallWang1995",
  "parameters_Ker1980b",
  "parameters_Ker1984",
  "parameters_Freedman1982",
  "parameters_NationalTaperModelsDBH",
  "parameters_NationalTaperModelsDBHHT",
  "parameters_Honer",
  "parameters_Kozak94",
  "parameters_Zakrzewski2013",
  "parameters_Huang94",
  "parameters_GalBella94",
  "parameters_Klos2007",
  "parameters_Sharma2021",
  "parameters_fortin2007",
  "parameters_Nigh2016",
  "parameters_v2b",
  "ecozones",
  "parameters_volNL",
  "parameters_Payandeh1974",
  "parameters_LungrenDolid1970",
  "parameters_KerBowling1991",
  "parameters_CieszewskiBella1991",
  "parameters_ScottVoorhis1986",
  "parameters_Nigh2000_gi",
  "parameters_Nigh1998_gi",
  "parameters_Thrower1994",
  "parameters_ChenKlinka1998",
  "parameters_HuGarcia2009",
  "parameters_Huang2009",
  "parameters_Huang2026",
  "parameters_Huang2026_climate",
  "parameters_Alemdag1991",
  "parameters_Nigh1997",
  "parameters_Nigh2002",
  "parameters_Nigh2004",
  "parameters_Nigh2009",
  "parameters_Nigh2017",
  "parameters_Brisco2002",
  "parameters_Goudie1984",
  "parameters_Cieszewski1993",
  "parameters_Huang1994_si",
  "parameters_Carmean1989",
  "parameters_Carmean1996",
  "parameters_Carmean2006",
  "parameters_Carmean2001",
  "parameters_Goelz1992",
  "parameters_QC_IQS2013",
  "qc_iqs_ecological_keys_2013",
  "parameters_CarmeanHahn1981",
  "parameters_AugerWard2021",
  "parameters_Sharma2022",
  "parameters_Nigh1998_ht",
  "parameters_Buckman2006",
  "parameters_Batho2014",
  "parameters_hd_Huang2016",
  "hd_huang2016_natural_subregions",
  "parameters_hd_Huang1994",
  "parameters_hd_Huang2016b",
  "parameters_hd_SharmaParton2007",
  "parameters_hd_Sharma2016",
  "parameters_hd_SharmaZhang2004",
  "parameters_hd_Eslamdoust2026",
  "parameters_hd_Eslamdoust2026b",
  "parameters_hd_Huang2009",
  "parameters_hd_Auger2016",
  "parameters_hd_Auger2016_classes",
  "parameters_hd_Fortin2009",
  "parameters_hd_Fortin2009_effects",
  "hd_fortin2009_ecoregions",
  "parameters_hd_Auger2025",
  "parameters_hd_Zhang2002",
  "parameters_hd_Temesgen2004",
  "parameters_hd_StaudhammerLeMay2000",
  "parameters_hd_Rijal2012",
  "parameters_hg_Penner2010",
  "penner2010_hg_species_map"
)

# sanity check: make sure they exist before saving
missing <- internal_objs[
  !vapply(internal_objs, exists, logical(1), envir = environment())
]
if (length(missing)) {
  stop("Missing internal objects: ", paste(missing, collapse = ", "))
}

save(list = internal_objs, file = "R/sysdata.rda", compress = "bzip2")
