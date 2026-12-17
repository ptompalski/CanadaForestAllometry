# Tree Aboveground Biomass Models

### Lambert and Ung national models

The `CanadaForestAllometry` package implements the national aboveground
biomass (AGB) equations originally developed by Lambert et al.
([2005](#ref-Lambert2005)) and subsequently revised by Ung et al.
([2008](#ref-Ung2008)). The revision by Ung et al.
([2008](#ref-Ung2008)) incorporated previously unavailable British
Columbia data, expanding species coverage and updating parameter
estimates while preserving the original additive modelling framework.

These equations were derived from destructively sampled trees across
Canada and estimate dry biomass for four aboveground components: stem
wood, stem bark, branches, and foliage. Two model formulations were
developed: one using DBH alone, and a second using DBH combined with
total tree height.

The
[`agb_lambert_ung()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_lambert_ung.md)
function implements both equation systems within a single interface.
When a valid height is supplied, the DBH–height formulation is used;
otherwise, the DBH-only formulation is applied. The national function
returns total biomass in `Btotal`; the other allometric AGB functions
use `agb_total`. Both columns are in kg per tree or shrub, on the weight
basis documented for each model.

#### Example

``` r

 trees <- tibble::tibble(
  tree_id = 1:4,
  DBH = c(22, 30, 18, 35),
  height = c(18, 24, NA, 27),
  species = c("PICE.GLA", "PICE.GLA", "ABIE.BAL", "PINU.BAN")
 )

trees |>
  dplyr::mutate(
    agb = agb_lambert_ung(
      DBH = DBH,
      height = height,
      species = species,
      keep_model_id = TRUE
    )
  ) |>
  unnest(agb)
#> # A tibble: 4 × 12
#>   tree_id   DBH height species  Bwood Bbark Bstem Bfoliage Bbranches Bcrown
#>     <int> <dbl>  <dbl> <chr>    <dbl> <dbl> <dbl>    <dbl>     <dbl>  <dbl>
#> 1       1    22     18 PICE.GLA 113.   15.1 128.      13.5      17.4   30.9
#> 2       2    30     24 PICE.GLA 261.   31.6 293.      20.8      32.8   53.6
#> 3       3    18     NA ABIE.BAL  55.5  10.2  65.7     10.5      10.8   21.3
#> 4       4    35     27 PINU.BAN 488.   29.6 518.      18.7      38.4   57.1
#> # ℹ 2 more variables: Btotal <dbl>, model_id <chr>
```

### Find an AGB model

Use
[`agb_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_model_registry.md)
to see which predictors, species, weight bases, and components each fit
supports. Use
[`find_agb_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_agb_models.md)
to narrow that list without running any predictions. This example looks
for oven-dry white spruce fits for Alberta when DBH and total height are
available:

``` r

find_agb_models(
  jurisdiction = "AB",
  species = "PICE.GLA",
  available = c("DBH", "height"),
  weight_basis = "oven_dry"
)[c("model_id", "engine", "required_predictors")]
#> # A tibble: 6 × 3
#>   model_id                      engine           required_predictors
#>   <chr>                         <chr>            <list>             
#> 1 casehall2008                  agb_casehall2008 <chr [1]>          
#> 2 lambert_ung_dbh               agb_lambert_ung  <chr [1]>          
#> 3 lambert_ung_dbh_height        agb_lambert_ung  <chr [2]>          
#> 4 xing2019_additive_aboveground agb_xing2019     <chr [1]>          
#> 5 xing2019_additive_total       agb_xing2019     <chr [1]>          
#> 6 xing2019_separate             agb_xing2019     <chr [1]>
```

Check the model help for calibration conditions and units before using a
fit. For example, availability of both diameter and height does not make
an upland tree a suitable candidate for the Voicu peatland equations.

### Other AGB models

- [`agb_marshallwang1995()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_marshallwang1995.md)
  — Four sets of tree-level biomass equations for interior Douglas-fir
  near Williams Lake, British Columbia ([Marshall and Wang,
  1995](#ref-MarshallWang1995)).
- [`agb_ker1980()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1980.md)
  — DBH-only fits for oven-dry and fresh aboveground weight of ten tree
  species in Cumberland County, Nova Scotia ([Ker,
  1980](#ref-Ker1980b)).
- [`agb_ker1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_ker1984.md)
  — Additive DBH-only and DBH-plus-height estimates of fresh and
  oven-dry tree biomass in New Brunswick and Nova Scotia ([Ker,
  1984](#ref-Ker1984)).
- [`agb_freedman1982()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_freedman1982.md)
  — DBH-only fits for oven-dry and fresh aboveground weight of ten tree
  species in central Nova Scotia, including merchantable stem weight
  ([Freedman et al., 1982](#ref-Freedman1982)).
- [`agb_casehall2008()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_casehall2008.md)
  — DBH-only estimates of total aboveground biomass for ten boreal tree
  species in west-central Canada ([Case and Hall,
  2008](#ref-CaseHall2008)).
- [`agb_campbell1985()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_campbell1985.md)
  — DBH-only and DBH-plus-height fits for trembling aspen near Fort
  McMurray, Dawson City, Carbondale River, and Drywood Creek ([Campbell
  et al., 1985](#ref-Campbell1985)).
- [`agb_bondlamberty2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_bondlamberty2002.md)
  — Stand-age and diameter equations for trembling aspen, paper birch,
  black spruce, jack pine, tamarack, and willow in post-fire stands near
  Thompson and Leaf Rapids, northern Manitoba ([Bond-Lamberty et al.,
  2002](#ref-BondLamberty2002)).
- [`agb_xing2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xing2019.md)
  — Biomass equations for mature upland white spruce, trembling aspen,
  and balsam poplar in the Lower Boreal Highlands of northwestern
  Alberta ([Xing et al., 2019](#ref-Xing2019)).
- [`agb_flade2020()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_flade2020.md)
  — Total AGB for alder, birch, willow, shrubby cinquefoil, and Canadian
  buffaloberry in the Taiga Plains and Taiga Shield of the Northwest
  Territories, and for short paper birch, white and black spruce,
  trembling aspen, and balsam poplar near Fort Liard in the Taiga Plains
  ([Flade et al., 2020](#ref-Flade2020)).
- [`agb_xu2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_xu2021.md)
  — Climate-adjusted total AGB for trembling aspen and tamarack, fitted
  to ENFOR samples from across Canada ([Xu et al., 2021](#ref-Xu2021)).
- [`agb_voicu2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/agb_voicu2026.md)
  — Total and component AGB for small black spruce on treed peatlands in
  the Boreal Plains and Taiga Plains of Canada ([Voicu et al.,
  2026](#ref-Voicu2026)).

#### DBH, height, and stand age

For these examples, DBH and basal diameter are in cm, height is in m,
and stand age is in years. Campbell and Ker (1984) select the
DBH-plus-height fit when `height` is supplied and `variant` is omitted.

``` r

agb_marshallwang1995(DBH = 20, height = 15)
#> # A tibble: 1 × 8
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_stump_wood
#>           <dbl>         <dbl>        <dbl>       <dbl>          <dbl>
#> 1          85.9          22.8         9.43        11.6           4.29
#> # ℹ 3 more variables: agb_stump_bark <dbl>, agb_crown <dbl>, agb_total <dbl>
agb_ker1980(DBH = 15, species = "PICE.GLA", weight_basis = "fresh")
#> # A tibble: 1 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          64.7          9.37     74.3           NA          NA      39.1
#> # ℹ 1 more variable: agb_total <dbl>
agb_ker1984(DBH = 20, height = 13, species = "PICE.GLA")
#> # A tibble: 1 × 7
#>   agb_stem_wood agb_stem_bark agb_stem agb_branches agb_foliage agb_crown
#>           <dbl>         <dbl>    <dbl>        <dbl>       <dbl>     <dbl>
#> 1          73.1          9.62     82.7         23.3        13.8      37.0
#> # ℹ 1 more variable: agb_total <dbl>
agb_freedman1982(DBH = 15, species = "BETU.PAP", weight_basis = "fresh")
#> # A tibble: 1 × 12
#>   agb_merch_stem_wood agb_merch_stem_bark agb_merch_stem agb_stem_wood
#>                 <dbl>               <dbl>          <dbl>         <dbl>
#> 1                  NA                  NA           92.6            NA
#> # ℹ 8 more variables: agb_stem_bark <dbl>, agb_stem <dbl>,
#> #   agb_dead_branches <dbl>, agb_live_branches <dbl>, agb_foliage <dbl>,
#> #   agb_crown_1 <dbl>, agb_crown_2 <dbl>, agb_total <dbl>
agb_casehall2008(DBH = 15, species = "PICE.MAR")
#> # A tibble: 1 × 1
#>   agb_total
#>       <dbl>
#> 1      64.6
agb_campbell1985(DBH = 20, height = 15, study_area = "yukon")
#> # A tibble: 1 × 1
#>   agb_total
#>       <dbl>
#> 1      107.
agb_bondlamberty2002(DBH = 8, species = "PICE.MAR", stand_age = 32)
#> # A tibble: 1 × 9
#>   agb_stem agb_branches agb_branches_new agb_branches_old agb_foliage
#>      <dbl>        <dbl>            <dbl>            <dbl>       <dbl>
#> 1     8.20         2.70           0.0346             2.44        3.27
#> # ℹ 4 more variables: agb_foliage_new <dbl>, agb_foliage_old <dbl>,
#> #   agb_wood <dbl>, agb_total <dbl>
agb_xing2019(DBH = 25, height = 22, species = "PICE.GLA")
#> # A tibble: 1 × 6
#>   agb_stem agb_branches agb_foliage agb_total belowground_biomass total_biomass
#>      <dbl>        <dbl>       <dbl>     <dbl>               <dbl>         <dbl>
#> 1     192.         26.5        18.8      238.                53.1          291.
```

#### Climate, shrub volume, and small peatland trees

Xu uses frost-free days for trembling aspen and mean annual temperature
in degrees Celsius for tamarack. Flade’s shrub-volume predictor is
maximum height times line-intercept cover times width, all in metres.
Voicu can use basal diameter (`BD`) when the tree is too short to
measure DBH.

``` r

agb_xu2021(
  DBH = c(20, 20), species = c("POPU.TRE", "LARI.LAR"),
  FFP = c(80, NA), MAT = c(NA, 2)
)
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1      124.
#> 2      135.
agb_flade2020(c(0.7, 0.9), plant_group = "shrub", ecozone = c("TP", "TS"))
#> # A tibble: 2 × 1
#>   agb_total
#>       <dbl>
#> 1     0.202
#> 2     0.253
agb_voicu2026(BD = c(1, 2), height = c(0.6, 1.2))
#> # A tibble: 2 × 5
#>   agb_stem_wood agb_stem_bark agb_branches agb_foliage agb_total
#>           <dbl>         <dbl>        <dbl>       <dbl>     <dbl>
#> 1        0.0123       0.00539       0.0135      0.0233    0.0545
#> 2        0.0774       0.0308        0.0605      0.0779    0.247
```

## References

Bond-Lamberty, B., Wang, C., Gower, S.T., 2002. Aboveground and
belowground biomass and sapwood area allometric equations for six boreal
tree species of northern Manitoba. Canadian Journal of Forest Research
32, 1441–1450. <https://doi.org/10.1139/X02-063>

Campbell, J.S., Lieffers, V.J., Pielou, E.C., 1985. Regression equations
for estimating single tree biomass of trembling aspen: Assessing their
applicability to more than one population. Forest Ecology and Management
11, 283–295.

Case, B.S., Hall, R.J., 2008. Assessing prediction errors of generalized
tree biomass and volume equations for the boreal forest region of
west-central Canada. Canadian Journal of Forest Research 38, 878–889.
<https://doi.org/10.1139/X07-212>

Flade, L., Hopkinson, C., Chasmer, L., 2020. Allometric equations for
shrub and short-stature tree aboveground biomass within boreal
ecosystems of northwestern canada. Forests 11, 1207.
<https://doi.org/10.3390/f11111207>

Freedman, B., Duinker, P.N., Barclay, H., Morash, R., Prager, U., 1982.
Forest biomass and nutrient studies in Central Nova Scotia, part 1
(Information Report No. M-X-134). Maritimes Forest Research Centre,
Canadian Forestry Service, Fredericton, New Brunswick.

Ker, M.F., 1984. Biomass equations for seven major Maritimes tree
species (Information Report No. M-X-148). Canadian Forestry Service,
Maritimes Forest Research Centre, Fredericton, New Brunswick.

Ker, M.F., 1980. Tree biomass equations for ten major species in
Cumberland County, Nova Scotia (Information Report No. M-X-108).
Canadian Forestry Service, Maritimes Forest Research Centre,
Fredericton, New Brunswick.

Lambert, M.C., Ung, C.H., Raulier, F., 2005. Canadian national tree
aboveground biomass equations. Canadian Journal of Forest Research 35,
1996–2018. <https://doi.org/10.1139/x05-112>

Marshall, P.L., Wang, Y., 1995. Above ground tree biomass of interior
uneven-aged Douglas-Fir stands (Working Paper No. WP-1.5-003).
Canada–British Columbia Partnership Agreement on Forest Resource
Development (FRDA II).

Ung, C.-H., Bernier, P., Guo, X.-J., 2008. Canadian national biomass
equations: New parameter estimates that include British Columbia data.
Canadian Journal of Forest Research 38, 1123–1132.
<https://doi.org/10.1139/X07-224>

Voicu, M., Metsaranta, J., Hararuk, O., Shaw, C., Rea, T., Groenewegen,
K., Smith, L., Zhang, G., Fellows, M., Kurz, W., Bona, K., 2026. Revised
allometric representations for small black spruce trees on treed
peatlands of Canada: Individual-tree and plot-level models and their
implementation into the Canadian model for peatlands. Wetlands Ecology
and Management 34, 76. <https://doi.org/10.1007/s11273-026-10146-8>

Xing, D., Bergeron, J.A.C., Solarik, K.A., Tomm, B., Macdonald, S.E.,
Spence, J.R., He, F., 2019. Challenges in estimating forest biomass: Use
of allometric equations for three boreal tree species. Canadian Journal
of Forest Research 49, 1613–1622.
<https://doi.org/10.1139/cjfr-2019-0258>

Xu, K., Jiang, J., He, F., 2021. Climate-based allometric biomass
equations for five major Canadian timber species. Canadian Journal of
Forest Research 51, 1633–1642. <https://doi.org/10.1139/cjfr-2020-0485>
