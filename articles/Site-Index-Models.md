# Site Index Models

## Introduction

The package currently includes 45 site-index model functions, covering a
wide range of tree species, provinces and territories, and stand types,
including natural stands and plantations. They range from Lundgren and
Dolid’s **1970** models ([Lundgren and Dolid,
1970](#ref-LundgrenDolid1970)) to Huang et al.’s **2026** models ([Huang
et al., 2026](#ref-HuangEtAl2026)).

Most follow the same logic: estimate site index from age and height, or
predict height from age and site index. However, the definitions differ.
Some use **total age**, others **breast-height age** (years since
reaching 1.3 m). The package also groups years since planting under
total age for models that use it, including Auger-Ward and Prégent. The
reference age is most commonly **50 years**, but some models use 25
years or another age. Height may mean top height measured from the
ground, or height above breast height. These differences matter when
choosing a model and interpreting its results.

Each model is implemented following its publication, without modifying
the published equations or coefficients.

## Using `si()`

To make these models easier to use,
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
selects a suitable model for each observation from the available
age-height models. In addition to `age`, `height` or `si`, and
`species`, it needs:

- `jurisdiction`: the province or territory, such as `"QC"` or `"BC"`;
- `input_age_basis`: how age was measured, usually `"total_age"` or
  `"breast_height_age"`;
- `stand_origin`: `"natural"` or `"plantation"` for automatic selection.

Some models also need regional information, such as `bec_zone` in
British Columbia or `natural_subregion` in Alberta. Ages are in years;
heights and site indices are in metres. Species use NFI codes, such as
`"PICE.GLA"` for white spruce.

For Auger-Ward and Prégent models, use `input_age_basis = "total_age"`
and supply years since planting. The function uses these ages as
supplied, without adding or subtracting nursery years.

### Estimate site index from measured height

For example, estimate site index for two white spruce observations from
plantations in Quebec, with age measured since planting:

``` r

si_estimates <- si(
  age = c(20, 30),
  height = c(10, 15),
  species = "PICE.GLA",
  jurisdiction = "QC",
  input_age_basis = "total_age",
  stand_origin = "plantation"
)

si_estimates |>
  dplyr::select(si, model_id, reference_age, status)
#> # A tibble: 2 × 4
#>      si model_id    reference_age status 
#>   <dbl> <chr>               <dbl> <chr>  
#> 1  12.7 pregent2010            25 success
#> 2  12.5 pregent2010            25 success
```

The result includes the estimated `si`, the selected `model_id`, its
`reference_age` and a `status` indicating whether the prediction
succeeded. Here, the selected model is `pregent2010`, which uses a
reference age of **25 years since planting**. You can supply several
observations at once; shared values such as species and jurisdiction
only need to be supplied once.

### Predict height from site index

When supplying site index, the simplest option is to give the `model_id`
of the model used to estimate it. A value such as `si = 18` could refer
to height at age 25 or 50, with age measured since planting or at breast
height. The model ID identifies these definitions and keeps height
predictions consistent with the model used to estimate site index.

For example, predict height for a white spruce plantation with a Pregent
site index of 18 m at 25 years since planting:

``` r

si(
  age = c(20, 30, 40),
  si = 18,
  species = "PICE.GLA",
  jurisdiction = "QC",
  input_age_basis = "total_age",
  stand_origin = "plantation",
  model_id = "pregent2010"
) |>
  dplyr::select(height, model_id, reference_age, status)
#> # A tibble: 3 × 4
#>   height model_id    reference_age status 
#>    <dbl> <chr>               <dbl> <chr>  
#> 1   14.7 pregent2010            25 success
#> 2   20.9 pregent2010            25 success
#> 3   25.3 pregent2010            25 success
```

Alternatively, you can omit `model_id` if you explicitly supply the SI
reference age (`reference_age`), its age type (`reference_age_basis`),
whether SI height is measured from the ground or above breast height
(`si_datum`), and whether the value is site index or height index
(`productivity_quantity`). In this case,
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
warns because models with the same definitions can still predict
different heights at other ages.

Keep the same model when predicting heights at different ages: a
site-index value from one model should not simply be used in another.
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md)
does not convert between age types or height definitions. If no suitable
model is available, it returns a missing prediction with a warning; the
`reason` column explains why.

Growth-intercept models, ecological-site curves and climate-dependent
models are used through their individual functions rather than
[`si()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si.md).

## Finding models and their inputs

[`find_si_models()`](https://ptompalski.github.io/CanadaForestAllometry/reference/find_si_models.md)
helps you explore models for your species and jurisdiction and see which
additional inputs they need. In this example, `"infer_si_from_height"`
means estimating site index from measured height:

``` r

find_si_models(
  jurisdiction = "QC",
  species = "PICE.GLA",
  operation = "infer_si_from_height",
  available = c("age", "height"),
  input_age_basis = "total_age",
  stand_origin = "plantation"
) |>
  dplyr::select(model_id, discovery_status, missing_predictors)
#> # A tibble: 7 × 3
#>   model_id                   discovery_status missing_predictors
#>   <chr>                      <chr>            <list>            
#> 1 pregent2010                names_complete   <chr [0]>         
#> 2 payandeh1974               incompatible     <chr [0]>         
#> 3 lafleche2013_potential     incompatible     <chr [0]>         
#> 4 lafleche2013_observed      incompatible     <chr [0]>         
#> 5 scottvoorhis1986_bh_age    incompatible     <chr [0]>         
#> 6 scottvoorhis1986_total_age incompatible     <chr [0]>         
#> 7 alemdag1991                incompatible     <chr [0]>
```

The results also include models that do not match your inputs, so this
is a browsing tool rather than a list of recommended models.

Use
[`get_si_model_info()`](https://ptompalski.github.io/CanadaForestAllometry/reference/get_si_model_info.md)
to look up an individual model:

``` r

info <- get_si_model_info("pregent2010")
info$description
#> [1] "Pregent et al. (2010) white spruce plantation site-index model"
info$species
#> [1] "PICE.GLA"
info$native_defaults$base_age
#> [1] 25
```

Here, `base_age` is the reference age used by the model. For a full list
of models and their age types, use
[`si_model_registry()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_model_registry.md):

``` r

si_model_registry() |>
  dplyr::select(model_id, engine, age_basis)
#> # A tibble: 59 × 3
#>    model_id                                    engine                 age_basis 
#>    <chr>                                       <chr>                  <chr>     
#>  1 buckman2006                                 si_buckman2006         total_age 
#>  2 carmean1989                                 si_carmean1989         total_age 
#>  3 carmean1996                                 si_carmean1996         breast_he…
#>  4 carmeanhahn1981                             si_carmeanhahn1981     total_age 
#>  5 cieszewskibella1991                         si_cieszewskibella1991 breast_he…
#>  6 kerbowling1991                              si_kerbowling1991      breast_he…
#>  7 lundgrendolid1970_exponential_monomolecular si_lundgrendolid1970   species_d…
#>  8 lundgrendolid1970_monomolecular             si_lundgrendolid1970   species_d…
#>  9 nigh2000                                    si_nigh2000            breast_he…
#> 10 nigh2000_gi                                 si_nigh2000_gi         breast_he…
#> # ℹ 49 more rows
```

## Site index models included in the package

The sections below briefly describe each function and illustrate its
height-age curves where available. Numbers beside the curves are
site-index values. Follow the function-reference links for arguments and
usage details.

### `si_alemdag1991()`

- Function reference:
  [`si_alemdag1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_alemdag1991.md)

- Model ID: `alemdag1991`

- Description: Canada-wide model for white spruce in natural stands

- Reference: Alemdag ([1991](#ref-Alemdag1991))

- Age type: Breast-height age (years)

- Coverage: Canada (all provinces/territories)

- Species coverage: PICE.GLA

![](Site-Index-Models_files/figure-html//si-curves-alemdag1991-default.png)

### `si_augerward2021()`

- Function reference:
  [`si_augerward2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_augerward2021.md)

- Model ID: `augerward2021`

- Description: Jack pine and black spruce plantations in Quebec

- Reference: Auger and Ward ([2021](#ref-AugerWard2021))

- Age type: Total age (years since planting)

- Coverage: QC

- Species coverage: PICE.MAR, PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-augerward2021-default.png)

### `si_batho2014()`

- Function reference:
  [`si_batho2014()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_batho2014.md)

- Model ID: `batho2014`

- Description: Lodgepole pine in British Columbia

- Reference: Batho and García ([2014](#ref-Batho2014))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: PINU.CON

![](Site-Index-Models_files/figure-html//si-curves-batho2014-default.png)

### `si_brisco2002()`

- Function reference:
  [`si_brisco2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_brisco2002.md)

- Model ID: `brisco2002`

- Description: Western larch in British Columbia

- Reference: Brisco et al. ([2002](#ref-Brisco2002))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: LARI.OCC

![](Site-Index-Models_files/figure-html//si-curves-brisco2002-default.png)

### `si_buckman2006()`

- Function reference:
  [`si_buckman2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_buckman2006.md)

- Model ID: `buckman2006`

- Description: Red pine site-index model

- Reference: Buckmann et al. ([2006](#ref-Buckman2006))

- Age type: Total age (years)

- Coverage: ON

- Species coverage: PINU.RES

![](Site-Index-Models_files/figure-html//si-curves-buckman2006-default.png)

### `si_carmean1989()`

- Function reference:
  [`si_carmean1989()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean1989.md)

- Model ID: `carmean1989`

- Description: Site-index models for eastern tree species

- Reference: Carmean et al. ([1989](#ref-Carmean1989))

- Age type: Total age (years)

- Coverage: ON, QC, NB, NS, PE, NL

- Species coverage: ACER.SAH, BETU.ALL, FAGU.GRA, FRAX.AME, FRAX.NIG,
  PRUN.SER, QUER.RUB, THUJ.OCC, TILI.AME, TSUG.CAN, ULMU.AME

![](Site-Index-Models_files/figure-html//si-curves-carmean1989-default.png)

### `si_carmean1996()`

- Function reference:
  [`si_carmean1996()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean1996.md)

- Model ID: `carmean1996`

- Description: Site-index models for northwestern Ontario

- Reference: Carmean ([1996](#ref-Carmean1996))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: ABIE.BAL, BETU.PAP, LARI.LAR, PICE.GLA, PICE.MAR,
  PINU.BAN, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-carmean1996-default.png)

### `si_carmean2001()`

- Function reference:
  [`si_carmean2001()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2001.md)

- Model ID: `carmean2001`

- Description: Jack pine in northern Ontario

- Reference: Carmean et al. ([2001](#ref-Carmean2001))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-carmean2001-default.png)

### `si_carmean2006()`

- Function reference:
  [`si_carmean2006()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmean2006.md)

- Model ID: `carmean2006`

- Description: Black spruce and trembling aspen in northwestern Ontario

- Reference: Carmean et al. ([2006](#ref-Carmean2006))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PICE.MAR, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-carmean2006-default.png)

### `si_carmeanhahn1981()`

- Function reference:
  [`si_carmeanhahn1981()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_carmeanhahn1981.md)

- Model ID: `carmeanhahn1981`

- Description: Balsam fir and white spruce site-index models

- Reference: Carmean and Hahn ([1981](#ref-CarmeanHahn1981))

- Age type: Total age (years)

- Coverage: ON

- Species coverage: ABIE.BAL, PICE.GLA

![](Site-Index-Models_files/figure-html//si-curves-carmeanhahn1981-default.png)

### `si_chenklinka2000()`

- Function reference:
  [`si_chenklinka2000()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_chenklinka2000.md)

- Model ID: `chenklinka2000`

- Description: Subalpine fir, Engelmann spruce and lodgepole pine in
  British Columbia

- Reference: Chen and Klinka ([2000](#ref-ChenKlinka2000))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: ABIE.LAS, PICE.ENG, PINU.CON

![](Site-Index-Models_files/figure-html//si-curves-chenklinka2000-default.png)

### `si_cieszewski1993()`

- Function reference:
  [`si_cieszewski1993()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_cieszewski1993.md)

- Model ID: `cieszewski1993`

- Description: Site-index models for eleven Saskatchewan species

- Reference: Cieszewski et al. ([1993](#ref-Cieszewski1993))

- Age type: Breast-height age (years)

- Coverage: SK

- Species coverage: ABIE.BAL, ACER.NEG, BETU.PAP, LARI.LAR, PICE.GLA,
  PICE.MAR, PINU.BAN, PINU.CON, POPU.BAL, POPU.TRE, ULMU.AME

![](Site-Index-Models_files/figure-html//si-curves-cieszewski1993-default.png)

### `si_cieszewskibella1991()`

- Function reference:
  [`si_cieszewskibella1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_cieszewskibella1991.md)

- Model ID: `cieszewskibella1991`

- Description: Site-index models for four Alberta species

- Reference: Cieszewski and Bella ([1991](#ref-CieszewskiBella1991))

- Age type: Breast-height age (years)

- Coverage: AB

- Species coverage: PICE.GLA, PICE.MAR, PINU.CON, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-cieszewskibella1991-default.png)

### `si_goelz1992()`

- Function reference:
  [`si_goelz1992()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_goelz1992.md)

- Model ID: `goelz1992`

- Description: Jack pine in north-central Ontario

- Reference: Goelz and Burk ([1992](#ref-Goelz1992))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-goelz1992-default.png)

### `si_goudie1984()`

- Function reference:
  [`si_goudie1984()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_goudie1984.md)

- Model ID: `goudie1984`

- Description: Lodgepole pine and white spruce in British Columbia

- Reference: Goudie ([1984](#ref-Goudie1984))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: PICE.GLA, PINU.CON

![](Site-Index-Models_files/figure-html//si-curves-goudie1984-default.png)

### `si_huang1994()`

- Function reference:
  [`si_huang1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang1994.md)

- Model ID: `huang1994`

- Description: Site-index models for Alberta tree species

- Reference: Huang et al. ([1994](#ref-Huang1994si))

- Age type: Breast-height age (years)

- Coverage: AB

- Species coverage: ABIE.BAL, PICE.GLA, PICE.MAR, PINU.BAN, PINU.CON,
  POPU.BAL, POPU.TRE, PSEU.MEN

![](Site-Index-Models_files/figure-html//si-curves-huang1994-default.png)

### `si_huang2009()`

- Function reference:
  [`si_huang2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang2009.md)

#### `huang2009_bh_age`

- Model ID: `huang2009_bh_age`
- Description: Top-height and site-index models for four Alberta species
- Reference: Huang et al. ([2009](#ref-Huang2009gypsy))
- Age type: Total age (years)
- Coverage: AB
- Species coverage: PICE.GLA, PICE.MAR, PINU.CON, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-huang2009_bh_age-default.png)

#### `huang2009_total_age`

- Model ID: `huang2009_total_age`
- Description: Top-height and site-index models for four Alberta species
- Reference: Huang et al. ([2009](#ref-Huang2009gypsy))
- Age type: Total age (years)
- Coverage: AB
- Species coverage: PICE.GLA, PICE.MAR, PINU.CON, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-huang2009_total_age-default.png)

### `si_huang2026()`

- Function reference:
  [`si_huang2026()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_huang2026.md)

#### Non-climate

- Model ID: `huang2026`
- Description: Height-age models for eight Alberta species, with and
  without climate inputs
- Reference: Huang et al. ([2026](#ref-HuangEtAl2026))
- Age type: Total age (years)
- Coverage: AB
- Species coverage: ABIE.BAL, PICE.GLA, PICE.MAR, PINU.BAN, PINU.CON,
  POPU.BAL, POPU.TRE, PSEU.MEN

This version predicts height without climate inputs, using a height
index at 50 years total age.

![](Site-Index-Models_files/figure-html//si-curves-huang2026-default.png)

#### Climate-sensitive

- Model ID: `huang2026_climate`
- Description: Height-age models for eight Alberta species, with and
  without climate inputs
- Reference: Huang et al. ([2026](#ref-HuangEtAl2026))
- Age type: Total age (years)
- Coverage: AB
- Species coverage: ABIE.BAL, PICE.GLA, PICE.MAR, PINU.BAN, PINU.CON,
  POPU.BAL, POPU.TRE, PSEU.MEN

This version also requires precipitation and warmest-month temperature,
plus their long-term averages; see the function reference for inputs.
The figures compare two illustrative, fixed climate settings: reference
conditions, and 10% less precipitation with a 1 degree C warmer warmest
month. Labels show the model’s climate-adjusted height index, not
necessarily height at age 50. These are illustrations, not forecasts of
growth under changing climate.

##### Climate averages equal the reference normals

![](Site-Index-Models_files/figure-html//si-curves-huang2026_climate-at_normals.png)

##### Warmer/drier: MAP 10% lower, MWMT 1 degree C higher

![](Site-Index-Models_files/figure-html//si-curves-huang2026_climate-warmer_drier.png)

### `si_hugarcia2009()`

- Function reference:
  [`si_hugarcia2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_hugarcia2009.md)

- Model ID: `hugarcia2009`

- Description: Interior spruce in British Columbia

- Reference: Hu and García ([2010](#ref-HuGarcia2009))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: PICE.ENG, PICE.GLA

![](Site-Index-Models_files/figure-html//si-curves-hugarcia2009-default.png)

### `si_kerbowling1991()`

- Function reference:
  [`si_kerbowling1991()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_kerbowling1991.md)

- Model ID: `kerbowling1991`

- Description: Softwood site-index models for New Brunswick

- Reference: Ker and Bowling ([1991](#ref-KerBowling1991))

- Age type: Breast-height age (years)

- Coverage: NB

- Species coverage: ABIE.BAL, PICE.GLA, PICE.MAR, PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-kerbowling1991-default.png)

### `si_lafleche2013()`

- Function reference:
  [`si_lafleche2013()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_lafleche2013.md)

#### `lafleche2013_observed`

- Model ID: `lafleche2013_observed`
- Description: Height curves based on species and ecological
  classification in Quebec
- Reference: Lafleche et al. ([2013](#ref-LaflecheEtAl2013))
- Age type: Age (years)
- Coverage: QC
- Species coverage: ABIE.BAL, BETU.PAP, PICE.GLA, PICE.MAR, PICE.RUB,
  PINU.BAN, PINU.STR, POPU.GRA, POPU.TRE, THUJ.OCC

This model predicts height from species and ecological classification.
The figure shows examples from the observed curve set.

![](Site-Index-Models_files/figure-html//si-curves-lafleche2013_observed-default.png)

#### `lafleche2013_potential`

- Model ID: `lafleche2013_potential`
- Description: Height curves based on species and ecological
  classification in Quebec
- Reference: Lafleche et al. ([2013](#ref-LaflecheEtAl2013))
- Age type: Corrected age above 1 m (years)
- Coverage: QC
- Species coverage: ABIE.BAL, BETU.PAP, PICE.GLA, PICE.MAR, PICE.RUB,
  PINU.BAN, PINU.STR, POPU.GRA, POPU.TRE, THUJ.OCC

This model predicts height from species and ecological classification.
The figure shows examples from the potential curve set.

![](Site-Index-Models_files/figure-html//si-curves-lafleche2013_potential-default.png)

### `si_lundgrendolid1970()`

- Function reference:
  [`si_lundgrendolid1970()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_lundgrendolid1970.md)

#### `lundgrendolid1970_exponential_monomolecular`

- Model ID: `lundgrendolid1970_exponential_monomolecular`
- Description: Two alternative curve forms for several Lake States tree
  species
- Reference: Lundgren and Dolid ([1970](#ref-LundgrenDolid1970))
- Age type: Age (years; type varies by species)
- Coverage: ON
- Species coverage: ABIE.BAL, BETU.PAP, LARI.LAR, PICE.GLA, PICE.MAR,
  PINU.BAN, PINU.RES, PINU.STR, POPU.TRE, QUER.RUB, THUJ.OCC

![](Site-Index-Models_files/figure-html//si-curves-lundgrendolid1970_exponential_monomolecular-default.png)

#### `lundgrendolid1970_monomolecular`

- Model ID: `lundgrendolid1970_monomolecular`
- Description: Two alternative curve forms for several Lake States tree
  species
- Reference: Lundgren and Dolid ([1970](#ref-LundgrenDolid1970))
- Age type: Age (years; type varies by species)
- Coverage: ON
- Species coverage: ABIE.BAL, BETU.PAP, LARI.LAR, PICE.GLA, PICE.MAR,
  PINU.BAN, PINU.RES, PINU.STR, POPU.TRE, QUER.RUB, THUJ.OCC

**Some curve points were omitted after prediction errors:** Negative
height prediction generated in
[`si_lundgrendolid1970()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_lundgrendolid1970.md).
ℹ Check inputs and species-specific parameters.

![](Site-Index-Models_files/figure-html//si-curves-lundgrendolid1970_monomolecular-default.png)

### `si_nigh1997()`

- Function reference:
  [`si_nigh1997()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1997.md)

- Model ID: `nigh1997`

- Description: Sitka spruce in coastal British Columbia

- Reference: Nigh ([1997](#ref-Nigh1997))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: PICE.SIT

![](Site-Index-Models_files/figure-html//si-curves-nigh1997-default.png)

### `si_nigh1998()`

- Function reference:
  [`si_nigh1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1998.md)

- Model ID: `nigh1998`

- Description: Western hemlock in interior British Columbia

- Reference: Nigh ([1998](#ref-Nigh1998))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: TSUG.HET

![](Site-Index-Models_files/figure-html//si-curves-nigh1998-default.png)

### `si_nigh1998_gi()`

- Function reference:
  [`si_nigh1998_gi()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh1998_gi.md)

- Model ID: `nigh1998_gi`

- Description: Estimates site index from annual height growth for
  western hemlock

- Reference: Nigh ([1998](#ref-Nigh1998))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: TSUG.HET

*No height curve graphic is available for this variant.*

### `si_nigh2000()`

- Function reference:
  [`si_nigh2000()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2000.md)

- Model ID: `nigh2000`

- Description: Western redcedar in interior British Columbia

- Reference: Nigh ([2000](#ref-Nigh2000))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: THUJ.PLI

![](Site-Index-Models_files/figure-html//si-curves-nigh2000-default.png)

### `si_nigh2000_gi()`

- Function reference:
  [`si_nigh2000_gi()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2000_gi.md)

- Model ID: `nigh2000_gi`

- Description: Estimates site index from annual height growth for
  western redcedar

- Reference: Nigh ([2000](#ref-Nigh2000))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: THUJ.PLI

*No height curve graphic is available for this variant.*

### `si_nigh2002()`

- Function reference:
  [`si_nigh2002()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2002.md)

- Model ID: `nigh2002`

- Description: Trembling aspen in British Columbia

- Reference: Nigh et al. ([2002](#ref-Nigh2002))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-nigh2002-default.png)

### `si_nigh2004()`

- Function reference:
  [`si_nigh2004()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2004.md)

- Model ID: `nigh2004`

- Description: Young lodgepole pine and interior spruce in British
  Columbia

- Reference: Nigh ([2004](#ref-Nigh2004))

- Age type: Total age (years)

- Coverage: BC

- Species coverage: PICE.ENG, PICE.GLA, PINU.CON

![](Site-Index-Models_files/figure-html//si-curves-nigh2004-default.png)

### `si_nigh2009()`

- Function reference:
  [`si_nigh2009()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2009.md)

- Model ID: `nigh2009`

- Description: Paper birch in British Columbia

- Reference: Nigh et al. ([2009](#ref-Nigh2009))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: BETU.PAP

![](Site-Index-Models_files/figure-html//si-curves-nigh2009-default.png)

### `si_nigh2017()`

- Function reference:
  [`si_nigh2017()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nigh2017.md)

- Model ID: `nigh2017`

- Description: Lodgepole pine in British Columbia

- Reference: Nigh ([2017](#ref-Nigh2017))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: PINU.CON

![](Site-Index-Models_files/figure-html//si-curves-nigh2017-default.png)

### `si_nighcourtin1998()`

- Function reference:
  [`si_nighcourtin1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_nighcourtin1998.md)

#### `nighcourtin1998_si25`

- Model ID: `nighcourtin1998_si25`
- Description: Red alder, with site index expressed at age 25 or 50
- Reference: Nigh and Courtin ([1998](#ref-NighCourtin1998))
- Age type: Breast-height age (years)
- Coverage: BC
- Species coverage: ALNU.RUB

![](Site-Index-Models_files/figure-html//si-curves-nighcourtin1998_si25-default.png)

#### `nighcourtin1998_si50`

- Model ID: `nighcourtin1998_si50`
- Description: Red alder, with site index expressed at age 25 or 50
- Reference: Nigh and Courtin ([1998](#ref-NighCourtin1998))
- Age type: Breast-height age (years)
- Coverage: BC
- Species coverage: ALNU.RUB

![](Site-Index-Models_files/figure-html//si-curves-nighcourtin1998_si50-default.png)

### `si_parresolvissage1998()`

- Function reference:
  [`si_parresolvissage1998()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_parresolvissage1998.md)

- Model ID: `parresolvissage1998`

- Description: Eastern white pine site-index model

- Reference: Parresol and Vissage ([1998](#ref-ParresolVissage1998))

- Age type: Total age (years)

- Coverage: NB, NS, PE, NL, QC, ON

- Species coverage: PINU.STR

**Some curve points were omitted after prediction errors:** `age` must
contain values \>= 10.

![](Site-Index-Models_files/figure-html//si-curves-parresolvissage1998-default.png)

### `si_payandeh1974()`

- Function reference:
  [`si_payandeh1974()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_payandeh1974.md)

- Model ID: `payandeh1974`

- Description: Site-index models for several North American tree species

- Reference: Payandeh ([1974](#ref-Payandeh1974))

- Age type: Total age (years)

- Coverage: Canada (all provinces/territories)

- Species coverage: ABIE.BAL, PICE.GLA, PICE.RUB, PICE.SIT, PINU.CON,
  PINU.MON, PINU.PON, PSEU.MEN, TSUG.HET

![](Site-Index-Models_files/figure-html//si-curves-payandeh1974-default.png)

### `si_pregent2010()`

- Function reference:
  [`si_pregent2010()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_pregent2010.md)

- Model ID: `pregent2010`

- Description: White spruce plantations in Quebec

- Reference: Pregent et al. ([2010](#ref-Pregent2010))

- Age type: Total age (years since planting)

- Coverage: QC

- Species coverage: PICE.GLA

The figure uses a reference age of 50 years (`base_age = 50`); the
function’s default is 25 years since planting.

![](Site-Index-Models_files/figure-html//si-curves-pregent2010-default.png)

### `si_pregent2016()`

- Function reference:
  [`si_pregent2016()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_pregent2016.md)

- Model ID: `pregent2016`

- Description: Norway spruce plantations in Quebec

- Reference: Pregent and Auger ([2016](#ref-Pregent2016))

- Age type: Total age (years since planting)

- Coverage: QC

- Species coverage: PICE.ABI

The figure uses a reference age of 50 years (`base_age = 50`); the
function’s default is 25 years since planting.

![](Site-Index-Models_files/figure-html//si-curves-pregent2016-default.png)

### `si_scottvoorhis1986()`

- Function reference:
  [`si_scottvoorhis1986()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_scottvoorhis1986.md)

#### `scottvoorhis1986_bh_age`

- Model ID: `scottvoorhis1986_bh_age`
- Description: Site-index models accepting total or breast-height age
- Reference: Scott and Voorhis ([1986](#ref-ScottVoorhis1986))
- Age type: Total age (years)
- Coverage: NB, NS, PE, NL, QC, ON
- Species coverage: ABIE.BAL, ACER.SAH, BETU.ALL, BETU.PAP, FRAX.AME,
  LIRI.TUL, PICE.GLA, PICE.MAR, PICE.RUB, PINU.BAN, PINU.RES, PINU.STR,
  POPU.GRA, QUER.ALB, THUJ.OCC

![](Site-Index-Models_files/figure-html//si-curves-scottvoorhis1986_bh_age-default.png)

#### `scottvoorhis1986_total_age`

- Model ID: `scottvoorhis1986_total_age`
- Description: Site-index models accepting total or breast-height age
- Reference: Scott and Voorhis ([1986](#ref-ScottVoorhis1986))
- Age type: Breast-height age (years)
- Coverage: NB, NS, PE, NL, QC, ON
- Species coverage: ABIE.BAL, ACER.SAH, BETU.ALL, BETU.PAP, FRAX.AME,
  LIRI.TUL, PICE.GLA, PICE.MAR, PICE.RUB, PINU.BAN, PINU.RES, PINU.STR,
  POPU.GRA, QUER.ALB, THUJ.OCC

![](Site-Index-Models_files/figure-html//si-curves-scottvoorhis1986_total_age-default.png)

### `si_sharma2015()`

- Function reference:
  [`si_sharma2015()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2015.md)

#### `sharma2015`

- Model ID: `sharma2015`
- Description: Jack pine and black spruce plantations
- Reference: Sharma et al. ([2015](#ref-SharmaEtAl2015))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.MAR, PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-sharma2015-default.png)

#### `sharma2015_si25`

- Model ID: `sharma2015_si25`
- Description: Jack pine and black spruce plantations
- Reference: Sharma et al. ([2015](#ref-SharmaEtAl2015))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.MAR, PINU.BAN

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharma2015_si25-default.png)

#### `sharma2015_si25_above_bh`

- Model ID: `sharma2015_si25_above_bh`
- Description: Jack pine and black spruce plantations
- Reference: Sharma et al. ([2015](#ref-SharmaEtAl2015))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.MAR, PINU.BAN

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharma2015_si25_above_bh-default.png)

### `si_sharma2021()`

- Function reference:
  [`si_sharma2021()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2021.md)

- Model ID: `sharma2021`

- Description: Jack pine and black spruce in mixed stands

- Reference: Sharma ([2021](#ref-Sharma2021SI))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PICE.MAR, PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-sharma2021-default.png)

### `si_sharma2022()`

- Function reference:
  [`si_sharma2022()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharma2022.md)

- Model ID: `sharma2022`

- Description: Black spruce and trembling aspen in mixed stands

- Reference: Sharma ([2022](#ref-Sharma2022))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PICE.MAR, POPU.TRE

![](Site-Index-Models_files/figure-html//si-curves-sharma2022-default.png)

### `si_sharmaparton2018a()`

- Function reference:
  [`si_sharmaparton2018a()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2018a.md)

#### `sharmaparton2018a`

- Model ID: `sharmaparton2018a`
- Description: White spruce plantations
- Reference: Sharma and Parton ([2018a](#ref-SharmaParton2018a))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.GLA

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018a-default.png)

#### `sharmaparton2018a_si25`

- Model ID: `sharmaparton2018a_si25`
- Description: White spruce plantations
- Reference: Sharma and Parton ([2018a](#ref-SharmaParton2018a))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.GLA

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018a_si25-default.png)

#### `sharmaparton2018a_si25_above_bh`

- Model ID: `sharmaparton2018a_si25_above_bh`
- Description: White spruce plantations
- Reference: Sharma and Parton ([2018a](#ref-SharmaParton2018a))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PICE.GLA

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018a_si25_above_bh-default.png)

### `si_sharmaparton2018b()`

- Function reference:
  [`si_sharmaparton2018b()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2018b.md)

#### `sharmaparton2018b`

- Model ID: `sharmaparton2018b`
- Description: Red pine plantations
- Reference: Sharma and Parton ([2018b](#ref-SharmaParton2018b))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.RES

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018b-default.png)

#### `sharmaparton2018b_si25`

- Model ID: `sharmaparton2018b_si25`
- Description: Red pine plantations
- Reference: Sharma and Parton ([2018b](#ref-SharmaParton2018b))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.RES

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018b_si25-default.png)

#### `sharmaparton2018b_si25_above_bh`

- Model ID: `sharmaparton2018b_si25_above_bh`
- Description: Red pine plantations
- Reference: Sharma and Parton ([2018b](#ref-SharmaParton2018b))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.RES

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2018b_si25_above_bh-default.png)

### `si_sharmaparton2019()`

- Function reference:
  [`si_sharmaparton2019()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmaparton2019.md)

#### `sharmaparton2019`

- Model ID: `sharmaparton2019`
- Description: White pine plantations
- Reference: Sharma and Parton ([2019](#ref-SharmaParton2019))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.STR

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2019-default.png)

#### `sharmaparton2019_si25`

- Model ID: `sharmaparton2019_si25`
- Description: White pine plantations
- Reference: Sharma and Parton ([2019](#ref-SharmaParton2019))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.STR

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2019_si25-default.png)

#### `sharmaparton2019_si25_above_bh`

- Model ID: `sharmaparton2019_si25_above_bh`
- Description: White pine plantations
- Reference: Sharma and Parton ([2019](#ref-SharmaParton2019))
- Age type: Breast-height age (years)
- Coverage: ON
- Species coverage: PINU.STR

The curves use SI25 measured above breast height at breast-height age
25.

![](Site-Index-Models_files/figure-html//si-curves-sharmaparton2019_si25_above_bh-default.png)

### `si_sharmareid2018()`

- Function reference:
  [`si_sharmareid2018()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_sharmareid2018.md)

- Model ID: `sharmareid2018`

- Description: Jack pine and black spruce in natural stands

- Reference: Sharma and Reid ([2018](#ref-SharmaReid2018))

- Age type: Breast-height age (years)

- Coverage: ON

- Species coverage: PICE.MAR, PINU.BAN

![](Site-Index-Models_files/figure-html//si-curves-sharmareid2018-default.png)

### `si_thrower1994()`

- Function reference:
  [`si_thrower1994()`](https://ptompalski.github.io/CanadaForestAllometry/reference/si_thrower1994.md)

- Model ID: `thrower1994`

- Description: Site-index models for interior British Columbia species

- Reference: Thrower et al. ([1994](#ref-Thrower1994))

- Age type: Breast-height age (years)

- Coverage: BC

- Species coverage: ABIE.LAS, BETU.PAP, LARI.OCC, PICE.GLA, PINU.CON,
  PINU.MON, PINU.PON, POPU.TRE, PSEU.MEN, THUJ.PLI, TSUG.HET

![](Site-Index-Models_files/figure-html//si-curves-thrower1994-default.png)

## References

Alemdag, I.S., 1991. National site-index and height-growth curves for
white spruce growing in natural stands in Canada. Canadian Journal of
Forest Research 21, 1466–1474. <https://doi.org/10.1139/x91-206>

Auger, I., Ward, C., 2021. Tables de rendement pour les plantations
d’epinette noire et les plantations de pin gris au quebec (No. SSS-06),
Avis technique. Gouvernement du Quebec, Quebec.

Batho, A., García, O., 2014. A site index model for lodgepole pine in
British Columbia. Forest Science 60, 982–987.
<https://doi.org/10.5849/forsci.13-509>

Brisco, D., Klinka, K., Nigh, G., 2002. Height growth models for western
larch in British Columbia. Western Journal of Applied Forestry 17,
66–74. <https://doi.org/10.1093/wjaf/17.2.66>

Buckmann, R.E., Bishaw, B., Hanson, T.J., Benford, F.A., 2006. Growth
and yield of red pine in the lake states (No. NC-271), General technical
report. U.S. Department of Agriculture, Forest Service.

Carmean, W.H., 1996. Site-quality evaluation, site-quality maintenance,
and site-specific management for forest land in northwest ontario (No.
TR-105), NWST technical report. Ontario Ministry of Natural Resources,
Northwest Science; Technology, Thunder Bay, Ontario.

Carmean, W.H., Hahn, J.T., 1981. Revised Site Index Curves for Balsam
Fir and White Spruce in the Lake States. Research Note NC-269. St. Paul,
MN: U.S. Dept. of Agriculture, Forest Service, North Central Forest
Experiment Station 269. <https://doi.org/10.2737/NC-RN-269>

Carmean, W.H., Hahn, J.T., Jacobs, R.D., 1989. Site index curves for
forest tree species in the eastern united states (No. NC-128), General
technical report. U.S. Department of Agriculture, Forest Service, North
Central Forest Experiment Station.

Carmean, W.H., Hazenberg, G., Deschamps, K.C., 2006. Polymorphic site
index curves for black spruce and trembling aspen in northwest Ontario.
The Forestry Chronicle 82, 231–242. <https://doi.org/10.5558/tfc82231-2>

Carmean, W.H., Niznowski, G.P., Hazenberg, G., 2001. Polymorphic site
index curves for jack pine in northern Ontario. The Forestry Chronicle
77, 141–150. <https://doi.org/10.5558/tfc77141-1>

Chen, H.Y.H., Klinka, K., 2000. Height growth models for high-elevation
subalpine fir, engelmann spruce, and lodgepole pine in british columbia.
Western Journal of Applied Forestry 15, 62–69.

Cieszewski, C.J., Bella, I.E., 1991. Polymorphic height and site index
curves for the major tree species in alberta (No. 51), Forest management
note. Forestry Canada, Northwest Region, Northern Forestry Centre,
Edmonton, Alberta.

Cieszewski, C.J., Bella, I.E., Yeung, D.P., 1993. Preliminary site-index
height growth curves for eleven timber species in Saskatchewan (Draft
unpublished project report). Natural Resources Canada, Canadian Forest
Service, Prince Albert, Saskatchewan.

Goelz, J.C.G., Burk, T.E., 1992. Development of a well-behaved site
index equation: Jack pine in north central Ontario. Canadian Journal of
Forest Research 22, 776–784. <https://doi.org/10.1139/x92-105>

Goudie, J.W., 1984. Height growth and site index curves for lodgepole
pine and white spruce and interim managed stand yield tables for
lodgepole pine in British Columbia (Final Report FY-1983-84). Research
Branch, British Columbia Ministry of Forests, Victoria, B.C.

Hu, Z., García, O., 2010. A height-growth and site-index model for
interior spruce in the Sub-Boreal Spruce biogeoclimatic zone of British
Columbia. Canadian Journal of Forest Research 40, 1175–1183.
<https://doi.org/10.1139/X10-076>

Huang, S., Meng, S.X., Yang, Y., 2009. A growth and yield projection
system (GYPSY) for natural and post-harvest stands in Alberta (No. Tech.
Rep. Pub. No. T/216). Forest Management Branch, Alberta Sustainable
Resource Development, Edmonton, Alberta.

Huang, S., Stadt, K., Hossain, K., Odell, R., 2026. [Improved height
growth models for major Alberta tree species with and without climate
variables](https://open.alberta.ca/publications/improved-height-growth-models-for-major-alberta-tree-species)
(No. T/2026-RIBS01). Alberta Ministry of Forestry; Parks, Government of
Alberta, Edmonton, Alberta.

Huang, S., Titus, S.J., Lakusta, T.W., 1994. Ecologically based site
index curves and tables for major Alberta tree species. Tech. Report No.
T307.

Ker, M.F., Bowling, C., 1991. Polymorphic site index equations for four
New Brunswick softwood species. Canadian Journal of Forest Research 21,
728–732. <https://doi.org/10.1139/x91-103>

Lafleche, V., Bernier, S., Saucier, J.-P., Gagne, C., 2013. Indices de
qualite de station des principales essences commerciales en fonction des
types ecologiques du quebec meridional. Ministere des Ressources
naturelles, Direction des inventaires forestiers, Quebec.

Lundgren, A.L., Dolid, W.A., 1970. Biological growth functions describe
published site index curves for Lake States timber species. Research
Paper NC-36. St. Paul, MN: U.S. Dept. of Agriculture, Forest Service,
North Central Forest Experiment Station 36.

Nigh, G.D., 2017. [Development of a lodgepole pine site index model with
the grounded-Generalized Algebraic Difference Approach
(g-GADA)](https://www.for.gov.bc.ca/hfd/pubs/Docs/Rr/Rr31.htm) (Research
Report No. 31). Province of British Columbia, Victoria, B.C.

Nigh, G.D., 2004. [Juvenile height models for lodgepole pine and
interior spruce: Validation of existing models and development of new
models](https://www.for.gov.bc.ca/hfd/pubs/Docs/Rr/Rr25.htm) (Research
Report No. 25). Province of British Columbia, Victoria, B.C.

Nigh, G.D., 2000. Western redcedar site index models for the interior of
British Columbia (No. Rep. 18). BC Ministry of Forests, Research Branch,
Victoria, B.C.

Nigh, G.D., 1998. A system for estimating height and site index of
western hemlock in the interior of British Columbia. The Forestry
Chronicle 74, 588–596.

Nigh, G.D., 1997. A Sitka spruce height-age model with improved
extrapolation properties. The Forestry Chronicle 73, 363–369.

Nigh, G.D., Courtin, P.J., 1998. Height models for Red Alder (Alnus
rubra Bong.) in British Columbia. New Forests 16, 59–70.
<https://doi.org/10.1023/A:1006561502635>

Nigh, G.D., Krestov, P.V., Klinka, K., 2002. Trembling aspen height-age
models for British Columbia. Northwest Science 76, 202–212.

Nigh, G.D., Thomas, K.D., Yearsley, K., Wang, J., 2009. Site-dependent
height-age models for paper birch in British Columbia. Northwest Science
83, 253–261. <https://doi.org/10.3955/046.083.0308>

Parresol, B.R., Vissage, J.S., 1998. White pine site index for the
southern forest survey (No. Research Paper SRS-10). U.S. Department of
Agriculture, Forest Service, Southern Research Station, Asheville, NC.

Payandeh, B., 1974. Nonlinear site index equations for several major
Canadian timber species. The Forestry Chronicle 50, 194–196.
<https://doi.org/10.5558/tfc50194-5>

Pregent, G., Auger, I., 2016. Tarif de cubage, tables de rendement et
modeles de croissance pour les plantations d’epinette de norvege au
quebec (No. 176), Memoire de recherche forestiere. Ministere des Forets,
de la Faune et des Parcs, Direction de la recherche forestiere, Quebec.

Pregent, G., Picher, G., Auger, I., 2010. Tarif de cubage, tables de
rendement et modeles de croissance pour les plantations d’epinette
blanche au quebec (No. 160), Memoire de recherche forestiere. Ministere
des Ressources naturelles et de la Faune, Direction de la recherche
forestiere, Quebec.

Scott, C.T., Voorhis, N.G., 1986. Northeastern Forest Survey Site Index
Equations and Site Productivity Classes. Northern Journal of Applied
Forestry 3, 144–148. <https://doi.org/10.1093/njaf/3.4.144>

Sharma, M., 2022. Climate effects on black spruce and trembling aspen
productivity in natural origin mixed stands. Forests 13, 430.
<https://doi.org/10.3390/f13030430>

Sharma, M., 2021. Climate effects on jack pine and black spruce
productivity in natural origin mixed stands and site index conversion
equations. Trees, Forests and People 5, 100089.
<https://doi.org/10.1016/j.tfp.2021.100089>

Sharma, M., Parton, J., 2019. Modelling the effects of climate on site
productivity of white pine plantations. Canadian Journal of Forest
Research 49, 1289–1297. <https://doi.org/10.1139/cjfr-2019-0165>

Sharma, M., Parton, J., 2018a. Analyzing and modelling effects of
climate on site productivity of white spruce plantations. The Forestry
Chronicle 94, 173–182.

Sharma, M., Parton, J., 2018b. Climatic effects on site productivity of
red pine plantations. Forest Science 64, 544–554.

Sharma, M., Reid, D.E.B., 2018. Stand height/site index equations for
jack pine and black spruce trees grown in natural stands. Forest Science
64, 33–40. <https://doi.org/10.5849/FS-2016-133>

Sharma, M., Subedi, N., Ter-Mikaelian, M., Parton, J., 2015. Modeling
climatic effects on stand height/site index of plantation-grown jack
pine and black spruce trees. Forest Science 61, 25–34.
<https://doi.org/10.5849/forsci.13-190>

Thrower, J.S., Nussbaum, A.F., Di Lucca, C.M., 1994. Site index curves
and tables for british columbia: Interior species (No. Field Guide
Insert 6), Land management handbook. B.C. Ministry of Forests.
