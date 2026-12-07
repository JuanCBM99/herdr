# R Workflow & Worked Example

This guide covers the standard R workflow for `herdr`: initializing a
project, organizing input tables, running individual modules or a full
impact assessment, and scaling to multi-region or automatic herd-cycle
scenarios.

## 1. Project Setup

Create a working directory with editable CSV templates and bundled
reference examples:

``` r

library(herdr)
herdr_init()
```

[`herdr_init()`](https://juancbm99.github.io/herdr/reference/herdr_init.md)
creates two directories:

- `user_data/`: active project files — 7 scenario CSVs you edit
  (`livestock_census.csv`, `livestock_weights.csv`,
  `ruminant_definitions.csv`, `monogastric_definitions.csv`,
  `diet_profiles.csv`, `diet_ingredients.csv`, `manure_management.csv`)
  and 4 reference libraries (`feed_characteristics.csv`, `mapping.csv`,
  `ipcc_coefficients.csv`, `ipcc_mm.csv`).
- `Examples/`: five ready-to-run templates (`Blank_IPCC_2019`,
  `Level1_Spain_Dairy_Cattle_2015`, `Level2_Spain_Dairy_Cattle_2015`,
  `Monogastric_Example`, `Video_Example`).

When `saveoutput = TRUE` (the default), results are written to
`output/`.

## 2. Cohort Keys & Taxonomy

All scenario tables join by exact lowercase string matching on four
keys:

- **`farm_id`** (required): farm or holding identifier (e.g., `farm_1`).
- **`animal_tag`** (required): cohort identifier (e.g.,
  `mature_dairy_cattle`, `fattening_pigs`).
- **`region`** (optional): country or macro-region (e.g., `spain`).
- **`subregion`** (optional): administrative or management sub-unit
  (e.g., `north`).

Cohorts belonging to the same physical enterprise share
`(farm_id, region, subregion)` so that breeding/rearing overheads are
integrated into commercial outputs in `results$intensities`. The row
order in `livestock_census.csv` controls display order in tables and
plots.

`ruminant_definitions.csv` and `monogastric_definitions.csv` enforce
strict values:

| File | `animal_type` | `animal_subtype` | `production_role` |
|:---|:---|:---|:---|
| `ruminant_definitions.csv` | `cattle`, `sheep`, `goat` | `dairy`, `meat` | `mature`, `replacement`, `growing`, `slaughter` |
| `monogastric_definitions.csv` | `swine` | `meat` | `mature`, `replacement`, `growing`, `slaughter` |
| `monogastric_definitions.csv` | `poultry` | `meat`, `layer` | `mature`, `replacement`, `growing`, `slaughter` |

See the [Data
Dictionary](https://juancbm99.github.io/herdr/articles/Technical_reference.md)
for the full column-by-column schema.

## 3. Worked Example (Offline Modular Execution)

The bundled `Level1_Spain_Dairy_Cattle_2015` dataset models national
mature dairy cattle in Spain (2015). First, inspect how the scenario
CSVs are structured:

``` r

library(herdr)

ex_dir <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")

# Census table (cohort keys and Annual Average Population)
read.csv(file.path(ex_dir, "livestock_census.csv"))
#>   farm_id          animal_tag region subregion population
#> 1  farm_1 mature_dairy_cattle  spain        NA     848686

# Active diet ingredients (non-zero shares within each ingredient_type)
diets <- read.csv(file.path(ex_dir, "diet_ingredients.csv"))
head(diets[diets$ingredient_share > 0, ], 5)
#>             diet_tag ingredient_type             ingredient ingredient_share
#> 1  diet_dairy_mature     concentrate                   corn            44.85
#> 6  diet_dairy_mature     concentrate     soybean_meal_44_cp            17.12
#> 9  diet_dairy_mature     concentrate rapeseed_meal_00_33_cp            28.71
#> 17 diet_dairy_mature     concentrate     sodium_bicarbonate             2.26
#> 18 diet_dairy_mature     concentrate      calcium_carbonate             2.11
#>    country_of_origin custom_yield_kg_ha
#> 1              Spain                 NA
#> 6                                    NA
#> 9                                    NA
#> 17                                   NA
#> 18                                   NA
```

All core physiological, direct emission, upstream feed, and production
modules run offline directly from the bundled data:

``` r

# 1. Dry matter intake (kg DM / head / day)
dmi <- calculate_DMI(saveoutput = FALSE, data_dir = ex_dir)
data.frame(
  animal_tag = dmi$animal_tag,
  GE_MJday   = round(dmi$GE_MJday, 1),
  DMI_kgday  = round(dmi$DMI_kgday, 2),
  DMI_bw_pct = round(dmi$DMI_bw_pct, 2)
)
#>            animal_tag GE_MJday DMI_kgday DMI_bw_pct
#> 1 mature_dairy_cattle    331.5     18.72       2.77

# 2. Direct enteric CH4 and manure CH4 (Gg CH4 / yr)
enteric <- calculate_emissions_enteric(saveoutput = FALSE, data_dir = ex_dir)
manure <- calculate_CH4_manure(saveoutput = FALSE, data_dir = ex_dir)

data.frame(
  animal_tag     = enteric$animal_tag,
  CH4_enteric_Gg = round(enteric$total_CH4_enteric_Ggyear, 2),
  CH4_manure_Gg  = round(sum(manure$total_CH4_mm_kgyear) / 1e6, 2)
)
#>            animal_tag CH4_enteric_Gg CH4_manure_Gg
#> 1 mature_dairy_cattle         110.72         35.12

# 3. Upstream feed carbon (Gg CO2e / yr) and AWARE water deprivation (Mm3 depriv. / yr)
feed <- calculate_feed_emissions(saveoutput = FALSE, data_dir = ex_dir, DMI_df = dmi)
data.frame(
  animal_tag         = feed$animal_tag,
  feed_CO2e_total_Gg = round(feed$feed_CO2e_total_kg_year / 1e6, 1),
  feed_CO2e_luc_Gg   = round(feed$feed_CO2e_luc_kg_year / 1e6, 1),
  feed_water_Mm3     = round(feed$feed_water_m3_year / 1e6, 1)
)
#>            animal_tag feed_CO2e_total_Gg feed_CO2e_luc_Gg feed_water_Mm3
#> 1 mature_dairy_cattle             2556.5            737.9         1216.7

# 4. Physical production and edible protein outputs (kt / yr)
prod <- calculate_production(saveoutput = FALSE, data_dir = ex_dir)
data.frame(
  animal_tag       = prod$animal_tag,
  milk_FPCM_kt     = round(prod$milk_FPCM_kg / 1e6, 1),
  meat_carcass_kt  = round(prod$meat_carcass_weight_kg / 1e6, 1),
  total_protein_kt = round(prod$total_protein_kg / 1e6, 1),
  total_HDP_kt     = round(prod$total_HDP_kg / 1e6, 1)
)
#>            animal_tag milk_FPCM_kt meat_carcass_kt total_protein_kt
#> 1 mature_dairy_cattle       7350.5            83.5            269.1
#>   total_HDP_kt
#> 1        311.1
```

Multi-cohort outputs can also be visualized offline with
[`plot_herdr_results()`](https://juancbm99.github.io/herdr/reference/plot_herdr_results.md).
Here is the upstream feed carbon footprint (fossil vs. land-use change)
across all 10 swine and poultry cohorts in the bundled
`Monogastric_Example`:

``` r

mono_dir <- system.file("Examples/Monogastric_Example", package = "herdr")
mono_feed <- calculate_feed_emissions(saveoutput = FALSE, data_dir = mono_dir)

plot_herdr_results(
  df              = mono_feed,
  group_cols      = "animal_tag",
  func_name       = "calculate_feed_emissions",
  impact_category = "ghg"
)
```

![](Workflow_files/figure-html/worked-plot-1.png)

## 4. Full Integrated Assessment & Plotting

[`generate_impact_assessment()`](https://juancbm99.github.io/herdr/reference/generate_impact_assessment.md)
orchestrates the entire pipeline — population, energy, enteric CH4,
manure CH4 and N2O, feed LCA and water, FAOSTAT land use, production,
biophysical co-product allocation (IDF 2022), DIAAS protein efficiency
(`EPCR_DIAAS`, `PQR`), and Land Use Ratio (`LUR`):

``` r

results <- generate_impact_assessment(
  farm_country = "Spain",
  year         = 2024,
  gwp_report   = "AR5",
  data_dir     = "user_data"
)

# Table 1: Cohort-level emissions, land, water, and per-head footprints
results$totals

# Table 2: Enterprise product, protein, DIAAS, and LUR intensities
results$intensities
```

> **Background datasets:** The first time
> [`calculate_land_use()`](https://juancbm99.github.io/herdr/reference/calculate_land_use.md)
> or
> [`generate_impact_assessment()`](https://juancbm99.github.io/herdr/reference/generate_impact_assessment.md)
> runs, `herdr` downloads and caches `fao_crops.parquet` (~24 MB) and,
> when any `country_of_origin` is `NA`, `fao_trade_matrix.parquet` (~187
> MB). Both files are stored once in
> [`herdr_cache_dir()`](https://juancbm99.github.io/herdr/reference/herdr_cache_dir.md)
> and reused automatically.

Results can be plotted directly with
[`plot_herdr_results()`](https://juancbm99.github.io/herdr/reference/plot_herdr_results.md):

``` r

# GHG footprint per kg edible protein (Scope 1 + feed fossil + feed LUC)
plot_herdr_results(results, impact_category = "ghg", functional_unit = "protein")

# Agroecological land use (cropland vs. convertible / unconvertible grassland)
plot_herdr_results(results, impact_category = "land", functional_unit = "total")

# Water deprivation (AWARE) per kg commercial product
plot_herdr_results(results, impact_category = "water", functional_unit = "milk")

# Protein efficiency (FCR, EPCR_DIAAS, PQR) and Land Use Ratio (LUR)
plot_herdr_results(results, impact_category = "fcr")

# Three-panel overview (GHG, land, water)
plot_herdr_results(results, impact_category = "overview")
```

## 5. Scaling Up: Regions, Multi-Cohort Herds & Automatic Cycles

- **Multi-region or multi-farm comparisons** (see
  `Examples/Level2_Spain_Dairy_Cattle_2015`): add rows with distinct
  `farm_id`, `region`, or `subregion` values across all input tables.
  Cohorts with different diets or climates use distinct `diet_tag`
  values and climate parameters, and can be aggregated with
  `group_cols = c("region", "subregion")` in
  [`plot_herdr_results()`](https://juancbm99.github.io/herdr/reference/plot_herdr_results.md).
- **Automatic herd demography** (`automatic_cycle = TRUE`): declare only
  mature breeding stock in `livestock_census.csv`; `herdr` derives
  replacements, growing phases (such as `beef_calves_*` and
  `beef_fattening_*`), and standing slaughter places using IPCC Average
  Annual Population (AAP). See [Herd Demography &
  Manure](https://juancbm99.github.io/herdr/articles/Herd_Demography.md).
- **Custom GWP values:** choose `"SAR"`, `"AR4"`, `"AR5"`, or `"AR6"`,
  or pass a custom named vector via
  `gwp_report = c(CH4 = 27, N2O = 273)`.
- **Filtering subsets:** pass `farm_id`, `region`, `subregion`, `animal`
  (`animal_type`), or `type` (`animal_subtype`) vectors to
  [`generate_impact_assessment()`](https://juancbm99.github.io/herdr/reference/generate_impact_assessment.md)
  to evaluate specific strata without editing the CSV files.
- **Feed LCA, land competition & equations:** see [Feed Footprint, Land
  Use & Custom
  Ingredients](https://juancbm99.github.io/herdr/articles/Feed_and_Land_Use.md)
  and [Methodology (Theoretical
  Basis)](https://juancbm99.github.io/herdr/articles/Theoretical_basis.md).
