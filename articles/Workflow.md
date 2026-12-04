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

## 3. Worked Example (Modular Execution)

The bundled `Level1_Spain_Dairy_Cattle_2015` dataset models national
mature dairy cattle in Spain (2015). All core physiological, direct
emission, upstream feed, and production modules run offline directly
from the package data:

``` r

library(herdr)

ex_dir <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")

# 1. Dry matter intake (kg DM / head / day)
dmi <- calculate_DMI(saveoutput = FALSE, data_dir = ex_dir)
dmi[, c("animal_tag", "GE_MJday", "DMI_kgday", "DMI_bw_pct")]
#> # A tibble: 1 × 4
#>   animal_tag          GE_MJday DMI_kgday DMI_bw_pct
#>   <chr>                  <dbl>     <dbl>      <dbl>
#> 1 mature_dairy_cattle     331.      18.7       2.77

# 2. Direct enteric CH4 and manure CH4
enteric <- calculate_emissions_enteric(saveoutput = FALSE, data_dir = ex_dir)
manure  <- calculate_CH4_manure(saveoutput = FALSE, data_dir = ex_dir)

data.frame(
  animal_tag       = enteric$animal_tag,
  CH4_enteric_Gg   = round(enteric$total_CH4_enteric_Ggyear, 2),
  CH4_manure_Gg    = round(sum(manure$total_CH4_mm_kgyear) / 1e6, 2)
)
#>            animal_tag CH4_enteric_Gg CH4_manure_Gg
#> 1 mature_dairy_cattle         110.72         35.12

# 3. Upstream feed carbon and AWARE water footprints
feed <- calculate_feed_emissions(saveoutput = FALSE, data_dir = ex_dir, DMI_df = dmi)
feed[, c("animal_tag", "feed_CO2e_total_kg_year", "feed_CO2e_luc_kg_year", "feed_water_m3_year")]
#> # A tibble: 1 × 4
#>   animal_tag     feed_CO2e_total_kg_y…¹ feed_CO2e_luc_kg_year feed_water_m3_year
#>   <chr>                           <dbl>                 <dbl>              <dbl>
#> 1 mature_dairy_…            2556450478.            737886180.        1216697707.
#> # ℹ abbreviated name: ¹​feed_CO2e_total_kg_year

# 4. Physical production and edible protein outputs
prod <- calculate_production(saveoutput = FALSE, data_dir = ex_dir)
prod[, c("animal_tag", "milk_FPCM_kg", "meat_carcass_weight_kg", "total_protein_kg", "total_HDP_kg")]
#> # A tibble: 1 × 5
#>   animal_tag   milk_FPCM_kg meat_carcass_weight_kg total_protein_kg total_HDP_kg
#>   <chr>               <dbl>                  <dbl>            <dbl>        <dbl>
#> 1 mature_dair…  7350477303.              83523433.       269131739.   311050085.
```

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
