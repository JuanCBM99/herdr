# Data Dictionary: Input Files, Outputs & Reference Databases

`herdr` uses two groups of files: editable scenario CSVs in `user_data/`
and read-only reference libraries bundled in `inst/extdata/` or cached
automatically from GitHub Releases.

All scenario tables join by exact lowercase string matching across four
cohort keys: `farm_id` (required), `animal_tag` (required), `region`
(optional), and `subregion` (optional). The row order in
`livestock_census.csv` controls the display order in output tables and
charts.

## I. User Input Tables (`user_data/`)

### 1. `livestock_census.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `farm_id` | character | — | Yes | Farm or holding identifier (e.g., `farm_1`). |
| `animal_tag` | character | — | Yes | Cohort identifier (e.g., `mature_dairy_cattle`, `fattening_pigs`). |
| `region` | character | — | No | Broad geographic stratum or country (e.g., `spain`). |
| `subregion` | character | — | No | Administrative or management sub-unit (e.g., `north`). |
| `population` | numeric | head | Yes | Annual Average Population (AAP) of live animals. |

### 2. `livestock_weights.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `farm_id`, `animal_tag`, `region`, `subregion` | character | — | Yes | Cohort keys matching `livestock_census.csv`. |
| `adult_weight_kg` | numeric | kg | Ruminants / Poultry | Mature live body weight (optional for swine). |
| `productive_period_days` | numeric | days | Yes | Inter-parturition interval for breeding females (ewes, does, sows), flock laying cycle for hens, or phase duration (days on feed) for growing/fattening/replacement cohorts. |
| `initial_weight_kg` | numeric | kg | Yes | Live weight at the start of the phase. |
| `final_weight_kg` | numeric | kg | Yes | Live weight at the end of the phase. |
| `sows_gestation_days` | numeric | days | Swine sows | Gestation duration (typical `115`; `0` if blank). |
| `sows_lactation_days` | numeric | days | Swine sows | Lactation duration (typical `21`–`28`; `0` if blank). |
| `piglet_birth_weight_kg` | numeric | kg | Swine sows | Mean newborn piglet weight (typical `1.4`; `0` if blank). |
| `piglet_weaning_weight_kg` | numeric | kg | Swine sows | Mean weaned piglet weight (typical `5.9`–`6.5`; `0` if blank). |
| `sow_reserve_gain_kg` | numeric | kg | Swine sows | Maternal reserve gain during gestation (typical `5`–`15`; `0` if blank). |

### 3. `ruminant_definitions.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `farm_id`, `animal_tag`, `region`, `subregion` | character | — | Yes | Cohort keys matching `livestock_census.csv`. |
| `animal_type` | character | — | Yes | Strict: `cattle`, `sheep`, or `goat`. |
| `animal_subtype` | character | — | Yes | Strict: `dairy` or `meat`. |
| `production_role` | character | — | Yes | Strict: `mature`, `replacement`, `growing`, or `slaughter`. |
| `diet_tag` | character | — | Yes | Diet identifier matching `diet_profiles.csv`. |
| `cfi` | character | — | Yes | Maintenance coefficient descriptor (`ipcc_coefficients.csv`). |
| `ca` | character | — | Yes | Activity coefficient descriptor (`ipcc_coefficients.csv`). |
| `c` | character | — | Cattle | Cattle growth coefficient (`females`, `castrates`, `bulls`). |
| `a`, `b` | character | — | Sheep / Goat | Growth constants matching `ipcc_coefficients.csv`. |
| `milk_yield_kg_year` | numeric | kg/head/yr | Dairy | Annual fresh milk yield. |
| `fat_content_pct` | numeric | % | Dairy | Milk fat percentage. |
| `protein_content_pct` | numeric | % | Dairy | Milk crude protein percentage (if blank/`0`, IPCC fat regression for cattle; GLEAM defaults 5.8% sheep / 3.4% goat). |
| `wool_yield_kg_year` | numeric | kg/head/yr | Sheep | Annual greasy wool yield. |
| `work_hours` | numeric | h/day | Working | Daily work hours (default `0`). |
| `pr_sheep_goat` | numeric | offspring/birth | Sheep / Goat | Prolificacy per parturition. |
| `c_pregnancy_cattle` | character | — | Cattle | Pregnancy descriptor (`ipcc_coefficients.csv`). |
| `pregnancy_rate` | numeric | 0–1 | Cattle | Annual calving/pregnancy rate. |
| `replacement_rate` | numeric | 0–1 | Breeding | Annual culling/replacement rate (demographic closure and cull meat). |

### 4. `monogastric_definitions.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `farm_id`, `animal_tag`, `region`, `subregion` | character | — | Yes | Cohort keys matching `livestock_census.csv`. |
| `animal_type` | character | — | Yes | Strict: `swine` or `poultry`. |
| `animal_subtype` | character | — | Yes | Strict: `meat` for swine; `meat` or `layer` for poultry. |
| `production_role` | character | — | Yes | Strict: `mature`, `replacement`, `growing`, or `slaughter`. |
| `diet_tag` | character | — | Yes | Diet identifier matching `diet_profiles.csv`. |
| `cfi_maintenance` | numeric | kcal/kg^alpha | Yes | Daily metabolizable energy maintenance requirement. |
| `frac_fat_pct` | numeric | 0–1 | Monogastric | Decimal fraction of weight gain deposited as fat (e.g., `0.266`, not `26.6`). |
| `frac_protein_pct` | numeric | 0–1 | Monogastric | Decimal fraction of weight gain deposited as protein (e.g., `0.159`, not `15.9`). |
| `eggs_per_year` | numeric | eggs/hen/yr | Poultry | Annual egg output per hen. |
| `egg_weight_g` | numeric | g/egg | Poultry | Mean fresh egg weight. |
| `fertility_rate` | numeric | 0–1 | Breeders | Hatching/fertility rate in breeder flocks. |
| `alpha` | numeric | — | Swine | Metabolic body weight exponent (`0.60` growing, `0.75` adults; fixed `0.75` poultry). |
| `piglets_born` | numeric | piglets/litter | Swine sows | Total piglets born per litter. |
| `piglets_suckling` | numeric | piglets/litter | Swine sows | Weaned piglets per litter. |
| `replacement_rate` | numeric | 0–1.5 | Breeding | Annual replacement/culling fraction. |

### 5. `diet_profiles.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `diet_tag` | character | — | Yes | Unique diet identifier. |
| `forage_share` | numeric | % | Yes | Forage share of diet DM. |
| `concentrate_share` | numeric | % | Yes | Concentrate share of diet DM. |
| `milk_share` | numeric | % | Yes | Whole suckled milk share of diet DM. |
| `milk_replacer_share` | numeric | % | Yes | Milk replacer share of diet DM. |

The four shares must sum to `100` ($`\pm 0.1`$) for every `diet_tag`.

### 6. `diet_ingredients.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `diet_tag` | character | — | Yes | Diet identifier matching `diet_profiles.csv`. |
| `ingredient_type` | character | — | Yes | `forage`, `concentrate`, `milk`, or `milk_replacer`. |
| `ingredient` | character | — | Yes | Exact name matching `feed_characteristics.csv`. |
| `ingredient_share` | numeric | % | Yes | Share within `ingredient_type` (must sum to `100` per category). |
| `country_of_origin` | character | — | No | Producing country (`NA` triggers FAO bilateral trade tracing). |
| `custom_yield_kg_ha` | numeric | kg DM/ha | No | Optional farm-specific yield override (tagged `"Custom Data"`). |

### 7. `manure_management.csv`

| Column | Type | Unit | Required | Description |
|:---|:--:|:--:|:--:|:---|
| `farm_id`, `animal_tag`, `region`, `subregion` | character | — | Yes | Cohort keys matching `livestock_census.csv`. |
| `system_base` | character | — | Yes | IPCC manure system (`liquid_slurry`, `solid_storage`, `pasture_range_paddock`, etc.). |
| `system_variant` | character | — | Varies | System subtype (see [Herd Demography & Manure](https://juancbm99.github.io/herdr/articles/Herd_Demography.md)). |
| `management_months` | character/int | months | Varies | Storage duration (`1`, `3`, `4`, `6`, `12`, `>1`, `<1`). |
| `system_climate` | character | — | Yes | `cool`, `temperate`, or `warm`. |
| `system_subclimate` | character | — | Varies | `boreal`, `temperate`, or `tropical`. |
| `climate_zone` | character | — | Varies | `zone_dry`, `zone_moist`, `zone_wet`, or `zone_montane`. |
| `climate_moisture` | character | — | Yes | `dry`, `wet`, or `default`. |
| `b_0` | character | — | Yes | Maximum methane producing capacity descriptor (`ipcc_coefficients.csv`). |
| `allocation` | numeric | 0–1 | Yes | Fraction of cohort manure in this system (must sum to `1.0` per cohort). |

## II. Output Tables (`generate_impact_assessment`)

### 1. `results$totals` (`output/total_emissions_and_land_use.csv`)

- **Cohort & Feed Intake:** `farm_id`, `region`, `subregion`,
  `animal_tag`, `animal_type`, `animal_subtype`, `production_role`,
  `population`, `DMI_kgday`, `feed_intake_kg`, `feed_CP_total_kg`,
  `feed_CP_human_edible_kg`, `feed_HDP_kg`, `potential_crop_HDP_kg`.
- **Native Gases (Gg/yr):** `CH4_enteric_Gg`, `CH4_manure_Gg`,
  `N2O_direct_Gg`, `N2O_vol_Gg`, `N2O_lea_Gg`, `N2O_indirect_Gg`.
- **Carbon Footprint (Gg CO2e/yr):** `CO2eq_enteric`, `CO2eq_manure`,
  `CO2eq_N2O_direct`, `CO2eq_N2O_indirect`, `CO2eq_N2O`,
  `CO2eq_feed_fossil_Gg`, `CO2eq_feed_luc_Gg`, `CO2eq_feed_Gg`,
  `CO2eq_Total_Gg` (Scope 1), `CO2eq_cradle_to_farm_Gg` (Scope 1 +
  Feed).
- **Land & Water:** `Land_cropland_m2`, `Land_grassland_convertible_m2`,
  `Land_grassland_unconvertible_m2`, `Land_other_m2`, `Land_m2`,
  `Water_feed_m3` (m³ depriv.).
- **Per-Head Annual Footprints:** `CO2eq_Total_head`,
  `CO2eq_cradle_to_farm_head`, `Land_head`, `Water_head`.

### 2. `results$intensities` (`output/product_intensities.csv`)

- **Physical Outputs (kg/yr):** `milk_FPCM_kg`,
  `meat_carcass_weight_kg`, `egg_fresh_kg`, `wool_kg`,
  `total_protein_kg`, `total_HDP_kg`.
- **Product Intensities:** `GHG_intensity_*`, `GHG_cradle_to_farm_*`,
  `Land_intensity_*`, and `Water_intensity_*` for `milk` (per kg FPCM),
  `meat` (per kg carcass), `egg` (per kg fresh), `wool` (per kg greasy),
  and `protein` (per kg edible protein).
- **Efficiency & Competition:** `Protein_FCR_total`,
  `Protein_FCR_human_edible`, `EPCR_DIAAS`, `PQR`, and `LUR`.

## III. Reference Libraries & Data Provenance

Every parameter and background dataset used by `herdr` comes from one of
the reference files below. Files in `user_data/` are copied by
[`herdr_init()`](https://juancbm99.github.io/herdr/reference/herdr_init.md)
and can be edited per project; files in `inst/extdata/` are bundled with
the package; large FAOSTAT tables are downloaded once on demand to
[`herdr_cache_dir()`](https://juancbm99.github.io/herdr/reference/herdr_cache_dir.md).

| File | Location | Size / Rows | Contents & Primary Sources |
|:---|:---|---:|:---|
| `feed_characteristics.csv` | `user_data/` | 370 feeds | Chemical composition (`DM_pct`, `CP_pct`, `NDF_pct`, `ASH_pct`, `EE_pct`), `land_type` (Mottet et al., 2017), ruminant `DE_pct` (`source_DE`: FEDNA 2019, Feedipedia, INRAE-CIRAD-AFZ, MAPA), `GE_feed_kcal_kg` (`source_GE`: Ewan 1989 for organic feeds; INRAE-CIRAD-AFZ / NIST / `0` for minerals and additives), and monogastric ME/DE (FEDNA 2019; INRAE-CIRAD-AFZ FeedTables). |
| `mapping.csv` | `user_data/` | 370 feeds | Links each `ingredient` to `yield_name`, `agribalyse_name`, `ea_reference`, `economic_allocation`, `kg_coproduct_per_1ton_maincrop`, `human_edible`, `diaas_pct` (FAO 2013 0.5–3 yr untruncated), and `diaas_reference` (Ertl et al., 2016a, 2016b; Cervantes-Pahm et al., 2014; Rutherfurd et al., 2015; Kraievska et al., 2017; Nosworthy et al., 2018; Herreman et al., 2020; Tang et al., 2026). |
| `ipcc_coefficients.csv` | `user_data/` | 54 constants | IPCC (2019 Refinement / 2006) Vol. 4, Ch. 10 biological constants (`cfi`, `ca`, `c`, `a`, `b`, `c_pregnancy`, `b_0`). |
| `ipcc_mm.csv` | `user_data/` | 3,694 pathways | IPCC (2019 Refinement / 2006) Vol. 4, Ch. 10 manure management matrix (`MCF_pct`, `EF3`, `EF4`, `EF5`, `frac_gas`, `frac_leach`). |
| `ecoalim.parquet` | `inst/extdata/` | 254 LCIs | EF 3.1 carbon (total, fossil, LUC) and AWARE water deprivation factors (Boulay et al., 2018): INRAE/ADEME/GIS REVALIM ECOALIM v9 (2024), AGRIBALYSE v3.2 (*Agriculture + Processing*), cottonseed co-products derived via economic allocation from AGRIBALYSE v3.2 `Cottonseed oil` (Keshavarz Afshar et al., 2026), whole-crop silages (Fan et al., 2017), and Spanish ryegrass/grassland forages (MAPA 2010 + IPCC 2019 Ch. 11 + EU Reg. 2022/996 Annex IX + Salcedo 2020). |
| `forages.parquet` | `inst/extdata/` | 25 forage items | Curated Spanish national forage yields (MAPA 2024, kg DM/ha). |
| `gaez_suitability.parquet` | `inst/extdata/` | 1,784 rows | FAO/IIASA GAEZ v5 (`RES05-SUX` / `RES06-HAR`, 2001–2020, CC BY 4.0) suitability table (`Area`, `fao_item`, `crop_group`, `pct_cropland_gt55`) for `LUR` (van Zanten et al., 2016; Hennessy et al., 2021). |
| `fao_crops.parquet` | [`herdr_cache_dir()`](https://juancbm99.github.io/herdr/reference/herdr_cache_dir.md) | ~24 MB | Auto-downloaded FAOSTAT national crop yields (`Yield`) and production (`Production`) by `Area` and `Item`. |
| `fao_trade_matrix.parquet` | [`herdr_cache_dir()`](https://juancbm99.github.io/herdr/reference/herdr_cache_dir.md) | ~187 MB | Auto-downloaded FAOSTAT bilateral trade matrix used for recursive origin tracing when `country_of_origin` is `NA`. |

For full equations and bibliographic references, see [Methodology
(Theoretical
Basis)](https://juancbm99.github.io/herdr/articles/Theoretical_basis.md)
and [Feed Footprint, Land Use & Custom
Ingredients](https://juancbm99.github.io/herdr/articles/Feed_and_Land_Use.md).
