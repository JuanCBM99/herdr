# Changelog

## herdr 2.0.0

### Breaking Changes

- **Multi-Farm Benchmarking Architecture (`farm_id`)**: Replaced legacy
  `class_flex` with `farm_id` as a first-class identifier across all
  user inputs, calculation pipelines, tests, and Shiny GUI data tables,
  strictly separating geographical location (`region`, `subregion`) from
  holding identity (`farm_id`) and biological management (`animal_tag`).
- **Consolidation of `replacement_rate`**: Integrated `replacement_rate`
  directly into `ruminant_definitions.csv` and
  `monogastric_definitions.csv`, removing the legacy
  `reproduction_parameters.csv` file across all demographic functions,
  templates, vignettes, and the Shiny UI.
- **Strict Cohort Taxonomy (`production_role`)**: Enforced explicit
  `production_role` (`mature`, `replacement`, `growing`, `slaughter`)
  and `animal_subtype` values across definitions and production
  attribution, removing legacy tag-regex fallbacks.
- **Missing manure management systems now stop the calculation**:
  `calculate_N2O_direct_manure`, `calculate_CH4_manure`,
  `calculate_N2O_indirect_volatilization` and
  `calculate_N2O_indirect_leaching` raise an error if a cohort with
  animals has no row in `manure_management.csv` (previously its manure
  emissions were silently reported as 0).

### New Features

- **Upstream Feed Environmental Footprints & Water Deprivation
  (`calculate_feed_emissions`)**:
  - Integrated the bundled **INRAE / ADEME / GIS REVALIM ECOALIM v9**
    and **AGRIBALYSE v3.2** (*Agriculture + Processing* stages) life
    cycle inventory database (`ecoalim.parquet`), extended with
    whole-crop cereal/oilseed silages (Fan et al., 2017) and bottom-up
    Spanish ryegrass/grassland forage LCIs (MAPA 2010 + IPCC 2019 Ch.
    11 + EU Reg. 2022/996 Annex IX + Salcedo 2020), to quantify
    cradle-to-farm-gate Scope 3 feed production burdens.
  - Implemented the international **AWARE** (*Available WAter
    REmaining*, Boulay et al., 2018) characterization model adopted
    under the European Commission’s **Environmental Footprint (EF 3.1)**
    standard for freshwater deprivation.
  - Standardized water units across all functional scales: absolute herd
    water footprints in $`\text{Mm}^3\text{ depriv.}`$
    ($`10^6\text{ m}^3\text{ depriv.} = 1\text{ hm}^3\text{ depriv.}`$),
    per animal head in $`\text{m}^3\text{ depriv.} / \text{head}`$, per
    commercial product in
    $`\text{m}^3\text{ depriv.} / \text{kg product}`$, and per edible
    protein in $`\text{m}^3\text{ depriv.} / \text{kg protein}`$.
  - Partitioned feed carbon footprints into fossil inputs
    ($`\text{CO}_2\text{e}_{\text{fossil}}`$) and land-use change /
    deforestation ($`\text{CO}_2\text{e}_{\text{luc}}`$).
  - Consolidated feed LCA, agroecological land use, LUR, and custom
    ingredient instructions into `vignettes/Feed_and_Land_Use.Rmd`.
- **Consolidated Impact Assessment & Functional Units
  (`generate_impact_assessment`)**:
  - Implemented 5 standardized functional units across modeling and
    graphics (`plot_herdr_results`): `total` (absolute inventory in Gg
    CO2e, ha, and Mm3 depriv.), `protein` (intensities per kg edible
    human protein), `product` (intensities per kg commercial product),
    `head` (per animal head per year), and `fcr` (Protein Feed
    Conversion Ratio and human food competition).
  - Adopted the updated **IDF Bulletin 520/2022** physical Net Energy
    allocation method for dairy systems (3.1 MJ/kg FPCM milk vs. 15.0
    MJ/kg live weight gain) to partition impacts and feed intake between
    milk and surplus meat co-products.
  - Implemented the human-edible Protein FCR (**Wilkinson, 2011**),
    **DIAAS-adjusted (FAO 2013; Ertl et al., 2016a, 2016b)** Protein
    Feed Efficiency and Quality framework, and **Land Use Ratio (`LUR`;
    van Zanten et al., 2016; Hennessy et al., 2021; GAEZ v5)**: reports
    `feed_CP_total_kg`, `feed_CP_human_edible_kg`, `feed_HDP_kg`,
    `potential_crop_HDP_kg`, `total_HDP_kg`, `Protein_FCR_total`,
    `Protein_FCR_human_edible`, `EPCR_DIAAS` (quality-adjusted Edible
    Protein Conversion Ratio), `PQR` (Protein Quality Ratio), and `LUR`
    (Land Use Ratio using bundled
    `inst/extdata/gaez_suitability.parquet` with a 50/50 global +
    protein crop rotation).
  - Enhanced land use reporting with complete agroecological
    partitioning following **Mottet et al. (2017)**: `Land_cropland_m2`,
    `Land_grassland_convertible_m2`, `Land_grassland_unconvertible_m2`,
    and `Land_other_m2`.
- **Enhanced Interactive Shiny Application**:
  - Added dynamic grouping selector supporting species (`animal_type`)
    and production subtype (`animal_subtype`) alongside cohort and
    regional keys.
  - Symmetrical 2-level impact selection: primary choice of Impact
    Category (Carbon GHG, Land Use, Water Deprivation, Overview, Protein
    Efficiency FCR & EPCR DIAAS) followed by Functional Unit and
    Commercial Product subselector applied uniformly across Carbon,
    Land, and Water.
  - Interactive preview table with sorted column previews and CSV/PNG
    download handlers.
- **User-Defined Milk Protein Percentage (`protein_content_pct`)**:
  Added support for entering explicit milk crude protein percentage in
  `ruminant_definitions.csv` alongside `fat_content_pct` (particularly
  relevant for dairy sheep and goats where fat:protein ratios diverge
  from cattle), falling back to the IPCC fat regression
  (`1.9 + 0.4 * fat`) for cattle and GLEAM species defaults for sheep
  (5.8%) and goats (3.4%) when omitted or set to 0.

### Bug Fixes and Improvements

- **Swine enteric CH4 (`calculate_emissions_enteric`)**: Replaced the
  liveweight-scaled factor (`1.5 * (W/72)^0.75`, not an IPCC method)
  with the fixed IPCC 2019 Refinement Tier 1 factor of 1.5 kg
  CH4/head/year for high productivity systems (Vol 4, Ch 10, Table 10.10
  and Eq. 10.19). Swine enteric emissions no longer depend on
  `livestock_weights.csv`. Results change for swine with liveweight
  below 72 kg (e.g. ~1.40 to 1.5 kg CH4/head/year for fattening pigs).
- **No intermediate rounding**: Removed
  [`round()`](https://rdrr.io/r/base/Round.html) from the calculation
  functions (energy, DMI, VS, enteric, manure CH4/N2O, land use,
  production). Small herds were truncated to 0 when expressed in Gg.
  Outputs are now returned at full precision.
- **DMI check**: `calculate_DMI` warns when a category ends with
  `DMI = 0` because diet or energy data are missing.
- **Swine N2O retention in weaned piglets
  (`calculate_N2O_direct_manure`)**: In IPCC 2019 Refinement Eq. 10.33b,
  nitrogen retained and exported in weaned piglets now uses
  `piglets_suckling` (weaned litter size) rather than total piglets born
  alive (`piglets_born`), aligning with survival to weaning age.
- **Dairy Feedlot Meat Accounting**: Refined dairy co-product detection
  in `R/14_summary.R` and `R/plots.R` so cohorts born from dairy herds
  that yield meat (e.g. `feedlot_calves_male`, `feedlot_calves_female`)
  are integrated into the dairy enterprise pool and accounted for in
  meat intensities, Protein FCRs, and `EPCR_DIAAS`.
- **Dry Phase Meat Allocation**: True non-milking, non-meat phases
  (e.g. `dry_phase` where both milk and meat are 0) have `AF_meat = 0`,
  `AF_milk = 0`, and intensities set to `NA` (rendered as empty bars in
  charts) to avoid 100% allocation of dry-period emissions to cull meat.
- **Feed Database & Input Robustness**: Corrected `GE_feed_kcal_kg` for
  inorganic minerals, salts, urea (`2530` kcal/kg), pure amino acids
  (INRAE-CIRAD-AFZ FeedTables), organic acids (NIST/FEDNA combustion
  enthalpy), and non-energetic additives, adding a `source_GE`
  provenance column; unified character-typed CSV key loading
  (`herdr_read_input_csv()`); made `region` strictly optional; added
  single-species and 0-row filter guards; and hardened Shiny
  UI/validation (`frac_fat_pct`/`frac_protein_pct` 0–1 docs, 0-row
  `save_clean()`, manure modal cascades, NA-safe validation).
- Resolved factor level duplication error in
  [`plot_herdr_results()`](https://juancbm99.github.io/herdr/reference/plot_herdr_results.md)
  when grouping solely by species (`animal_type`), and fixed
  `functional_unit = "product"` primary-product selection for layers and
  multi-cohort dairy systems.
- Decoupled dairy cohort detection in aggregation routines to support
  arbitrary demographic grouping combinations without losing co-product
  allocation rules.
- Standardized forage data lookup in `R/utils.R`, deprecating legacy
  `fao_forages.parquet` in favor of bundled `forages.parquet`.
- Fully registered package global variables to ensure 0 errors, 0
  warnings, and 0 notes under `R CMD check --as-cran`.
- **Beef Growing/Fattening Split & `growing` Cohort Role**: Added
  `growing` as a first-class `production_role` across
  [`calculate_population_cattle()`](https://juancbm99.github.io/herdr/reference/calculate_population_cattle.md),
  [`calculate_production()`](https://juancbm99.github.io/herdr/reference/calculate_production.md),
  [`generate_impact_assessment()`](https://juancbm99.github.io/herdr/reference/generate_impact_assessment.md),
  and the Shiny UI so intermediate cohorts (such as `beef_calves_*`
  transitioning to `beef_fattening_*`) are AAP-scaled cleanly and
  integrated into enterprise pools without direct slaughter exits.
- **Pre-Publication Scientific Audit & Architecture Hardening**:
  - Corrected IPCC 2019 `ipcc_mm.csv` factors (`composting | vessel`
    `MCF_pct` 50 → 0.5%, `daily_spread` `MCF_pct` 0.1/0.5/1.0%,
    sheep/goat `pasture_range_paddock` `EF3` → 0.003), pruned 320
    unsupported cross-species manure rows, and fixed 36 duplicate
    moisture keys.
  - Fixed net-exporter stock-drawdown self-sufficiency ratio
    (`SSR = Inf` when `Production > Total_Import` and
    `Apparent_Consumption <= 0`), canonicalized case-insensitive country
    and species matching, restricted bilateral trade loading to active
    land-requiring crops, and deduplicated upstream joins.
  - Hardened input validation across both R (`R/validation.R`, `R/io.R`)
    and Shiny (`inst/app/R/01b_validation.R`): optional
    `region`/`subregion` columns on cohort CSVs, rejection of negative
    shares/weights/yields/custom GWP and invalid `b_0` or blank manure
    allocations, and modularized `R/plots.R`.
- Expanded test suite to 840 passing unit test assertions across 30 test
  suites (0 warnings, 0 skips).
- Consolidated package documentation into 6 core vignettes (`app.Rmd`,
  `Workflow.Rmd`, `Herd_Demography.Rmd`, `Feed_and_Land_Use.Rmd`,
  `Technical_reference.Rmd`, `Theoretical_basis.Rmd`) and modernized
  `README.md`, `pkgdown/index.md`, and `_pkgdown.yml`.

## herdr 1.0.3

### New Features

- Full integration of monogastric animals (swine and poultry) using
  FEDNA energy requirement equations.
- Automatic herd demographic modeling for swine (breeding sows,
  replacement, fattening) and poultry (broilers, layer hens, breeders).
- Tier 1 enteric fermentation methane calculation with liveweight
  scaling for swine.
- Land use allocation module with FAO trade matrix tracing and
  self-sufficiency ratio (SSR) thresholds.
- Interactive Shiny graphical user interface with cascading dropdowns,
  dynamic validation, and automated report generation.

### Bug Fixes and Improvements

- Isolated test environments and anti-download shields for offline
  execution.
- Scaled small ruminant nitrogen retention to intake according to
  GLEAM/IPCC standards.
- Refined input validation for manure management combinations and diet
  profiles.
