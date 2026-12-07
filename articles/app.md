# Web Application

The `herdr` Shiny application provides a spreadsheet-style interface for
setting up farm scenarios, validating inputs, running calculations, and
exporting tables and figures without writing R code.

![herdr Shiny web application workspace showing the Data Source and
Configuration sidebar alongside the Census spreadsheet loaded with the
10-cohort Monogastric_Example dataset.](figures/app-workspace.png)

## Launching the Application

- **Hosted web app (no R required):**
  <https://juancbm99.shinyapps.io/herdr/>
- **Local session from R:**

``` r

library(herdr)
run_herdr_app()
```

## 1. Setup (Sidebar)

1.  **Data Source:** Load one of the bundled examples
    (`Blank_IPCC_2019`, `Level1_Spain_Dairy_Cattle_2015`,
    `Level2_Spain_Dairy_Cattle_2015`, `Monogastric_Example`,
    `Video_Example`), upload your own CSV tables, or start from empty
    tables.
    - `Blank_IPCC_2019` pre-populates all standard ruminant and
      monogastric `animal_tag` cohorts with valid taxonomy and default
      replacement rates (`population = 0`), so you only fill in the
      headcounts present on your farm.
2.  **Configuration:** Set the farm country (`farm_country`), FAO
    reference year (`year`), and IPCC GWP standard (`AR6`, `AR5`, `AR4`,
    or `SAR`). Enable **Use automatic herd cycle** if you declare only
    mature breeding animals in `Census` and want `herdr` to derive
    replacement, growing, and slaughter cohorts automatically (see [Herd
    Demography &
    Manure](https://juancbm99.github.io/herdr/articles/Herd_Demography.md)).

## 2. Editing Scenario Tables

Work left-to-right across the top tabs. Every cohort is linked across
tables by four keys: `farm_id`, `animal_tag`, `region`, and `subregion`.

- **Census:** Enter each cohort’s Average Annual Population
  (`population`). The row order in `Census` controls the display order
  in output tables and charts.
- **Diet Profiles:** Assign each `diet_tag` its dry matter shares
  (`forage_share`, `concentrate_share`, `milk_share`,
  `milk_replacer_share`), summing to 100%.
- **Ingredients:** Assign ingredients from `Feed Char.` to each
  `diet_tag` and `ingredient_type`, summing to 100% within each
  category. Leave `country_of_origin` and `custom_yield_kg_ha` blank to
  use automatic FAO trade tracing, or fill either column with local farm
  data.
- **Ruminants / Monogastrics:** Select strict dropdown values for
  `animal_type`, `animal_subtype`, and `production_role` (`mature`,
  `replacement`, `growing`, or `slaughter`) and enter productivity and
  IPCC/FEDNA coefficients.
- **Weights:** Enter `adult_weight_kg`, `initial_weight_kg`,
  `final_weight_kg`, and `productive_period_days`.
- **Manure:** Use the cascading dropdowns to select valid IPCC system
  and climate combinations; `allocation` must sum to `1.0` per cohort.

Cells can be edited directly in the grid or via **Add Record**. Column
definitions and units are available in header tooltips and in the **Data
Dictionary** tab (or [Data
Dictionary](https://juancbm99.github.io/herdr/articles/Technical_reference.md)).

## 3. Pre-Flight Validation

Before running calculations, the app checks cohort key alignment, strict
taxonomy values, IPCC coefficient compatibility, 100% diet share sums,
and `1.0` manure allocations. If an issue is found, a badge highlights
the affected tab and the sidebar **Review** button jumps directly to the
table.

## 4. Running Calculations & Exporting

1.  Select **Full Assessment** (`generate_impact_assessment`) or an
    individual module in the sidebar and click **Run Selected**.
2.  In the **Results** tab, adjust:
    - **Group Chart By:** `farm_id`, `animal_tag`, `animal_type`,
      `animal_subtype`, `region`, or `subregion`.
    - **Impact Category:** Carbon Footprint (GHG), Land Footprint (Land
      Use), Water Deprivation (AWARE / EF 3.1), Multi-Impact Overview,
      or Protein Efficiency & Land Use Ratio (`FCR`, `EPCR` & `LUR`).
    - **Functional Unit / Scale:** Total Farm / Herd, Per Commercial
      Product (`Milk`, `Meat`, `Eggs`, or `Wool`), Per kg Edible
      Protein, or Per Animal Head.
3.  Toggle between **Table 1: Total Inventory** and **Table 2: Product &
    Protein Intensities** below the chart.
4.  Export figures via **Download Chart** (`300 DPI` PNG) in the Results
    tab and result tables via **1. Download Results** in the sidebar.

**Saving your session:** On the hosted web app, edits stay in browser
memory only. Use **2. Download Input Data (ZIP)** in the sidebar before
closing or refreshing the tab so you can reload your scenario later.

For methodology details, upstream feed databases, or adding custom
ingredients, see [Feed Footprint, Land Use & Custom
Ingredients](https://juancbm99.github.io/herdr/articles/Feed_and_Land_Use.md)
and [Methodology (Theoretical
Basis)](https://juancbm99.github.io/herdr/articles/Theoretical_basis.md).
