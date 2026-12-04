# herdr

`herdr` estimates greenhouse gas emissions, feed-related land and water
footprints, livestock production, and protein efficiency (including
DIAAS and Land Use Ratio) for cattle, sheep, goats, swine, and poultry
using IPCC Tier 2 and FEDNA methodologies.

## Web App

Use `herdr` directly in your browser without installing R or downloading
datasets. The web application runs the same calculation engine as the R
package.

[Launch herdr Web App](https://juancbm99.shinyapps.io/herdr/)

## R Package

For scripted workflows, batch scenarios, or custom analyses in R (\>=
4.1.0):

``` r

# install.packages("remotes")
remotes::install_github("JuanCBM99/herdr")
library(herdr)

# Initialize a working directory with template CSV files and examples
herdr_init()

# Run a full cradle-to-farm-gate assessment
results <- generate_impact_assessment(
  farm_country = "Spain",
  year = 2024,
  gwp_report = "AR5"
)

results$totals
results$intensities

# Plot results or launch the Shiny app locally
plot_herdr_results(results, impact_category = "ghg", functional_unit = "protein")
run_herdr_app()
```

## Documentation

### Guides

- [Web Application](https://juancbm99.github.io/herdr/articles/app.md) —
  Scenario setup, validation, plotting, and ZIP export in the browser.
- [R Workflow & Worked
  Example](https://juancbm99.github.io/herdr/articles/Workflow.md) —
  Project structure, modular execution with real outputs, full
  assessment, and plotting.
- [Herd Demography & Manure
  Pathways](https://juancbm99.github.io/herdr/articles/Herd_Demography.md)
  — Manual vs. automatic herd cycles (AAP) and valid IPCC manure system
  combinations.
- [Feed Footprint, Land Use & Custom
  Ingredients](https://juancbm99.github.io/herdr/articles/Feed_and_Land_Use.md)
  — FAOSTAT yields, bilateral trade tracing, ECOALIM/AWARE feed LCA,
  Land Use Ratio (`LUR`), and adding ingredients.

### Reference

- [Data
  Dictionary](https://juancbm99.github.io/herdr/articles/Technical_reference.md)
  — Complete input/output schemas and data provenance table.
- [Methodology (Theoretical
  Basis)](https://juancbm99.github.io/herdr/articles/Theoretical_basis.md)
  — Full IPCC Tier 2, FEDNA, FAO/GLEAM, IDF 2022, DIAAS, and LUR
  equations and references.
- [Function Reference (R
  API)](https://juancbm99.github.io/herdr/reference/index.md) — Manual
  pages for all exported R functions.
