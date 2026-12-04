# herdr

`herdr` estimates greenhouse gas emissions, feed-related land and water footprints, livestock production, and protein efficiency (including DIAAS and Land Use Ratio) for cattle, sheep, goats, swine, and poultry using IPCC Tier 2 and FEDNA methodologies.

## Web App

Use `herdr` directly in your browser without installing R or downloading datasets. The web application runs the same calculation engine as the R package.

<div style="text-align: center; margin: 20px 0;">
  <a href="https://juancbm99.shinyapps.io/herdr/" target="_blank" rel="noopener noreferrer" style="display: inline-block; padding: 12px 24px; background-color: #2c7fb8; color: #ffffff; font-weight: 600; font-size: 1.05em; border-radius: 6px; text-decoration: none;">
    Launch herdr Web App
  </a>
</div>

<div style="text-align: center; margin: 24px 0;">
  <iframe
    width="560"
    height="315"
    src="https://www.youtube-nocookie.com/embed/wmGIQ3g-ZFk"
    title="herdr video tutorial"
    frameborder="0"
    allow="accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture"
    allowfullscreen
    style="max-width: 100%; border-radius: 8px;">
  </iframe>
</div>

## R Package

For scripted workflows, batch scenarios, or custom analyses in R (>= 4.1.0):

```r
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

- [Web Application](articles/app.html) — Scenario setup, validation, plotting, and ZIP export in the browser.
- [R Workflow & Worked Example](articles/Workflow.html) — Project structure, modular execution with real outputs, full assessment, and plotting.
- [Herd Demography & Manure Pathways](articles/Herd_Demography.html) — Manual vs. automatic herd cycles (AAP) and valid IPCC manure system combinations.
- [Feed Footprint, Land Use & Custom Ingredients](articles/Feed_and_Land_Use.html) — FAOSTAT yields, bilateral trade tracing, ECOALIM/AWARE feed LCA, Land Use Ratio (`LUR`), and adding ingredients.

### Reference

- [Data Dictionary](articles/Technical_reference.html) — Complete input/output schemas and data provenance table.
- [Methodology (Theoretical Basis)](articles/Theoretical_basis.html) — Full IPCC Tier 2, FEDNA, FAO/GLEAM, IDF 2022, DIAAS, and LUR equations and references.
- [Function Reference (R API)](reference/index.html) — Manual pages for all exported R functions.
