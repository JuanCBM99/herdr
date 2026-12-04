# herdr <img src="man/figures/logo.png" align="right" height="139" alt="herdr logo" />

[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active) [![R-CMD-check](https://github.com/JuanCBM99/herdr/actions/workflows/build.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/build.yaml) [![docs](https://github.com/JuanCBM99/herdr/actions/workflows/docs.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/docs.yaml) [![codecov](https://codecov.io/gh/JuanCBM99/herdr/branch/main/graph/badge.svg?token=GMIP6FM869)](https://codecov.io/gh/JuanCBM99/herdr) [![test-coverage](https://github.com/JuanCBM99/herdr/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/test-coverage.yaml) [![Tutorial](https://img.shields.io/badge/Video-Tutorial-red?logo=youtube&logoColor=white)](https://www.youtube.com/watch?v=wmGIQ3g-ZFk) [![Made with R](https://img.shields.io/badge/Made%20with-R-276DC3.svg)](https://www.r-project.org/)

`herdr` estimates greenhouse gas emissions, feed-related land and water footprints, livestock production, and protein efficiency (including DIAAS and Land Use Ratio) for cattle, sheep, goats, swine, and poultry using IPCC Tier 2 and FEDNA methodologies.

## Web App

Use `herdr` directly in your browser without installing R or downloading datasets:

- **Launch the app**: <https://juancbm99.shinyapps.io/herdr/>
- **Video tutorial**: <https://youtu.be/wmGIQ3g-ZFk>
- **Documentation**: <https://juancbm99.github.io/herdr/>

## R Package

For scripted workflows, batch runs, or custom analyses in R (>= 4.1.0), install the package from GitHub:

```r
# install.packages("remotes")
remotes::install_github("JuanCBM99/herdr")
```

```r
library(herdr)

# Initialize a project with template CSV files
herdr_init()

# Run a full assessment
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

On the first local run, `herdr` downloads and caches the FAOSTAT background datasets (`fao_crops.parquet`, ~24 MB; `fao_trade_matrix.parquet`, ~187 MB when bilateral trade tracing is used) once. Full methodology, input formats, and worked examples are available in the [documentation](https://juancbm99.github.io/herdr/).

## Citation

```r
citation("herdr")
```

> Baez, J. C., Sampedro, J., Pardo, G., & del Prado, A. `herdr`: Livestock Greenhouse Gas Emissions and Land Footprint Accounting. <https://github.com/JuanCBM99/herdr>

## License

MIT License — see [LICENSE](LICENSE). Bug reports and contributions are welcome via [GitHub Issues](https://github.com/JuanCBM99/herdr/issues).
