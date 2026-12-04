------------------------------------------------------------------------

# herdr <img src="man/figures/logo.png" align="right" height="139"/>

[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active) [![R-CMD-check](https://github.com/JuanCBM99/herdr/actions/workflows/build.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/build.yaml) [![docs](https://github.com/JuanCBM99/herdr/actions/workflows/docs.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/docs.yaml) [![codecov](https://codecov.io/gh/JuanCBM99/herdr/branch/dev/graph/badge.svg?token=GMIP6FM869)](https://codecov.io/gh/JuanCBM99/herdr) [![test-coverage](https://github.com/JuanCBM99/herdr/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/JuanCBM99/herdr/actions/workflows/test-coverage.yaml) [![Tutorial](https://img.shields.io/badge/Video-Tutorial-red?logo=youtube&logoColor=white)](https://www.youtube.com/watch?v=wmGIQ3g-ZFk) [![Made with R](https://img.shields.io/badge/Made%20with-R-276DC3.svg)](https://www.r-project.org/)

------------------------------------------------------------------------

# 🌱 herdr: Greenhouse Gas Emissions & Land Use Assessment for Livestock

**herdr** is an R package for estimating **greenhouse gas (GHG) emissions**, **feed-related land use**, and **livestock production** from livestock production systems using **IPCC Tier 2** methodologies.

The package currently supports:

- 🐄 Cattle
- 🐑 Sheep
- 🐐 Goats
- 🐖 Swine
- 🐔 Poultry

It provides estimates of:

- Enteric methane ($\text{CH}_4$)
- Methane from manure management ($\text{CH}_4$)
- Direct and indirect nitrous oxide emissions ($\text{N}_2\text{O}$)
- Upstream feed carbon footprint — fossil vs. land-use change / deforestation ($\text{CO}_2\text{e}$, ECOALIM v9 / EF 3.1)
- Feed freshwater deprivation ($\text{m}^3\text{ depriv.}$, AWARE model)
- Feed-related land use & agroecological competition ($\text{m}^2$, Mottet et al. 2017)
- Milk (FPCM), carcass meat, fresh eggs, greasy wool, edible human protein, human-edible Protein FCRs, DIAAS-adjusted `EPCR_DIAAS`, Protein Quality Ratio (`PQR`), and Land Use Ratio (`LUR`, van Zanten et al. 2016; Hennessy et al. 2021; GAEZ v5)

------------------------------------------------------------------------

# 🌐 Web Interface (No R or installation required!)

You don't need to be a programmer or have R installed to use **herdr**. A fully interactive web application allows users to estimate greenhouse gas emissions, calculate feed-related land use, modify diets, and export results directly from a web browser.

👉 **Launch the herdr Web Interface:**\
[**https://juancbm99.shinyapps.io/herdr/**](https://juancbm99.shinyapps.io/herdr/)

> **Note:** The web application performs all calculations in the background and does not require any software installation or local datasets.

------------------------------------------------------------------------

# 📺 Video Tutorial

A complete walkthrough covering installation, project setup, input files, and running your first assessment is available on YouTube.

👉 <https://youtu.be/wmGIQ3g-ZFk>

------------------------------------------------------------------------

# 💻 Prerequisites (For Local Installation)

To use **herdr** locally, first install both **R** and **RStudio**.

## Install R

<https://cran.r-project.org/>

## Install RStudio

<https://posit.co/download/rstudio-desktop/>

------------------------------------------------------------------------

# 🚀 Installation

Install the development version directly from GitHub.

``` r
if (!requireNamespace("remotes", quietly = TRUE))
  install.packages("remotes")

remotes::install_github("JuanCBM99/herdr")

library(herdr)
```

------------------------------------------------------------------------

# 🖥️ Launch the Interactive Application

Once the package has been installed, launch the graphical interface directly from R.

``` r
library(herdr)

run_herdr_app()
```

------------------------------------------------------------------------

# ⚡ Quick Start (Command Line)

## 1. Initialize a new project

``` r
herdr_init()
```

## 2. Run the assessment

``` r
results <- generate_impact_assessment(
  farm_country = "Spain",
  year = 2024,
  gwp_report = "AR5"
)

# Table 1: Absolute cohort inventory & per-head footprints
results$totals

# Table 2: Enterprise-integrated product & protein intensities
results$intensities
```

> **Important:** The first time an assessment requires feed origin allocation, **herdr** automatically downloads the required FAO background dataset (\~187 MB). This download occurs only once and is reused in future analyses.

Output files are automatically saved in the `output/` directory.

------------------------------------------------------------------------

# ✨ Main Features

- 🌐 Interactive web interface requiring no programming experience.
- 📖 Full implementation of the **IPCC 2019 Refinement (Tier 2)** methodology.
- 🐄 Support for both ruminant and monogastric livestock.
- 🐖 FEDNA-based energy requirement equations for swine and poultry.
- 🔄 Automatic herd demography modeling (`automatic_cycle = TRUE`).
- ⚡ Automatic calculation of:
  - Gross Energy (GE)
  - Dry Matter Intake (DMI)
  - Volatile Solids (VS)
  - Nitrogen intake, retention and excretion
- 🌿 Enteric methane ($\text{CH}_4$) emissions.
- ♻️ Manure methane ($\text{CH}_4$) emissions.
- 🌱 Direct and indirect nitrous oxide ($\text{N}_2\text{O}$) emissions.
- 🏭 Upstream feed LCA (fossil vs. LUC deforestation $\text{CO}_2\text{e}$) and **AWARE** water deprivation ($\text{m}^3\text{ depriv.}$) via **ECOALIM v9 / AGRIBALYSE v3.1 (EF 3.1)**.
- 🌾 Feed-related land use & human food competition (Mottet et al., 2017) using:
  - FAOSTAT crop yields (`cropland`, `grassland_convertible`, `grassland_unconvertible`)
  - Curated national forage yield databases (`forages.parquet`)
  - Dynamic FAO bilateral trade allocation matrix
  - 70% domestic self-sufficiency allocation rule
- 🥩 Milk (FPCM), carcass meat, fresh eggs, greasy wool, and edible human protein outputs, with **IDF (2022)** biophysical co-product allocation, human-edible Protein FCRs (**Wilkinson, 2011**), **DIAAS-adjusted `EPCR_DIAAS` / `PQR`** (**FAO, 2013**; **Ertl et al., 2016a, 2016b**), and **Land Use Ratio (`LUR`)** (**van Zanten et al., 2016**; **Hennessy et al., 2021**; **GAEZ v5**).
- 🧩 Modular workflow allowing both individual calculations and complete assessments.
- 📄 Transparent CSV-based input files that can easily be modified by users.

------------------------------------------------------------------------

# 📚 Documentation

Complete documentation, theoretical background, workflow guides, and examples are available at:

<https://juancbm99.github.io/herdr/>

------------------------------------------------------------------------

# 📖 Methodology

**herdr** follows the methodologies described in:

> **2019 Refinement to the 2006 IPCC Guidelines for National Greenhouse Gas Inventories**
>
> Volume 4 — Agriculture, Forestry and Other Land Use (AFOLU)
>
> Chapter 10 — Emissions from Livestock and Manure Management.

Energy requirement equations for swine and poultry follow the **FEDNA** methodology published by the Spanish Ministry of Agriculture.

### Co-Product Biophysical Allocation (Table 2)

Co-product footprint intensities (greenhouse gases, agroecological land use, and freshwater deprivation) are partitioned across enterprise products following the biophysical energy allocation framework of the **International Dairy Federation (IDF Bulletin 520 / 2022)**, the **2019 IPCC Refinement**, and **FAO LEAP**:

$$AF_k = \frac{\text{Energy}_k}{\sum_j \text{Energy}_j}$$

Where net biophysical energy requirements per unit of production are:
- **Cattle Milk**: $3.1\text{ MJ/kg FPCM}$ (IDF Bulletin 520 / 2022; Nemecek & Thoma).
- **Sheep Milk**: $4.6\text{ MJ/kg fresh milk}$ at 7% fat (IPCC 2019 Refinement, Vol 4, Ch 10; AFRC 1993, 1995).
- **Goat Milk**: $3.0\text{ MJ/kg fresh milk}$ at 3.8% fat (IPCC 2019 Refinement, Vol 4, Ch 10; AFRC 1998).
- **Mature Cull Meat**: $15.0\text{ MJ/kg live weight}$ (IDF Bulletin 520 / 2022).
- **Slaughter & Fattening Meat**: $11.0\text{ MJ/kg live weight}$ (IDF Bulletin 520 / 2022).
- **Greasy Wool**: $24.0\text{ MJ/kg}$ (IPCC 2019 Refinement, Vol 4, Ch 10, Eq. 10.12; AFRC 1995).
- **Fresh Eggs**: $6.0\text{ MJ/kg}$ (FAO LEAP Poultry Guidelines / GLEAM v3.0).

For **Edible Animal Protein**, non-edible fiber (wool) is excluded:

$$AF_{\text{protein}} = 1 - AF_{\text{wool}} = \frac{\text{Energy}_{\text{milk}} + \text{Energy}_{\text{meat}} + \text{Energy}_{\text{eggs}}}{\sum \text{Energy}}$$

The allocated footprint is divided by the enterprise total edible protein, ensuring consistent nutritional footprints across cohorts without double-counting. Physical meat intensities are expressed per kilogram of carcass weight ($\text{kg carcass}$).

------------------------------------------------------------------------

# 🤝 Contributing

Contributions are welcome.

If you encounter a bug, identify an error, or have suggestions for improvements, please open an issue or submit a pull request.

------------------------------------------------------------------------

# 📄 License

This project is distributed under the **MIT License**.

See the `LICENSE` file for details.
