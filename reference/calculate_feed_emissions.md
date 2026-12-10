# Calculate Feed Environmental Footprint (GHG Emissions and Water Use)

Computes greenhouse gas emissions (total, fossil, and land-use change /
deforestation) and water deprivation footprint (m3 depriv., AWARE)
resulting from animal feed consumption based on the bundled EF 3.1 feed
LCI table (\`ecoalim.parquet\`), combining INRAE/ADEME ECOALIM v9,
AGRIBALYSE v3.2 (Agriculture + Processing stages), cottonseed
co-products scaled via economic allocation from AGRIBALYSE v3.2
Cottonseed oil (Keshavarz Afshar et al., 2026), whole-crop silages (Fan
et al., 2017), and Spanish ryegrass/grassland forages (MAPA 2010, IPCC
2019 Ch. 11, EU Reg. 2022/996 Annex IX, and Salcedo 2020).

## Usage

``` r
calculate_feed_emissions(
  automatic_cycle = FALSE,
  saveoutput = TRUE,
  data_dir = "user_data",
  DMI_df = NULL,
  population_df = NULL
)
```

## Arguments

- automatic_cycle:

  Logical. If TRUE, uses the built-in model for automatic farm cycle
  calculation. Default is FALSE.

- saveoutput:

  Logical. If TRUE (default), results are saved to output folder.

- data_dir:

  Path to the directory containing input CSV/data files. Defaults to
  \`"user_data"\`.

- DMI_df:

  Optional precalculated DMI dataframe.

- population_df:

  Optional precalculated population dataframe.

## Value

Tibble containing feed environmental footprints by animal category,
including total GHG (kg CO2e), fossil GHG, LUC GHG, and water
consumption (m3).

## Examples

``` r
if (FALSE) { # \dontrun{
calculate_feed_emissions(saveoutput = FALSE, data_dir = "user_data")
} # }
```
