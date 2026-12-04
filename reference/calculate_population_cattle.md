# Calculate Cattle Population Structure

Models the complete cattle herd structure from mature breeding animals
using biological reproduction rates, replacement dynamics, and feeding
period durations.

## Usage

``` r
calculate_population_cattle(
  census_cattle,
  rate_parameters = NULL,
  definitions = NULL,
  weights = NULL,
  data_dir = "user_data"
)
```

## Arguments

- census_cattle:

  Filtered census data for cattle.

- rate_parameters:

  Reproduction and replacement rates table.

- definitions:

  Optional definitions table (e.g., ruminant_definitions) containing
  `pregnancy_rate`.

- weights:

  Optional weights table (e.g., livestock_weights) containing
  `productive_period_days`.

- data_dir:

  Character. Path to the folder containing input CSV files. Default is
  `"user_data"`.

## Value

A tibble with the modeled cattle population structure.

## Demographic Flow Logic

- **Mature Parents**: `mature_dairy_cattle`, `mature_beef_cattle`,
  `mature_beef_bull`.

- **Replacements**: Female and male calves and yearlings retained
  annually to maintain mature stock, scaled to Average Annual Population
  (AAP, IPCC Eq. 10.1) using each replacement cohort's
  `productive_period_days` (`days / 365`, defaulting to 365 days when
  omitted).

- **Births**: Calculated assuming an equal 50:50 sex ratio (calves
  divided by 2).

- **Slaughter / Feedlot Calves**: Non-replacement offspring
  (`Births - Annual Replacements`) scaled to Average Annual Population
  (AAP, IPCC Eq. 10.1) based on feeding duration (`days / 365`). For
  beef cattle, surplus calves pass sequentially through two phases —
  suckling/growing (`beef_calves_male`, `beef_calves_female`) and
  fattening/finishing (`beef_fattening_male`, `beef_fattening_female`) —
  each requiring an explicit `productive_period_days` entry in
  `livestock_weights.csv`.

## Examples

``` r
if (FALSE) { # \dontrun{
census <- tibble::tibble(
  farm_id = "farm_1",
  animal_tag = "mature_dairy_cattle",
  region = "spain",
  subregion = "galicia",
  population = 100
)
calculate_population_cattle(census)
} # }
```
