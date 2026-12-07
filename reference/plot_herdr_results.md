# Plot herdr Environmental Impact and Production Results

Plot herdr Environmental Impact and Production Results

## Usage

``` r
plot_herdr_results(
  df,
  group_cols = c("farm_id", "animal_tag", "region", "subregion"),
  func_name = NULL,
  gwp_report = "AR5",
  ar = NULL,
  functional_unit = "total",
  impact_category = NULL
)
```

## Arguments

- df:

  A dataframe returned by an individual `herdr` calculation module, or
  the named list (`totals` and `intensities`) returned by
  [`generate_impact_assessment()`](https://juancbm99.github.io/herdr/reference/generate_impact_assessment.md).

- group_cols:

  Character vector of columns to group the plot by.

- func_name:

  Name of the function that generated the data.

- gwp_report:

  Character string or named numeric vector. IPCC GWP standard used as
  fallback when GWP columns are not pre-calculated. Options: \`"AR5"\`,
  \`"AR6"\`, \`"AR4"\`, \`"SAR"\`. Default is \`"AR5"\`.

- ar:

  Optional alias for \`gwp_report\`.

- functional_unit:

  Character string specifying the functional unit for impact assessment
  plots: \`"total"\` (Gg CO2e, ha, Mm3 depriv.), \`"protein"\` (per kg
  edible protein), \`"product"\` (per kg commercial product), \`"fcr"\`
  (Protein Feed Conversion Ratios, \`EPCR_DIAAS\`, \`PQR\`, and Land Use
  Ratio \`LUR\`), \`"milk"\`, \`"meat"\`, \`"wool"\`, \`"egg"\`, or
  \`"head"\` (per animal head). Default is \`"total"\`.

- impact_category:

  Character string specifying the environmental impact category to
  visualize: \`"ghg"\` (carbon footprint), \`"land"\` (land use
  footprint), \`"water"\` (feed water deprivation footprint),
  \`"overview"\` (multi-criteria comparison of all footprints), or
  \`"fcr"\` (protein feed efficiency and Land Use Ratio). Default is
  \`NULL\` (auto-selected).

## Value

A ggplot2 object.

## Examples

``` r
if (FALSE) { # \dontrun{
res <- generate_impact_assessment(saveoutput = FALSE, data_dir = "user_data")
plot_herdr_results(res, impact_category = "ghg")
} # }
```
