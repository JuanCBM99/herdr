# Feed Footprint, Land Use & Custom Ingredients

This guide documents how `herdr` computes feed-related land use
([`calculate_land_use()`](https://juancbm99.github.io/herdr/reference/calculate_land_use.md)),
upstream feed greenhouse gas and water deprivation footprints
([`calculate_feed_emissions()`](https://juancbm99.github.io/herdr/reference/calculate_feed_emissions.md)),
Land Use Ratio (`LUR`), and how to add a new feed ingredient.

## 1. Agroecological Land Use (`calculate_land_use`)

### Land Classification

Every ingredient in `feed_characteristics.csv` is assigned a `land_type`
following Mottet et al. (2017):

- **`cropland`**: arable land suitable for human food crops (cereal
  grains, oilseeds, pulses, tubers, agro-industrial by-products, annual
  silages).
- **`grassland_convertible`**: fertile pastures that could agronomically
  be converted to arable cropland.
- **`grassland_unconvertible`**: permanent native pastures, upland
  scrub, and rangelands unsuitable for cultivation (e.g.,
  `atlantic_pasture_fresh`, `mediterranean_pasture_fresh`,
  `mountain_pasture_fresh`).
- **`none`** (or `no_land`): inputs with zero direct agricultural land
  footprint (synthetic amino acids, minerals, vitamins, technological
  additives, recycled fats, and animal/marine co-products).

### Land Occupation Equations

For each diet ingredient $`i`$ with daily cohort intake
$`DMI_{\text{kg/day}}`$, diet macro-share $`Share_{cat}`$
(`diet_profiles.csv`), and within-category share $`Share_i`$
(`diet_ingredients.csv`):

``` math
AnnualDMI_i = (DMI_{\text{kg/day}} \times 365) \times \frac{Share_{cat}}{100} \times \frac{Share_i}{100}
```

Arable yields from FAOSTAT (`fao_crops.parquet`, fresh weight) are
converted to dry matter using `DM_pct` from `feed_characteristics.csv`
($`Yield_i = RawYield_i \times DM\_pct_i / 100`$). National forage
yields (`forages.parquet`) and user overrides (`custom_yield_kg_ha`) are
already in kg DM/ha and are used directly.

Co-product land use is scaled by the economic allocation share
($`EA_i \in [0, 1]`$) and physical co-product mass fraction
($`MF_i = \text{kg\_coproduct\_per\_1ton\_maincrop}_i / 1000`$) from
`mapping.csv`:

``` math
LandUsePerAnimal_i\;(\text{m}^2/\text{yr}) = \frac{1}{Yield_i} \times \frac{EA_i}{MF_i} \times AnnualDMI_i \times 10{,}000
```

*(Non-land inputs with `land_type %in% c("none", "no_land")` immediately
receive 0 m².)*

### Yield Resolution Hierarchy & FAO Trade Tracing

`herdr` resolves $`Yield_i`$ in five ordered steps:

1.  **Non-land inputs** (`land_type == "none"`): set to 0 without
    database queries.
2.  **Custom yield**: `custom_yield_kg_ha` in `diet_ingredients.csv`
    overrides all lookups (tagged `"Custom Data"`).
3.  **FAOSTAT crop yield**: matched by `(country_of_origin, yield_name)`
    in `fao_crops.parquet` for the target year (`Area Code < 5000`).
4.  **Bundled Spanish forages (`forages.parquet`)**: official national
    forage yields (MAPA 2024, kg DM/ha). For farms outside Spain without
    `custom_yield_kg_ha`, `herdr` uses the Spanish yield as a proxy and
    emits a warning.
5.  **Global mix fallback**: if a crop yield is missing for the resolved
    country, `herdr` computes the production-weighted average yield of
    the top 3 global producers (`"Global Mix (Top 3 Producers)"`).

When `country_of_origin` is `NA`, `herdr` traces the primary producing
country using `fao_trade_matrix.parquet` (~187 MB, auto-downloaded
once): starting from `farm_country`, it evaluates the Self-Sufficiency
Ratio
$`SSR = \text{Production} / \max(1, \text{Production} + \text{Imports} - \text{Exports})`$.
If $`SSR \ge \text{ssr\_threshold}`$ (default `0.70`), origin resolves
locally; otherwise, it follows the top bilateral supplier recursively up
to `max_trace_hops` (default `4`) to look past re-export hubs before
falling back to the global top-3 mix.

## 2. Upstream Feed GHG & Water Footprint (`calculate_feed_emissions`)

[`calculate_feed_emissions()`](https://juancbm99.github.io/herdr/reference/calculate_feed_emissions.md)
multiplies annual feed consumption by cradle-to-feed-gate
characterization factors in `inst/extdata/ecoalim.parquet` (European
Commission EF 3.1):

- **As-fed conversion**: for concentrates,
  $`AnnualFresh_i = AnnualDMI_i / (DM\_pct_i / 100)`$; for forages
  (`ingredient_type == "forage"`), `ecoalim.parquet` factors are already
  per kg DM (`DM_pct = 100`).
- **Carbon footprint**: total (`Climate change - EF 3.1`), fossil
  (`Climate change - Fossil`), and direct land-use change /
  deforestation (`Climate change - Land use and LU change`).
- **Water deprivation**: `Water use (m3 depriv.)` from the WULCA
  **AWARE** scarcity model (m³ world-eq; Boulay et al., 2018), not raw
  volumetric water intake.
- **Co-product scaling**: dedicated co-product LCIs (e.g., soybean meal,
  wheat bran) are already allocated in ECOALIM/Agribalyse (multiplier
  `1.0`). Co-products mapped to an unallocated parent grain or oilseed
  LCI (`EA < 1`) are scaled by $`EA_i / MF_i`$.

### Sources Bundled in `ecoalim.parquet`

1.  **INRAE, ADEME & GIS REVALIM ECOALIM v9 (2024)**: primary feedstuff
    LCI backbone (EF 3.1).
2.  **AGRIBALYSE v3.2** *(Agriculture + Processing stages only)*:
    selected food-grade ingredients absent from ECOALIM v9.
3.  **Cottonseed co-products** (`Cottonseed, whole`, `Cottonseed meal`,
    `Cottonseed hulls`): derived from AGRIBALYSE v3.2 `Cottonseed oil`
    (Agriculture + Transformation) by exact economic-allocation scaling
    using the ginning/crushing allocation and mass-yield ratios from
    Keshavarz Afshar et al. (2026):
    $`\text{EF}_{\text{cop}} = \text{EF}_{\text{oil}} \times \frac{EA_{\text{cop}} / MF_{\text{cop}}}{EA_{\text{oil}} / MF_{\text{oil}}}`$.
    Because the parent AGRIBALYSE process includes edible-oil refining,
    CO₂e footprints represent a slight upper bound (~5–10%), whereas
    AWARE water footprints are nearly exact (\>98% field irrigation).
4.  **Whole-crop cereal & oilseed silages**: 100% DM combinations of
    ECOALIM grain and straw processes weighted by Harvest Index
    ($`\text{HI}`$) from Fan et al. (2017):
    $`\text{EF}_{\text{silage}} = \text{HI} \cdot \text{EF}_{\text{grain, DM}} + (1 - \text{HI}) \cdot \text{EF}_{\text{straw, DM}}`$.
5.  **Spanish ryegrass & grassland forages** (`Ryegrass, fresh`,
    `Ryegrass, hay`, `Ryegrass, silage`, `Grass, silage`): bottom-up
    public LCI estimates combining MAPA (2010, Ch. 22) fertilization
    rates, IPCC (2019, Ch. 11) soil $`\text{N}_2\text{O}`$ (fertilizer +
    crop residues), Commission Implementing Regulation (EU) 2022/996
    (Annex IX) fertilizer manufacturing factors, and Salcedo (2020)
    field operations, plastics, and conservation losses.

## 3. Food-Feed Competition, DIAAS & Land Use Ratio (`LUR`)

- **Direct food competition**: controlled by `human_edible` (`0/1` or
  `[0, 1]`) and `diaas_pct` (FAO 2013 `0.5–3 yr` pattern, untruncated;
  Ertl et al., 2016a, 2016b) in `mapping.csv`, yielding
  `Protein_FCR_human_edible`, `EPCR_DIAAS`, and `PQR`.
- **Land Use Ratio (`LUR`)**: compares the potential human-digestible
  protein (`potential_crop_HDP_kg`) from a 50/50 global + protein
  food-crop rotation on the enterprise’s `cropland` and
  `grassland_convertible` footprint against the animal HDP produced
  (`total_HDP_kg`), using bundled FAO/IIASA **GAEZ v5** crop suitability
  (`gaez_suitability.parquet`, $`\text{SI} > 55`$ on $`\ge 20\%`$ of
  country cropland; van Zanten et al., 2016; Hennessy et al., 2021).
  `grassland_unconvertible` has zero opportunity cost.

## 4. Adding a Custom Ingredient

Adding a reusable ingredient (e.g., `brewers_grains_wet`) involves three
CSV files in `user_data/`:

1.  **`feed_characteristics.csv`**: add a row with a unique lowercase
    `ingredient` name, `ingredient_type` (`forage`, `concentrate`,
    `milk`, `milk_replacer`), `land_type`, `DM_pct`, nutritional
    fractions (`ASH_pct`, `CP_pct`, `EE_pct`, `NDF_pct`, `DE_pct`), and
    `GE_feed_kcal_kg` (for organic feeds without calorimetry, Ewan 1989:
    $`\text{GE} = 4140 - 44\,\text{ASH} + 15\,\text{CP} + 56\,\text{EE}`$
    kcal/kg DM; `0` for inorganic minerals).
2.  **`mapping.csv`**: add a matching row with `yield_name` (exact
    `Item` in `fao_crops.parquet` or `forages.parquet`),
    `agribalyse_name` (exact `Simapro LCI name` in `ecoalim.parquet`),
    `economic_allocation`, `kg_coproduct_per_1ton_maincrop`,
    `human_edible`, and `diaas_pct`.
3.  **`diet_ingredients.csv`**: reference the ingredient in your
    `diet_tag`, ensuring `ingredient_share` sums to 100% within each
    `ingredient_type`.

To inspect valid `yield_name` or `agribalyse_name` strings directly in
R:

``` r

library(arrow)
library(herdr)

crops <- read_parquet(herdr_get_fao_crops_path())
unique(crops$Item)[grepl("barley", unique(crops$Item), ignore.case = TRUE)]

eco <- read_parquet(herdr_get_ecoalim_path())
eco$`Simapro LCI name`[grepl("brewer", eco$`Simapro LCI name`, ignore.case = TRUE)]
```

### Troubleshooting

| Issue | Likely Cause | Fix |
|:---|:---|:---|
| Unrecognized ingredient | Name mismatch with `feed_characteristics.csv` | Match lowercase spelling and underscores exactly. |
| Shares do not sum to 100% | `ingredient_share` within `diet_tag` + `ingredient_type` $`\neq 100`$ | Adjust shares to sum to 100% ($`\pm 0.1\%`$). |
| Zero land use for an arable feed | `land_type = "none"`, `economic_allocation = 0`, or unmatched `yield_name` | Verify `land_type`, `economic_allocation`, and exact `Item` in parquet files. |
| Missing yield warning | Country lacks FAOSTAT yield for that year | Leave `country_of_origin` as `NA` (trade tracing) or supply `custom_yield_kg_ha`. |
| Missing ECOALIM factor warning | `agribalyse_name` is `NA` or does not match `ecoalim.parquet` | Map to an exact `Simapro LCI name` in `mapping.csv`. |

## References

- ADEME (2024). *AGRIBALYSE v3.2 database*. Agence de la Transition
  Écologique (ADEME), France.
- Boulay, A.-M., et al. (2018). The WULCA-consensus characterization
  model for water scarcity footprint: assessing impacts of water
  consumption based on available water remaining (AWARE). *Int. J. Life
  Cycle Assess.*, 23(2), 368–378.
- Ertl, P., Knaus, W., & Zollitsch, W. (2016a). An approach to including
  protein quality when assessing the net contribution of livestock to
  human food supply. *Animal*, 10(11), 1883–1889.
- Ertl, P., Steinwidder, A., Schönauer, M., Krimberger, K., Knaus, W., &
  Zollitsch, W. (2016b). Net food production of different livestock: A
  national analysis for Austria including relative occupation of
  different land categories. *Die Bodenkultur*, 67(2), 91–103.
- European Commission (2022). *Commission Implementing Regulation (EU)
  2022/996*, Annex IX. Official Journal of the European Union.
- Ewan, R. C. (1989). Predicting the energy utilization of diets and
  feed ingredients by pigs. In Y. van der Honing & W. H. Close (Eds.),
  *Energy Metabolism of Farm Animals* (EAAP Publ. No. 43, pp. 215–218).
  Pudoc, Wageningen.
- Fan, J., McConkey, B., Janzen, H., Townley-Smith, L., & Wang, H.
  (2017). Harvest index–yield relationship for estimating crop residue
  in cold continental climates. *Field Crops Research*, 204, 153–157.
- FAO (2013). *Dietary protein quality evaluation in human nutrition*.
  FAO Food and Nutrition Paper 92, Rome.
- FAO & IIASA (2025). *Global Agro-Ecological Zoning version 5 (GAEZ
  v5)*. <https://data.apps.fao.org/gaez/> (CC BY 4.0).
- Hennessy, D. P., Shalloo, L., van Zanten, H. H. E., Schop, M., & de
  Boer, I. J. M. (2021). The net contribution of livestock to the supply
  of human edible protein: the case of Ireland. *The Journal of
  Agricultural Science*, 159(7–8), 463–471.
- INRAE, ADEME, & GIS REVALIM (2024). *ECOALIM v9 dataset (EF 3.1)*.
  <https://ecoalim.hub.inrae.fr/>
- IPCC (2019). *2019 Refinement to the 2006 IPCC Guidelines for National
  Greenhouse Gas Inventories*. Vol. 4, Ch. 11.
- Keshavarz Afshar, R., et al. (2026). Transparent and harmonized
  allocation factors for crop-processing co-products in U.S. dairy
  rations. *Int. J. Life Cycle Assess.*, 31.
  <https://doi.org/10.1007/s11367-026-02750-w>
- MAPA (2010). *Guía práctica de la fertilización racional de los
  cultivos en España* (Parte II, Cap. 22). MAPA (2024). *Anuario de
  Estadística Agraria*.
- Mottet, A., et al. (2017). More fuel than food: Global food security
  and the role of livestock feed. *Global Food Security*, 14, 1–8.
- Salcedo, G. (2020). Emisiones en la producción de forrajes de las
  explotaciones lecheras. *ITEA*, 116(4), 311–337.
- van Zanten, H. H. E., et al. (2016). Global food supply: land use
  efficiency of livestock systems. *Int. J. Life Cycle Assess.*, 21(5),
  747–758.
