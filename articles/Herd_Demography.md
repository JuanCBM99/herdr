# Herd Demography & Manure Pathways

This guide documents two core scenario configuration topics: herd
population modeling
([`calculate_population()`](https://juancbm99.github.io/herdr/reference/calculate_population.md))
and valid IPCC manure management pathways (`manure_management.csv`).

## Part 1: Herd Demography

### Manual Census vs. Automatic Cycle

[`calculate_population()`](https://juancbm99.github.io/herdr/reference/calculate_population.md)
supports two modes:

``` r

# Manual census (default): uses headcounts declared in livestock_census.csv
calculate_population(automatic_cycle = FALSE)

# Automatic biological cycle: derives replacements and offspring from mature breeders
calculate_population(automatic_cycle = TRUE)
```

- Use **`automatic_cycle = FALSE`** when you already have observed herd
  records or Average Annual Population (AAP) counts for every cohort.
- Use **`automatic_cycle = TRUE`** for scenario or prospective modeling
  where you declare only mature breeding stock in `livestock_census.csv`
  and let `herdr` close the herd balance automatically.

### Universal Demographic Flow

In automatic mode, every species follows the same conservation logic:

1.  Start from the mature breeding base declared in
    `livestock_census.csv`.
2.  Compute annual offspring born (or hatching eggs) from species
    reproductive rates.
3.  Retain the annual replacement flow required to maintain mature stock
    (`replacement_rate`).
4.  Route surplus offspring (`annual_births - annual_replacements`) to
    growing and fattening/slaughter cohorts.
5.  Convert annual cohort throughput into standing headcount using IPCC
    Average Annual Population (Vol. 4, Ch. 10, Eq. 10.1):

``` math
\text{AAP} = \text{Annual Cohort Throughput} \times \frac{\text{productive\_period\_days}}{365}
```

Because surplus slaughter counts are calculated from *annual* births
minus *annual* replacement inflows, changing a replacement cohort’s
rearing duration never distorts commercial slaughter numbers.

### Species-Specific Rules

| Species | Breeding Base (`livestock_census.csv`) | Reproduction Driver | Replacement Logic | Slaughter / Growing Flow |
|:---|:---|:---|:---|:---|
| **Cattle** | `mature_dairy_cattle`, `mature_beef_cattle`, `mature_beef_bull` | `pregnancy_rate` (50:50 sex split) | Two tiers: replacement calves + yearlings (both AAP-scaled; female only in dairy, both sexes in beef) | Dairy surplus $`\to`$`feedlot_calves_*` (`slaughter`). Beef surplus $`\to`$`beef_calves_*` (`growing`) $`\to`$`beef_fattening_*` (`slaughter`), each requiring explicit `productive_period_days`. |
| **Sheep & Goats** | `mature_sheep_*`, `mature_goat_*` | `pr_sheep_goat` $`\times`$$`(365 / \text{productive\_period\_days})`$ | Single replacement cohort per sex, AAP-scaled | Surplus $`\to`$ slaughter lambs / kids (`slaughter`), AAP-scaled. |
| **Swine** | `breeder_sows`, `boars` | `piglets_suckling` $`\times`$$`(365 / \text{productive\_period\_days})`$*(falls back to $`0.85 \times \text{piglets\_born}`$, default `12.0`)* | Female gilts (`replacement_sows`), AAP-scaled (boars sourced externally) | Surplus $`\to`$`fattening_pigs` (`slaughter`), AAP-scaled. |
| **Poultry** | `laying_hens`, `free_range_laying_hens`, `breeder_meat_hens` | `eggs_per_year` $`\times`$`fertility_rate` | All-in/all-out batch turnover ($`365 / \text{productive\_period\_days}`$) or explicit `replacement_rate` | Meat breeder chicks $`\to`$`broilers` (`slaughter`), AAP-scaled. If `broilers` has a positive count in `livestock_census.csv`, that manual count is preserved without overwriting. |

When `replacement_rate` is omitted in `automatic_cycle = TRUE`, `herdr`
applies species defaults (`0.27` dairy cows, `0.15` beef cows, `0.125`
beef bulls, `0.30` ewes/does, `0.23`–`0.25` rams/bucks, `0.25` sows,
`0.30` boars); explicit CSV values (including `0`) always take
precedence.

### Role of `productive_period_days`

In `livestock_weights.csv`, `productive_period_days` serves three
distinct roles depending on the cohort:

1.  **Breeding females (ewes, does, sows):** inter-parturition interval
    in days (e.g., `149` days for sows $`\approx 2.45`$ farrowings/yr;
    `200`–`365` days for ewes/does). For mature cows, births are
    governed directly by `pregnancy_rate`.
2.  **Laying hens and poultry breeders:** commercial laying cycle
    duration until flock depopulation (e.g., `511` days for layers,
    `301` days for meat breeders).
3.  **Growing, fattening, and replacement cohorts (all species):** phase
    duration (days on feed). Used for both AAP scaling and Average Daily
    Gain
    ($`\text{ADG} = (\text{BW}_{\text{final}} - \text{BW}_{\text{initial}}) / \text{productive\_period\_days}`$).

## Part 2: Manure Management Pathways

Manure $`\text{CH}_4`$ and direct/indirect $`\text{N}_2\text{O}`$
emissions depend on exact matches between `manure_management.csv` and
the IPCC master matrix `ipcc_mm.csv`.

Two rules always apply:

1.  **Allocation sum:** within every cohort (`farm_id`, `animal_tag`,
    `region`, `subregion`), `allocation` must sum to `1.0` (e.g.,
    `0.583` liquid slurry + `0.417` pasture for 7 months indoors / 5
    months grazing).
2.  **Strict lowercase:** all system, variant, climate, and moisture
    descriptors must be lowercase (e.g., `zone_dry`).

### Storage-Duration Systems (`MCF` depends on storage months and climate)

| `system_base` | Valid `system_variant` | `management_months` | `system_climate` | `system_subclimate` | `climate_zone` | `climate_moisture` |
|:---|:---|:--:|:--:|:--:|:---|:--:|
| `liquid_slurry` | `with_natural_crust_cover`, `without_natural_crust_cover`, `with_cover` | `1`, `3`, `4`, `6`, `12` | `cool` / `warm` | `boreal`, `temperate`, `tropical` | `zone_dry`, `zone_moist` (+ `zone_wet`, `zone_montane` in tropical) | `dry`, `wet` |
| `pit_storage` | `below_animal_confinements` | `1`, `3`, `4`, `6`, `12` | `cool` / `warm` | `boreal`, `temperate`, `tropical` | `zone_dry`, `zone_moist` (+ `zone_wet`, `zone_montane` in tropical) | `dry`, `wet` |
| `anaerobic_lagoon` | `uncovered` | *(blank)* | `cool` / `warm` | `boreal`, `temperate`, `tropical` | `zone_dry`, `zone_moist` (+ `zone_wet`, `zone_montane` in tropical) | `dry`, `wet` |
| `deep_bedding` | `active_mixing`, `no_mixing` | `>1` | `cool` / `warm` | `boreal`, `temperate`, `tropical` | `zone_dry`, `zone_moist` (+ `zone_wet`, `zone_montane` in tropical) | `dry`, `wet` |
| `deep_bedding` | `active_mixing`, `no_mixing` | `<1` | `cool`, `temperate`, `warm` | *(blank)* | *(blank)* | `default` |

*(Note: `boreal` applies only under `cool`; `tropical` applies only
under `warm`.)*

### Standard Systems (Climate-Only)

Leave `management_months`, `system_subclimate`, and `climate_zone`
blank:

| `system_base` | Valid `system_variant` | `system_climate` | `climate_moisture` |
|:---|:---|:---|:--:|
| `solid_storage` | `additives`, `bulking_agent_addition`, `covered_compacted`, or *(blank)* | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |
| `composting` | `intensive_windrow`, `passive_windrow`, `static_pile`, `vessel` | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |
| `anaerobic_digester` | `low_leakage_open_storage`, `low_leak_high_gastight`, `low_leak_low_gastight`, `high_leakage_open_storage`, `high_leakage_high_gastight`, `high_leakage_low_gastight` | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |
| `aerobic_treatment` | `forced_aeration`, `natural_aeration` | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |
| `poultry_manure` | `with_litter`, `without_litter` | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |
| `pasture_range_paddock`, `daily_spread`, `dry_lot`, `burned_for_fuel` | *(blank)* | `cool`, `temperate`, `warm` | `default`, `dry`, `wet` |

### Climate & Moisture Conventions

- **`system_climate` (IPCC 2019 Vol. 4, Ch. 10, Table 10.17):**
  - *Storage-duration systems* (`liquid_slurry`, `pit_storage`,
    `anaerobic_lagoon`, `deep_bedding` `>1`): `system_climate` uses two
    tiers (`cool` vs. `warm`) paired with `system_subclimate` (`cool` +
    `boreal`; `cool` + `temperate` for cool temperate \< 15 °C; `warm` +
    `temperate` for warm temperate 15–25 °C; `warm` + `tropical` for \>
    25 °C).
  - *Standard climate-only systems* (`solid_storage`, `composting`,
    `pasture_range_paddock`, `deep_bedding` `<1`, etc.):
    `system_climate` directly takes `cool` (\< 15 °C), `temperate`
    (15–25 °C), or `warm` (\> 25 °C), with `system_subclimate` left
    blank.
- **`climate_moisture`:** match `zone_wet` / `zone_moist` /
  `zone_montane` to `wet` and `zone_dry` to `dry`. For standard systems,
  IPCC 2019 distinguishes `EF4` volatilization factors between `wet`
  (`0.014`), `dry` (`0.005`), and `default` (`0.010`).

For the full mathematical equations ($`VS`$, $`B_0`$, $`MCF`$, $`EF_3`$,
$`EF_4`$, $`EF_5`$), see [Methodology &
Equations](https://juancbm99.github.io/herdr/articles/Theoretical_basis.md).
