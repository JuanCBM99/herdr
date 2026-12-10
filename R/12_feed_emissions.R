#' Calculate Feed Environmental Footprint (GHG Emissions and Water Use)
#'
#' Computes greenhouse gas emissions (total, fossil, and land-use change / deforestation)
#' and water deprivation footprint (m3 depriv., AWARE) resulting from animal feed consumption
#' based on the bundled EF 3.1 feed LCI table (`ecoalim.parquet`), combining INRAE/ADEME
#' ECOALIM v9, AGRIBALYSE v3.2 (Agriculture + Processing stages), cottonseed co-products
#' scaled via economic allocation from AGRIBALYSE v3.2 Cottonseed oil (Keshavarz Afshar
#' et al., 2026), whole-crop silages (Fan et al., 2017), and Spanish ryegrass/grassland
#' forages (MAPA 2010, IPCC 2019 Ch. 11, EU Reg. 2022/996 Annex IX, and Salcedo 2020).
#'
#' @param automatic_cycle Logical. If TRUE, uses the built-in model for automatic farm cycle calculation. Default is FALSE.
#' @param saveoutput Logical. If TRUE (default), results are saved to output folder.
#' @param data_dir Path to the directory containing input CSV/data files. Defaults to `"user_data"`.
#' @param DMI_df Optional precalculated DMI dataframe.
#' @param population_df Optional precalculated population dataframe.
#' @return Tibble containing feed environmental footprints by animal category,
#'   including total GHG (kg CO2e), fossil GHG, LUC GHG, and water consumption (m3).
#' @examples
#' \dontrun{
#' calculate_feed_emissions(saveoutput = FALSE, data_dir = "user_data")
#' }
#' @export
calculate_feed_emissions <- function(automatic_cycle = FALSE,
                                     saveoutput = TRUE,
                                     data_dir = "user_data",
                                     DMI_df = NULL,
                                     population_df = NULL) {
  message("[herdr] Calculating feed environmental footprint (GHG & water)...")

  # Load Reference Datasets
  ecoalim_path <- herdr_get_ecoalim_path(data_dir)
  if (is.null(ecoalim_path) || !file.exists(ecoalim_path)) {
    stop("Could not locate ecoalim.parquet in '", data_dir, "' or package extdata.")
  }
  ecoalim <- arrow::read_parquet(ecoalim_path)

  mapping_path <- file.path(data_dir, "mapping.csv")
  if (!file.exists(mapping_path)) {
    stop("Could not locate mapping.csv in '", data_dir, "'.")
  }
  name_mapping <- readr::read_csv(mapping_path, show_col_types = FALSE)

  feed_chars_path <- file.path(data_dir, "feed_characteristics.csv")
  if (!file.exists(feed_chars_path)) {
    stop("Could not locate feed_characteristics.csv in '", data_dir, "'.")
  }
  feed_chars_raw <- readr::read_csv(feed_chars_path, show_col_types = FALSE)

  # Clean Reference Tables
  feed_chars <- feed_chars_raw %>%
    dplyr::filter(!is.na(ingredient)) %>%
    dplyr::mutate(
      DM_pct = suppressWarnings(as.numeric(DM_pct)),
      land_type = if ("land_type" %in% names(.)) tolower(trimws(as.character(land_type))) else NA_character_
    ) %>%
    dplyr::select(ingredient, DM_pct, land_type) %>%
    dplyr::distinct(ingredient, .keep_all = TRUE)

  mapping_clean <- name_mapping %>%
    dplyr::mutate(
      economic_allocation = if ("economic_allocation" %in% names(.)) {
        suppressWarnings(as.numeric(economic_allocation))
      } else {
        1
      },
      kg_coproduct_per_1ton_maincrop = if ("kg_coproduct_per_1ton_maincrop" %in% names(.)) {
        suppressWarnings(as.numeric(kg_coproduct_per_1ton_maincrop))
      } else {
        1000
      }
    ) %>%
    dplyr::select(ingredient, agribalyse_name, economic_allocation, kg_coproduct_per_1ton_maincrop) %>%
    dplyr::distinct(ingredient, .keep_all = TRUE)

  ecoalim_clean <- ecoalim %>%
    dplyr::select(
      agribalyse_name = `Simapro LCI name`,
      ecoalim_feedstuff = Feedstuff,
      ecoalim_category = `Types of feedstuffs for livestock`,
      ef_climate_total = `Climate change - EF 3.1 (kg CO2 eq)`,
      ef_climate_fossil = `Climate change - Fossil (kg CO2 eq/kg)`,
      ef_climate_luc = `Climate change - Land use and LU change (kg CO2 eq/kg)`,
      ef_water = `Water use (m3 depriv.)`
    )

  # Load Upstream Operational Data
  if (is.null(DMI_df)) {
    DMI_df <- suppressMessages(calculate_DMI(saveoutput = FALSE, data_dir = data_dir))
  }
  if (nrow(DMI_df) == 0) {
    message("[herdr] No DMI data found. Returning empty structure.")
    return(dplyr::tibble())
  }
  DMI_df <- DMI_df %>%
    dplyr::distinct(dplyr::across(dplyr::any_of(c("farm_id", "region", "diet_tag", "subregion", "animal_tag"))), .keep_all = TRUE)

  if (is.null(population_df)) {
    population_df <- suppressMessages(calculate_population(automatic_cycle = automatic_cycle, saveoutput = FALSE, data_dir = data_dir))
  }

  diet_profiles <- herdr_read_input_csv(file.path(data_dir, "diet_profiles.csv"))
  diet_ingredients_raw <- herdr_read_input_csv(file.path(data_dir, "diet_ingredients.csv"))

  norm_diets <- herdr_normalize_diets(diet_profiles, diet_ingredients_raw)
  diet_profiles <- norm_diets$diets
  diet_ingredients_raw <- norm_diets$ingredients
  diet_join_keys <- norm_diets$diet_join_keys

  # 1 Validate Diet Categories and Ingredient Shares
  herdr_validate_diet_shares(diet_profiles, diet_ingredients_raw, diet_join_keys = diet_join_keys)

  # Merge Diets, Characteristics, Population and ECOALIM Factors
  pop_join_keys <- intersect(names(DMI_df), names(population_df))
  pop_join_keys <- pop_join_keys[!pop_join_keys %in% c("population", "n_heads", "n_standing_places")]

  pop_num_col <- if ("population" %in% names(population_df)) {
    "population"
  } else if ("n_heads" %in% names(population_df)) {
    "n_heads"
  } else {
    names(population_df)[which(sapply(population_df, is.numeric))[1]]
  }

  pop_clean <- population_df %>%
    dplyr::select(dplyr::all_of(pop_join_keys), population = dplyr::all_of(pop_num_col)) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(pop_join_keys)), .keep_all = TRUE)

  joined <- DMI_df %>%
    dplyr::inner_join(diet_profiles, by = diet_join_keys) %>%
    dplyr::inner_join(diet_ingredients_raw, by = diet_join_keys, relationship = "many-to-many") %>%
    dplyr::left_join(feed_chars, by = "ingredient") %>%
    dplyr::left_join(mapping_clean, by = "ingredient") %>%
    dplyr::left_join(ecoalim_clean, by = "agribalyse_name") %>%
    dplyr::left_join(pop_clean, by = pop_join_keys) %>%
    dplyr::mutate(
      population = tidyr::replace_na(suppressWarnings(as.numeric(population)), 0),
      share_factor = dplyr::case_when(
        ingredient_type == "forage" ~ forage_share / 100,
        ingredient_type == "concentrate" ~ concentrate_share / 100,
        ingredient_type == "milk" ~ milk_share / 100,
        ingredient_type == "milk_replacer" ~ milk_replacer_share / 100,
        TRUE ~ 0
      )
    )

  # Detect consumed ingredients without matching emission factor (active cohorts only)
  missing_factors <- joined %>%
    dplyr::filter(
      population > 0,
      share_factor > 0,
      as.numeric(ingredient_share) > 0,
      is.na(ef_climate_total),
      dplyr::coalesce(economic_allocation, 1) > 0,
      !ingredient_type %in% c("milk"),
      !dplyr::coalesce(land_type == "grassland_unconvertible", FALSE)
    ) %>%
    dplyr::select(ingredient) %>%
    dplyr::distinct()

  if (nrow(missing_factors) > 0) {
    warning(
      "[herdr] Feed emissions disclaimer: No ECOALIM emission factor found for: ",
      paste(missing_factors$ingredient, collapse = ", "),
      ". Set their footprints to 0. Please map them in 'mapping.csv' if available.",
      call. = FALSE
    )
  }

  # Calculate Feed Consumption and Footprints
  calc <- joined %>%
    dplyr::mutate(
      DM_pct = dplyr::case_when(
        ingredient_type == "forage" ~ 100,
        is.na(DM_pct) | DM_pct <= 0 ~ 100,
        TRUE ~ DM_pct
      ),
      coproduct_mass_fraction = dplyr::if_else(
        !is.na(kg_coproduct_per_1ton_maincrop) & kg_coproduct_per_1ton_maincrop > 0,
        kg_coproduct_per_1ton_maincrop / 1000,
        1
      ),
      # Apply economic & mass allocation when a co-product (EA < 1) is mapped to a raw parent crop LCI
      # (avoiding double-allocation for LCIs that are already co-products in ECOALIM/Agribalyse)
      lci_alloc_factor = dplyr::if_else(
        !is.na(economic_allocation) & economic_allocation < 1 &
          ecoalim_category %in% c("Cereal grains", "Legumes and oilseeds"),
        economic_allocation / coproduct_mass_fraction,
        1
      ),
      ef_climate_total = ef_climate_total * lci_alloc_factor,
      ef_climate_fossil = ef_climate_fossil * lci_alloc_factor,
      ef_climate_luc = ef_climate_luc * lci_alloc_factor,
      ef_water = ef_water * lci_alloc_factor,
      annual_dmi_kg_head = (DMI_kgday * 365) * share_factor * (as.numeric(ingredient_share) / 100),
      annual_fresh_kg_head = annual_dmi_kg_head / (DM_pct / 100),
      annual_dmi_kg_herd = annual_dmi_kg_head * population,
      annual_fresh_kg_herd = annual_fresh_kg_head * population,
      feed_CO2e_herd_kg = annual_fresh_kg_herd * dplyr::coalesce(ef_climate_total, 0),
      feed_CO2e_fossil_herd_kg = annual_fresh_kg_herd * dplyr::coalesce(ef_climate_fossil, 0),
      feed_CO2e_luc_herd_kg = annual_fresh_kg_herd * dplyr::coalesce(ef_climate_luc, 0),
      feed_water_herd_m3 = annual_fresh_kg_herd * dplyr::coalesce(ef_water, 0)
    )

  # Aggregate Summary by Animal Tag
  summary_by_animal <- calc %>%
    dplyr::group_by(farm_id, region, subregion, animal_tag, animal_type, animal_subtype, population) %>%
    dplyr::summarise(
      feed_dmi_kg_year = sum(annual_dmi_kg_herd, na.rm = TRUE),
      feed_fresh_kg_year = sum(annual_fresh_kg_herd, na.rm = TRUE),
      feed_CO2e_total_kg_year = sum(feed_CO2e_herd_kg, na.rm = TRUE),
      feed_CO2e_fossil_kg_year = sum(feed_CO2e_fossil_herd_kg, na.rm = TRUE),
      feed_CO2e_luc_kg_year = sum(feed_CO2e_luc_herd_kg, na.rm = TRUE),
      feed_water_m3_year = sum(feed_water_herd_m3, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      feed_CO2e_per_head_year = dplyr::if_else(population > 0, feed_CO2e_total_kg_year / population, 0),
      feed_water_per_head_year = dplyr::if_else(population > 0, feed_water_m3_year / population, 0)
    )

  if (saveoutput) {
    if (!dir.exists("output")) dir.create("output", recursive = TRUE)

    # Detailed ingredient breakdown
    ingredient_report <- calc %>%
      dplyr::select(
        farm_id, region, subregion, animal_tag, animal_type, animal_subtype, population,
        ingredient_type, ingredient, agribalyse_name, ecoalim_feedstuff,
        ingredient_share_pct = ingredient_share, DM_pct,
        annual_dmi_kg_head, annual_fresh_kg_head,
        annual_fresh_kg_herd,
        ef_climate_total_kgCO2e_kg = ef_climate_total,
        ef_climate_fossil_kgCO2e_kg = ef_climate_fossil,
        ef_climate_luc_kgCO2e_kg = ef_climate_luc,
        ef_water_m3_kg = ef_water,
        feed_CO2e_herd_kg, feed_CO2e_fossil_herd_kg, feed_CO2e_luc_herd_kg, feed_water_herd_m3
      )

    herdr_save_output(ingredient_report, "output/feed_emissions_by_ingredient.csv", TRUE)
    herdr_save_output(summary_by_animal, "output/feed_emissions_summary.csv", TRUE)
  }

  summary_by_animal
}
