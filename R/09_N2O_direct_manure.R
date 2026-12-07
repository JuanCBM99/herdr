#' Calculate direct N2O emissions from manure
#'
#' Computes direct N2O emissions based on nitrogen excretion logic,
#' emission factors, management system, and climate (IPCC Eq 10.25).
#' @param automatic_cycle Logical. If TRUE, uses the built-in model for automatic farm cycle calculation. Default is FALSE.
#' @param saveoutput Logical. If TRUE (default), results are saved to output folder.
#' @param data_dir Path to the directory containing input CSV/data files. Defaults to `"user_data"`.
#' @param ge_df Optional precalculated Gross Energy dataframe.
#' @param cp_df Optional precalculated weighted nutritional variables dataframe.
#' @param pop_df Optional precalculated population dataframe.
#' @param neg_df Optional precalculated NEg dataframe.
#' @param dmi_df Optional precalculated DMI dataframe.
#' @return A tibble with daily nitrogen intake (\code{N_intake_kgheadday}), daily nitrogen
#'   retention (\code{N_retention_kg_day}), annual nitrogen excretion (\code{N_excreted_kgheadyear},
#'   kg N/head/year), \code{EF3}, and direct manure N2O emissions (\code{direct_N2O_kgyear},
#'   kg N2O/year) by cohort and management system.
#' @examples
#' \dontrun{
#' calculate_N2O_direct_manure(saveoutput = FALSE, data_dir = "user_data")
#' }
#' @export
calculate_N2O_direct_manure <- function(automatic_cycle = FALSE, saveoutput = TRUE, data_dir = "user_data",
                                        ge_df = NULL, cp_df = NULL, pop_df = NULL, neg_df = NULL, dmi_df = NULL) {
  message("Calculating direct N2O emissions from manure...")

  # --- 1. Data Loading ---
  cat_csv <- herdr_read_input_csv(
    file.path(data_dir, "ruminant_definitions.csv"),
    optional = TRUE,
    empty_cols = c("farm_id", "region", "subregion", "animal_tag", "milk_yield_kg_year", "fat_content_pct", "protein_content_pct")
  )
  weights_csv <- herdr_read_input_csv(
    file.path(data_dir, "livestock_weights.csv"),
    optional = TRUE,
    empty_cols = c(
      "farm_id", "region", "subregion", "animal_tag", "initial_weight_kg", "final_weight_kg",
      "productive_period_days", "sows_gestation_days", "sows_lactation_days",
      "piglet_birth_weight_kg", "piglet_weaning_weight_kg"
    )
  )
  user_manure <- herdr_read_manure_table(file.path(data_dir, "manure_management.csv"))
  ipcc_master <- herdr_read_manure_table(file.path(data_dir, "ipcc_mm.csv"))
  mono_csv <- herdr_read_input_csv(
    file.path(data_dir, "monogastric_definitions.csv"),
    optional = TRUE,
    empty_cols = c(
      "farm_id", "region", "subregion", "animal_tag",
      "eggs_per_year", "egg_weight_g", "piglets_born", "piglets_suckling"
    )
  )

  # Calculate daily egg mass internally for IPCC N retention: (eggs_per_year / 365) * egg_weight_g
  mono_csv$egg_mass_g_day <- herdr_calc_egg_mass_g_day(mono_csv)

  if (is.null(cp_df)) cp_df <- suppressMessages(calculate_weighted_variable(saveoutput = FALSE, data_dir = data_dir))
  if (is.null(ge_df)) ge_df <- suppressMessages(calculate_ge(saveoutput = FALSE, data_dir = data_dir, de_df = cp_df))
  if (is.null(pop_df)) pop_df <- suppressMessages(calculate_population(automatic_cycle = automatic_cycle, saveoutput = FALSE, data_dir = data_dir))
  if (is.null(neg_df)) {
    neg_df <- if ("NEg_MJday" %in% names(ge_df)) {
      ge_df
    } else {
      suppressMessages(calculate_NEg(saveoutput = FALSE, data_dir = data_dir))
    }
  }
  if (is.null(dmi_df)) dmi_df <- suppressMessages(calculate_DMI(saveoutput = FALSE, data_dir = data_dir, ge_req = ge_df, diet_char = cp_df))

  join_keys <- c("farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype")

  # --- 2. Validations ---
  herdr_validate_manure_systems(user_manure, ipcc_master, animal_metadata = ge_df)
  herdr_validate_manure_allocation(user_manure)
  herdr_validate_manure_coverage(pop_df, user_manure)

  # --- 3. Master Dataset Construction & Joins ---

  results <- ge_df %>%
    dplyr::select(dplyr::all_of(join_keys), GE_MJday) %>%
    dplyr::left_join(
      cp_df %>% dplyr::select(dplyr::all_of(join_keys), CP_pct),
      by = join_keys
    ) %>%
    dplyr::left_join(
      pop_df %>% dplyr::select(dplyr::all_of(join_keys), population),
      by = join_keys
    ) %>%
    dplyr::left_join(
      dmi_df %>% dplyr::select(dplyr::all_of(join_keys), DMI_kgday),
      by = join_keys
    ) %>%
    dplyr::left_join(
      (if ("protein_content_pct" %in% names(cat_csv)) {
        cat_csv %>% dplyr::select(farm_id, region, subregion, animal_tag, milk_yield_kg_year, fat_content_pct, protein_content_pct)
      } else {
        cat_csv %>%
          dplyr::select(farm_id, region, subregion, animal_tag, milk_yield_kg_year, fat_content_pct) %>%
          dplyr::mutate(protein_content_pct = 0)
      }),
      by = c("farm_id", "region", "subregion", "animal_tag")
    ) %>%
    # Read structural fields matching livestock_weights.csv
    dplyr::left_join(
      weights_csv %>%
        dplyr::select(dplyr::any_of(c(
          "farm_id", "region", "subregion", "animal_tag", "initial_weight_kg", "final_weight_kg",
          "productive_period_days", "sows_gestation_days", "sows_lactation_days",
          "piglet_birth_weight_kg", "piglet_weaning_weight_kg"
        ))),
      by = c("farm_id", "region", "subregion", "animal_tag")
    ) %>%
    # Read biological fields matching monogastric_definitions.csv
    dplyr::left_join(
      mono_csv %>%
        dplyr::select(farm_id, region, subregion, animal_tag, egg_mass_g_day, piglets_born, piglets_suckling),
      by = c("farm_id", "region", "subregion", "animal_tag")
    ) %>%
    dplyr::left_join(
      neg_df %>%
        dplyr::select(farm_id, region, subregion, animal_tag, NEg_MJday),
      by = c("farm_id", "region", "subregion", "animal_tag")
    ) %>%
    dplyr::left_join(
      user_manure %>%
        dplyr::select(
          farm_id, region, subregion, animal_tag,
          system_base, management_months, system_climate,
          system_subclimate, climate_zone, system_variant,
          climate_moisture, allocation
        ),
      by = c("farm_id", "region", "subregion", "animal_tag")
    ) %>%
    dplyr::left_join(
      ipcc_master %>%
        dplyr::select(
          system_base, management_months, system_climate,
          system_subclimate, climate_zone, system_variant,
          climate_moisture, animal_type, animal_subtype, EF3
        ),
      by = c(
        "system_base", "management_months", "system_climate",
        "system_subclimate", "climate_zone", "system_variant",
        "climate_moisture", "animal_type", "animal_subtype"
      )
    )

  for (col in c("sows_gestation_days", "sows_lactation_days", "piglet_birth_weight_kg", "piglet_weaning_weight_kg")) {
    if (!col %in% names(results)) results[[col]] <- 0
  }

  na_ef3 <- !is.na(results$system_base) & is.na(suppressWarnings(as.numeric(results$EF3))) &
    tidyr::replace_na(suppressWarnings(as.numeric(results$population)), 0) > 0 &
    tidyr::replace_na(suppressWarnings(as.numeric(results$allocation)), 0) > 0
  if (any(na_ef3)) {
    pairs <- unique(sprintf("%s (%s)", results$animal_tag[na_ef3], results$system_base[na_ef3]))
    warning("[herdr] No IPCC default EF3 in 'ipcc_mm.csv' for ", paste(pairs, collapse = ", "),
            "; assuming 0 direct manure N2O.", call. = FALSE)
  }

  # --- 4. Calculations ---
  results <- results %>%
    dplyr::mutate(
      dplyr::across(
        c(
          GE_MJday, CP_pct, population, DMI_kgday, milk_yield_kg_year, fat_content_pct, protein_content_pct,
          initial_weight_kg, final_weight_kg, productive_period_days, sows_gestation_days, sows_lactation_days,
          piglets_born, piglets_suckling, egg_mass_g_day, piglet_birth_weight_kg, piglet_weaning_weight_kg, NEg_MJday, allocation, EF3
        ),
        ~ tidyr::replace_na(suppressWarnings(as.numeric(.)), 0)
      ),
      daily_milk = milk_yield_kg_year / 365,
      daily_gain = dplyr::if_else(
        productive_period_days > 0,
        (final_weight_kg - initial_weight_kg) / productive_period_days,
        0
      ),
      milk_protein = dplyr::case_when(
        protein_content_pct > 0 ~ protein_content_pct,
        fat_content_pct > 0 ~ 1.9 + 0.4 * fat_content_pct,
        TRUE ~ 3.3
      ),

      # [IPCC 2019] Dynamic Ngain growth factor selector based on final body weight (Table 10.20B)
      ipcc_swine_n_gain_factor = dplyr::case_when(
        tolower(animal_type) == "swine" & final_weight_kg <= 7 ~ 0.031,
        tolower(animal_type) == "swine" & final_weight_kg <= 20 ~ 0.028,
        tolower(animal_type) == "swine" & final_weight_kg <= 40 ~ 0.025,
        tolower(animal_type) == "swine" & final_weight_kg <= 80 ~ 0.024,
        tolower(animal_type) == "swine" & final_weight_kg > 80 ~ 0.021,
        TRUE ~ 0
      ),

      # [IPCC 2019] Annualized Fertility Rate (FR) based on productive timeline days
      ipcc_swine_fr = dplyr::if_else(productive_period_days > 0, 365 / productive_period_days, 0),

      # [IPCC 2019] Sow body weight change from parturition to parturition (Skg)
      ipcc_swine_Skg = dplyr::if_else(
        tolower(animal_type) == "swine" & piglets_born > 0,
        ((piglets_born * piglet_birth_weight_kg) / 0.806),
        0
      ),

      # [IPCC 2019] Eq 10.33a: Mother sow body tissue annual nitrogen retention (kg N/animal/year)
      ipcc_swine_N_gain_sow = 0.025 * ipcc_swine_fr * ipcc_swine_Skg,

      # [IPCC 2019] Eq 10.33b: Exported nitrogen content inside weaned piglets annual pool (kg N/animal/year)
      ipcc_swine_N_weaned_piglets = dplyr::if_else(
        tolower(animal_type) == "swine" & piglets_suckling > 0,
        (0.025 * piglets_suckling * ipcc_swine_fr * pmax(0, piglet_weaning_weight_kg - piglet_birth_weight_kg) / 0.98),
        0
      ),

      # Daily Nitrogen Feed Intake (kg N / animal / day)
      N_intake_kgheadday = dplyr::if_else(
        tolower(animal_type) %in% c("poultry", "swine"),
        DMI_kgday * (CP_pct / 100 / 6.25),
        (GE_MJday / 18.45) * (CP_pct / 100 / 6.25)
      ),

      # --- Unified Daily Nitrogen Retention Switch (kg N / animal / day) ---
      N_retention_kg_day = dplyr::case_when(
        # Poultry lifecycle retention rate (Layers)
        tolower(animal_type) == "poultry" & egg_mass_g_day > 0 ~
          (0.028 * pmax(0, daily_gain)) + ((0.0185 * egg_mass_g_day) / 1000),

        # Poultry lifecycle retention rate (Pullets and Broilers)
        tolower(animal_type) == "poultry" & productive_period_days > 0 ~
          (pmax(0, final_weight_kg - initial_weight_kg) * 0.028) / productive_period_days,

        # Small Ruminants baseline retention rate (IPCC 2019 Table 10.20 Option 1: 10% of N intake)
        tolower(animal_type) %in% c("sheep", "goat") ~ 0.10 * N_intake_kgheadday,

        # IPCC 2019 SWINE Scenario 1: Active Reproductora Mothers (Switch activated by gestation/lactation days)
        tolower(animal_type) == "swine" & (sows_gestation_days > 0 | sows_lactation_days > 0) ~
          (ipcc_swine_N_gain_sow + ipcc_swine_N_weaned_piglets) / 365,

        # IPCC 2019 SWINE Scenario 2: Standard Growing Animals (Switch activated when lifecycle phase days are 0)
        tolower(animal_type) == "swine" & productive_period_days > 0 & sows_gestation_days == 0 & sows_lactation_days == 0 ~
          (pmax(0, final_weight_kg - initial_weight_kg) * ipcc_swine_n_gain_factor) / productive_period_days,

        # Cattle: milk protein retention + tissue growth retention (IPCC 2019 Eq. 10.33)
        tolower(animal_type) == "cattle" ~
          dplyr::if_else(daily_milk > 0, (daily_milk * (milk_protein / 100)) / 6.38, 0) +
          dplyr::if_else(
            daily_gain > 0 & NEg_MJday > 0,
            (daily_gain * pmax(0, 268 - (7.03 * NEg_MJday / daily_gain)) / 1000) / 6.25,
            0
          ),
        TRUE ~ 0
      ),
      N_retention_kg_day = pmax(0, N_retention_kg_day),

      # Annual Nitrogen Excretion (kg N / animal / year) [IPCC Eq 10.31a]
      N_excreted_kgheadyear = pmax(0, (N_intake_kgheadday - N_retention_kg_day) * 365),

      # Direct nitrous oxide emissions per active block system (kg N2O / year)
      direct_N2O_kgyear = population * N_excreted_kgheadyear * allocation * EF3 * (44 / 28)
    )

  # Physical mass conservation check: Nitrogen retention cannot exceed Nitrogen intake
  # Only evaluate active cohorts (population > 0) so inactive template rows do not abort a run.
  imbalanced_n <- results %>%
    dplyr::filter(population > 0, N_retention_kg_day > N_intake_kgheadday + 1e-4) %>%
    dplyr::distinct(farm_id, region, subregion, animal_tag, .keep_all = TRUE)

  if (nrow(imbalanced_n) > 0) {
    details <- paste0(
      imbalanced_n$animal_tag,
      " (intake = ", round(imbalanced_n$N_intake_kgheadday, 4),
      " kg N/day, retention = ", round(imbalanced_n$N_retention_kg_day, 4),
      " kg N/day)",
      collapse = ", "
    )
    stop("Biological Imbalance Error: Daily nitrogen retention exceeds daily nitrogen intake for: ",
      details, ". An animal cannot retain more nitrogen than it ingests. Check crude protein (CP%) or production rates.",
      call. = FALSE
    )
  }

  # --- 5. Final Formatting ---
  results <- results %>%
    dplyr::select(
      dplyr::all_of(join_keys),
      system_base, management_months, system_variant, climate_moisture, climate_zone, system_climate,
      system_subclimate, allocation, ipcc_swine_N_weaned_piglets, ipcc_swine_Skg, ipcc_swine_N_gain_sow, ipcc_swine_fr,
      N_intake_kgheadday, N_retention_kg_day, N_excreted_kgheadyear, EF3, population, direct_N2O_kgyear
    )

  # --- 6. Save Output ---
  if (isTRUE(saveoutput)) {
    if (!dir.exists("output")) dir.create("output")
    readr::write_csv(results, "output/N2O_direct_manure.csv")
    message("[herdr] Saved output to output/N2O_direct_manure.csv")
  }

  return(results)
}
