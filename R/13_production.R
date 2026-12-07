#' Calculate Total Livestock Production
#'
#' Computes total production of milk, meat, eggs, and fibre in physical units
#' (fresh milk, FPCM, live weight, carcass weight) and nutritional units
#' (kg of edible protein, DIAAS-adjusted human-digestible protein, and fibre)
#' based on FAO/GLEAM (Equations 9.1 to 9.5), IDF standards, and Ertl et al.
#' (2016b, Table 5; FAO 2013 0.5-3 yr child scoring pattern, untruncated).
#'
#' @param automatic_cycle Logical. If TRUE, uses the built-in model for automatic farm cycle calculation. Default is FALSE.
#' @param saveoutput Logical. If TRUE (default), results are saved to output folder.
#' @param data_dir Path to the directory containing input CSV/data files. Defaults to "user_data".
#' @param pop_df Optional precalculated population dataframe.
#' @return Tibble with annual animal production per cohort, including physical outputs
#'   (\code{milk_fresh_kg}, \code{milk_FPCM_kg}, \code{meat_live_weight_kg},
#'   \code{meat_carcass_weight_kg}, \code{egg_fresh_kg}, \code{wool_kg}), edible protein
#'   (\code{milk_protein_kg}, \code{meat_protein_kg}, \code{egg_protein_kg},
#'   \code{total_protein_kg}, kg/year), and DIAAS-adjusted human-digestible animal protein
#'   (\code{total_HDP_kg}, kg HDP/year).
#' @examples
#' \dontrun{
#' calculate_production(saveoutput = FALSE, data_dir = "user_data")
#' }
#' @export
calculate_production <- function(automatic_cycle = FALSE, saveoutput = TRUE, data_dir = "user_data",
                                 pop_df = NULL) {
  message("[herdr] Calculating total livestock production (physical products & protein)...")

  join_keys <- c("farm_id", "region", "subregion", "animal_tag")

  # --- 1. Load Data Assets ---

  # FIX: Select only necessary columns from population to prevent .x and .y suffixes later
  if (is.null(pop_df)) {
    pop_df <- suppressMessages(calculate_population(automatic_cycle = automatic_cycle, saveoutput = FALSE, data_dir = data_dir))
  }
  pop_df <- pop_df %>%
    dplyr::select(dplyr::all_of(join_keys), population) %>%
    dplyr::distinct()

  weights_file <- file.path(data_dir, "livestock_weights.csv")
  weights <- if (file.exists(weights_file)) herdr_read_input_csv(weights_file) else tibble::tibble()

  ruminants_file <- file.path(data_dir, "ruminant_definitions.csv")
  ruminants <- if (file.exists(ruminants_file)) herdr_read_input_csv(ruminants_file) else tibble::tibble()

  monogastrics_file <- file.path(data_dir, "monogastric_definitions.csv")
  monogastrics <- if (file.exists(monogastrics_file)) herdr_read_input_csv(monogastrics_file) else tibble::tibble()

  # Consolidate Definitions
  if (nrow(ruminants) > 0) {
    if (!"production_role" %in% names(ruminants)) {
      stop(paste0(
        "Data Error: Missing required column 'production_role' in '", ruminants_file,
        "'. Valid options: 'mature', 'replacement', 'growing', 'slaughter'."
      ), call. = FALSE)
    }
    ruminants$production_role <- tolower(trimws(as.character(ruminants$production_role)))
    ruminants$animal_subtype <- tolower(trimws(as.character(ruminants$animal_subtype)))

    active_rum <- ruminants[!is.na(ruminants$animal_type) & trimws(as.character(ruminants$animal_type)) != "", , drop = FALSE]
    if (nrow(active_rum) > 0) {
      bad_role <- active_rum$animal_tag[is.na(active_rum$production_role) | !active_rum$production_role %in% c("mature", "replacement", "growing", "slaughter")]
      if (length(bad_role) > 0) {
        stop(paste0(
          "Data Error: Invalid 'production_role' in '", ruminants_file, "' for cohort(s): ",
          paste(unique(bad_role), collapse = ", "),
          ". Must be strictly 'mature', 'replacement', 'growing', or 'slaughter'."
        ), call. = FALSE)
      }
      bad_sub <- active_rum$animal_tag[is.na(active_rum$animal_subtype) | !active_rum$animal_subtype %in% c("dairy", "meat")]
      if (length(bad_sub) > 0) {
        stop(paste0(
          "Data Error: Invalid 'animal_subtype' in '", ruminants_file, "' for cohort(s): ",
          paste(unique(bad_sub), collapse = ", "),
          ". Must be strictly 'dairy' or 'meat'."
        ), call. = FALSE)
      }
    }

    if (!"protein_content_pct" %in% names(ruminants)) {
      ruminants$protein_content_pct <- 0
    }

    if (!"replacement_rate" %in% names(ruminants)) {
      ruminants$replacement_rate <- NA_real_
    }

    ruminants_clean <- ruminants %>%
      dplyr::select(dplyr::all_of(join_keys), animal_type, animal_subtype, milk_yield_kg_year, fat_content_pct, protein_content_pct, wool_yield_kg_year, production_role, replacement_rate) %>%
      dplyr::mutate(
        replacement_rate = suppressWarnings(as.numeric(replacement_rate)),
        has_replacement_rate = !is.na(replacement_rate),
        dplyr::across(c(milk_yield_kg_year, fat_content_pct, protein_content_pct, wool_yield_kg_year), ~ tidyr::replace_na(suppressWarnings(as.numeric(.)), 0)),
        egg_mass_g_day = 0
      )
  } else {
    ruminants_clean <- tibble::tibble()
  }

  if (nrow(monogastrics) > 0) {
    if (!"production_role" %in% names(monogastrics)) {
      stop(paste0(
        "Data Error: Missing required column 'production_role' in '", monogastrics_file,
        "'. Valid options: 'mature', 'replacement', 'growing', 'slaughter'."
      ), call. = FALSE)
    }
    monogastrics$production_role <- tolower(trimws(as.character(monogastrics$production_role)))
    monogastrics$animal_subtype <- tolower(trimws(as.character(monogastrics$animal_subtype)))

    active_mono <- monogastrics[!is.na(monogastrics$animal_type) & trimws(as.character(monogastrics$animal_type)) != "", , drop = FALSE]
    if (nrow(active_mono) > 0) {
      bad_role_m <- active_mono$animal_tag[is.na(active_mono$production_role) | !active_mono$production_role %in% c("mature", "replacement", "growing", "slaughter")]
      if (length(bad_role_m) > 0) {
        stop(paste0(
          "Data Error: Invalid 'production_role' in '", monogastrics_file, "' for cohort(s): ",
          paste(unique(bad_role_m), collapse = ", "),
          ". Must be strictly 'mature', 'replacement', 'growing', or 'slaughter'."
        ), call. = FALSE)
      }
      a_type_m <- tolower(trimws(as.character(active_mono$animal_type)))
      bad_swine <- active_mono$animal_tag[a_type_m == "swine" & (is.na(active_mono$animal_subtype) | active_mono$animal_subtype != "meat")]
      if (length(bad_swine) > 0) {
        stop(paste0(
          "Data Error: Invalid 'animal_subtype' in '", monogastrics_file, "' for swine cohort(s): ",
          paste(unique(bad_swine), collapse = ", "),
          ". For swine, 'animal_subtype' must be strictly 'meat'."
        ), call. = FALSE)
      }
      bad_poultry <- active_mono$animal_tag[a_type_m == "poultry" & (is.na(active_mono$animal_subtype) | !active_mono$animal_subtype %in% c("meat", "layer"))]
      if (length(bad_poultry) > 0) {
        stop(paste0(
          "Data Error: Invalid 'animal_subtype' in '", monogastrics_file, "' for poultry cohort(s): ",
          paste(unique(bad_poultry), collapse = ", "),
          ". For poultry, 'animal_subtype' must be strictly 'meat' or 'layer'."
        ), call. = FALSE)
      }
    }

    # Calculate daily egg mass internally for egg yield: (eggs_per_year / 365) * egg_weight_g
    monogastrics$egg_mass_g_day <- herdr_calc_egg_mass_g_day(monogastrics)

    if (!"replacement_rate" %in% names(monogastrics)) {
      monogastrics$replacement_rate <- NA_real_
    }

    monogastrics_clean <- monogastrics %>%
      dplyr::select(dplyr::all_of(join_keys), animal_type, animal_subtype, egg_mass_g_day, production_role, replacement_rate) %>%
      dplyr::mutate(
        replacement_rate = suppressWarnings(as.numeric(replacement_rate)),
        has_replacement_rate = !is.na(replacement_rate),
        egg_mass_g_day = tidyr::replace_na(suppressWarnings(as.numeric(egg_mass_g_day)), 0),
        milk_yield_kg_year = 0,
        fat_content_pct = 0,
        protein_content_pct = 0,
        wool_yield_kg_year = 0
      )
  } else {
    monogastrics_clean <- tibble::tibble()
  }

  # FIX: Simplified distinct syntax to avoid across() bugs in newer dplyr versions
  animal_defs <- dplyr::bind_rows(ruminants_clean, monogastrics_clean)
  if (nrow(animal_defs) > 0) {
    animal_defs <- animal_defs %>%
      dplyr::distinct(farm_id, region, subregion, animal_tag, .keep_all = TRUE)
  }

  # --- 2. FAO/GLEAM Technical Coefficients (Table 9.1) & Animal Product DIAAS ---
  # Animal product DIAAS (%) from Ertl et al. (2016b), Die Bodenkultur 67(2):91-103, Table 5
  # (FAO 2013 0.5-3 yr child scoring pattern, untruncated; cow milk from Ertl et al. 2016a, Table 1).
  production_constants <- tibble::tribble(
    ~animal_type, ~BFM,  ~MEAT_prot, ~DP_pct, ~MILK_prot_def, ~MILK_diaas_pct, ~MEAT_diaas_pct,
    "cattle",     0.75,  0.2113,     54.0,    0.033,          115.9,           109.3,
    "sheep",      0.70,  0.2013,     47.0,    0.058,          109.1,           116.8,
    "goat",       0.70,  0.1920,     47.0,    0.034,          123.5,           116.8,
    "swine",      0.65,  0.2020,     73.0,    0.000,            0.0,           113.9,
    "poultry",    0.75,  0.1900,     70.0,    0.000,            0.0,           108.2
  )

  egg_prot_fraction <- 0.1240
  egg_diaas_pct <- 116.4 # Ertl et al. (2016b), Table 5: Whole chicken egg

  # --- 3. Pipeline Calculation ---
  results <- pop_df
  if (nrow(animal_defs) > 0) {
    results <- results %>% dplyr::left_join(animal_defs, by = join_keys)
  }
  if (nrow(weights) > 0) {
    w_keys <- intersect(names(weights), join_keys)
    weights_clean <- weights %>%
      dplyr::select(dplyr::any_of(c(join_keys, "productive_period_days", "adult_weight_kg", "final_weight_kg"))) %>%
      dplyr::distinct(dplyr::across(dplyr::all_of(w_keys)), .keep_all = TRUE)
    results <- results %>% dplyr::left_join(weights_clean, by = w_keys)
  }
  for (wcol in c("productive_period_days", "adult_weight_kg", "final_weight_kg")) {
    if (!wcol %in% names(results)) results[[wcol]] <- 0
  }
  results <- results %>%
    dplyr::mutate(animal_type = tolower(trimws(as.character(animal_type)))) %>%
    dplyr::left_join(production_constants, by = "animal_type") %>%
    dplyr::mutate(
      has_replacement_rate = tidyr::replace_na(has_replacement_rate, FALSE),
      dplyr::across(
        c(
          population, milk_yield_kg_year, fat_content_pct, protein_content_pct, wool_yield_kg_year,
          egg_mass_g_day, replacement_rate, productive_period_days, adult_weight_kg,
          final_weight_kg, BFM, MEAT_prot, DP_pct, MILK_prot_def, MILK_diaas_pct, MEAT_diaas_pct
        ),
        ~ tidyr::replace_na(suppressWarnings(as.numeric(.)), 0)
      ),

      # Live weight at slaughter (LW)
      slaughter_weight_kg = dplyr::case_when(
        final_weight_kg > 0 ~ final_weight_kg,
        adult_weight_kg > 0 ~ adult_weight_kg,
        TRUE ~ 0
      ),

      # Effective replacement rate: user CSV takes precedence; fallback to demographic defaults when automatic_cycle = TRUE
      effective_repl_rate = dplyr::case_when(
        has_replacement_rate ~ replacement_rate,
        automatic_cycle & animal_tag == "mature_dairy_cattle" ~ 0.27,
        automatic_cycle & animal_tag == "mature_beef_cattle" ~ 0.15,
        automatic_cycle & animal_tag == "mature_beef_bull" ~ 0.125,
        automatic_cycle & animal_tag %in% c("mature_sheep_male_dairy", "mature_goat_male_dairy") ~ 0.23,
        automatic_cycle & animal_tag %in% c("mature_sheep_male_meat", "mature_goat_male_meat") ~ 0.25,
        automatic_cycle & animal_tag %in% c(
          "mature_sheep_female_dairy", "mature_sheep_female_meat",
          "mature_goat_female_dairy", "mature_goat_female_meat"
        ) ~ 0.30,
        automatic_cycle & animal_tag == "breeder_sows" ~ 0.25,
        automatic_cycle & animal_tag == "boars" ~ 0.30,
        TRUE ~ 0
      ),

      # Annual number of animals exiting for slaughter (N_exit)
      N_exit = dplyr::case_when(
        # 1. Replacement/rearing/growing stock: do not exit directly to commercial slaughter
        production_role %in% c("replacement", "growing") ~ 0,

        # 2. Mature breeding stock with replacement rate defined in CSV (or automatic_cycle default)
        #    If replacement_rate == 0 in CSV, yields 0 (breeding stock are not culled)
        production_role == "mature" & (has_replacement_rate | (automatic_cycle & effective_repl_rate > 0)) ~
          population * effective_repl_rate,

        # 3. Mature animals without replacement rate in CSV (poultry culling by laying cycle: e.g. 511 d)
        production_role == "mature" & !has_replacement_rate & animal_type == "poultry" & productive_period_days > 0 ~
          population * (365 / productive_period_days),

        # 4. Commercial slaughter/fattening cohort (broilers, fattening pigs, calves, lambs)
        production_role == "slaughter" ~
          population * (365 / dplyr::if_else(productive_period_days > 0, productive_period_days, 365)),
        TRUE ~ 0
      ),

      # --- A) MILK PRODUCTION ---
      # Only commercial milk from dairy systems (suckled milk in meat systems is an internal flow)
      milk_fresh_kg = dplyr::if_else(animal_subtype %in% "dairy", population * milk_yield_kg_year, 0),
      # Real milk protein percentage: user input preferred; cattle IPCC fat regression; GLEAM species default
      milk_prot_pct = dplyr::case_when(
        protein_content_pct > 0 ~ protein_content_pct / 100,
        animal_type == "cattle" & fat_content_pct > 0 ~ (1.9 + 0.4 * fat_content_pct) / 100,
        TRUE ~ MILK_prot_def
      ),
      milk_protein_kg = milk_fresh_kg * milk_prot_pct,
      # FPCM (Fat and Protein Corrected Milk - IDF for large ruminants; fresh milk for small ruminants)
      milk_FPCM_kg = dplyr::if_else(
        !tolower(animal_type) %in% c("sheep", "goat") & milk_fresh_kg > 0 & fat_content_pct > 0,
        milk_fresh_kg * (0.1226 * fat_content_pct + 0.0776 * (milk_prot_pct * 100) + 0.2534),
        milk_fresh_kg
      ),

      # --- B) MEAT PRODUCTION ---
      meat_live_weight_kg = N_exit * slaughter_weight_kg,
      meat_carcass_weight_kg = meat_live_weight_kg * (DP_pct / 100),
      meat_boneless_kg = meat_carcass_weight_kg * BFM,
      meat_protein_kg = meat_boneless_kg * MEAT_prot,

      # --- C) EGG PRODUCTION ---
      # Only commercial table eggs from layer systems (hatching eggs in meat breeders are an internal flow)
      egg_fresh_kg = dplyr::if_else(
        animal_subtype %in% "layer" & egg_mass_g_day > 0,
        (egg_mass_g_day * 365 / 1000) * population,
        0
      ),
      egg_protein_kg = egg_fresh_kg * egg_prot_fraction,

      # --- D) FIBRE / WOOL ---
      wool_kg = population * wool_yield_kg_year,

      # --- E) TOTAL EDIBLE PROTEIN & DIAAS-ADJUSTED HUMAN-DIGESTIBLE PROTEIN (HDP) ---
      total_protein_kg = milk_protein_kg + meat_protein_kg + egg_protein_kg,
      milk_HDP_kg = milk_protein_kg * (MILK_diaas_pct / 100),
      meat_HDP_kg = meat_protein_kg * (MEAT_diaas_pct / 100),
      egg_HDP_kg = egg_protein_kg * (egg_diaas_pct / 100),
      total_HDP_kg = milk_HDP_kg + meat_HDP_kg + egg_HDP_kg
    ) %>%
    dplyr::select(
      dplyr::all_of(join_keys), animal_type, animal_subtype, production_role, fat_content_pct, protein_content_pct, population, N_exit,
      # Commercial products
      milk_fresh_kg, milk_FPCM_kg, meat_live_weight_kg, meat_carcass_weight_kg, egg_fresh_kg, wool_kg,
      # Edible protein (GLEAM) & DIAAS-adjusted HDP (Ertl et al., 2016b, Table 5)
      milk_protein_kg, meat_protein_kg, egg_protein_kg, total_protein_kg, total_HDP_kg
    )

  # --- 4. Save output file ---
  if (isTRUE(saveoutput)) {
    if (!dir.exists("output")) dir.create("output")
    readr::write_csv(results, "output/production.csv")
    message("[herdr] Production report saved to output/production.csv")
  }

  return(results)
}
