#' Calculate land use
#'
#' Computes total land use (m2) per animal based on validated DMI and specific origin countries.
#' @param automatic_cycle Logical. If TRUE, uses the built-in model for automatic farm cycle calculation. Default is FALSE.
#' @param saveoutput If TRUE (default) the results are saved in the output folder.
#' @param farm_country Character. The country of the farm/study (e.g., "Spain"). Default is "Spain".
#' @param year Numeric. The reference year for FAO trade data calculation if origins are missing. Default is 2024.
#' @param max_trace_hops Numeric. When an ingredient's country of origin has to be inferred from
#'   trade data, this caps how many countries the algorithm will follow through re-export hubs. Default is 4.
#' @param ssr_threshold Numeric. Self-Sufficiency Ratio (Production / Apparent Consumption)
#'   above which a country is considered a genuine producer. Default is 0.70.
#' @param data_dir Path to the directory containing input CSV/data files. Defaults to "user_data".
#' @param DMI_df Optional precalculated DMI dataframe.
#' @param population_df Optional precalculated population dataframe.
#' @return A tibble with feed-related land use per animal (\code{land_use_per_animal_m2},
#'   m2/head/year) and total cohort land use (\code{total_land_use_m2}, m2/year) grouped by
#'   cohort, \code{ingredient}, \code{land_type} (\code{cropland}, \code{grassland_convertible},
#'   \code{grassland_unconvertible}, \code{none}), and \code{country_of_origin}.
#' @examples
#' \dontrun{
#' calculate_land_use(saveoutput = FALSE, data_dir = "user_data")
#' }
#' @export
calculate_land_use <- function(automatic_cycle = FALSE,
                               saveoutput = TRUE,
                               farm_country = "Spain",
                               year = 2024,
                               max_trace_hops = 4,
                               ssr_threshold = 0.70,
                               data_dir = "user_data",
                               DMI_df = NULL,
                               population_df = NULL) {

  message("[herdr] Calculating land use...")

  year_col <- paste0("Y", year)

  # FAOSTAT uses Area Codes >= 5000 for regional and other aggregate areas.
  country_area_code_max <- 5000

  # --- 1. Load reference data ---
  fao_crops_path <- herdr_get_fao_crops_path(data_dir)
  if (is.null(fao_crops_path) || !file.exists(fao_crops_path)) {
    stop("Could not locate fao_crops.parquet in '", data_dir, "' or user cache. Please verify your internet connection or supply the file.")
  }
  fao_ds <- arrow::open_dataset(fao_crops_path)
  if (!year_col %in% names(fao_ds)) {
    stop("Year '", year, "' (column '", year_col, "') is not available in fao_crops.parquet.", call. = FALSE)
  }
  fao_filtered <- dplyr::filter(fao_ds, Element == "Yield")
  if ("Area Code" %in% names(fao_ds)) {
    fao_filtered <- dplyr::filter(fao_filtered, `Area Code` < country_area_code_max)
  }
  fao_raw <- fao_filtered %>%
    dplyr::select(Area, Item, dplyr::all_of(year_col)) %>%
    dplyr::collect() %>%
    dplyr::rename(Value = dplyr::all_of(year_col))

  # Curated forage yields (MAPA 2024 / BC3); supports forages.parquet with package fallback
  forage_path <- herdr_get_forages_path(data_dir)
  forage_raw <- arrow::read_parquet(forage_path) %>%
    dplyr::rename(Value = Yield)

  name_mapping <- readr::read_csv(file.path(data_dir, "mapping.csv"), show_col_types = FALSE)
  if (!"kg_coproduct_per_1ton_maincrop" %in% names(name_mapping)) {
    name_mapping$kg_coproduct_per_1ton_maincrop <- 1000
  }

  feed_chars_raw <- readr::read_csv(file.path(data_dir, "feed_characteristics.csv"), show_col_types = FALSE)

  if (!"land_type" %in% colnames(feed_chars_raw)) {
    warning("[herdr] Column 'land_type' not found in feed_characteristics.csv. Setting as NA.")
    feed_chars_raw$land_type <- NA_character_
  }

  if (!"DM_pct" %in% colnames(feed_chars_raw)) {
    warning("[herdr] Column 'DM_pct' not found in feed_characteristics.csv. Assuming 100%.")
    feed_chars_raw$DM_pct <- 100
  }

  feed_chars <- feed_chars_raw %>%
    dplyr::filter(!is.na(ingredient)) %>%
    dplyr::mutate(DM_pct = suppressWarnings(as.numeric(DM_pct))) %>%
    dplyr::select(ingredient, land_type, DM_pct) %>%
    dplyr::distinct(ingredient, .keep_all = TRUE)

  # --- 2. Process yields by country ---
  yields_combined <- dplyr::bind_rows(
    fao_raw %>% dplyr::select(Area, Item, Value),
    forage_raw %>% dplyr::select(Area, Item, Value)
  ) %>%
    dplyr::filter(!is.na(Value), !is.na(Area)) %>%
    dplyr::distinct(Area, Item, .keep_all = TRUE)

  canonical_areas <- unique(yields_combined$Area)
  canon_area <- function(x) {
    x <- trimws(as.character(x))
    x[!nzchar(x)] <- NA_character_
    idx <- match(tolower(x), tolower(canonical_areas))
    dplyr::if_else(!is.na(idx), canonical_areas[idx], x)
  }
  farm_country <- canon_area(farm_country)

  fao_yields <- name_mapping %>%
    dplyr::filter(!is.na(yield_name)) %>%
    dplyr::inner_join(yields_combined, by = c("yield_name" = "Item"), relationship = "many-to-many") %>%
    dplyr::transmute(
      ingredient,
      country_of_origin = Area,
      fao_yield = Value,
      economic_allocation = as.numeric(economic_allocation),
      kg_coproduct_per_1ton_maincrop = suppressWarnings(as.numeric(kg_coproduct_per_1ton_maincrop))
    )

  # Spain national forage yields lookup as fallback proxy for other countries
  spain_forage_yields <- name_mapping %>%
    dplyr::filter(!is.na(yield_name)) %>%
    dplyr::inner_join(
      forage_raw %>% dplyr::filter(Area == "Spain") %>% dplyr::select(Item, Value),
      by = c("yield_name" = "Item"),
      relationship = "many-to-many"
    ) %>%
    dplyr::transmute(
      ingredient,
      spain_forage_yield = Value
    ) %>%
    dplyr::distinct(ingredient, .keep_all = TRUE)

  # --- 3. Load operational data & Handle Hybrid Country Origins ---
  if (is.null(DMI_df)) {
    DMI_df <- suppressMessages(calculate_DMI(saveoutput = FALSE, data_dir = data_dir))
  }
  DMI_df <- DMI_df %>%
    dplyr::distinct(farm_id, region, diet_tag, subregion, animal_tag, .keep_all = TRUE)

  diet_profiles <- herdr_read_input_csv(file.path(data_dir, "diet_profiles.csv"))
  diet_ingredients_raw <- herdr_read_input_csv(
    file.path(data_dir, "diet_ingredients.csv"),
    extra_char_cols = "custom_yield_kg_ha"
  )
  if (!"custom_yield_kg_ha" %in% names(diet_ingredients_raw)) {
    diet_ingredients_raw$custom_yield_kg_ha <- NA_character_
  }

  norm_diets <- herdr_normalize_diets(diet_profiles, diet_ingredients_raw)
  diet_profiles <- norm_diets$diets
  diet_ingredients_raw <- norm_diets$ingredients
  diet_join_keys <- norm_diets$diet_join_keys

  diet_ingredients_raw <- diet_ingredients_raw %>%
    dplyr::mutate(
      custom_yield_kg_ha = suppressWarnings(as.numeric(gsub(",", ".", custom_yield_kg_ha))),
      country_of_origin = canon_area(country_of_origin),
      country_of_origin = dplyr::if_else(!is.na(custom_yield_kg_ha), "Custom Data", country_of_origin)
    )

  bad_yield <- !is.na(diet_ingredients_raw$custom_yield_kg_ha) & diet_ingredients_raw$custom_yield_kg_ha <= 0
  if (any(bad_yield)) {
    bad_ing <- unique(diet_ingredients_raw$ingredient[bad_yield])
    stop("Data Error: 'custom_yield_kg_ha' must be > 0 in 'diet_ingredients.csv' for: ",
         paste(bad_ing, collapse = ", "), ".", call. = FALSE)
  }

  land_ing_set <- intersect(
    feed_chars$ingredient[!feed_chars$land_type %in% c("none", "no_land")],
    name_mapping$ingredient[!is.na(name_mapping$yield_name)]
  )
  needs_trade_trace <- any(
    is.na(diet_ingredients_raw$country_of_origin) &
      diet_ingredients_raw$ingredient %in% land_ing_set &
      suppressWarnings(as.numeric(diet_ingredients_raw$ingredient_share)) > 0,
    na.rm = TRUE
  )

  if (needs_trade_trace) {

    path_parquet_trade <- herdr_get_fao_trade_matrix_path(data_dir)
    if (is.null(path_parquet_trade) || !file.exists(path_parquet_trade)) {
      stop("Could not locate or download fao_trade_matrix.parquet. Please check your internet connection.")
    }

    message(paste0("[herdr] Missing countries of origin found. Tracing real origin (beyond re-export hubs) for ", farm_country, " (", year, ")..."))

    fao_items <- unique(stats::na.omit(name_mapping$yield_name))

    # --- 3a. Load global production & trade tables ONCE ---
    global_prod_ds <- arrow::open_dataset(fao_crops_path)
    global_prod_filtered <- dplyr::filter(
      global_prod_ds,
      Item %in% fao_items,
      Element == "Production"
    )
    if ("Area Code" %in% names(global_prod_ds)) {
      global_prod_filtered <- dplyr::filter(global_prod_filtered, `Area Code` < country_area_code_max)
    }
    global_prod <- global_prod_filtered %>%
      dplyr::select(Area, Item, dplyr::all_of(year_col)) %>%
      dplyr::collect() %>%
      dplyr::rename(Production = dplyr::all_of(year_col)) %>%
      dplyr::group_by(Area, Item) %>%
      dplyr::summarise(Production = sum(Production, na.rm = TRUE), .groups = "drop")

    trade_ds <- arrow::open_dataset(path_parquet_trade)
    if (!year_col %in% names(trade_ds)) {
      stop("Year '", year, "' (column '", year_col, "') is not available in fao_trade_matrix.parquet.", call. = FALSE)
    }
    global_trade <- trade_ds %>%
      dplyr::select(`Reporter Countries`, `Partner Countries`, Item, Element, dplyr::all_of(year_col)) %>%
      dplyr::filter(Item %in% fao_items) %>%
      dplyr::collect() %>%
      dplyr::rename(Value = dplyr::all_of(year_col)) %>%
      dplyr::filter(!is.na(Value))

    global_exp <- global_trade %>%
      dplyr::filter(Element == "Export quantity") %>%
      dplyr::group_by(`Reporter Countries`, Item) %>%
      dplyr::summarise(Total_Export = sum(Value, na.rm = TRUE), .groups = "drop")

    global_imp <- global_trade %>%
      dplyr::filter(Element == "Import quantity") %>%
      dplyr::group_by(`Reporter Countries`, Item) %>%
      dplyr::mutate(Total_Import = sum(Value, na.rm = TRUE)) %>%
      dplyr::arrange(dplyr::desc(Value)) %>%
      dplyr::slice(1) %>%
      dplyr::ungroup() %>%
      dplyr::select(`Reporter Countries`, Item, Top_Partner = `Partner Countries`, Total_Import)

    chain_table <- global_prod %>%
      dplyr::rename(`Reporter Countries` = Area) %>%
      dplyr::full_join(global_imp, by = c("Reporter Countries", "Item")) %>%
      dplyr::full_join(global_exp, by = c("Reporter Countries", "Item")) %>%
      dplyr::mutate(dplyr::across(c(Production, Total_Import, Total_Export), ~ tidyr::replace_na(., 0))) %>%
      dplyr::mutate(
        Apparent_Consumption   = Production + Total_Import - Total_Export,
        Self_Sufficiency_Ratio = dplyr::case_when(
          Apparent_Consumption > 0 ~ Production / Apparent_Consumption,
          Production > Total_Import ~ Inf,
          TRUE ~ 0
        )
      )

    # --- 3b. Bounded recursive traceback ---
    trace_origin <- function(item, start_country, chain_table,
                             max_hops = max_trace_hops, threshold = ssr_threshold) {

      current <- start_country
      visited <- character(0)

      for (hop in seq_len(max_hops)) {
        visited <- c(visited, current)

        row <- chain_table[chain_table$`Reporter Countries` == current & chain_table$Item == item, ]

        if (nrow(row) == 0 || is.na(row$Self_Sufficiency_Ratio[1])) {
          return(NA_character_)
        }
        if (row$Self_Sufficiency_Ratio[1] >= threshold) {
          return(current)
        }

        next_country <- row$Top_Partner[1]

        if (is.na(next_country) || next_country %in% visited) {
          return(NA_character_)
        }

        current <- next_country
      }

      NA_character_
    }

    resolved_origin <- purrr::map_chr(fao_items, function(it) trace_origin(it, farm_country, chain_table))
    names(resolved_origin) <- fao_items

    # --- 3c. Fallback for unresolved items ---
    fallback_yields <- purrr::map_dfr(fao_items, function(it) {
      top_producers <- global_prod %>%
        dplyr::filter(Item == it, Production > 0) %>%
        dplyr::arrange(dplyr::desc(Production)) %>%
        dplyr::slice_head(n = 3)

      if (nrow(top_producers) == 0) {
        return(tibble::tibble(Item = it, fallback_yield = NA_real_))
      }

      weighted_yield <- top_producers %>%
        dplyr::inner_join(yields_combined, by = c("Area", "Item")) %>%
        dplyr::summarise(fallback_yield = stats::weighted.mean(Value, w = Production, na.rm = TRUE)) %>%
        dplyr::pull(fallback_yield)

      if (length(weighted_yield) == 0 || is.nan(weighted_yield)) weighted_yield <- NA_real_

      tibble::tibble(Item = it, fallback_yield = weighted_yield)
    })

    yield_keys <- paste(yields_combined$Area, yields_combined$Item, sep = "\r")
    has_resolved_yield <- !is.na(resolved_origin) &
      paste(unname(resolved_origin), fao_items, sep = "\r") %in% yield_keys

    fao_dictionary <- tibble::tibble(
      Item            = fao_items,
      resolved_origin = unname(resolved_origin),
      used_fallback   = !has_resolved_yield
    ) %>%
      dplyr::left_join(fallback_yields, by = "Item") %>%
      dplyr::mutate(
        Calculated_Origin = dplyr::case_when(
          !used_fallback                        ~ resolved_origin,
          used_fallback & !is.na(fallback_yield) ~ "Global Mix (Top 3 Producers)",
          TRUE                                   ~ farm_country
        ),
        fallback_yield = dplyr::if_else(used_fallback, fallback_yield, NA_real_)
      ) %>%
      dplyr::select(Item, Calculated_Origin, fallback_yield)

    final_dictionary <- name_mapping %>%
      dplyr::filter(!is.na(yield_name)) %>%
      dplyr::left_join(fao_dictionary, by = c("yield_name" = "Item")) %>%
      dplyr::mutate(Calculated_Origin = tidyr::replace_na(Calculated_Origin, farm_country)) %>%
      dplyr::select(ingredient, Calculated_Origin, fallback_yield) %>%
      dplyr::distinct(ingredient, .keep_all = TRUE)

    diet_ingredients <- diet_ingredients_raw %>%
      dplyr::left_join(final_dictionary, by = "ingredient") %>%
      dplyr::mutate(
        country_of_origin = dplyr::coalesce(country_of_origin, Calculated_Origin)
      ) %>%
      dplyr::select(-Calculated_Origin)
  } else {
    diet_ingredients <- diet_ingredients_raw %>%
      dplyr::mutate(fallback_yield = NA_real_)
  }

  if (is.null(population_df)) {
    population_df <- suppressMessages(calculate_population(automatic_cycle = automatic_cycle, saveoutput = FALSE, data_dir = data_dir))
  }
  population_df <- population_df %>%
    dplyr::distinct(farm_id, animal_tag, region, subregion, population)

  # --- 4. Validate diet and ingredient shares ---
  herdr_validate_diet_shares(diet_profiles, diet_ingredients, diet_join_keys = diet_join_keys)

  # --- 5. Merge data and calculate impact ---
  results <- DMI_df %>%
    dplyr::inner_join(diet_profiles, by = diet_join_keys) %>%
    dplyr::inner_join(diet_ingredients, by = diet_join_keys, relationship = "many-to-many") %>%
    dplyr::left_join(fao_yields, by = c("ingredient", "country_of_origin")) %>%
    dplyr::left_join(spain_forage_yields, by = "ingredient") %>%
    dplyr::left_join(
      name_mapping %>%
        dplyr::select(
          ingredient,
          alloc_ref = economic_allocation,
          coproduct_ref = kg_coproduct_per_1ton_maincrop
        ) %>%
        dplyr::distinct(ingredient, .keep_all = TRUE),
      by = "ingredient"
    ) %>%
    dplyr::left_join(feed_chars, by = "ingredient") %>%
    dplyr::left_join(population_df, by = c("farm_id", "region", "subregion", "animal_tag")) %>%
    dplyr::mutate(
      population = tidyr::replace_na(suppressWarnings(as.numeric(population)), 0),
      share_factor = dplyr::case_when(
        ingredient_type == "forage"        ~ forage_share / 100,
        ingredient_type == "concentrate"   ~ concentrate_share / 100,
        ingredient_type == "milk"          ~ milk_share / 100,
        ingredient_type == "milk_replacer" ~ milk_replacer_share / 100,
        TRUE ~ 0
      )
    )

  # Detect consumed ingredients using Spain's forage yield as fallback proxy
  forages_with_proxy <- results %>%
    dplyr::filter(
      population > 0,
      share_factor > 0,
      is.na(custom_yield_kg_ha),
      is.na(fao_yield),
      !is.na(spain_forage_yield),
      as.numeric(ingredient_share) > 0
    ) %>%
    dplyr::select(ingredient, country_of_origin) %>%
    dplyr::distinct()

  if (nrow(forages_with_proxy) > 0) {
    items_txt <- paste0(forages_with_proxy$ingredient, " (", forages_with_proxy$country_of_origin, ")", collapse = ", ")
    warning(paste0(
      "[herdr] Forage yields disclaimer: Currently herdr only includes established national forage yield data for Spain (MAPA). ",
      "Using Spanish yield as proxy for: ", items_txt, ". ",
      "To provide local yield data, specify 'custom_yield_kg_ha' in 'diet_ingredients.csv'."
    ), call. = FALSE)
  }

  results <- results %>%
    dplyr::mutate(
      raw_yield = dplyr::case_when(
        land_type %in% c("none", "no_land")                         ~ 0,
        !is.na(custom_yield_kg_ha)                                   ~ custom_yield_kg_ha,
        !is.na(fao_yield)                                            ~ fao_yield,
        !is.na(spain_forage_yield)                                   ~ spain_forage_yield,
        !is.na(fallback_yield)                                       ~ fallback_yield,
        TRUE                                                         ~ NA_real_
      ),
      dm_yield = dplyr::case_when(
        !is.na(custom_yield_kg_ha)                                   ~ raw_yield,
        !is.na(spain_forage_yield) | ingredient_type == "forage"     ~ raw_yield,
        !is.na(raw_yield) & raw_yield > 0 ~ {
          dm_eff <- suppressWarnings(as.numeric(DM_pct))
          raw_yield * (dplyr::if_else(is.na(dm_eff) | dm_eff <= 0, 100, dm_eff) / 100)
        },
        TRUE                                                         ~ raw_yield
      ),
      ha_per_kg = dplyr::if_else(!is.na(dm_yield) & dm_yield > 0, 1 / dm_yield, 0)
    )

  # --- Validate that all consumed ingredients requiring land have yields ---
  results <- results %>%
    dplyr::mutate(
      economic_allocation = dplyr::coalesce(economic_allocation, suppressWarnings(as.numeric(alloc_ref)), 1),
      kg_coproduct_per_1ton_maincrop = dplyr::coalesce(
        kg_coproduct_per_1ton_maincrop,
        suppressWarnings(as.numeric(coproduct_ref)),
        1000
      ),
      coproduct_mass_fraction = dplyr::if_else(
        !is.na(kg_coproduct_per_1ton_maincrop) & kg_coproduct_per_1ton_maincrop > 0,
        kg_coproduct_per_1ton_maincrop / 1000,
        1
      )
    )

  missing_yields <- results %>%
    dplyr::filter(
      population > 0,
      share_factor > 0,
      is.na(dm_yield) | dm_yield <= 0,
      !land_type %in% c("none", "no_land"),
      as.numeric(ingredient_share) > 0,
      dplyr::coalesce(economic_allocation, 1) > 0
    ) %>%
    dplyr::select(ingredient, country_of_origin, ingredient_type) %>%
    dplyr::distinct()

  if (nrow(missing_yields) > 0) {
    forage_miss <- missing_yields %>% dplyr::filter(ingredient_type == "forage")
    other_miss  <- missing_yields %>% dplyr::filter(ingredient_type != "forage")
    warn_msgs <- c()
    if (nrow(forage_miss) > 0) {
      warn_msgs <- c(warn_msgs, paste0(
        "Forage yields are currently only available for Spain (MAPA). No yield found for: ",
        paste0(forage_miss$ingredient, " (", forage_miss$country_of_origin, ")", collapse = ", "),
        ". Land use set to 0 m2 for these forages. Please specify 'custom_yield_kg_ha' in 'diet_ingredients.csv'."
      ))
    }
    if (nrow(other_miss) > 0) {
      warn_msgs <- c(warn_msgs, paste0(
        "Missing yield for: ", paste0(other_miss$ingredient, " (", other_miss$country_of_origin, ")", collapse = ", "),
        ". Land use set to 0 m2. Please specify 'custom_yield_kg_ha' in 'diet_ingredients.csv'."
      ))
    }
    warning(paste0("[herdr] Land use disclaimer: ", paste(warn_msgs, collapse = " | ")), call. = FALSE)
  }

  results <- results %>%
    dplyr::mutate(
      ha_kg_allocated = dplyr::if_else(
        land_type %in% c("none", "no_land"),
        0,
        dplyr::coalesce(ha_per_kg, 0) * (dplyr::coalesce(economic_allocation, 1) / coproduct_mass_fraction)
      ),
      annual_cons_kg = (DMI_kgday * 365) * share_factor * (as.numeric(ingredient_share) / 100),
      land_use_m2 = (ha_kg_allocated * annual_cons_kg) * 10000
    ) %>%
    tidyr::drop_na(animal_tag) %>%
    dplyr::group_by(
      farm_id, region, subregion, animal_tag,
      ingredient, land_type, country_of_origin,
      animal_type, animal_subtype
    ) %>%
    dplyr::summarise(
      population = dplyr::first(population),
      DM_pct = dplyr::first(DM_pct),
      dm_yield = dplyr::first(dm_yield),
      land_use_per_animal_m2 = sum(land_use_m2, na.rm = TRUE),
      total_land_use_m2 = sum(land_use_m2 * population, na.rm = TRUE),
      .groups = "drop"
    )

  # --- 6. Save output ---
  if (isTRUE(saveoutput)) {
    if (!dir.exists("output")) dir.create("output")
    readr::write_csv(results, "output/land_use.csv")
    message("[herdr] Land use report saved to output/land_use.csv")
  }

  return(results)
}
