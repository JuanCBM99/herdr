# ==============================================================================
# Input & Domain Validation Engine (single source of truth for R/ modules)
# ==============================================================================

#' Run Fast Pre-Flight Validation Before Full Assessment Pipeline
#' @noRd
herdr_validate_inputs <- function(data_dir, automatic_cycle = FALSE) {
  census <- herdr_read_input_csv(file.path(data_dir, "livestock_census.csv"))
  herdr_validate_census(census, automatic_cycle = automatic_cycle)

  rum_path <- file.path(data_dir, "ruminant_definitions.csv")
  if (file.exists(rum_path)) {
    rum <- herdr_read_input_csv(rum_path)
    if (nrow(rum) > 0) herdr_validate_definitions(rum, "ruminant", rum_path)
  }

  mono_path <- file.path(data_dir, "monogastric_definitions.csv")
  if (file.exists(mono_path)) {
    mono <- herdr_read_input_csv(mono_path)
    if (nrow(mono) > 0) herdr_validate_definitions(mono, "monogastric", mono_path)
  }

  invisible(TRUE)
}

#' Reject Negative Physical Weights, Durations, and Yields
#' @noRd
herdr_validate_non_negative <- function(df, file_label = "input file") {
  non_neg_cols <- intersect(c(
    "adult_weight_kg", "initial_weight_kg", "final_weight_kg", "productive_period_days",
    "milk_yield_kg_year", "wool_yield_kg_year", "fat_content_pct", "protein_content_pct",
    "eggs_per_year", "egg_weight_g"
  ), names(df))

  for (col in non_neg_cols) {
    vals <- suppressWarnings(as.numeric(as.character(df[[col]])))
    if (any(!is.na(vals) & vals < 0)) {
      stop("Data Error: Negative value(s) in '", col, "' of '", file_label, "'.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' Validate Livestock Census Counts and Uniqueness
#' @noRd
herdr_validate_census <- function(census_df, automatic_cycle = FALSE) {
  if (any(census_df$population < 0, na.rm = TRUE)) {
    stop("Critical Error: Negative population values found in 'livestock_census.csv'.")
  }

  if (!isTRUE(automatic_cycle)) {
    dup_idx <- duplicated(census_df[, c("farm_id", "region", "subregion", "animal_tag"), drop = FALSE])
    if (any(dup_idx)) {
      stop(
        "Data Error: Duplicate cohort keys (farm_id, region, subregion, animal_tag) found in 'livestock_census.csv': ",
        paste(unique(census_df$animal_tag[dup_idx]), collapse = ", "), ".",
        call. = FALSE
      )
    }
  }
  invisible(TRUE)
}

#' Validate Ruminant or Monogastric Definitions Schema and Allowed Values
#' @noRd
herdr_validate_definitions <- function(df, species_group = c("ruminant", "monogastric"), file_label = "") {
  species_group <- match.arg(species_group)
  valid_roles <- c("mature", "replacement", "growing", "slaughter")

  if (!"production_role" %in% names(df)) {
    stop(
      "Data Error: Missing required column 'production_role' in '", file_label,
      "'. Valid options: 'mature', 'replacement', 'growing', 'slaughter'.",
      call. = FALSE
    )
  }

  df$production_role <- tolower(trimws(as.character(df$production_role)))
  df$animal_subtype <- tolower(trimws(as.character(df$animal_subtype)))

  active <- df[!is.na(df$animal_type) & trimws(as.character(df$animal_type)) != "", , drop = FALSE]
  if (nrow(active) == 0) return(df)

  bad_role <- active$animal_tag[is.na(active$production_role) | !active$production_role %in% valid_roles]
  if (length(bad_role) > 0) {
    stop(
      "Data Error: Invalid 'production_role' in '", file_label, "' for cohort(s): ",
      paste(unique(bad_role), collapse = ", "),
      ". Must be strictly 'mature', 'replacement', 'growing', or 'slaughter'.",
      call. = FALSE
    )
  }

  if (species_group == "ruminant") {
    bad_sub <- active$animal_tag[is.na(active$animal_subtype) | !active$animal_subtype %in% c("dairy", "meat")]
    if (length(bad_sub) > 0) {
      stop(
        "Data Error: Invalid 'animal_subtype' in '", file_label, "' for cohort(s): ",
        paste(unique(bad_sub), collapse = ", "),
        ". Must be strictly 'dairy' or 'meat'.",
        call. = FALSE
      )
    }
  } else {
    a_type <- tolower(trimws(as.character(active$animal_type)))
    bad_swine <- active$animal_tag[a_type == "swine" & (is.na(active$animal_subtype) | active$animal_subtype != "meat")]
    if (length(bad_swine) > 0) {
      stop(
        "Data Error: Invalid 'animal_subtype' in '", file_label, "' for swine cohort(s): ",
        paste(unique(bad_swine), collapse = ", "),
        ". For swine, 'animal_subtype' must be strictly 'meat'.",
        call. = FALSE
      )
    }
    bad_poultry <- active$animal_tag[a_type == "poultry" & (is.na(active$animal_subtype) | !active$animal_subtype %in% c("meat", "layer"))]
    if (length(bad_poultry) > 0) {
      stop(
        "Data Error: Invalid 'animal_subtype' in '", file_label, "' for poultry cohort(s): ",
        paste(unique(bad_poultry), collapse = ", "),
        ". For poultry, 'animal_subtype' must be strictly 'meat' or 'layer'.",
        call. = FALSE
      )
    }
  }

  df
}

#' Validate Custom Crop Yields (> 0 when supplied)
#' @noRd
herdr_validate_custom_yields <- function(ingredients) {
  if (!"custom_yield_kg_ha" %in% names(ingredients)) return(invisible(TRUE))
  bad <- !is.na(ingredients$custom_yield_kg_ha) & ingredients$custom_yield_kg_ha <= 0
  if (any(bad)) {
    bad_ing <- unique(ingredients$ingredient[bad])
    stop(
      "Data Error: 'custom_yield_kg_ha' must be > 0 in 'diet_ingredients.csv' for: ",
      paste(bad_ing, collapse = ", "), ".",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Validate Manure System Allocation Fractions
#' @noRd
herdr_validate_manure_allocation <- function(user_manure, tolerance = 1e-3) {
  if (is.null(user_manure) || nrow(user_manure) == 0 || !"allocation" %in% names(user_manure)) {
    return(invisible(NULL))
  }

  alloc_num <- suppressWarnings(as.numeric(user_manure$allocation))
  if ("system_base" %in% names(user_manure)) {
    has_sys <- !is.na(user_manure$system_base) & nzchar(trimws(as.character(user_manure$system_base)))
    if (any(has_sys & is.na(alloc_num))) {
      bad_tags <- unique(user_manure$animal_tag[has_sys & is.na(alloc_num)])
      stop("Data Error: Missing manure allocation for cohorts with assigned systems: ",
           paste(bad_tags, collapse = ", "), ".", call. = FALSE)
    }
  }
  if (any(!is.na(alloc_num) & alloc_num < 0)) {
    bad_tags <- unique(user_manure$animal_tag[!is.na(alloc_num) & alloc_num < 0])
    stop("Data Error: Negative manure allocation found for cohorts: ",
         paste(bad_tags, collapse = ", "), ".", call. = FALSE)
  }

  allocation_sums <- user_manure %>%
    dplyr::filter(!is.na(allocation)) %>%
    dplyr::group_by(dplyr::across(dplyr::any_of(c("farm_id", "region", "subregion", "animal_tag")))) %>%
    dplyr::summarise(total_alloc = sum(as.numeric(allocation), na.rm = TRUE), .groups = "drop")

  if (nrow(allocation_sums) == 0) return(invisible(allocation_sums))

  over_allocated <- allocation_sums %>% dplyr::filter(total_alloc > (1 + tolerance))
  if (nrow(over_allocated) > 0) {
    details <- paste0(over_allocated$animal_tag, " (sum = ", round(over_allocated$total_alloc, 3), ")", collapse = ", ")
    stop("Data Error: Manure allocation exceeds 1.0 (100%) for cohorts: ", details, call. = FALSE)
  }

  under_allocated <- allocation_sums %>% dplyr::filter(total_alloc < (1 - tolerance))
  if (nrow(under_allocated) > 0) {
    details <- paste0(under_allocated$animal_tag, " (sum = ", round(under_allocated$total_alloc, 3), ")", collapse = ", ")
    stop("Data Error: Manure allocation is less than 1.0 (100%) for cohorts: ", details,
         ". Total manure allocation must sum to exactly 1.0.", call. = FALSE)
  }

  invisible(allocation_sums)
}

#' Validate That Every Populated Cohort Has a Manure Management System
#' @noRd
herdr_validate_manure_coverage <- function(pop_df, user_manure) {
  keys <- c("farm_id", "region", "subregion", "animal_tag")
  key_of <- function(df) do.call(paste, c(lapply(df[intersect(keys, names(df))], as.character), sep = " | "))

  populated <- pop_df[!is.na(pop_df$population) & pop_df$population > 0, , drop = FALSE]
  covered <- user_manure[
    !is.na(user_manure$system_base) & nzchar(trimws(as.character(user_manure$system_base))),
    ,
    drop = FALSE
  ]

  missing_tags <- unique(populated$animal_tag[!key_of(populated) %in% key_of(covered)])
  if (length(missing_tags) > 0) {
    stop("Data Error: Cohorts with animals have no manure management system in 'manure_management.csv': ",
         paste(missing_tags, collapse = ", "), ".", call. = FALSE)
  }

  invisible(TRUE)
}

#' Validate Diet Profiles and Ingredient Shares
#' @noRd
herdr_validate_diet_shares <- function(diets, ingredients, diet_join_keys = "diet_tag", tolerance = 0.1) {
  if (is.null(diets) || nrow(diets) == 0 || is.null(ingredients) || nrow(ingredients) == 0) {
    return(invisible(TRUE))
  }

  category_cols <- c("forage_share", "concentrate_share", "milk_share", "milk_replacer_share")
  present_cats <- intersect(category_cols, names(diets))

  if (length(present_cats) > 0) {
    cat_list <- lapply(diets[present_cats], function(x) {
      tidyr::replace_na(suppressWarnings(as.numeric(as.character(x))), 0)
    })
    cat_matrix <- do.call(cbind, cat_list)
    if (any(cat_matrix < 0)) {
      bad <- unique(diets$diet_tag[apply(cat_matrix < 0, 1, any)])
      stop("Diet Profile Error: Negative share(s) in 'diet_profiles.csv' for: ",
           paste(bad, collapse = ", "), ".", call. = FALSE)
    }
    diet_totals <- rowSums(cat_matrix)
    invalid_diets <- which(abs(diet_totals - 100) > tolerance)

    if (length(invalid_diets) > 0) {
      details <- paste0(diets$diet_tag[invalid_diets], " (sum = ", round(diet_totals[invalid_diets], 2), "%)", collapse = ", ")
      stop("Diet Profile Error: Shares do not sum to 100% in 'diet_profiles.csv' for: ", details, call. = FALSE)
    }
  }

  join_keys <- intersect(diet_join_keys, names(ingredients))
  if (length(join_keys) == 0) join_keys <- "diet_tag"

  ing_num <- suppressWarnings(as.numeric(as.character(ingredients$ingredient_share)))
  if (any(!is.na(ing_num) & ing_num < 0)) {
    bad <- unique(ingredients$diet_tag[!is.na(ing_num) & ing_num < 0])
    stop("Ingredient Error: Negative ingredient_share in 'diet_ingredients.csv' for: ",
         paste(bad, collapse = ", "), ".", call. = FALSE)
  }

  ing_totals <- ingredients %>%
    dplyr::filter(!is.na(ingredient_share)) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(join_keys, "ingredient_type")))) %>%
    dplyr::summarise(total_ing = sum(as.numeric(ingredient_share), na.rm = TRUE), .groups = "drop") %>%
    dplyr::filter(abs(total_ing - 100) > tolerance)

  if (nrow(ing_totals) > 0) {
    details <- paste0(ing_totals$diet_tag, " [", ing_totals$ingredient_type, "] (sum = ", round(ing_totals$total_ing, 2), "%)", collapse = ", ")
    stop("Ingredient Error: Shares do not sum to 100% within a category in 'diet_ingredients.csv' for: ", details, call. = FALSE)
  }

  type_map <- c(
    "forage" = "forage_share",
    "concentrate" = "concentrate_share",
    "milk" = "milk_share",
    "milk_replacer" = "milk_replacer_share"
  )

  missing_ingredients <- character()
  for (type_name in names(type_map)) {
    share_col <- type_map[[type_name]]
    if (share_col %in% names(diets)) {
      active_rows <- which(!is.na(diets[[share_col]]) & as.numeric(diets[[share_col]]) > tolerance)
      for (r in active_rows) {
        d_tag <- diets$diet_tag[r]
        match_idx <- rep(TRUE, nrow(ingredients))
        for (k in intersect(diet_join_keys, names(ingredients))) {
          if (k %in% names(diets)) {
            kv_d <- as.character(diets[[k]][r])
            kv_i <- as.character(ingredients[[k]])
            if (is.na(kv_d)) {
              match_idx <- match_idx & is.na(kv_i)
            } else {
              match_idx <- match_idx & !is.na(kv_i) & kv_i == kv_d
            }
          }
        }
        has_ings <- any(match_idx &
                        ingredients$ingredient_type == type_name &
                        !is.na(ingredients$ingredient_share) &
                        suppressWarnings(as.numeric(as.character(ingredients$ingredient_share))) > 0)
        if (!has_ings) {
          missing_ingredients <- c(missing_ingredients, paste0(d_tag, " [", type_name, " = ", diets[[share_col]][r], "%]"))
        }
      }
    }
  }

  if (length(missing_ingredients) > 0) {
    stop("Ingredient Error: Active diet categories missing ingredients in 'diet_ingredients.csv': ",
         paste(missing_ingredients, collapse = ", "), call. = FALSE)
  }

  invisible(TRUE)
}

#' Validate Manure Management Systems and Reference Factors
#' @noRd
herdr_validate_manure_systems <- function(user_manure, ipcc_master, coefficients = NULL, animal_metadata = NULL) {
  if (is.null(user_manure) || nrow(user_manure) == 0 || is.null(ipcc_master) || nrow(ipcc_master) == 0) {
    return(invisible(TRUE))
  }

  check_data <- user_manure %>% dplyr::filter(!is.na(system_base))
  if (nrow(check_data) == 0) return(invisible(TRUE))

  sys_keys <- c("system_base", "management_months", "system_climate", "system_subclimate",
                "system_variant", "climate_zone", "climate_moisture")

  if (all(sys_keys %in% names(check_data)) && all(sys_keys %in% names(ipcc_master))) {
    user_keys <- check_data %>%
      dplyr::mutate(key = paste(system_base, management_months, system_climate, system_subclimate, system_variant, climate_zone, climate_moisture, sep = " | ")) %>%
      dplyr::pull(key) %>%
      unique()

    master_keys <- ipcc_master %>%
      dplyr::mutate(key = paste(system_base, management_months, system_climate, system_subclimate, system_variant, climate_zone, climate_moisture, sep = " | ")) %>%
      dplyr::pull(key)

    invalid_combos <- user_keys[!user_keys %in% master_keys]
    if (length(invalid_combos) > 0) {
      stop("Data Error: Invalid system/climate combinations detected in 'manure_management.csv':\n",
           paste("- ", invalid_combos, collapse = "\n"),
           "\nPlease consult the 'Manure System Guide' and ensure names match 'ipcc_mm.csv' exactly.",
           call. = FALSE)
    }
  }

  if ("b_0" %in% names(check_data) && !is.null(coefficients) && "description" %in% names(coefficients)) {
    b0_coeffs <- coefficients$description[tolower(coefficients$coefficient) == "b_0"]
    b0_vals <- trimws(as.character(check_data$b_0))
    missing_b0 <- is.na(b0_vals) | !nzchar(b0_vals)
    if (any(missing_b0)) {
      stop("Data Error: Missing methane producing capacity (b_0) in 'manure_management.csv' for cohorts: ",
           paste(unique(check_data$animal_tag[missing_b0]), collapse = ", "), ".", call. = FALSE)
    }
    invalid_b0 <- unique(b0_vals[!b0_vals %in% b0_coeffs])
    if (length(invalid_b0) > 0) {
      stop("Data Error: Unknown methane producing capacity (b_0) tags in 'manure_management.csv': ",
           paste(invalid_b0, collapse = ", "),
           ". Please verify valid b_0 descriptions in 'ipcc_coefficients.csv'.",
           call. = FALSE)
    }
  }

  if (!is.null(animal_metadata) && all(c("animal_type", "animal_subtype") %in% names(animal_metadata))) {
    join_cols <- intersect(c("farm_id", "region", "subregion", "animal_tag"), names(check_data))
    matched_manure <- check_data %>%
      dplyr::left_join(
        animal_metadata %>% dplyr::select(dplyr::all_of(c(join_cols, "animal_type", "animal_subtype"))) %>% dplyr::distinct(),
        by = join_cols
      ) %>%
      dplyr::filter(!is.na(animal_type), !is.na(animal_subtype))

    if (nrow(matched_manure) > 0) {
      user_spec_keys <- matched_manure %>%
        dplyr::mutate(key = paste(system_base, management_months, system_climate, system_subclimate,
                                  system_variant, climate_zone, climate_moisture, animal_type, animal_subtype, sep = " | ")) %>%
        dplyr::pull(key) %>%
        unique()

      master_spec_keys <- ipcc_master %>%
        dplyr::mutate(key = paste(system_base, management_months, system_climate, system_subclimate,
                                  system_variant, climate_zone, climate_moisture, animal_type, animal_subtype, sep = " | ")) %>%
        dplyr::pull(key)

      invalid_spec_combos <- user_spec_keys[!user_spec_keys %in% master_spec_keys]
      if (length(invalid_spec_combos) > 0) {
        stop("Data Error: Manure management system is not supported for animal category in 'ipcc_mm.csv':\n",
             paste("- ", invalid_spec_combos, collapse = "\n"),
             call. = FALSE)
      }

      if ("b_0" %in% names(matched_manure) && !is.null(coefficients) &&
          all(c("description", "animal_type") %in% names(coefficients))) {
        b0_rows <- coefficients[tolower(coefficients$coefficient) == "b_0", , drop = FALSE]
        b0_sp <- tolower(b0_rows$animal_type[match(trimws(matched_manure$b_0), b0_rows$description)])
        bad <- !is.na(b0_sp) & b0_sp != tolower(matched_manure$animal_type)
        if (any(bad)) {
          details <- unique(sprintf(
            "%s ('%s' is for %s, not %s)",
            matched_manure$animal_tag[bad], matched_manure$b_0[bad], b0_sp[bad], matched_manure$animal_type[bad]
          ))
          stop("Data Error: Incompatible b_0 species tag in 'manure_management.csv': ",
               paste(details, collapse = "; "), ".", call. = FALSE)
        }
      }
    }
  }

  invisible(TRUE)
}

#' Validate Ruminant Biological Coefficients
#' @noRd
herdr_validate_ruminant_coefficients <- function(definitions, coefficients) {
  if (is.null(definitions) || nrow(definitions) == 0 || is.null(coefficients) || nrow(coefficients) == 0) {
    return(invisible(TRUE))
  }

  check_tag <- function(col_name, coeff_type, label) {
    if (!col_name %in% names(definitions)) return(character())
    vals <- stats::na.omit(definitions[[col_name]])
    vals <- vals[vals != "" & vals != "NA"]
    if (length(vals) == 0) return(character())
    valid_tags <- coefficients$description[tolower(coefficients$coefficient) == tolower(coeff_type)]
    bad <- vals[!vals %in% valid_tags]
    if (length(bad) > 0) {
      paste0(label, " (col '", col_name, "'): ", paste(unique(bad), collapse = ", "))
    } else {
      character()
    }
  }

  c_preg_col <- intersect(c("c_pregnancy_cattle", "c_pregnancy"), names(definitions))

  errors <- c(
    check_tag("cfi", "cfi", "Maintenance coefficient"),
    check_tag("ca", "ca", "Activity coefficient"),
    check_tag("c", "c", "Growth coefficient c"),
    check_tag("a", "a", "Growth coefficient a"),
    check_tag("b", "b", "Growth coefficient b"),
    if (length(c_preg_col) > 0) check_tag(c_preg_col[1], "c_pregnancy", "Pregnancy coefficient") else character()
  )

  if (length(errors) > 0) {
    stop("Data Error: Unknown coefficient tags in 'ruminant_definitions.csv':\n",
         paste("- ", errors, collapse = "\n"),
         "\nPlease verify valid coefficient descriptions in 'ipcc_coefficients.csv'.",
         call. = FALSE)
  }

  if ("animal_type" %in% names(definitions) && "animal_type" %in% names(coefficients)) {
    coeff_map <- list(
      cfi = "cfi", ca = "ca", c = "c", a = "a", b = "b",
      c_pregnancy_cattle = "c_pregnancy", c_pregnancy = "c_pregnancy"
    )
    spec_errors <- character()
    for (r in seq_len(nrow(definitions))) {
      s_type <- tolower(trimws(as.character(definitions$animal_type[r])))
      if (is.na(s_type) || s_type == "") next
      cohort_lbl <- if ("animal_tag" %in% names(definitions)) definitions$animal_tag[r] else paste("Row", r)

      for (col_name in names(coeff_map)) {
        if (!col_name %in% names(definitions)) next
        val <- trimws(as.character(definitions[[col_name]][r]))
        if (is.na(val) || val == "" || val == "NA") next

        c_type <- coeff_map[[col_name]]
        allowed_spec <- coefficients$description[
          !is.na(coefficients$coefficient) &
          !is.na(coefficients$animal_type) &
          tolower(coefficients$coefficient) == tolower(c_type) &
          tolower(coefficients$animal_type) == s_type
        ]
        if (length(allowed_spec) == 0) {
          spec_errors <- c(spec_errors, paste0("Cohort '", cohort_lbl, "' specifies '", col_name, "' = '", val,
                                               "', but '", col_name, "' is not applicable to animal_type '", s_type,
                                               "' in 'ipcc_coefficients.csv'."))
        } else if (!val %in% allowed_spec && val %in% coefficients$description[tolower(coefficients$coefficient) == tolower(c_type)]) {
          spec_errors <- c(spec_errors, paste0("Cohort '", cohort_lbl, "' has incompatible '", col_name, "' = '", val,
                                               "' for animal_type '", s_type, "'. Valid options in 'ipcc_coefficients.csv': ",
                                               paste(allowed_spec, collapse = ", ")))
        }
      }
    }
    if (length(spec_errors) > 0) {
      stop("Data Error: Incompatible species coefficients in 'ruminant_definitions.csv':\n",
           paste("- ", unique(spec_errors), collapse = "\n"),
           "\nPlease consult 'ipcc_coefficients.csv' for valid species-specific entries.",
           call. = FALSE)
    }
  }

  invisible(TRUE)
}
