#' Initialize herdr project folders and example data
#'
#' This function creates the 'user_data' and 'Examples' folders in your
#' current working directory and populates them with the default files from the package.
#'
#' @return Invisibly returns \code{NULL} after creating \code{user_data/} and \code{Examples/} in the working directory.
#' @examples
#' \dontrun{
#' herdr_init()
#' }
#' @export
herdr_init <- function() {

  folders <- c("user_data", "Examples")

  message("[herdr] Initializing project structure...")

  for (f in folders) {
    if (!dir.exists(f)) {
      dir.create(f, showWarnings = FALSE)
      message("[herdr] Created folder: ", f)
    }
  }

  path_default_example <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")
  if (path_default_example != "") {
    files_ud <- list.files(path_default_example, full.names = TRUE)

    file.copy(files_ud, "user_data", overwrite = FALSE)
    message("[herdr] Copied default template (Level1_Spain_Dairy_Cattle_2015) to 'user_data/'.")
  } else {
    message("[herdr] Note: Default example 'Level1_Spain_Dairy_Cattle_2015' not found in package.")
  }

  path_examples <- system.file("Examples", package = "herdr")
  if (path_examples != "") {
    items_to_copy <- list.files(path_examples, full.names = TRUE)

    file.copy(items_to_copy, "Examples", recursive = TRUE, overwrite = FALSE)
    message("[herdr] Copied reference examples (including subfolders) to 'Examples/'.")
  } else {
    message("[herdr] Note: No 'Examples' folder found in package.")
  }

  message("[herdr] Project initialized successfully.")
  message("[herdr] Working directory: ", getwd())
}

#' Validate Manure System Allocation Fractions
#'
#' Verifies that manure management system allocation fractions per animal cohort
#' sum to 1.0 (100%). Throws a fatal error if allocations do not sum to 1.0 within
#' the specified numerical tolerance.
#'
#' @param user_manure A data.frame containing user manure management data.
#' @param tolerance Numeric. Numerical tolerance for rounding differences. Default is 1e-3 (0.001).
#' @return Invisibly returns the aggregated allocation data.frame.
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

  if (nrow(allocation_sums) == 0) {
    return(invisible(allocation_sums))
  }

  # 1. Over-allocation check (> 100%)
  over_allocated <- allocation_sums %>% dplyr::filter(total_alloc > (1 + tolerance))
  if (nrow(over_allocated) > 0) {
    details <- paste0(over_allocated$animal_tag, " (sum = ", round(over_allocated$total_alloc, 3), ")", collapse = ", ")
    stop("Data Error: Manure allocation exceeds 1.0 (100%) for cohorts: ", details, call. = FALSE)
  }

  # 2. Under-allocation check (< 100%)
  under_allocated <- allocation_sums %>% dplyr::filter(total_alloc < (1 - tolerance))
  if (nrow(under_allocated) > 0) {
    details <- paste0(under_allocated$animal_tag, " (sum = ", round(under_allocated$total_alloc, 3), ")", collapse = ", ")
    stop("Data Error: Manure allocation is less than 1.0 (100%) for cohorts: ", details,
         ". Total manure allocation must sum to exactly 1.0.", call. = FALSE)
  }

  invisible(allocation_sums)
}

#' Validate That Every Populated Cohort Has a Manure Management System
#'
#' Stops if a cohort with animals has no row in \code{manure_management.csv};
#' otherwise its manure emissions would silently be reported as 0.
#'
#' @param pop_df Data frame with cohort keys and a \code{population} column (head).
#' @param user_manure Data frame from \code{manure_management.csv}.
#' @return Invisibly returns TRUE if all populated cohorts are covered.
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
#'
#' Verifies that:
#' \enumerate{
#'   \item Category shares in \code{diet_profiles} (forage, concentrate, milk, milk replacer) sum to 100%.
#'   \item For every category with a share > 0%, matching ingredients exist in \code{diet_ingredients}
#'         and their shares sum to 100%.
#' }
#' Throws a fatal error with informative diagnostics if any constraint is violated.
#'
#' @param diets A data.frame containing diet profiles.
#' @param ingredients A data.frame containing diet ingredients.
#' @param diet_join_keys Character vector of grouping keys (e.g. \code{"diet_tag"}). Default is \code{"diet_tag"}.
#' @param tolerance Numeric. Maximum allowable difference from 100%. Default is 0.1.
#' @return Invisibly returns TRUE if all validations pass.
#' @noRd
herdr_validate_diet_shares <- function(diets, ingredients, diet_join_keys = "diet_tag", tolerance = 0.1) {
  if (is.null(diets) || nrow(diets) == 0 || is.null(ingredients) || nrow(ingredients) == 0) {
    return(invisible(TRUE))
  }

  category_cols <- c("forage_share", "concentrate_share", "milk_share", "milk_replacer_share")
  present_cats <- intersect(category_cols, names(diets))

  # 1. Check that diet profiles categories sum to 100%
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

  # 2. Check that ingredient shares within each category sum to 100%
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

  # 3. Cross-validation: Ensure categories declared > 0% have matching ingredients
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
#'
#' Verifies that:
#' \enumerate{
#'   \item Every system combination declared in \code{user_manure}
#'         (\code{system_base}, \code{management_months}, \code{system_climate},
#'         \code{system_subclimate}, \code{climate_zone}, \code{system_variant},
#'         \code{climate_moisture}) exists in \code{ipcc_mm.csv}.
#'   \item If present in \code{user_manure}, methane producing capacity (\code{b_0}) tags
#'         exist in \code{ipcc_coefficients.csv}.
#'   \item If \code{animal_metadata} is provided, verifies that the system has valid
#'         emission factors for that specific \code{animal_type} and \code{animal_subtype}.
#' }
#' Throws a fatal error with diagnostic details if any combination or tag is invalid.
#'
#' @param user_manure Data frame containing user manure management allocations.
#' @param ipcc_master Data frame containing master IPCC manure systems (from \code{ipcc_mm.csv}).
#' @param coefficients Optional data frame of IPCC coefficients (from \code{ipcc_coefficients.csv}).
#' @param animal_metadata Optional data frame containing animal identifiers and types.
#' @return Invisibly returns TRUE if all validations pass.
#' @noRd
herdr_validate_manure_systems <- function(user_manure, ipcc_master, coefficients = NULL, animal_metadata = NULL) {
  if (is.null(user_manure) || nrow(user_manure) == 0 || is.null(ipcc_master) || nrow(ipcc_master) == 0) {
    return(invisible(TRUE))
  }

  check_data <- user_manure %>% dplyr::filter(!is.na(system_base))
  if (nrow(check_data) == 0) {
    return(invisible(TRUE))
  }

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

  # Validate b_0 tags against ipcc_coefficients if present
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

  # Validate species-specific support in ipcc_mm if animal metadata is provided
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
#'
#' Validates that biological coefficient tags declared in \code{ruminant_definitions.csv}
#' (\code{cfi}, \code{ca}, \code{c}, \code{a}, \code{b}, \code{c_pregnancy_cattle})
#' match valid entries in \code{ipcc_coefficients.csv}.
#'
#' @param definitions Data frame of ruminant definitions.
#' @param coefficients Data frame of IPCC coefficients.
#' @return Invisibly returns TRUE if all validations pass.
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

  # Species-specific compatibility check if animal_type is present in both tables
  if ("animal_type" %in% names(definitions) && "animal_type" %in% names(coefficients)) {
    coeff_map <- list(
      cfi = "cfi",
      ca = "ca",
      c = "c",
      a = "a",
      b = "b",
      c_pregnancy_cattle = "c_pregnancy",
      c_pregnancy = "c_pregnancy"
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

#' Filter Lookup Rows by a Stratum Column Without Cross-Stratum Leakage
#' @noRd
herdr_filter_stratum <- function(m, col, val) {
  if (!col %in% names(m) || nrow(m) == 0) return(m)
  col_vals <- trimws(as.character(m[[col]]))
  is_empty <- is.na(col_vals) | col_vals == "" | col_vals == "NA"

  if (!is.na(val) && nzchar(trimws(as.character(val)))) {
    v <- trimws(as.character(val))
    m_exact <- m[!is_empty & col_vals == v, , drop = FALSE]
    if (nrow(m_exact) > 0) return(m_exact)
    return(m[is_empty, , drop = FALSE])
  }

  m[is_empty, , drop = FALSE]
}

#' Resolve Demographic Parameters by Stratum
#'
#' Hierarchically matches and resolves zootechnical parameters (replacement rates,
#' fertility rates, prolificacy) per stratum (region, subregion).
#'
#' @param base_df Data.frame containing base mature cohorts (with region, subregion).
#' @param tag Character. Animal tag to resolve parameters for.
#' @param param_col Character. Column name in definitions table (e.g. "replacement_rate").
#' @param param_name Character. Parameter name in rate_parameters table. Defaults to param_col.
#' @param definitions Optional definitions data.frame (e.g. ruminant_definitions or monogastric_definitions).
#' @param rate_parameters Optional rate_parameters data.frame.
#' @param default_val Numeric. Fallback default value if not found. Default is 0.
#'
#' @return A numeric vector of length nrow(base_df).
#' @noRd
herdr_resolve_demographic_param <- function(base_df, tag, param_col, param_name = param_col,
                                           definitions = NULL, rate_parameters = NULL, default_val = 0) {
  if (is.null(base_df) || nrow(base_df) == 0) return(numeric(0))
  n <- nrow(base_df)
  out <- numeric(n)
  if (length(default_val) == 1) default_val <- rep(default_val, n)

  has_defs <- !is.null(definitions) && nrow(definitions) > 0 && param_col %in% names(definitions)
  sub_defs <- if (has_defs) definitions[definitions$animal_tag == tag, , drop = FALSE] else NULL
  if (!is.null(sub_defs) && nrow(sub_defs) == 0) sub_defs <- NULL

  has_rates <- !is.null(rate_parameters) && nrow(rate_parameters) > 0 &&
               "parameter" %in% names(rate_parameters) && "value" %in% names(rate_parameters)
  sub_rates <- if (has_rates) {
    rate_parameters[tolower(rate_parameters$parameter) == tolower(param_name) & rate_parameters$animal_tag == tag, , drop = FALSE]
  } else {
    NULL
  }
  if (!is.null(sub_rates) && nrow(sub_rates) == 0) sub_rates <- NULL

  for (i in seq_len(n)) {
    f <- if ("farm_id" %in% names(base_df)) base_df$farm_id[i] else NA_character_
    r <- if ("region" %in% names(base_df)) base_df$region[i] else NA_character_
    s <- if ("subregion" %in% names(base_df)) base_df$subregion[i] else NA_character_

    val_found <- NA_real_

    # 1. Try matching in definitions
    if (!is.null(sub_defs)) {
      m <- sub_defs %>%
        herdr_filter_stratum("farm_id", f) %>%
        herdr_filter_stratum("region", r) %>%
        herdr_filter_stratum("subregion", s)

      # Extract candidate
      for (row_idx in seq_len(nrow(m))) {
        cand <- suppressWarnings(as.numeric(m[[param_col]][row_idx]))
        if (!is.na(cand) && cand >= 0) {
          val_found <- cand
          break
        }
      }
    }

    # 2. Try matching in rate_parameters if not found in definitions
    if (is.na(val_found) && !is.null(sub_rates)) {
      m <- sub_rates %>%
        herdr_filter_stratum("farm_id", f) %>%
        herdr_filter_stratum("region", r) %>%
        herdr_filter_stratum("subregion", s)
      for (row_idx in seq_len(nrow(m))) {
        cand <- suppressWarnings(as.numeric(m$value[row_idx]))
        if (!is.na(cand) && cand >= 0) {
          val_found <- cand
          break
        }
      }
    }

    out[i] <- if (!is.na(val_found)) val_found else default_val[i]
  }

  return(out)
}

#' Resolve Productive Period Days by Stratum
#'
#' Resolves productive_period_days from livestock_weights.csv hierarchically
#' per stratum (region, subregion).
#'
#' @param base_df Data.frame containing base mature cohorts (with region, subregion).
#' @param tag Character. Animal tag to resolve period days for.
#' @param weights Optional weights data.frame (e.g. livestock_weights).
#' @param default_days Numeric or numeric vector of default period days. Default is 365.
#'
#' @return A numeric vector of length nrow(base_df).
#' @noRd
herdr_resolve_period_days <- function(base_df, tag, weights = NULL, default_days = 365) {
  if (is.null(base_df) || nrow(base_df) == 0) return(numeric(0))
  n <- nrow(base_df)
  out <- numeric(n)
  if (length(default_days) == 1) default_days <- rep(default_days, n)

  has_weights <- !is.null(weights) && nrow(weights) > 0 && "productive_period_days" %in% names(weights)

  generic_tag <- sub("_(male|female)$", "", tag)
  sub_w <- if (has_weights) {
    w_sub <- weights[weights$animal_tag == tag, , drop = FALSE]
    if (nrow(w_sub) == 0 && generic_tag != tag) {
      w_sub <- weights[weights$animal_tag == generic_tag, , drop = FALSE]
    }
    if (nrow(w_sub) > 0) w_sub else NULL
  } else {
    NULL
  }

  for (i in seq_len(n)) {
    f <- if ("farm_id" %in% names(base_df)) base_df$farm_id[i] else NA_character_
    r <- if ("region" %in% names(base_df)) base_df$region[i] else NA_character_
    s <- if ("subregion" %in% names(base_df)) base_df$subregion[i] else NA_character_

    val_found <- NA_real_

    if (!is.null(sub_w)) {
      m <- sub_w %>%
        herdr_filter_stratum("farm_id", f) %>%
        herdr_filter_stratum("region", r) %>%
        herdr_filter_stratum("subregion", s)

      for (row_idx in seq_len(nrow(m))) {
        cand <- suppressWarnings(as.numeric(m$productive_period_days[row_idx]))
        if (!is.na(cand) && cand > 0) {
          val_found <- cand
          break
        }
      }
    }

    out[i] <- if (!is.na(val_found)) val_found else default_days[i]
  }

  return(out)
}

#' Compute Daily Egg Mass (g/day) From Monogastric Definitions
#' @noRd
herdr_calc_egg_mass_g_day <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(numeric(0))
  egg_wt <- if ("egg_weight_g" %in% names(df)) suppressWarnings(as.numeric(df$egg_weight_g)) else rep(60, nrow(df))
  egg_wt <- dplyr::coalesce(egg_wt, 60)
  eggs_yr <- if ("eggs_per_year" %in% names(df)) suppressWarnings(as.numeric(df$eggs_per_year)) else rep(0, nrow(df))
  eggs_yr <- dplyr::coalesce(eggs_yr, 0)
  (eggs_yr / 365) * egg_wt
}

#' Normalize Diet Profiles and Ingredients Join Keys
#' @noRd
herdr_normalize_diets <- function(diets, ingredients) {
  legacy_diet_mode <- any(c("region", "subregion") %in% names(diets)) &&
    any(duplicated(diets$diet_tag))

  if (!legacy_diet_mode) {
    diets <- diets %>%
      dplyr::select(-dplyr::any_of(c("region", "subregion"))) %>%
      dplyr::distinct(diet_tag, .keep_all = TRUE)
    ingredients <- ingredients %>%
      dplyr::select(-dplyr::any_of(c("region", "subregion")))
    diet_join_keys <- "diet_tag"
  } else {
    diet_join_keys <- intersect(c("region", "subregion", "diet_tag"), names(diets))
    diets <- diets %>%
      dplyr::distinct(dplyr::across(dplyr::all_of(diet_join_keys)), .keep_all = TRUE)
  }

  list(diets = diets, ingredients = ingredients, diet_join_keys = diet_join_keys)
}

#' Read Standard herdr Input CSV With Character Identifier Keys
#'
#' Preserves leading zeros (e.g., `"001"`, `"08019"`) and prevents `<chr>` vs `<dbl>`
#' join mismatches across pipeline modules by parsing canonical key columns as character
#' at read time.
#'
#' @param path File path to the CSV.
#' @param optional Logical. If TRUE and file does not exist, return an empty typed tibble.
#' @param extra_char_cols Additional column names to parse as character if present.
#' @param empty_cols Column names to include when returning an empty optional tibble.
#' @return A tibble.
#' @noRd
herdr_read_input_csv <- function(path,
                                 optional = FALSE,
                                 extra_char_cols = character(),
                                 empty_cols = c("farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype")) {
  if (!file.exists(path)) {
    if (isTRUE(optional)) {
      cols_list <- stats::setNames(
        rep(list(character()), length(empty_cols)),
        empty_cols
      )
      return(tibble::as_tibble(cols_list))
    }
    stop("Data Error: Required input file not found: '", path, "'.", call. = FALSE)
  }

  hdr <- names(readr::read_csv(path, n_max = 0, show_col_types = FALSE))
  key_char_cols <- unique(c(
    "farm_id", "region", "subregion", "animal_tag", "diet_tag",
    "animal_type", "animal_subtype", "production_role",
    extra_char_cols
  ))
  present_char <- intersect(key_char_cols, hdr)
  col_spec <- if (length(present_char) > 0) {
    do.call(readr::cols, stats::setNames(
      rep(list(readr::col_character()), length(present_char)),
      present_char
    ))
  } else {
    readr::cols()
  }

  df <- readr::read_csv(path, col_types = col_spec, show_col_types = FALSE)

  if ("animal_tag" %in% names(df)) {
    if (!"region" %in% names(df)) df$region <- NA_character_
    if (!"subregion" %in% names(df)) df$subregion <- NA_character_
  }
  for (col in intersect(c("animal_type", "animal_subtype"), names(df))) {
    df[[col]] <- tolower(trimws(as.character(df[[col]])))
  }
  non_neg_cols <- intersect(c(
    "adult_weight_kg", "initial_weight_kg", "final_weight_kg", "productive_period_days",
    "milk_yield_kg_year", "wool_yield_kg_year", "fat_content_pct", "protein_content_pct",
    "eggs_per_year", "egg_weight_g"
  ), names(df))
  for (col in non_neg_cols) {
    vals <- suppressWarnings(as.numeric(as.character(df[[col]])))
    if (any(!is.na(vals) & vals < 0)) {
      stop("Data Error: Negative value(s) in '", col, "' of '", basename(path), "'.", call. = FALSE)
    }
  }

  df
}

#' Read Manure Management or IPCC Master CSV With Safe Character Keys
#' @noRd
herdr_read_manure_table <- function(path) {
  char_cols <- c(
    "farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype",
    "system_base", "management_months", "system_climate", "system_subclimate",
    "climate_zone", "system_variant", "climate_moisture", "b_0"
  )
  herdr_read_input_csv(path, optional = FALSE, extra_char_cols = char_cols)
}

#' Normalize Positional rate_parameters / definitions Arguments
#' @noRd
herdr_normalize_rate_params <- function(rate_parameters, definitions) {
  if (!is.null(rate_parameters)) {
    if (!("parameter" %in% names(rate_parameters) && "value" %in% names(rate_parameters))) {
      if (is.null(definitions)) {
        definitions <- rate_parameters
      }
      rate_parameters <- NULL
    }
  }
  list(rate_parameters = rate_parameters, definitions = definitions)
}

#' Load livestock_weights.csv Conditionally
#' @noRd
herdr_load_weights_df <- function(weights, data_dir) {
  if (!is.null(weights)) {
    return(
      weights %>%
        dplyr::mutate(dplyr::across(dplyr::any_of(c("farm_id", "region", "subregion", "animal_tag")), as.character))
    )
  }
  weights_path <- file.path(data_dir, "livestock_weights.csv")
  if (file.exists(weights_path)) {
    suppressMessages(herdr_read_input_csv(weights_path))
  } else {
    NULL
  }
}

#' Preserve Independent Non-Base Strata & Warn on Ignored Cohorts in Auto Mode
#' @noRd
herdr_preserve_non_base_cohorts <- function(census_df, base_tags, auto_tags, species_label) {
  pos <- census_df %>% dplyr::filter(population > 0)
  if (nrow(pos) == 0) {
    return(pos[0, c("farm_id", "region", "subregion", "animal_tag", "population"), drop = FALSE])
  }

  keys <- c("farm_id", "region", "subregion")
  active_strata <- pos %>%
    dplyr::filter(animal_tag %in% base_tags) %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(keys)))

  preserved <- dplyr::anti_join(pos, active_strata, by = keys) %>%
    dplyr::select(farm_id, region, subregion, animal_tag, population)

  ignored <- dplyr::semi_join(pos, active_strata, by = keys) %>%
    dplyr::filter(!animal_tag %in% auto_tags)

  if (nrow(ignored) > 0) {
    warning(sprintf(
      "Demographic Notice (%s): Non-base cohort(s) ignored in automatic_cycle = TRUE on strata with mature breeders: %s.",
      species_label, paste(unique(ignored$animal_tag), collapse = ", ")
    ), call. = FALSE)
  }

  preserved
}
