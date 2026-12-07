# ==============================================================================
# Shared Demographic & Diet Normalization Helpers
# ==============================================================================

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

#' Resolve Demographic Parameters Hierarchically by Stratum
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

    if (!is.null(sub_defs)) {
      m <- sub_defs %>%
        herdr_filter_stratum("farm_id", f) %>%
        herdr_filter_stratum("region", r) %>%
        herdr_filter_stratum("subregion", s)

      for (row_idx in seq_len(nrow(m))) {
        cand <- suppressWarnings(as.numeric(m[[param_col]][row_idx]))
        if (!is.na(cand) && cand >= 0) {
          val_found <- cand
          break
        }
      }
    }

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

  out
}

#' Resolve Productive Period Days Hierarchically by Stratum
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

  out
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
