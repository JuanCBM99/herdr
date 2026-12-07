#' Plot herdr Environmental Impact and Production Results
#'
#' @param df A dataframe returned by an individual \code{herdr} calculation
#'   module, or the named list (\code{totals} and \code{intensities}) returned
#'   by \code{generate_impact_assessment()}.
#' @param group_cols Character vector of columns to group the plot by.
#' @param func_name Name of the function that generated the data.
#' @param gwp_report Character string or named numeric vector. IPCC GWP standard used as fallback when GWP columns are not pre-calculated. Options: `"AR5"`, `"AR6"`, `"AR4"`, `"SAR"`. Default is `"AR5"`.
#' @param ar Optional alias for `gwp_report`.
#' @param functional_unit Character string specifying the functional unit for impact assessment plots: `"total"` (Gg CO2e, ha, Mm3 depriv.), `"protein"` (per kg edible protein), `"product"` (per kg commercial product), `"fcr"` (Protein Feed Conversion Ratios, `EPCR_DIAAS`, `PQR`, and Land Use Ratio `LUR`), `"milk"`, `"meat"`, `"wool"`, `"egg"`, or `"head"` (per animal head). Default is `"total"`.
#' @param impact_category Character string specifying the environmental impact category to visualize: `"ghg"` (carbon footprint), `"land"` (land use footprint), `"water"` (feed water deprivation footprint), `"overview"` (multi-criteria comparison of all footprints), or `"fcr"` (protein feed efficiency and Land Use Ratio). Default is `NULL` (auto-selected).
#' @return A ggplot2 object.
#' @examples
#' \dontrun{
#' res <- generate_impact_assessment(saveoutput = FALSE, data_dir = "user_data")
#' plot_herdr_results(res, impact_category = "ghg")
#' }
#' @export
#' @import ggplot2
#' @importFrom tidyr pivot_longer
#' @importFrom dplyr group_by summarise across all_of cur_column arrange mutate filter select bind_rows
#' @importFrom scales comma
plot_herdr_results <- function(df, group_cols = c("farm_id", "animal_tag", "region", "subregion"), func_name = NULL, gwp_report = "AR5", ar = NULL, functional_unit = "total", impact_category = NULL) {
  fu_check <- if (!is.null(functional_unit)) tolower(functional_unit[1]) else "total"
  ic_check <- if (!is.null(impact_category)) tolower(impact_category[1]) else ""

  if (is.list(df) && !is.data.frame(df)) {
    if (!is.null(df$totals) && !is.null(df$intensities)) {
      use_intensities <- (ic_check %in% c("fcr", "protein_fcr")) ||
        (fu_check %in% c("protein", "product", "milk", "meat", "wool", "egg", "fcr", "protein_fcr", "water_protein", "water_product"))

      if (use_intensities) {
        tot_df <- df$totals
        int_df <- df$intensities
        join_cols <- intersect(c("farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype", "production_role"), intersect(names(tot_df), names(int_df)))

        if (length(join_cols) > 0 && all(c("CO2eq_enteric", "CO2eq_manure", "CO2eq_N2O_direct", "CO2eq_N2O_indirect") %in% names(tot_df))) {
          ent_keys <- intersect(c("farm_id", "region", "subregion", "animal_type", "animal_subtype"), names(tot_df))
          tot_shares <- tot_df %>%
            dplyr::group_by(dplyr::across(dplyr::all_of(ent_keys))) %>%
            dplyr::mutate(
              .p_ent  = sum(CO2eq_enteric, na.rm = TRUE),
              .p_man  = sum(CO2eq_manure, na.rm = TRUE),
              .p_ndir = sum(CO2eq_N2O_direct, na.rm = TRUE),
              .p_nind = sum(CO2eq_N2O_indirect, na.rm = TRUE),
              .p_fos  = sum(CO2eq_feed_fossil_Gg, na.rm = TRUE),
              .p_luc  = sum(CO2eq_feed_luc_Gg, na.rm = TRUE),
              .p_crop = sum(Land_cropland_m2, na.rm = TRUE),
              .p_gcon = sum(Land_grassland_convertible_m2, na.rm = TRUE),
              .p_gunc = sum(Land_grassland_unconvertible_m2, na.rm = TRUE),
              .p_loth = sum(Land_other_m2, na.rm = TRUE),
              .s1_sum = .p_ent + .p_man + .p_ndir + .p_nind,
              .fd_sum = .p_fos + .p_luc,
              .ld_sum = .p_crop + .p_gcon + .p_gunc + .p_loth,
              share_ent     = dplyr::if_else(.s1_sum > 0, .p_ent / .s1_sum, 0),
              share_man     = dplyr::if_else(.s1_sum > 0, .p_man / .s1_sum, 0),
              share_n2o_dir = dplyr::if_else(.s1_sum > 0, .p_ndir / .s1_sum, 0),
              share_n2o_ind = dplyr::if_else(.s1_sum > 0, .p_nind / .s1_sum, 0),
              share_fossil  = dplyr::if_else(.fd_sum > 0, .p_fos / .fd_sum, 1),
              share_luc     = dplyr::if_else(.fd_sum > 0, .p_luc / .fd_sum, 0),
              share_crop    = dplyr::if_else(.ld_sum > 0, .p_crop / .ld_sum, 1),
              share_g_conv  = dplyr::if_else(.ld_sum > 0, .p_gcon / .ld_sum, 0),
              share_g_unco  = dplyr::if_else(.ld_sum > 0, .p_gunc / .ld_sum, 0),
              share_other   = dplyr::if_else(.ld_sum > 0, .p_loth / .ld_sum, 0)
            ) %>%
            dplyr::ungroup() %>%
            dplyr::select(dplyr::all_of(join_cols), share_ent, share_man, share_n2o_dir, share_n2o_ind, share_fossil, share_luc, share_crop, share_g_conv, share_g_unco, share_other)

          int_df <- dplyr::left_join(int_df, tot_shares, by = join_cols)
        }
        df <- int_df
      } else {
        df <- df$totals
      }
    }
  }

  if (!is.data.frame(df) || nrow(df) == 0) {
    return(NULL)
  }

  valid_groups <- intersect(group_cols, names(df))
  if (length(valid_groups) == 0) {
    return(NULL)
  }

  # Pre-populate generic '_product' intensity columns if Table 2 intensities are present
  has_table2_cols <- any(c("GHG_intensity_milk", "GHG_intensity_meat", "GHG_intensity_egg", "GHG_intensity_wool", "GHG_intensity_protein") %in% names(df))
  if (has_table2_cols) {
    m_kg <- if ("milk_FPCM_kg" %in% names(df)) tidyr::replace_na(df$milk_FPCM_kg, 0) else rep(0, nrow(df))
    c_kg <- if ("meat_carcass_weight_kg" %in% names(df)) tidyr::replace_na(df$meat_carcass_weight_kg, 0) else rep(0, nrow(df))
    e_kg <- if ("egg_fresh_kg" %in% names(df)) tidyr::replace_na(df$egg_fresh_kg, 0) else rep(0, nrow(df))
    w_kg <- if ("wool_kg" %in% names(df)) tidyr::replace_na(df$wool_kg, 0) else rep(0, nrow(df))

    sub_lc <- if ("animal_subtype" %in% names(df)) tolower(trimws(as.character(df$animal_subtype))) else rep(NA_character_, nrow(df))
    pick_primary <- function(milk_v, meat_v, egg_v, wool_v) {
      dplyr::case_when(
        sub_lc == "dairy" ~ milk_v,
        sub_lc == "layer" ~ egg_v,
        sub_lc == "meat"  ~ meat_v,
        TRUE              ~ dplyr::coalesce(milk_v, egg_v, meat_v, wool_v)
      )
    }

    df <- df %>%
      dplyr::mutate(
        GHG_intensity_product = pick_primary(GHG_intensity_milk, GHG_intensity_meat, GHG_intensity_egg, GHG_intensity_wool),
        GHG_cradle_to_farm_product = pick_primary(GHG_cradle_to_farm_milk, GHG_cradle_to_farm_meat, GHG_cradle_to_farm_egg, GHG_cradle_to_farm_wool),
        Land_intensity_product = if (all(c("Land_intensity_milk", "Land_intensity_meat", "Land_intensity_egg", "Land_intensity_wool") %in% names(df))) {
          pick_primary(Land_intensity_milk, Land_intensity_meat, Land_intensity_egg, Land_intensity_wool)
        } else {
          NA_real_
        },
        Water_intensity_product = if (all(c("Water_intensity_milk", "Water_intensity_meat", "Water_intensity_egg", "Water_intensity_wool") %in% names(df))) {
          pick_primary(Water_intensity_milk, Water_intensity_meat, Water_intensity_egg, Water_intensity_wool)
        } else {
          NA_real_
        }
      )
    df$product_weight_kg <- dplyr::case_when(
      sub_lc == "dairy" & !is.na(df$GHG_intensity_milk) & m_kg > 0 ~ m_kg,
      sub_lc == "layer" & !is.na(df$GHG_intensity_egg)  & e_kg > 0 ~ e_kg,
      sub_lc == "meat"  & !is.na(df$GHG_intensity_meat) & c_kg > 0 ~ c_kg,
      !is.na(df$GHG_intensity_milk) & m_kg > 0 ~ m_kg,
      !is.na(df$GHG_intensity_egg)  & e_kg > 0 ~ e_kg,
      !is.na(df$GHG_intensity_meat) & c_kg > 0 ~ c_kg,
      !is.na(df$GHG_intensity_wool) & w_kg > 0 ~ w_kg,
      TRUE ~ m_kg + c_kg + e_kg + w_kg
    )

    # Filter out non-producing (NA) rows for the selected functional unit before grouping
    target_fu <- dplyr::case_when(
      ic_check %in% c("fcr", "protein_fcr") | fu_check %in% c("fcr", "protein_fcr") ~ "fcr",
      fu_check %in% c("protein", "water_protein") ~ "protein",
      fu_check == "milk" ~ "milk",
      fu_check == "meat" ~ "meat",
      fu_check == "egg" ~ "egg",
      fu_check == "wool" ~ "wool",
      fu_check %in% c("product", "water_product") ~ "product",
      TRUE ~ ""
    )
    # Enterprise-level Table 2 intensities (FCR, protein, commercial products) are defined
    # at the enterprise level (farm_id, region, subregion, animal_type, animal_subtype), not per
    # animal_tag cohort. Replace animal_tag with animal_type + animal_subtype to avoid duplicate bars.
    if (target_fu %in% c("fcr", "protein", "milk", "meat", "egg", "wool", "product") &&
        "animal_tag" %in% valid_groups &&
        all(c("animal_type", "animal_subtype") %in% names(df))) {
      idx_tag <- match("animal_tag", valid_groups)
      valid_groups <- unique(append(valid_groups[-idx_tag], c("animal_type", "animal_subtype"), after = idx_tag - 1))
    }

    if (target_fu == "fcr" && "Protein_FCR_total" %in% names(df)) {
      keep_rows <- !is.na(df$Protein_FCR_total) & df$Protein_FCR_total > 0
      if (!any(keep_rows)) return(NULL)
      df <- df[keep_rows, , drop = FALSE]
    } else if (target_fu %in% c("milk", "meat", "egg", "wool", "product", "protein")) {
      g_col <- paste0("GHG_intensity_", target_fu)
      c_col <- paste0("GHG_cradle_to_farm_", target_fu)
      l_col <- paste0("Land_intensity_", target_fu)
      w_col <- paste0("Water_intensity_", target_fu)
      keep_rows <- rep(FALSE, nrow(df))
      for (col_chk in c(g_col, c_col, l_col, w_col)) {
        if (col_chk %in% names(df)) keep_rows <- keep_rows | (!is.na(df[[col_chk]]) & df[[col_chk]] > 0)
      }
      if (!any(keep_rows)) return(NULL)
      df <- df[keep_rows, , drop = FALSE]
    }
  }

  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  exclude_cols <- c("year", "fixed_coef", "weight_kg", "management_months")
  target_cols <- setdiff(num_cols, exclude_cols)

  wmean_safe <- function(x, w) {
    ok <- !is.na(x) & !is.na(w) & w > 0
    if (any(ok)) {
      return(sum(x[ok] * w[ok]) / sum(w[ok]))
    }
    val <- mean(x, na.rm = TRUE)
    if (is.nan(val)) NA_real_ else val
  }

  # 1. Build a single readable label per row from the grouping columns and preserve user's input order
  build_row_labels <- function(data_frame) {
    apply(data_frame[, valid_groups, drop = FALSE], 1, function(x) {
      valid_vals <- x[!is.na(x) & trimws(x) != ""]
      if (length(valid_vals) == 0) {
        return("Unknown")
      }
      paste(valid_vals, collapse = " - ")
    })
  }
  orig_label_order <- unique(build_row_labels(df))

  # 2. Smart aggregation: production-weighted mean for intensities/FCR/shares, sum for totals
  if (length(target_cols) > 0) {
    df_agg <- df %>%
      dplyr::group_by(dplyr::across(dplyr::all_of(valid_groups))) %>%
      dplyr::summarise(
        dplyr::across(dplyr::all_of(target_cols), function(x) {
          col_name <- dplyr::cur_column()
          cur_grp  <- dplyr::pick(dplyr::everything())

          if (grepl("_milk$", col_name, ignore.case = TRUE) && "milk_FPCM_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$milk_FPCM_kg)
          } else if (grepl("_meat$", col_name, ignore.case = TRUE) && "meat_carcass_weight_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$meat_carcass_weight_kg)
          } else if (grepl("_egg$", col_name, ignore.case = TRUE) && "egg_fresh_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$egg_fresh_kg)
          } else if (grepl("_wool$", col_name, ignore.case = TRUE) && "wool_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$wool_kg)
          } else if (grepl("^epcr|^lur$", col_name, ignore.case = TRUE) && "total_HDP_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$total_HDP_kg)
          } else if (grepl("_protein$|fcr|^epcr|^pqr$|^lur$", col_name, ignore.case = TRUE) && "total_protein_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$total_protein_kg)
          } else if (grepl("_product$", col_name, ignore.case = TRUE) && "product_weight_kg" %in% names(cur_grp)) {
            wmean_safe(x, cur_grp$product_weight_kg)
          } else if (grepl("^share_", col_name, ignore.case = TRUE)) {
            w_sh <- if (exists("target_fu") && target_fu == "milk" && "milk_FPCM_kg" %in% names(cur_grp)) {
              cur_grp$milk_FPCM_kg
            } else if (exists("target_fu") && target_fu == "meat" && "meat_carcass_weight_kg" %in% names(cur_grp)) {
              cur_grp$meat_carcass_weight_kg
            } else if (exists("target_fu") && target_fu == "egg" && "egg_fresh_kg" %in% names(cur_grp)) {
              cur_grp$egg_fresh_kg
            } else if (exists("target_fu") && target_fu == "wool" && "wool_kg" %in% names(cur_grp)) {
              cur_grp$wool_kg
            } else if (exists("target_fu") && target_fu == "protein" && "total_protein_kg" %in% names(cur_grp)) {
              cur_grp$total_protein_kg
            } else if ("product_weight_kg" %in% names(cur_grp)) {
              cur_grp$product_weight_kg
            } else if ("population" %in% names(cur_grp)) {
              cur_grp$population
            } else {
              rep(1, length(x))
            }
            wmean_safe(x, w_sh)
          } else if (grepl("pct|ef|factor|intensity|^ghg_cradle_to_farm_|rate|^dmi_kgday$|^dmi_bw_pct$|_head|kghead|_mjday|_kcal|_kgday|^rem$|^reg$|^adg_gday$|^cfi_maintenance$", col_name, ignore.case = TRUE)) {
            w_pop <- if ("population" %in% names(cur_grp)) cur_grp$population else rep(1, length(x))
            wmean_safe(x, w_pop)
          } else {
            sum(x, na.rm = TRUE)
          }
        }),
        .groups = "drop"
      )
  } else {
    df_agg <- df
  }

  df_agg$plot_label <- build_row_labels(df_agg)
  df_agg <- df_agg[order(match(df_agg$plot_label, orig_label_order)), , drop = FALSE]
  df_agg$plot_label <- factor(df_agg$plot_label, levels = rev(unique(df_agg$plot_label)))

  # =================================================================
  # VISUAL THEME
  # =================================================================
  grid_color <- "#EEF0F3"
  text_dark <- "#111827"
  text_mid <- "#4B5563"
  text_light <- "#9CA3AF"

  theme_herdr_plot <- function() {
    theme_minimal(base_size = 14, base_family = "sans") +
      theme(
        plot.title.position = "plot",
        plot.caption.position = "plot",
        plot.title = element_text(face = "bold", size = 20, color = text_dark, margin = margin(b = 6)),
        plot.subtitle = element_text(color = text_mid, size = 13.5, margin = margin(b = 20)),
        plot.caption = element_text(color = text_light, size = 10, margin = margin(t = 14), hjust = 0),
        axis.text.y = element_text(face = "bold", color = "#1F2937", size = 13, margin = margin(r = 6)),
        axis.text.x = element_text(color = "#374151", size = 12),
        axis.title.x = element_text(face = "bold", color = text_mid, size = 12.5, margin = margin(t = 12)),
        axis.title.y = element_blank(),
        axis.ticks = element_blank(),
        panel.grid.major.x = element_line(color = grid_color, linewidth = 0.7),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = unit(2.0, "lines"),
        legend.position = "top",
        legend.justification = "left",
        legend.title = element_blank(),
        legend.text = element_text(size = 12, color = text_mid),
        legend.key.size = unit(1.1, "lines"),
        legend.margin = margin(b = 10),
        strip.text = element_text(face = "bold", color = text_mid, size = 13.5),
        plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.margin = margin(t = 22, r = 36, b = 20, l = 20)
      )
  }

  fmt_num <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
  palette_categorical <- c("#2F6B4F", "#D9A441", "#B4483C", "#3B6EA5", "#6C5B9E")

  # =================================================================
  # SPECIAL-CASE PLOTS
  # =================================================================

  # A0) ENVIRONMENTAL IMPACT ASSESSMENT (Stacked Emissions + Land Footprint)
  is_impact_assessment <- identical(func_name, "generate_impact_assessment") ||
    all(c("CH4_enteric_Gg", "CH4_manure_Gg") %in% names(df_agg)) ||
    all(c("CO2eq_enteric", "CO2eq_manure") %in% names(df_agg)) ||
    has_table2_cols

  if (is_impact_assessment) {
    # 1. Resolve impact_category & functional_unit
    fu_raw <- tolower(functional_unit[1])
    fu <- fu_raw

    if (is.null(impact_category)) {
      if (fu %in% c("fcr", "protein_fcr")) {
        impact_cat <- "fcr"
      } else if (fu %in% c("cradle_breakdown", "cradle", "overview")) {
        impact_cat <- "overview"
        fu <- "total"
      } else if (fu %in% c("water", "water_total", "water_protein", "water_product", "water_head")) {
        impact_cat <- "water"
        fu <- dplyr::case_when(
          fu == "water_protein" ~ "protein",
          fu == "water_head"    ~ "head",
          fu == "water_product" ~ "product",
          TRUE                  ~ "total"
        )
      } else if (fu %in% c("land", "land_total")) {
        impact_cat <- "land"
        fu <- "total"
      } else {
        # Default fallback when not specified: overview maintains backwards-compatibility for legacy multi-panel tests
        impact_cat <- "overview"
      }
    } else {
      impact_cat <- tolower(impact_category[1])
    }

    if (impact_cat %in% c("carbon", "emissions")) impact_cat <- "ghg"
    if (impact_cat == "protein_fcr") impact_cat <- "fcr"
    if (!impact_cat %in% c("ghg", "land", "water", "overview", "fcr")) impact_cat <- "ghg"

    if (!fu %in% c("total", "protein", "product", "milk", "meat", "wool", "egg", "head", "fcr", "overview")) {
      fu <- "total"
    }

    # 2. GWP factors
    effective_gwp <- if (!is.null(ar)) ar else gwp_report
    default_factors <- tryCatch(
      resolve_gwp(effective_gwp)$values,
      error = function(e) resolve_gwp("AR5")$values
    )

    # 3. Raw GHG sources (Gg CO2e)
    co2e_ch4_ent <- if ("CO2eq_enteric" %in% names(df_agg)) {
      df_agg$CO2eq_enteric
    } else if ("CH4_enteric_Gg" %in% names(df_agg)) {
      df_agg$CH4_enteric_Gg * default_factors[["CH4"]]
    } else {
      0
    }

    co2e_ch4_man <- if ("CO2eq_manure" %in% names(df_agg)) {
      df_agg$CO2eq_manure
    } else if ("CH4_manure_Gg" %in% names(df_agg)) {
      df_agg$CH4_manure_Gg * default_factors[["CH4"]]
    } else {
      0
    }

    co2e_n2o_dir <- if ("CO2eq_N2O_direct" %in% names(df_agg)) {
      df_agg$CO2eq_N2O_direct
    } else if ("N2O_direct_Gg" %in% names(df_agg)) {
      df_agg$N2O_direct_Gg * default_factors[["N2O"]]
    } else {
      0
    }

    co2e_n2o_ind <- if ("CO2eq_N2O_indirect" %in% names(df_agg)) {
      df_agg$CO2eq_N2O_indirect
    } else if (all(c("N2O_vol_Gg", "N2O_lea_Gg") %in% names(df_agg))) {
      (df_agg$N2O_vol_Gg + df_agg$N2O_lea_Gg) * default_factors[["N2O"]]
    } else if ("CO2eq_N2O" %in% names(df_agg)) {
      pmax(0, df_agg$CO2eq_N2O - co2e_n2o_dir)
    } else {
      0
    }

    co2e_feed_fossil <- if ("CO2eq_feed_fossil_Gg" %in% names(df_agg)) {
      df_agg$CO2eq_feed_fossil_Gg
    } else {
      0
    }

    co2e_feed_luc <- if ("CO2eq_feed_luc_Gg" %in% names(df_agg)) {
      df_agg$CO2eq_feed_luc_Gg
    } else if ("CO2eq_feed_Gg" %in% names(df_agg)) {
      pmax(0, df_agg$CO2eq_feed_Gg - co2e_feed_fossil)
    } else {
      0
    }

    # 4. Raw Land components (m2)
    has_land <- "Land_m2" %in% names(df_agg) && any(df_agg$Land_m2 > 0, na.rm = TRUE)
    has_land_breakdown <- all(c("Land_cropland_m2", "Land_grassland_convertible_m2", "Land_grassland_unconvertible_m2") %in% names(df_agg))
    land_crop <- if ("Land_cropland_m2" %in% names(df_agg)) df_agg$Land_cropland_m2 else 0
    land_g_conv <- if ("Land_grassland_convertible_m2" %in% names(df_agg)) df_agg$Land_grassland_convertible_m2 else 0
    land_g_unco <- if ("Land_grassland_unconvertible_m2" %in% names(df_agg)) df_agg$Land_grassland_unconvertible_m2 else 0
    land_other <- if ("Land_other_m2" %in% names(df_agg)) df_agg$Land_other_m2 else 0
    land_total_m2 <- if ("Land_m2" %in% names(df_agg)) df_agg$Land_m2 else (land_crop + land_g_conv + land_g_unco + land_other)

    # 5. Raw Water components (m3)
    has_water <- ("Water_feed_m3" %in% names(df_agg) && any(df_agg$Water_feed_m3 > 0, na.rm = TRUE)) ||
                 ("feed_water_m3_year" %in% names(df_agg) && any(df_agg$feed_water_m3_year > 0, na.rm = TRUE))
    water_total_m3 <- if ("Water_feed_m3" %in% names(df_agg)) df_agg$Water_feed_m3 else if ("feed_water_m3_year" %in% names(df_agg)) df_agg$feed_water_m3_year else 0

    dairy_tags <- if (all(c("animal_tag", "animal_subtype") %in% names(df))) {
      unique(df$animal_tag[df$animal_subtype %in% "dairy"])
    } else {
      character()
    }

    # Special Case: Protein FCR and Human Food Competition (Mottet et al. 2017)
    if (impact_cat == "fcr" && any(c("total_protein_kg", "Protein_FCR_total") %in% names(df_agg))) {
      is_dairy <- if ("animal_subtype" %in% names(df_agg)) {
        df_agg$animal_subtype %in% "dairy"
      } else if ("animal_tag" %in% names(df_agg)) {
        df_agg$animal_tag %in% dairy_tags
      } else {
        FALSE
      }
      is_non_milking_dairy <- is_dairy &
        (if ("milk_FPCM_kg" %in% names(df_agg)) df_agg$milk_FPCM_kg == 0 else FALSE) &
        (if ("meat_carcass_weight_kg" %in% names(df_agg)) df_agg$meat_carcass_weight_kg == 0 else TRUE)

      has_direct_fcr <- "Protein_FCR_total" %in% names(df_agg) && "Protein_FCR_human_edible" %in% names(df_agg)
      has_raw_cp <- all(c("feed_CP_total_kg", "feed_CP_human_edible_kg", "total_protein_kg") %in% names(df_agg))
      has_direct_epcr <- "EPCR_DIAAS" %in% names(df_agg) && any(!is.na(df_agg$EPCR_DIAAS))
      has_raw_hdp <- all(c("feed_HDP_kg", "total_HDP_kg") %in% names(df_agg)) && any(!is.na(df_agg$feed_HDP_kg))
      has_epcr <- has_direct_epcr || has_raw_hdp
      has_direct_lur <- "LUR" %in% names(df_agg) && any(!is.na(df_agg$LUR))
      has_raw_lur <- all(c("potential_crop_HDP_kg", "total_HDP_kg") %in% names(df_agg)) && any(!is.na(df_agg$potential_crop_HDP_kg))
      has_lur <- has_direct_lur || has_raw_lur

      valid_prot <- (df_agg$total_protein_kg > 0) & !is_non_milking_dairy

      if (has_direct_fcr) {
        df_agg$fcr_total <- ifelse(valid_prot, tidyr::replace_na(df_agg$Protein_FCR_total, 0), 0)
        df_agg$fcr_human_edible <- ifelse(valid_prot, tidyr::replace_na(df_agg$Protein_FCR_human_edible, 0), 0)
      } else if (has_raw_cp) {
        df_agg$fcr_total <- ifelse(valid_prot & df_agg$total_protein_kg > 0, df_agg$feed_CP_total_kg / df_agg$total_protein_kg, 0)
        df_agg$fcr_human_edible <- ifelse(valid_prot & df_agg$total_protein_kg > 0, df_agg$feed_CP_human_edible_kg / df_agg$total_protein_kg, 0)
      } else {
        df_agg$fcr_total <- 0
        df_agg$fcr_human_edible <- 0
      }

      fcr_cols <- c("fcr_total", "fcr_human_edible")
      fcr_labels <- c("Total Protein FCR (Biological)", "Human-Edible Protein FCR (Crude Protein)")
      palette_fcr <- c(
        "Total Protein FCR (Biological)"           = "#0284C7",
        "Human-Edible Protein FCR (Crude Protein)" = "#D97706"
      )

      if (has_epcr) {
        if (has_direct_epcr) {
          df_agg$epcr_diaas <- ifelse(valid_prot, df_agg$EPCR_DIAAS, NA_real_)
        } else {
          df_agg$epcr_diaas <- ifelse(valid_prot & df_agg$total_HDP_kg > 0, df_agg$feed_HDP_kg / df_agg$total_HDP_kg, NA_real_)
        }
        fcr_cols <- c(fcr_cols, "epcr_diaas")
        fcr_labels <- c(fcr_labels, "EPCR DIAAS (Protein-Quality Adjusted)")
        palette_fcr <- c(palette_fcr, "EPCR DIAAS (Protein-Quality Adjusted)" = "#15803D")
      }

      if (has_lur) {
        if (has_direct_lur) {
          df_agg$lur <- ifelse(valid_prot, df_agg$LUR, NA_real_)
        } else {
          df_agg$lur <- ifelse(valid_prot & df_agg$total_HDP_kg > 0, df_agg$potential_crop_HDP_kg / df_agg$total_HDP_kg, NA_real_)
        }
        fcr_cols <- c(fcr_cols, "lur")
        fcr_labels <- c(fcr_labels, "LUR (Land Use Ratio)")
        palette_fcr <- c(palette_fcr, "LUR (Land Use Ratio)" = "#7C3AED")
      }

      if (has_epcr && has_lur) {
        fcr_subtitle <- "Enterprise-level feed protein & land competition: total CP, human-edible CP, DIAAS-adjusted EPCR, and GAEZ v5 Land Use Ratio (LUR)\nDashed red line at 1.0 indicates threshold: < 1.0 = Net Food Producer, > 1.0 = Net Consumer"
        fcr_xlab <- "Competition Ratio (kg feed/potential crop CP or HDP per kg animal protein or HDP)"
      } else if (has_epcr) {
        fcr_subtitle <- "Enterprise-level feed protein per kg animal protein: total CP, human-edible CP (mapping.csv), and DIAAS-adjusted HDP (FAO 2013 0.5-3 yr)\nDashed red line at 1.0 indicates threshold: < 1.0 = Net Food Producer, > 1.0 = Net Consumer"
        fcr_xlab <- "Protein Conversion Ratio (kg feed CP or HDP / kg animal protein or HDP)"
      } else {
        fcr_subtitle <- "Enterprise-level kg Crude Protein Intake per kg Animal Edible Protein Output (mapping.csv human_edible; crude protein basis)\nDashed red line at 1.0 indicates threshold: < 1.0 = Net Food Producer, > 1.0 = Net Consumer"
        fcr_xlab <- "Protein Feed Conversion Ratio (kg CP feed / kg edible protein)"
      }

      plot_long <- df_agg %>%
        dplyr::select(dplyr::all_of(c("plot_label", fcr_cols))) %>%
        tidyr::pivot_longer(
          cols = dplyr::all_of(fcr_cols),
          names_to = "metric_raw",
          values_to = "value"
        ) %>%
        dplyr::mutate(
          metric = factor(
            metric_raw,
            levels = fcr_cols,
            labels = fcr_labels
          ),
          label_text = ifelse(!is.na(value) & value > 0, sprintf("%.2f", value), "")
        )

      max_val <- if (nrow(plot_long) > 0 && any(!is.na(plot_long$value)) && max(plot_long$value, na.rm = TRUE) > 0) max(plot_long$value, na.rm = TRUE) else 2.0

      p <- ggplot(plot_long, aes(x = value, y = plot_label, fill = metric)) +
        geom_col(position = position_dodge(width = 0.78), width = 0.68, na.rm = TRUE) +
        geom_vline(xintercept = 1.0, linetype = "dashed", color = "#DC2626", linewidth = 0.85) +
        geom_text(
          aes(label = label_text),
          position = position_dodge(width = 0.78),
          hjust = -0.2,
          fontface = "bold",
          size = 3.8,
          color = "#1F2937",
          na.rm = TRUE
        ) +
        scale_fill_manual(values = palette_fcr) +
        scale_x_continuous(expand = expansion(mult = c(0, 0.18)), limits = c(0, max(max_val, 1.2) * 1.15)) +
        theme_herdr_plot() +
        theme(
          legend.position = "top",
          legend.title = element_blank(),
          legend.text = element_text(size = 11.5, face = "bold"),
          axis.title.x = element_text(margin = margin(t = 10), face = "bold", color = "#1F2937", size = 12)
        ) +
        labs(
          title = "Protein Feed Efficiency & Human Food Competition",
          subtitle = fcr_subtitle,
          x = fcr_xlab,
          y = NULL
        )

      return(p)
    }

    # 6. Scaling factors for functional units
    if (fu %in% c("protein", "product", "milk", "meat", "wool", "egg") && has_table2_cols) {
      sfx <- fu
      prod_label <- dplyr::case_when(
        fu == "milk"    ~ "FPCM milk",
        fu == "meat"    ~ "carcass meat",
        fu == "wool"    ~ "wool",
        fu == "egg"     ~ "fresh eggs",
        fu == "protein" ~ "protein",
        TRUE            ~ "product"
      )

      g_s1_col  <- paste0("GHG_intensity_", sfx)
      g_c2f_col <- paste0("GHG_cradle_to_farm_", sfx)
      l_col     <- paste0("Land_intensity_", sfx)
      w_col     <- paste0("Water_intensity_", sfx)

      s1_int    <- if (g_s1_col %in% names(df_agg)) tidyr::replace_na(df_agg[[g_s1_col]], 0) else rep(0, nrow(df_agg))
      c2f_int   <- if (g_c2f_col %in% names(df_agg)) dplyr::coalesce(df_agg[[g_c2f_col]], s1_int) else s1_int
      feed_int  <- pmax(0, c2f_int - s1_int)
      land_int  <- if (l_col %in% names(df_agg)) tidyr::replace_na(df_agg[[l_col]], 0) else rep(0, nrow(df_agg))
      water_int <- if (w_col %in% names(df_agg)) tidyr::replace_na(df_agg[[w_col]], 0) else rep(0, nrow(df_agg))

      if (all(c("share_ent", "share_man", "share_n2o_dir", "share_n2o_ind") %in% names(df_agg))) {
        co2e_ch4_ent     <- s1_int * tidyr::replace_na(df_agg$share_ent, 0)
        co2e_ch4_man     <- s1_int * tidyr::replace_na(df_agg$share_man, 0)
        co2e_n2o_dir     <- s1_int * tidyr::replace_na(df_agg$share_n2o_dir, 0)
        co2e_n2o_ind     <- s1_int * tidyr::replace_na(df_agg$share_n2o_ind, 0)
        co2e_feed_fossil <- feed_int * tidyr::replace_na(df_agg$share_fossil, 1)
        co2e_feed_luc    <- feed_int * tidyr::replace_na(df_agg$share_luc, 0)
      } else {
        co2e_ch4_ent     <- s1_int
        co2e_ch4_man     <- rep(0, nrow(df_agg))
        co2e_n2o_dir     <- rep(0, nrow(df_agg))
        co2e_n2o_ind     <- rep(0, nrow(df_agg))
        co2e_feed_fossil <- feed_int
        co2e_feed_luc    <- rep(0, nrow(df_agg))
      }

      if (all(c("share_crop", "share_g_conv", "share_g_unco", "share_other") %in% names(df_agg))) {
        land_crop          <- land_int * tidyr::replace_na(df_agg$share_crop, 1)
        land_g_conv        <- land_int * tidyr::replace_na(df_agg$share_g_conv, 0)
        land_g_unco        <- land_int * tidyr::replace_na(df_agg$share_g_unco, 0)
        land_other         <- land_int * tidyr::replace_na(df_agg$share_other, 0)
        land_total_m2      <- land_int
        has_land_breakdown <- TRUE
      } else {
        land_crop          <- land_int
        land_g_conv        <- rep(0, nrow(df_agg))
        land_g_unco        <- rep(0, nrow(df_agg))
        land_other         <- rep(0, nrow(df_agg))
        land_total_m2      <- land_int
        has_land_breakdown <- FALSE
      }

      water_total_m3 <- water_int
      has_land       <- any(land_int > 0, na.rm = TRUE)
      has_water      <- any(water_int > 0, na.rm = TRUE)

      emiss_scale <- rep(1, nrow(df_agg))
      land_scale  <- rep(1, nrow(df_agg))
      water_scale <- rep(1, nrow(df_agg))
      emiss_unit  <- paste0("kg CO2e / kg ", prod_label)
      land_unit   <- paste0("m2 / kg ", prod_label)
      water_unit  <- paste0("m\u00b3 depriv. / kg ", prod_label)
      scale_desc  <- if (fu == "protein") "per kg of edible animal protein (biophysical allocation)" else paste0("per kg of ", prod_label, " (biophysical allocation)")
    } else if (fu == "protein" && ("total_protein_kg" %in% names(df_agg) || "Water_intensity_protein" %in% names(df_agg))) {
      prot <- if ("total_protein_kg" %in% names(df_agg)) df_agg$total_protein_kg else rep(0, nrow(df_agg))
      is_dairy <- if ("animal_subtype" %in% names(df_agg)) df_agg$animal_subtype %in% "dairy" else if ("animal_tag" %in% names(df_agg)) df_agg$animal_tag %in% dairy_tags else FALSE
      is_dairy_dry <- is_dairy &
        (if ("milk_FPCM_kg" %in% names(df_agg)) df_agg$milk_FPCM_kg == 0 else FALSE) &
        (if ("meat_carcass_weight_kg" %in% names(df_agg)) df_agg$meat_carcass_weight_kg == 0 else TRUE)
      valid <- prot > 0 & !is_dairy_dry

      # Enterprise biophysical allocation to edible protein: excludes wool energy (af_protein = 1 - af_wool)
      m_kg <- if ("milk_FPCM_kg" %in% names(df_agg)) tidyr::replace_na(df_agg$milk_FPCM_kg, 0) else rep(0, nrow(df_agg))
      c_kg <- if ("meat_carcass_weight_kg" %in% names(df_agg)) tidyr::replace_na(df_agg$meat_carcass_weight_kg, 0) else rep(0, nrow(df_agg))
      e_kg <- if ("egg_fresh_kg" %in% names(df_agg)) tidyr::replace_na(df_agg$egg_fresh_kg, 0) else rep(0, nrow(df_agg))
      w_kg <- if ("wool_kg" %in% names(df_agg)) tidyr::replace_na(df_agg$wool_kg, 0) else rep(0, nrow(df_agg))
      lw_kg <- if ("meat_live_weight_kg" %in% names(df_agg)) tidyr::replace_na(df_agg$meat_live_weight_kg, 0) else c_kg / 0.54

      e_m_c <- dplyr::case_when(
        if ("animal_type" %in% names(df_agg)) df_agg$animal_type == "sheep" else FALSE ~ herdr_energy_coef$milk_sheep,
        if ("animal_type" %in% names(df_agg)) df_agg$animal_type == "goat" else FALSE ~ herdr_energy_coef$milk_goat,
        TRUE ~ herdr_energy_coef$milk_other
      )
      e_mt_c <- dplyr::case_when(
        if ("production_role" %in% names(df_agg)) df_agg$production_role == "mature" else TRUE ~ herdr_energy_coef$meat_cull,
        TRUE ~ herdr_energy_coef$meat_young
      )
      e_row_tot <- (e_m_c * m_kg) + (e_mt_c * lw_kg) + (herdr_energy_coef$egg * e_kg) + (herdr_energy_coef$wool * w_kg)
      af_prot_calc <- dplyr::if_else(e_row_tot > 0, ((e_m_c * m_kg) + (e_mt_c * lw_kg) + (herdr_energy_coef$egg * e_kg)) / e_row_tot, 1)

      emiss_scale <- ifelse(valid, (1e6 * af_prot_calc) / prot, 0)
      land_scale  <- ifelse(valid, af_prot_calc / prot, 0)
      if ("Water_intensity_protein" %in% names(df_agg) && !any(valid)) {
        water_total_m3 <- tidyr::replace_na(df_agg$Water_intensity_protein, 0)
        water_scale <- rep(1, nrow(df_agg))
        has_water <- any(water_total_m3 > 0, na.rm = TRUE)
      } else {
        water_scale <- ifelse(valid, af_prot_calc / prot, 0)
      }
      emiss_unit  <- "kg CO2e / kg protein"
      land_unit   <- "m2 / kg protein"
      water_unit  <- "m\u00b3 depriv. / kg protein"
      scale_desc  <- "per kg of edible animal protein (biophysical allocation)"
    } else if (fu == "head" && "population" %in% names(df_agg)) {
      pop <- df_agg$population
      valid <- pop > 0
      emiss_scale <- ifelse(valid, 1e6 / pop, 0)
      land_scale  <- ifelse(valid, 1 / pop, 0)
      water_scale <- ifelse(valid, 1 / pop, 0)
      emiss_unit  <- "kg CO2e / head"
      land_unit   <- "m2 / head"
      water_unit  <- "m\u00b3 depriv. / head"
      scale_desc  <- "per animal head per year"
    } else if (fu %in% c("product", "milk", "meat", "wool", "egg") && any(c("milk_FPCM_kg", "meat_carcass_weight_kg", "egg_fresh_kg", "wool_kg") %in% names(df_agg))) {
      milk_kg <- if ("milk_FPCM_kg" %in% names(df_agg)) df_agg$milk_FPCM_kg else 0
      meat_kg <- if ("meat_carcass_weight_kg" %in% names(df_agg)) df_agg$meat_carcass_weight_kg else 0
      meat_live_kg <- if ("meat_live_weight_kg" %in% names(df_agg)) df_agg$meat_live_weight_kg else (if ("meat_carcass_weight_kg" %in% names(df_agg)) df_agg$meat_carcass_weight_kg / 0.54 else 0)
      egg_kg <- if ("egg_fresh_kg" %in% names(df_agg)) df_agg$egg_fresh_kg else 0
      wool_kg <- if ("wool_kg" %in% names(df_agg)) df_agg$wool_kg else 0

      is_dairy <- if ("animal_subtype" %in% names(df_agg)) df_agg$animal_subtype %in% "dairy" else if ("animal_tag" %in% names(df_agg)) df_agg$animal_tag %in% dairy_tags else FALSE
      is_non_milking_dairy <- is_dairy & (milk_kg == 0) & (meat_kg == 0)

      e_milk_coef <- dplyr::case_when(
        if ("animal_type" %in% names(df_agg)) df_agg$animal_type == "sheep" else FALSE ~ herdr_energy_coef$milk_sheep,
        if ("animal_type" %in% names(df_agg)) df_agg$animal_type == "goat" else FALSE ~ herdr_energy_coef$milk_goat,
        TRUE ~ herdr_energy_coef$milk_other
      )
      nel_total_mj <- e_milk_coef * milk_kg

      e_meat_coef <- dplyr::case_when(
        if ("production_role" %in% names(df_agg)) df_agg$production_role == "mature" else TRUE ~ herdr_energy_coef$meat_cull,
        TRUE ~ herdr_energy_coef$meat_young
      )
      neg_total_mj <- ifelse(egg_kg > 0 | is_non_milking_dairy, 0, e_meat_coef * meat_live_kg)
      e_wool_mj <- herdr_energy_coef$wool * wool_kg
      e_egg_mj  <- herdr_energy_coef$egg * egg_kg
      e_tot_mj  <- nel_total_mj + neg_total_mj + e_wool_mj + e_egg_mj

      af_milk_calc <- ifelse(e_tot_mj > 0 & egg_kg == 0 & !is_non_milking_dairy, nel_total_mj / e_tot_mj, ifelse(milk_kg > 0, 1, 0))
      af_meat_calc <- ifelse(egg_kg > 0 | is_non_milking_dairy, 0, ifelse(e_tot_mj > 0, neg_total_mj / e_tot_mj, ifelse(meat_kg > 0, 1, 0)))
      af_wool_calc <- ifelse(e_tot_mj > 0 & egg_kg == 0 & !is_non_milking_dairy, e_wool_mj / e_tot_mj, ifelse(wool_kg > 0, 1, 0))
      af_egg_calc  <- ifelse(egg_kg > 0, 1, 0)

      if (fu == "milk") {
        prod_yield <- ifelse(is_non_milking_dairy, 0, milk_kg)
        af <- ifelse(is_non_milking_dairy, 0, af_milk_calc)
        prod_label <- "FPCM milk"
      } else if (fu == "meat") {
        prod_yield <- ifelse(is_non_milking_dairy, 0, meat_kg)
        af <- ifelse(is_non_milking_dairy, 0, af_meat_calc)
        prod_label <- "carcass meat"
      } else if (fu == "wool") {
        prod_yield <- ifelse(is_non_milking_dairy, 0, wool_kg)
        af <- ifelse(is_non_milking_dairy, 0, af_wool_calc)
        prod_label <- "wool"
      } else if (fu == "egg") {
        prod_yield <- egg_kg
        af <- af_egg_calc
        prod_label <- "fresh eggs"
      } else {
        prod_yield <- dplyr::case_when(
          is_non_milking_dairy ~ 0,
          milk_kg > 0 ~ milk_kg,
          egg_kg > 0 ~ egg_kg,
          meat_kg > 0 ~ meat_kg,
          wool_kg > 0 & af_wool_calc > 0 ~ wool_kg,
          TRUE ~ 0
        )
        af <- dplyr::case_when(
          is_non_milking_dairy ~ 0,
          milk_kg > 0 ~ af_milk_calc,
          egg_kg > 0 ~ af_egg_calc,
          meat_kg > 0 ~ af_meat_calc,
          wool_kg > 0 & af_wool_calc > 0 ~ af_wool_calc,
          TRUE ~ 0
        )
        prod_label <- "product"
      }

      valid <- prod_yield > 0 & af > 0
      emiss_scale <- ifelse(valid, (1e6 * af) / prod_yield, 0)
      land_scale  <- ifelse(valid, af / prod_yield, 0)
      water_scale <- ifelse(valid, af / prod_yield, 0)
      emiss_unit  <- paste0("kg CO2e / kg ", prod_label)
      land_unit   <- paste0("m2 / kg ", prod_label)
      water_unit  <- paste0("m\u00b3 depriv. / kg ", prod_label)
      scale_desc  <- paste0("per kg of ", prod_label, " (biophysical allocation)")
    } else {
      # Default: fu == "total"
      emiss_scale <- rep(1, nrow(df_agg))
      land_scale  <- rep(1 / 10000, nrow(df_agg)) # m2 to ha
      water_scale <- rep(1 / 1e6, nrow(df_agg))   # m3 to Mm3 (10^6 m3 depriv.)
      emiss_unit  <- "Gg CO2e"
      land_unit   <- "ha"
      water_unit  <- "Mm\u00b3 depriv."
      scale_desc  <- "total herd annual footprint"
    }

    # 7. Standardized Chart Renderers

    # --- Mode A: Carbon Footprint (GHG) ---
    if (impact_cat == "ghg") {
      df_agg$co2e_ch4_ent     <- co2e_ch4_ent * emiss_scale
      df_agg$co2e_ch4_man     <- co2e_ch4_man * emiss_scale
      df_agg$co2e_n2o_dir     <- co2e_n2o_dir * emiss_scale
      df_agg$co2e_n2o_ind     <- co2e_n2o_ind * emiss_scale
      df_agg$co2e_feed_fossil <- co2e_feed_fossil * emiss_scale
      df_agg$co2e_feed_luc    <- co2e_feed_luc * emiss_scale
      df_agg$total_val        <- df_agg$co2e_ch4_ent + df_agg$co2e_ch4_man + df_agg$co2e_n2o_dir +
                                 df_agg$co2e_n2o_ind + df_agg$co2e_feed_fossil + df_agg$co2e_feed_luc

      emiss_cols   <- c("co2e_ch4_ent", "co2e_ch4_man", "co2e_n2o_dir", "co2e_n2o_ind", "co2e_feed_fossil", "co2e_feed_luc")
      emiss_labels <- c("CH4 Enteric", "CH4 Manure", "N2O Direct", "N2O Indirect", "Feed Fossil GHG", "Feed LUC Deforestation")

      plot_long <- df_agg %>%
        dplyr::select(dplyr::all_of(c("plot_label", emiss_cols))) %>%
        tidyr::pivot_longer(cols = dplyr::all_of(emiss_cols), names_to = "component_raw", values_to = "value") %>%
        dplyr::mutate(component = factor(component_raw, levels = emiss_cols, labels = emiss_labels))

      active_comps <- plot_long %>%
        dplyr::group_by(component) %>%
        dplyr::summarise(s = sum(value, na.rm = TRUE), .groups = "drop") %>%
        dplyr::filter(s > 0) %>%
        dplyr::pull(component)

      if (length(active_comps) > 0) plot_long <- plot_long %>% dplyr::filter(component %in% active_comps)

      totals_df <- df_agg %>%
        dplyr::filter(total_val > 0) %>%
        dplyr::mutate(
          label_text = dplyr::case_when(
            total_val >= 1000 ~ scales::comma(total_val, accuracy = 1),
            total_val >= 10   ~ formatC(total_val, digits = 1, format = "f"),
            total_val >= 1    ~ formatC(total_val, digits = 2, format = "f"),
            TRUE              ~ formatC(total_val, digits = 3, format = "f")
          )
        )

      palette_ghg <- c(
        "CH4 Enteric"            = "#38BDF8",
        "CH4 Manure"             = "#1E40AF",
        "N2O Direct"             = "#7E22CE",
        "N2O Indirect"           = "#C084FC",
        "Feed Fossil GHG"        = "#D97706",
        "Feed LUC Deforestation" = "#DC2626"
      )

      p <- ggplot(plot_long, aes(x = value, y = plot_label, fill = component)) +
        geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
        geom_text(
          data = totals_df,
          aes(x = total_val, y = plot_label, label = label_text),
          inherit.aes = FALSE,
          hjust = -0.15,
          size = 4.0,
          fontface = "bold",
          color = "#1F2937"
        ) +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.20)), labels = scales::comma) +
        scale_fill_manual(values = palette_ghg) +
        labs(
          title = paste0("Carbon Footprint (", emiss_unit, ")"),
          subtitle = paste0("Greenhouse gas emissions breakdown ", scale_desc),
          x = emiss_unit,
          y = NULL
        )
      return(p)
    }

    # --- Mode B: Land Footprint (Land Use) ---
    if (impact_cat == "land") {
      df_agg$land_crop   <- land_crop * land_scale
      df_agg$land_g_conv <- land_g_conv * land_scale
      df_agg$land_g_unco <- land_g_unco * land_scale
      df_agg$land_other  <- land_other * land_scale
      df_agg$total_val   <- df_agg$land_crop + df_agg$land_g_conv + df_agg$land_g_unco + df_agg$land_other

      if (has_land_breakdown) {
        has_other <- any(df_agg$land_other > 0, na.rm = TRUE)
        l_cols <- if (has_other) c("land_crop", "land_g_conv", "land_g_unco", "land_other") else c("land_crop", "land_g_conv", "land_g_unco")
        l_labs <- if (has_other) c("Cropland", "Grassland (Conv.)", "Grassland (Unconv.)", "Land Other") else c("Cropland", "Grassland (Conv.)", "Grassland (Unconv.)")

        plot_long <- df_agg %>%
          dplyr::select(dplyr::all_of(c("plot_label", l_cols))) %>%
          tidyr::pivot_longer(cols = dplyr::all_of(l_cols), names_to = "component_raw", values_to = "value") %>%
          dplyr::mutate(component = factor(component_raw, levels = l_cols, labels = l_labs))
      } else {
        plot_long <- df_agg %>%
          dplyr::select(dplyr::all_of(c("plot_label", "total_val"))) %>%
          dplyr::mutate(value = total_val, component = factor("Land Use"))
      }

      active_comps <- plot_long %>%
        dplyr::group_by(component) %>%
        dplyr::summarise(s = sum(value, na.rm = TRUE), .groups = "drop") %>%
        dplyr::filter(s > 0) %>%
        dplyr::pull(component)

      if (length(active_comps) > 0) plot_long <- plot_long %>% dplyr::filter(component %in% active_comps)

      totals_df <- df_agg %>%
        dplyr::filter(total_val > 0) %>%
        dplyr::mutate(
          label_text = dplyr::case_when(
            total_val >= 1000 ~ scales::comma(total_val, accuracy = 1),
            total_val >= 10   ~ formatC(total_val, digits = 1, format = "f"),
            total_val >= 1    ~ formatC(total_val, digits = 2, format = "f"),
            TRUE              ~ formatC(total_val, digits = 3, format = "f")
          )
        )

      palette_land <- c(
        "Cropland"            = "#FFEA00",
        "Grassland (Conv.)"   = "#16A34A",
        "Grassland (Unconv.)" = "#15803D",
        "Land Other"          = "#9CA3AF",
        "Land Use"            = "#15803D"
      )

      p <- ggplot(plot_long, aes(x = value, y = plot_label, fill = component)) +
        geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
        geom_text(
          data = totals_df,
          aes(x = total_val, y = plot_label, label = label_text),
          inherit.aes = FALSE,
          hjust = -0.15,
          size = 4.0,
          fontface = "bold",
          color = "#1F2937"
        ) +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.20)), labels = scales::comma) +
        scale_fill_manual(values = palette_land) +
        labs(
          title = paste0("Land Footprint (", land_unit, ")"),
          subtitle = paste0("Land use requirement by agroecological type ", scale_desc),
          x = land_unit,
          y = NULL
        )
      return(p)
    }

    # --- Mode C: Water Footprint (Water Deprivation) ---
    if (impact_cat == "water") {
      df_agg$water_val <- water_total_m3 * water_scale

      totals_df <- df_agg %>%
        dplyr::filter(water_val > 0) %>%
        dplyr::mutate(
          label_text = dplyr::case_when(
            water_val >= 1000 ~ scales::comma(water_val, accuracy = 1),
            water_val >= 10   ~ formatC(water_val, digits = 1, format = "f"),
            water_val >= 1    ~ formatC(water_val, digits = 2, format = "f"),
            TRUE              ~ formatC(water_val, digits = 3, format = "f")
          )
        )

      p <- ggplot(df_agg, aes(x = water_val, y = plot_label)) +
        geom_col(width = 0.62, fill = "#0284C7", color = "#0369A1", linewidth = 0.3) +
        geom_text(
          data = totals_df,
          aes(x = water_val, y = plot_label, label = label_text),
          hjust = -0.15,
          size = 4.0,
          fontface = "bold",
          color = "#1F2937"
        ) +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.20)), labels = scales::comma) +
        labs(
          title = paste0("Water Deprivation Footprint (", water_unit, ")"),
          subtitle = paste0("Freshwater deprivation from feed production (AWARE / EF 3.1 scarcity-weighted) ", scale_desc),
          x = if (fu %in% c("protein", "product", "milk", "meat", "wool", "egg")) paste0("Water Intensity (", water_unit, ")") else if (fu == "head") paste0("Water Deprivation per Head (", water_unit, ")") else paste0("Water Deprivation (", water_unit, ")"),
          y = NULL
        )
      return(p)
    }

    # --- Mode D: Multi-Impact Overview ---
    if (impact_cat == "overview") {
      df_agg$co2e_ch4_ent     <- co2e_ch4_ent * emiss_scale
      df_agg$co2e_ch4_man     <- co2e_ch4_man * emiss_scale
      df_agg$co2e_n2o_dir     <- co2e_n2o_dir * emiss_scale
      df_agg$co2e_n2o_ind     <- co2e_n2o_ind * emiss_scale
      df_agg$co2e_feed_fossil <- co2e_feed_fossil * emiss_scale
      df_agg$co2e_feed_luc    <- co2e_feed_luc * emiss_scale

      emiss_cols   <- c("co2e_ch4_ent", "co2e_ch4_man", "co2e_n2o_dir", "co2e_n2o_ind", "co2e_feed_fossil", "co2e_feed_luc")
      emiss_labels <- c("CH4 Enteric", "CH4 Manure", "N2O Direct", "N2O Indirect", "Feed Fossil GHG", "Feed LUC Deforestation")

      if (fu_raw %in% c("cradle_breakdown", "cradle")) {
        emiss_panel <- "Cradle-to-Farm GHG (Gg CO2e)"
        land_panel  <- "Land Footprint (ha)"
        water_panel <- "Water Deprivation (Mm\u00b3 depriv.)"
        overview_title <- "Cradle-to-Farm-Gate Scope 1 + Scope 3 LCA Breakdown"
      } else if (fu == "head") {
        emiss_panel <- "GHG per Head (kg CO2e / head)"
        land_panel  <- "Land per Head (m2 / head)"
        water_panel <- "Water per Head (m\u00b3 depriv. / head)"
        overview_title <- "Environmental Impact Assessment"
      } else if (fu == "protein") {
        emiss_panel <- "GHG Intensity (kg CO2e / kg protein)"
        land_panel  <- "Land Footprint (m2 / kg protein)"
        water_panel <- "Water Intensity (m\u00b3 depriv. / kg protein)"
        overview_title <- "Environmental Impact Assessment"
      } else if (fu %in% c("product", "milk", "meat", "wool", "egg")) {
        emiss_panel <- paste0("GHG Intensity (", emiss_unit, ")")
        land_panel  <- paste0("Land Footprint (", land_unit, ")")
        water_panel <- paste0("Water Intensity (", water_unit, ")")
        overview_title <- "Environmental Impact Assessment"
      } else {
        emiss_panel <- "GHG Emissions (Gg CO2e)"
        land_panel  <- "Land Footprint (ha)"
        water_panel <- "Water Deprivation (Mm\u00b3 depriv.)"
        overview_title <- "Environmental Impact Assessment"
      }

      emissions_df <- df_agg %>%
        dplyr::select(dplyr::all_of(c("plot_label", emiss_cols))) %>%
        tidyr::pivot_longer(cols = dplyr::all_of(emiss_cols), names_to = "component_raw", values_to = "value") %>%
        dplyr::mutate(
          panel = emiss_panel,
          component = factor(component_raw, levels = emiss_cols, labels = emiss_labels)
        ) %>%
        dplyr::select(plot_label, value, panel, component)

      panel_list <- list(emissions_df)

      if (has_land) {
        if (has_land_breakdown) {
          df_agg$land_crop   <- land_crop * land_scale
          df_agg$land_g_conv <- land_g_conv * land_scale
          df_agg$land_g_unco <- land_g_unco * land_scale
          df_agg$land_other  <- land_other * land_scale
          has_other <- any(df_agg$land_other > 0, na.rm = TRUE)
          l_cols <- if (has_other) c("land_crop", "land_g_conv", "land_g_unco", "land_other") else c("land_crop", "land_g_conv", "land_g_unco")
          l_labs <- if (has_other) c("Cropland", "Grassland (Conv.)", "Grassland (Unconv.)", "Land Other") else c("Cropland", "Grassland (Conv.)", "Grassland (Unconv.)")

          land_df <- df_agg %>%
            dplyr::select(dplyr::all_of(c("plot_label", l_cols))) %>%
            tidyr::pivot_longer(cols = dplyr::all_of(l_cols), names_to = "component_raw", values_to = "value") %>%
            dplyr::mutate(panel = land_panel, component = factor(component_raw, levels = l_cols, labels = l_labs)) %>%
            dplyr::select(plot_label, value, panel, component)
        } else {
          df_agg$land_val <- land_total_m2 * land_scale
          land_df <- df_agg %>%
            dplyr::select(dplyr::all_of(c("plot_label", "land_val"))) %>%
            dplyr::mutate(value = land_val, panel = land_panel, component = factor("Land Use")) %>%
            dplyr::select(plot_label, value, panel, component)
        }
        panel_list <- c(panel_list, list(land_df))
      }

      if (has_water) {
        df_agg$water_val <- water_total_m3 * water_scale
        water_df <- df_agg %>%
          dplyr::select(dplyr::all_of(c("plot_label", "water_val"))) %>%
          dplyr::mutate(value = water_val, panel = water_panel, component = factor("Water Deprivation")) %>%
          dplyr::select(plot_label, value, panel, component)
        panel_list <- c(panel_list, list(water_df))
      }

      plot_data <- dplyr::bind_rows(panel_list)
      unique_panels <- unique(plot_data$panel)
      plot_data$panel <- factor(plot_data$panel, levels = unique_panels)

      palette_overview <- c(
        "CH4 Enteric"            = "#38BDF8",
        "CH4 Manure"             = "#1E40AF",
        "N2O Direct"             = "#7E22CE",
        "N2O Indirect"           = "#C084FC",
        "Feed Fossil GHG"        = "#D97706",
        "Feed LUC Deforestation" = "#DC2626",
        "Cropland"               = "#FFEA00",
        "Grassland (Conv.)"      = "#16A34A",
        "Grassland (Unconv.)"    = "#15803D",
        "Land Other"             = "#9CA3AF",
        "Land Use"               = "#15803D",
        "Water Deprivation"      = "#0284C7"
      )

      active_comps <- plot_data %>%
        dplyr::group_by(component) %>%
        dplyr::summarise(s = sum(value, na.rm = TRUE), .groups = "drop") %>%
        dplyr::filter(s > 0) %>%
        dplyr::pull(component)

      if (length(active_comps) > 0) plot_data <- plot_data %>% dplyr::filter(component %in% active_comps)

      totals_df <- plot_data %>%
        dplyr::group_by(plot_label, panel) %>%
        dplyr::summarise(total_val = sum(value, na.rm = TRUE), .groups = "drop") %>%
        dplyr::filter(total_val > 0) %>%
        dplyr::mutate(
          label_text = dplyr::case_when(
            total_val >= 1000 ~ scales::comma(total_val, accuracy = 1),
            total_val >= 10   ~ formatC(total_val, digits = 1, format = "f"),
            total_val >= 1    ~ formatC(total_val, digits = 2, format = "f"),
            TRUE              ~ formatC(total_val, digits = 3, format = "f")
          )
        )

      p <- ggplot(plot_data, aes(x = value, y = plot_label, fill = component)) +
        geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
        geom_text(
          data = totals_df,
          aes(x = total_val, y = plot_label, label = label_text),
          inherit.aes = FALSE,
          hjust = -0.15,
          size = 4.0,
          fontface = "bold",
          color = "#1F2937"
        ) +
        facet_wrap(~panel, scales = "free_x") +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.20)), labels = scales::comma) +
        scale_fill_manual(values = palette_overview, drop = TRUE) +
        labs(
          title = overview_title,
          subtitle = paste0("Multi-criteria environmental footprint summary ", scale_desc),
          x = NULL
        )
      return(p)
    }

    return(NULL)
  }

  # A_feed) FEED ENVIRONMENTAL FOOTPRINT (Standalone calculate_feed_emissions)
  is_feed_footprint <- identical(func_name, "calculate_feed_emissions") ||
    all(c("feed_CO2e_fossil_kg_year", "feed_CO2e_luc_kg_year", "feed_water_m3_year") %in% names(df_agg))

  if (is_feed_footprint) {
    fu <- tolower(functional_unit[1])
    is_per_head <- fu == "head" && ("population" %in% names(df_agg) || "feed_CO2e_per_head_year" %in% names(df_agg))
    feed_impact <- if (!is.null(impact_category)) tolower(impact_category[1]) else "overview"

    pop <- if ("population" %in% names(df_agg)) df_agg$population else 1
    pop_safe <- ifelse(pop > 0, pop, 1)

    if (is_per_head) {
      df_agg$fossil_val <- df_agg$feed_CO2e_fossil_kg_year / pop_safe
      df_agg$luc_val    <- df_agg$feed_CO2e_luc_kg_year / pop_safe
      df_agg$water_val  <- df_agg$feed_water_m3_year / pop_safe
      emiss_unit <- "kg CO2e / head"
      water_unit <- "m\u00b3 depriv. / head"
      sub_title  <- "Annual feed environmental footprint per animal head (ECOALIM V9 / EF 3.1 AWARE)"
    } else {
      df_agg$fossil_val <- df_agg$feed_CO2e_fossil_kg_year / 1000
      df_agg$luc_val    <- df_agg$feed_CO2e_luc_kg_year / 1000
      df_agg$water_val  <- df_agg$feed_water_m3_year
      emiss_unit <- "t CO2e"
      water_unit <- "m\u00b3 depriv."
      sub_title  <- "Total annual feed greenhouse gas emissions and water deprivation (ECOALIM V9 / EF 3.1 AWARE)"
    }

    df_agg$total_ghg <- df_agg$fossil_val + df_agg$luc_val

    if (feed_impact == "water") {
      totals_df <- df_agg %>%
        dplyr::filter(water_val > 0) %>%
        dplyr::mutate(label_text = ifelse(water_val >= 1000, scales::comma(water_val, accuracy = 1), formatC(water_val, digits = 1, format = "f")))

      p <- ggplot(df_agg, aes(x = water_val, y = plot_label)) +
        geom_col(width = 0.62, fill = "#0284C7", color = "#0369A1", linewidth = 0.3) +
        geom_text(data = totals_df, aes(x = water_val, y = plot_label, label = label_text), hjust = -0.15, size = 4.0, fontface = "bold", color = "#1F2937") +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.25)), labels = scales::comma) +
        labs(
          title = paste0("Feed Water Deprivation (", water_unit, ")"),
          subtitle = if (is_per_head) "Annual upstream feed water deprivation per animal head (AWARE / EF 3.1)" else "Total annual upstream feed water deprivation (AWARE / EF 3.1)",
          x = paste0("Water Deprivation (", water_unit, ")"),
          y = NULL
        )
      return(p)
    }

    if (feed_impact == "ghg") {
      ghg_long <- df_agg %>%
        dplyr::select(dplyr::all_of(c("plot_label", "fossil_val", "luc_val"))) %>%
        tidyr::pivot_longer(cols = c("fossil_val", "luc_val"), names_to = "component_raw", values_to = "value") %>%
        dplyr::mutate(component = factor(component_raw, levels = c("fossil_val", "luc_val"), labels = c("Fossil & Inputs", "LUC Deforestation")))

      totals_df <- df_agg %>%
        dplyr::filter(total_ghg > 0) %>%
        dplyr::mutate(label_text = ifelse(total_ghg >= 1000, scales::comma(total_ghg, accuracy = 1), formatC(total_ghg, digits = 1, format = "f")))

      p <- ggplot(ghg_long, aes(x = value, y = plot_label, fill = component)) +
        geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
        geom_text(data = totals_df, aes(x = total_ghg, y = plot_label, label = label_text), inherit.aes = FALSE, hjust = -0.15, size = 4.0, fontface = "bold", color = "#1F2937") +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.25)), labels = scales::comma) +
        scale_fill_manual(values = c("Fossil & Inputs" = "#D97706", "LUC Deforestation" = "#DC2626")) +
        labs(
          title = paste0("Feed Greenhouse Gas Emissions (", emiss_unit, ")"),
          subtitle = if (is_per_head) "Annual upstream feed GHG emissions per animal head (ECOALIM v9 / EF 3.1)" else "Total annual upstream feed GHG emissions (ECOALIM v9 / EF 3.1)",
          x = paste0("Feed GHG (", emiss_unit, ")"),
          y = NULL
        )
      return(p)
    }

    # Default: overview (2 panels)
    emiss_panel <- if (is_per_head) "Feed GHG per Head (kg CO2e / head)" else "Feed GHG Emissions (t CO2e)"
    water_panel <- if (is_per_head) "Water per Head (m\u00b3 depriv. / head)" else "Water Deprivation (m\u00b3 depriv.)"

    ghg_df <- df_agg %>%
      dplyr::select(dplyr::all_of(c("plot_label", "fossil_val", "luc_val"))) %>%
      tidyr::pivot_longer(cols = c("fossil_val", "luc_val"), names_to = "component_raw", values_to = "value") %>%
      dplyr::mutate(
        panel = emiss_panel,
        component = factor(component_raw, levels = c("fossil_val", "luc_val"), labels = c("Fossil & Inputs", "LUC Deforestation"))
      ) %>%
      dplyr::select(plot_label, value, panel, component)

    water_df <- df_agg %>%
      dplyr::select(dplyr::all_of(c("plot_label", "water_val"))) %>%
      dplyr::mutate(
        value = water_val,
        panel = water_panel,
        component = factor("Water Deprivation")
      ) %>%
      dplyr::select(plot_label, value, panel, component)

    plot_data <- dplyr::bind_rows(ghg_df, water_df)
    plot_data$panel <- factor(plot_data$panel, levels = c(emiss_panel, water_panel))

    palette_feed <- c(
      "Fossil & Inputs"   = "#D97706",
      "LUC Deforestation" = "#DC2626",
      "Water Deprivation" = "#0284C7"
    )

    totals_df <- plot_data %>%
      dplyr::group_by(plot_label, panel) %>%
      dplyr::summarise(total_val = sum(value, na.rm = TRUE), .groups = "drop") %>%
      dplyr::filter(total_val > 0) %>%
      dplyr::mutate(label_text = ifelse(total_val >= 1000, scales::comma(total_val, accuracy = 1), formatC(total_val, digits = 1, format = "f")))

    p <- ggplot(plot_data, aes(x = value, y = plot_label, fill = component)) +
      geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
      geom_text(data = totals_df, aes(x = total_val, y = plot_label, label = label_text), inherit.aes = FALSE, hjust = -0.15, size = 4.0, fontface = "bold", color = "#1F2937") +
      facet_wrap(~panel, scales = "free_x") +
      theme_herdr_plot() +
      scale_x_continuous(expand = expansion(mult = c(0, 0.20)), labels = scales::comma) +
      scale_fill_manual(values = palette_feed) +
      labs(
        title = "Feed Environmental Footprint",
        subtitle = sub_title,
        x = NULL
      )
    return(p)
  }

  # A) DIET / NUTRIENT PROFILES (grouped bars)
  if (all(c("DE_pct", "CP_pct") %in% names(df_agg))) {
    cols_to_pivot <- intersect(c("DE_pct", "CP_pct", "NDF_pct", "ASH_pct"), names(df_agg))

    df_long <- tidyr::pivot_longer(df_agg, cols = dplyr::all_of(cols_to_pivot), names_to = "Nutrient", values_to = "Percentage")

    return(
      ggplot(df_long, aes(x = Percentage, y = plot_label, fill = Nutrient)) +
        geom_col(position = position_dodge(width = 0.72), width = 0.66) +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
        scale_fill_manual(values = palette_categorical) +
        labs(
          title = "Diet Composition Profiles",
          subtitle = "Nutritional variables comparison (%)",
          x = "Percentage (%)"
        )
    )
  }

  # C) LAND USE BREAKDOWN (stacked bars by land_type)
  if ("land_type" %in% names(df) && any(c("total_land_use_m2", "land_use_per_animal_m2") %in% names(df))) {
    target_land_var <- if ("total_land_use_m2" %in% names(df)) "total_land_use_m2" else "land_use_per_animal_m2"

    df_land <- df %>%
      dplyr::filter(!land_type %in% c("none", "no_land", NA_character_))

    if (nrow(df_land) > 0) {
      df_land_agg <- df_land %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(c(valid_groups, "land_type")))) %>%
        dplyr::summarise(
          Land_Val = sum(.data[[target_land_var]], na.rm = TRUE),
          .groups = "drop"
        )

      df_land_agg$plot_label <- build_row_labels(df_land_agg)

      totals <- stats::aggregate(Land_Val ~ plot_label, data = df_land_agg, FUN = sum)
      totals <- totals[order(match(totals$plot_label, orig_label_order)), , drop = FALSE]
      df_land_agg$plot_label <- factor(df_land_agg$plot_label, levels = rev(unique(totals$plot_label)))
      totals$plot_label <- factor(totals$plot_label, levels = levels(df_land_agg$plot_label))

      totals$label_text <- dplyr::case_when(
        totals$Land_Val >= 1000 ~ scales::comma(totals$Land_Val, accuracy = 1),
        totals$Land_Val >= 10 ~ formatC(totals$Land_Val, digits = 1, format = "f"),
        totals$Land_Val >= 1 ~ formatC(totals$Land_Val, digits = 2, format = "f"),
        TRUE ~ formatC(totals$Land_Val, digits = 3, format = "f")
      )

      palette_land <- c(
        "cropland"                = "#D97706",
        "grassland_convertible"   = "#16A34A",
        "grassland_unconvertible" = "#15803D"
      )

      labels_land <- c(
        "cropland"                = "Cropland",
        "grassland_convertible"   = "Grassland (Convertible)",
        "grassland_unconvertible" = "Grassland (Unconvertible)"
      )

      unit_title <- if (target_land_var == "total_land_use_m2") "Total Land Use (m2)" else "Land Use per Animal (m2)"
      subtitle_txt <- if (target_land_var == "total_land_use_m2") "Total land footprint breakdown by agroecological type" else "Land footprint per animal by agroecological type"

      return(
        ggplot(df_land_agg, aes(x = Land_Val, y = plot_label, fill = land_type)) +
          geom_col(position = position_stack(reverse = TRUE), width = 0.62) +
          geom_text(
            data = totals,
            aes(x = Land_Val, y = plot_label, label = label_text),
            inherit.aes = FALSE,
            hjust = -0.15,
            size = 4.0,
            fontface = "bold",
            color = "#1F2937"
          ) +
          theme_herdr_plot() +
          scale_x_continuous(expand = expansion(mult = c(0, 0.18)), labels = scales::comma) +
          scale_fill_manual(
            values = palette_land,
            labels = labels_land,
            drop = TRUE
          ) +
          labs(
            title = "Feed-Related Land Use",
            subtitle = subtitle_txt,
            x = unit_title
          )
      )
    }
  }

  # D) EDIBLE PROTEIN PRODUCTION (stacked bars by commodity)
  if (all(c("milk_protein_kg", "meat_protein_kg", "egg_protein_kg") %in% names(df_agg))) {
    df_long <- tidyr::pivot_longer(
      df_agg,
      cols = c("milk_protein_kg", "meat_protein_kg", "egg_protein_kg"),
      names_to = "Protein_Source", values_to = "Protein_kg"
    )

    palette_protein <- c(
      "milk_protein_kg" = "#3B6EA5",
      "meat_protein_kg" = "#B4483C",
      "egg_protein_kg"  = "#D9A441"
    )

    labels_protein <- c(
      "milk_protein_kg" = "Milk Protein",
      "meat_protein_kg" = "Meat Protein",
      "egg_protein_kg"  = "Egg Protein"
    )

    return(
      ggplot(df_long, aes(x = Protein_kg, y = plot_label, fill = Protein_Source)) +
        geom_col(width = 0.62) +
        theme_herdr_plot() +
        scale_x_continuous(expand = expansion(mult = c(0, 0.08)), labels = scales::comma) +
        scale_fill_manual(
          values = palette_protein,
          labels = labels_protein
        ) +
        labs(
          title = "Edible Protein Production",
          subtitle = "Total human-edible protein output by product (kg protein)",
          x = "Edible Protein (kg)"
        )
    )
  }

  # =================================================================
  # UNIVERSAL PLOT (all other functions)
  # =================================================================
  target_var_dict <- list(
    generate_impact_assessment            = "CO2eq_Total_Gg",
    calculate_DMI                         = "DMI_kgday",
    calculate_ge                          = "GE_MJday",
    calculate_vs                          = "VS_kgday",
    calculate_monogastric_energy          = "ME_total_kcal_day",
    calculate_population                  = "population",
    calculate_production                  = "total_protein_kg",
    calculate_emissions_enteric           = "total_CH4_enteric_Ggyear",
    calculate_CH4_manure                  = "total_CH4_mm_kgyear",
    calculate_N2O_direct_manure           = "direct_N2O_kgyear",
    calculate_N2O_indirect_leaching       = "N2O_leach_kgyear",
    calculate_N2O_indirect_volatilization = "N2O_vol_kgyear",
    calculate_land_use                    = "total_land_use_m2",
    calculate_NE_pregnancy                = "NEpregnancy_MJday",
    calculate_NE_wool                     = "NEwool_MJday",
    calculate_NE_work                     = "NEwork_MJday",
    calculate_NEa                         = "NEa_MJday",
    calculate_NEg                         = "NEg_MJday",
    calculate_NEl                         = "NEl_MJday",
    calculate_NEm                         = "NEm_MJday",
    calculate_feed_emissions              = "feed_CO2e_total_kg_year"
  )

  main_var <- NULL
  if (!is.null(func_name) && func_name %in% names(target_var_dict)) {
    if (target_var_dict[[func_name]] %in% names(df_agg)) main_var <- target_var_dict[[func_name]]
  }
  if (is.null(main_var)) {
    known_vars <- unlist(target_var_dict, use.names = FALSE)
    found_vars <- intersect(known_vars, names(df_agg))
    if (length(found_vars) > 0) main_var <- found_vars[1]
  }
  if (is.null(main_var)) {
    if (length(target_cols) == 0) {
      return(NULL)
    }
    main_var <- tail(target_cols, 1)
  }

  clean_title <- gsub("_", " ", main_var)
  palette <- if (grepl("NE|GE|ME", main_var, ignore.case = TRUE)) "inferno" else "mako"

  p <- ggplot(df_agg, aes(x = .data[[main_var]], y = plot_label, fill = .data[[main_var]])) +
    geom_col(show.legend = FALSE, width = 0.6) +
    geom_text(
      aes(label = fmt_num(.data[[main_var]])),
      hjust = -0.18, size = 4, fontface = "bold", color = text_mid
    ) +
    theme_herdr_plot() +
    scale_fill_viridis_c(option = palette, begin = 0.35, end = 0.85) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.22))) +
    labs(
      title = paste("Results for", clean_title),
      subtitle = paste("Aggregated by:", paste(valid_groups, collapse = ", ")),
      x = clean_title
    )

  return(p)
}
