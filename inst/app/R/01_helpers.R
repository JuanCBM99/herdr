# ==============================================================================
# herdr — Data I/O & Handsontable Helpers
# ==============================================================================

# --- Data I/O Sanitization ---

enforce_column_order <- function(df, id) {
  if (is.null(df) || ncol(df) == 0) return(df)

  desired_lead <- switch(id,
    "census" = c("farm_id", "animal_tag", "region", "subregion", "population"),
    "def" = c("farm_id", "animal_tag", "region", "subregion", "animal_type", "animal_subtype", "production_role"),
    "mono" = c("farm_id", "animal_tag", "region", "subregion", "animal_type", "animal_subtype", "production_role"),
    "weights" = c("farm_id", "animal_tag", "region", "subregion"),
    "manure" = c("farm_id", "animal_tag", "region", "subregion"),
    "diet_ingr" = c("diet_tag", "ingredient_type", "ingredient", "ingredient_share", "country_of_origin", "custom_yield_kg_ha"),
    NULL
  )

  if (!is.null(desired_lead)) {
    present_lead <- intersect(desired_lead, names(df))
    remaining <- setdiff(names(df), present_lead)
    df <- df[, c(present_lead, remaining), drop = FALSE]
  }
  df
}

read_clean <- function(path) {
  if (!file.exists(path)) return(data.frame())
  char_keys <- c(
    "farm_id", "region", "subregion", "animal_tag", "diet_tag",
    "animal_type", "animal_subtype", "production_role",
    "c", "a", "b", "description"
  )
  hdr <- tryCatch(
    names(readr::read_csv(path, n_max = 0, show_col_types = FALSE, progress = FALSE)),
    error = function(e) character(0)
  )
  present_char <- intersect(char_keys, hdr)
  col_spec <- if (length(present_char) > 0) {
    do.call(readr::cols, stats::setNames(rep(list(readr::col_character()), length(present_char)), present_char))
  } else {
    readr::cols()
  }

  df <- readr::read_csv(path, col_types = col_spec, show_col_types = FALSE, lazy = FALSE, progress = FALSE) %>%
    dplyr::mutate(dplyr::across(where(is.logical), as.character))

  fname <- basename(path)
  if (fname == "ruminant_definitions.csv") {
    df <- enforce_column_order(df, "def")
  } else if (fname == "monogastric_definitions.csv") {
    df <- enforce_column_order(df, "mono")
  } else if (fname == "diet_ingredients.csv") {
    df <- enforce_column_order(df, "diet_ingr")
  }
  df
}

save_clean <- function(df, path) {
  if (is.null(df) || ncol(df) == 0) return(invisible(NULL))
  fname <- basename(path)
  if (fname == "ruminant_definitions.csv") {
    df <- enforce_column_order(df, "def")
  } else if (fname == "monogastric_definitions.csv") {
    df <- enforce_column_order(df, "mono")
  } else if (fname == "diet_ingredients.csv") {
    df <- enforce_column_order(df, "diet_ingr")
  }
  if (nrow(df) == 0) {
    return(readr::write_csv(df, path, na = ""))
  }
  key_column <- intersect(c("animal_tag", "diet_tag", "ingredient", "description", "system_base"), names(df))[1]
  if (!is.na(key_column)) {
    df <- df %>% dplyr::filter(!is.na(.data[[key_column]]) & trimws(as.character(.data[[key_column]])) != "")
  }
  df %>%
    dplyr::mutate(dplyr::across(where(is.logical), ~ NA_character_)) %>%
    dplyr::mutate(dplyr::across(where(is.character), ~ dplyr::na_if(., ""))) %>%
    dplyr::mutate(dplyr::across(where(is.character), ~ dplyr::na_if(., "NA"))) %>%
    readr::write_csv(path, na = "")
}

build_keys <- function(df) {
  if (is.null(df) || nrow(df) == 0 || !"animal_tag" %in% names(df)) return(character(0))

  clean_col <- function(col_name) {
    if (col_name %in% names(df)) {
      v <- trimws(as.character(df[[col_name]]))
      v[is.na(v) | v == "NA"] <- ""
      v
    } else {
      rep("", nrow(df))
    }
  }

  tag <- clean_col("animal_tag")
  farm <- clean_col("farm_id")
  reg <- clean_col("region")
  subreg <- clean_col("subregion")

  keys <- paste(tag, farm, reg, subreg, sep = " | ")
  keys[tag == ""] <- ""
  keys
}

format_cohort_label <- function(key) {
  if (is.null(key) || length(key) == 0 || trimws(key) == "") return("")
  parts <- strsplit(key, " \\| ")[[1]]
  tag <- parts[1]
  if (is.na(tag) || trimws(tag) == "") return("")
  extras <- parts[-1]
  extras <- extras[extras != ""]
  if (length(extras) > 0) {
    paste0(tag, " (", paste(extras, collapse = " | "), ")")
  } else {
    tag
  }
}

# --- Canonical Demographic Cohorts Catalog ---
DEMOGRAPHIC_SPECIES_MAP <- list(
  cattle = c(
    "dairy_calves_female_replacement",
    "dairy_yearlings_female_replacement",
    "feedlot_calves_male",
    "feedlot_calves_female",
    "beef_calves_male",
    "beef_calves_female",
    "beef_fattening_male",
    "beef_fattening_female",
    "beef_calves_male_replacement",
    "beef_calves_female_replacement",
    "beef_yearlings_male_replacement",
    "beef_yearlings_female_replacement"
  ),
  sheep = c(
    "lamb_female_dairy_replacement",
    "lamb_male_dairy_replacement",
    "lamb_female_meat_replacement",
    "lamb_male_meat_replacement",
    "lamb_dairy_slaughter",
    "lamb_meat_slaughter"
  ),
  goat = c(
    "kid_goat_female_dairy_replacement",
    "kid_goat_male_dairy_replacement",
    "kid_goat_female_meat_replacement",
    "kid_goat_male_meat_replacement",
    "kid_goat_dairy_slaughter",
    "kid_goat_meat_slaughter"
  ),
  swine = c(
    "replacement_sows",
    "fattening_pigs"
  ),
  poultry = c(
    "replacement_meat_pullets",
    "replacement_layer_pullets",
    "broilers"
  )
)

ALL_DEMOGRAPHIC_TAGS <- unname(unlist(DEMOGRAPHIC_SPECIES_MAP))

# --- Dynamic & Cascading Dropdown Application ---

get_dropdown_options <- function(id, col_name, rv) {
  # Cascading manure columns handled by specialized cascade
  if (id == "manure" && col_name %in% MANURE_CASCADE_COLUMNS) {
    if (col_name == MANURE_CASCADE_COLUMNS[1] && !is.null(rv$ipcc_mm)) {
      opts <- as.character(unique(na.omit(rv$ipcc_mm[[col_name]])))
      return(sort(opts[trimws(opts) != ""]))
    }
    return(character(0))
  }

  rule <- if (id %in% names(dynamic_dropdowns)) dynamic_dropdowns[[id]][[col_name]] else NULL

  options <- character(0)
  if (!is.null(rule) && !is.null(rule$choices)) {
    options <- rule$choices
  } else if (!is.null(rule) && !is.null(rule$source_table)) {
    source_df <- rv[[rule$source_table]]
    if (!is.null(source_df) && nrow(source_df) > 0 && rule$extract_column %in% names(source_df)) {
      if (!is.null(rule$filter_column) && !is.null(rule$filter_value) && rule$filter_column %in% names(source_df)) {
        options <- source_df[[rule$extract_column]][source_df[[rule$filter_column]] == rule$filter_value]
      } else {
        options <- source_df[[rule$extract_column]]
      }
    }
  }

  # Multi-table cross-table pooling for key linking columns:
  if (col_name == "diet_tag") {
    options <- c(
      options,
      if (!is.null(rv$diet_prof) && "diet_tag" %in% names(rv$diet_prof)) rv$diet_prof$diet_tag,
      if (!is.null(rv$diet_ingr) && "diet_tag" %in% names(rv$diet_ingr)) rv$diet_ingr$diet_tag,
      if (!is.null(rv$def) && "diet_tag" %in% names(rv$def)) rv$def$diet_tag,
      if (!is.null(rv$mono) && "diet_tag" %in% names(rv$mono)) rv$mono$diet_tag
    )
  } else if (col_name == "animal_tag") {
    options <- c(
      options,
      ALL_DEMOGRAPHIC_TAGS,
      if (!is.null(rv$census) && "animal_tag" %in% names(rv$census)) rv$census$animal_tag,
      if (!is.null(rv$def) && "animal_tag" %in% names(rv$def)) rv$def$animal_tag,
      if (!is.null(rv$mono) && "animal_tag" %in% names(rv$mono)) rv$mono$animal_tag,
      if (!is.null(rv$weights) && "animal_tag" %in% names(rv$weights)) rv$weights$animal_tag,
      if (!is.null(rv$manure) && "animal_tag" %in% names(rv$manure)) rv$manure$animal_tag
    )
  } else if (col_name == "ingredient") {
    options <- c(
      options,
      if (!is.null(rv$feed_char) && "ingredient" %in% names(rv$feed_char)) rv$feed_char$ingredient,
      if (!is.null(rv$mapping) && "ingredient" %in% names(rv$mapping)) rv$mapping$ingredient,
      if (!is.null(rv$diet_ingr) && "ingredient" %in% names(rv$diet_ingr)) rv$diet_ingr$ingredient
    )
  }

  options <- as.character(unique(na.omit(options)))
  options <- options[trimws(options) != ""]
  sort(options)
}

apply_dynamic_dropdowns <- function(tbl, id, rv) {
  if (!id %in% names(dynamic_dropdowns)) return(tbl)
  for (target_col in names(dynamic_dropdowns[[id]])) {
    rule <- dynamic_dropdowns[[id]][[target_col]]
    if (!target_col %in% names(rv[[id]])) next

    options <- get_dropdown_options(id, target_col, rv)

    if (length(options) > 0) {
      col_type <- if (!is.null(rule$type)) rule$type else "dropdown"
      is_strict <- isTRUE(rule$strict)

      src_arg <- options
      if (id == "mono" && target_col == "animal_subtype" && "animal_type" %in% names(rv[[id]])) {
        type_col_idx <- match("animal_type", names(rv[[id]])) - 1
        src_arg <- htmlwidgets::JS(sprintf("function(query, process) {
          var hot = this.instance; var row = this.row;
          if (row === null || row === undefined) {
            var sel = hot.getSelected();
            if (sel && sel.length > 0) row = sel[0][0];
          }
          var aType = (row !== null && row !== undefined) ? String(hot.getDataAtCell(row, %d) || '').trim().toLowerCase() : '';
          if (aType === 'swine') { process(['meat']); } else { process(['meat', 'layer']); }
        }", type_col_idx))
      }

      if (is_strict) {
        tbl <- rhandsontable::hot_col(
          tbl,
          col = target_col,
          type = col_type,
          source = src_arg,
          strict = TRUE,
          allowInvalid = FALSE,
          filter = FALSE
        )
      } else {
        tbl <- rhandsontable::hot_col(
          tbl,
          col = target_col,
          type = col_type,
          source = src_arg,
          strict = FALSE,
          allowInvalid = TRUE,
          validator = htmlwidgets::JS("function(value, callback) { callback(true); }"),
          filter = FALSE
        )
      }
    }
  }
  tbl
}

CASCADE_AUTOCOMPLETE_JS_TEMPLATE <- "
function(query, process) {
  try {
    var db = %s; var colIndices = %s; var dbColNames = %s;
    var hot = this.instance; var row = this.row;
    if (row === null || row === undefined) {
      var sel = hot.getSelected();
      if (sel && sel.length > 0) row = sel[0][0];
    }
    if (row === null || row === undefined) return process([]);

    var myDbName = '%s'; var myStepIdx = dbColNames.indexOf(myDbName);
    function cln(s) { return (s == null) ? '' : String(s).trim().toLowerCase().replace(/[^a-z0-9]/g, ''); }

    var valid = db;
    for (var i = 0; i < myStepIdx; i++) {
      var dbName = dbColNames[i]; var visualColIdx = colIndices[i];
      if (visualColIdx < 0) continue;
      var val = hot.getDataAtCell(row, visualColIdx);
      var cleanVal = cln(val);
      if (cleanVal !== '' && cleanVal !== 'na') {
        valid = valid.filter(function(r) { return cln(r[dbName]) === cleanVal; });
      }
    }
    var out = [];
    valid.forEach(function(r) {
      var x = r[myDbName];
      if (cln(x) !== '' && cln(x) !== 'na') {
        var strX = String(x).trim();
        if (out.indexOf(strX) === -1) out.push(strX);
      }
    });
    process(out.sort());
  } catch(err) { console.error('Cascade Error:', err); process([]); }
}
"

apply_manure_cascade_dropdowns_fast <- function(tbl, current_manure_df, cached_json) {
  if (is.null(cached_json)) return(tbl)

  col_indices <- match(MANURE_CASCADE_COLUMNS, names(current_manure_df)) - 1
  col_indices[is.na(col_indices)] <- -1

  indices_json <- jsonlite::toJSON(col_indices, auto_unbox = TRUE)
  db_names_json <- jsonlite::toJSON(MANURE_CASCADE_COLUMNS, auto_unbox = TRUE)

  for (i in seq_along(MANURE_CASCADE_COLUMNS)) {
    col_name <- MANURE_CASCADE_COLUMNS[i]
    if (col_indices[i] >= 0) {
      js <- sprintf(CASCADE_AUTOCOMPLETE_JS_TEMPLATE, cached_json, indices_json, db_names_json, col_name)
      tbl <- rhandsontable::hot_col(
        tbl,
        col = col_name,
        type = "dropdown",
        source = htmlwidgets::JS(js),
        strict = FALSE,
        allowInvalid = TRUE,
        validator = htmlwidgets::JS("function(value, callback) { callback(true); }"),
        filter = FALSE
      )
    }
  }

  reset_js <- sprintf("
    function(el, x) {
      var hot = this.hot; var colIndices = %s;
      hot.addHook('afterChange', function(changes, source) {
        if (!changes || source === 'cascade' || source === 'loadData') return;
        changes.forEach(function(change) {
          var row = change[0], prop = change[1];
          var changedVisualCol = hot.propToCol(prop) ?? prop;
          var stepIdx = colIndices.indexOf(changedVisualCol);
          if (stepIdx < 0) return;
          for (var i = stepIdx + 1; i < colIndices.length; i++) {
            var targetVisualCol = colIndices[i];
            if (targetVisualCol >= 0) hot.setDataAtCell(row, targetVisualCol, '', 'cascade');
          }
        });
      });
    }
  ", indices_json)
  htmlwidgets::onRender(tbl, reset_js)
}

apply_diet_ingredient_cascade <- function(tbl, df, feed_char_df) {
  if (is.null(feed_char_df) || nrow(feed_char_df) == 0 ||
      !"ingredient_type" %in% names(feed_char_df) ||
      !"ingredient" %in% names(feed_char_df) ||
      !"ingredient_type" %in% names(df) ||
      !"ingredient" %in% names(df)) {
    return(tbl)
  }

  types <- unique(na.omit(as.character(feed_char_df$ingredient_type)))
  types <- types[trimws(types) != ""]
  lookup <- list()
  for (tp in types) {
    ingrs <- sort(unique(na.omit(as.character(feed_char_df$ingredient[feed_char_df$ingredient_type == tp]))))
    lookup[[tp]] <- ingrs[trimws(ingrs) != ""]
  }
  all_ingrs <- sort(unique(na.omit(as.character(feed_char_df$ingredient))))
  lookup[["all"]] <- all_ingrs[trimws(all_ingrs) != ""]

  lookup_json <- jsonlite::toJSON(lookup, auto_unbox = FALSE)
  type_col_idx <- match("ingredient_type", names(df)) - 1
  ingr_col_idx <- match("ingredient", names(df)) - 1

  cascade_js <- sprintf("
    function(query, process) {
      try {
        var lookup = %s;
        var hot = this.instance; var row = this.row;
        if (row === null || row === undefined) {
          var sel = hot.getSelected();
          if (sel && sel.length > 0) row = sel[0][0];
        }
        if (row === null || row === undefined) return process(lookup.all || []);
        var typeVal = hot.getDataAtCell(row, %d);
        if (typeVal && lookup[typeVal]) {
          process(lookup[typeVal]);
        } else {
          process(lookup.all || []);
        }
      } catch(err) {
        console.error('Diet Ingredient Cascade Error:', err);
        process([]);
      }
    }
  ", lookup_json, type_col_idx)

  tbl <- rhandsontable::hot_col(
    tbl,
    col = "ingredient",
    type = "dropdown",
    source = htmlwidgets::JS(cascade_js),
    strict = FALSE,
    allowInvalid = TRUE,
    validator = htmlwidgets::JS("function(value, callback) { callback(true); }"),
    filter = FALSE
  )

  reset_js <- sprintf("
    function(el, x) {
      var hot = this.hot;
      var typeCol = %d;
      var ingrCol = %d;
      var lookup = %s;
      hot.addHook('afterChange', function(changes, source) {
        if (!changes || source === 'cascade' || source === 'loadData') return;
        changes.forEach(function(change) {
          var row = change[0], prop = change[1], oldVal = change[2], newVal = change[3];
          var visualCol = hot.propToCol(prop) ?? prop;
          if (visualCol === typeCol && oldVal !== newVal) {
            var currentIngr = hot.getDataAtCell(row, ingrCol);
            if (currentIngr && lookup[newVal] && lookup[newVal].indexOf(currentIngr) === -1) {
              hot.setDataAtCell(row, ingrCol, '', 'cascade');
            }
          }
        });
      });
    }
  ", type_col_idx, ingr_col_idx, lookup_json)

  htmlwidgets::onRender(tbl, reset_js)
}

# Apply interactive info tooltip icons to Handsontable column headers
apply_column_tooltips <- function(tbl) {
  if (is.null(tbl) || is.null(tbl$x) || is.null(tbl$x$colHeaders)) return(tbl)

  headers <- tbl$x$colHeaders
  new_headers <- vapply(headers, function(col_header) {
    clean_name <- sub(" <i class=.*$", "", col_header)
    if (clean_name %in% names(modal_tooltips)) {
      tip <- modal_tooltips[[clean_name]]
      tip_escaped <- gsub("'", "&#39;", gsub("\"", "&quot;", tip, fixed = TRUE), fixed = TRUE)
      sprintf('%s <i class="fa-solid fas fa-circle-info herdr-col-info" title="%s" style="cursor:help; font-size:0.85em;" onclick="event.stopPropagation();"></i>', clean_name, tip_escaped)
    } else {
      col_header
    }
  }, FUN.VALUE = character(1), USE.NAMES = FALSE)

  tbl$x$colHeaders <- new_headers
  tbl
}

