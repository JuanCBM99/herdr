#' Initialize herdr project folders and example data
#'
#' Creates \code{user_data/} and \code{Examples/} in the current working
#' directory and populates them with the bundled template and reference examples.
#'
#' @return Invisibly returns \code{NULL}.
#' @examples
#' \dontrun{
#' herdr_init()
#' }
#' @export
herdr_init <- function() {
  message("[herdr] Initializing project structure...")

  for (f in c("user_data", "Examples")) {
    if (!dir.exists(f)) {
      dir.create(f, showWarnings = FALSE)
      message("[herdr] Created folder: ", f)
    }
  }

  path_default <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")
  if (nzchar(path_default)) {
    file.copy(list.files(path_default, full.names = TRUE), "user_data", overwrite = FALSE)
    message("[herdr] Copied default template (Level1_Spain_Dairy_Cattle_2015) to 'user_data/'.")
  } else {
    message("[herdr] Note: Default example 'Level1_Spain_Dairy_Cattle_2015' not found in package.")
  }

  path_examples <- system.file("Examples", package = "herdr")
  if (nzchar(path_examples)) {
    file.copy(list.files(path_examples, full.names = TRUE), "Examples", recursive = TRUE, overwrite = FALSE)
    message("[herdr] Copied reference examples (including subfolders) to 'Examples/'.")
  } else {
    message("[herdr] Note: No 'Examples' folder found in package.")
  }

  message("[herdr] Project initialized successfully.")
  message("[herdr] Working directory: ", getwd())
  invisible(NULL)
}

#' Read Standard herdr Input CSV With Character Identifier Keys
#'
#' Preserves leading zeros (e.g. \code{"001"}, \code{"08019"}), fills optional
#' \code{region}/\code{subregion} on cohort tables, normalizes species columns
#' to lowercase, and rejects negative physical weights or yields.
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
      cols_list <- stats::setNames(rep(list(character()), length(empty_cols)), empty_cols)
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

  herdr_validate_non_negative(df, basename(path))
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

#' Write Module Output CSV When Requested
#' @noRd
herdr_save_output <- function(df, path, saveoutput = TRUE, skip_empty = FALSE) {
  if (!isTRUE(saveoutput)) return(invisible(NULL))
  if (isTRUE(skip_empty) && nrow(df) == 0) return(invisible(NULL))

  out_dir <- dirname(path)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  readr::write_csv(df, path)
  message("[herdr] Saved output to ", path)
  invisible(path)
}
