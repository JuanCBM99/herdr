library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)

test_that("calculate_production executes and returns expected schema and non-negative values", {
  # 1. Create isolated temporary test environment
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  # Copy test data or user_data into temp environment
  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  withr::local_dir(temp_test_dir)

  # 2. Execute calculate_production without writing to disk
  res <- suppressMessages(calculate_production(automatic_cycle = FALSE, saveoutput = FALSE))

  # 3. Structure assertions
  expect_s3_class(res, "data.frame")
  expect_true(nrow(res) > 0)

  expected_cols <- c(
    "region", "subregion", "animal_tag",
    "animal_type", "animal_subtype", "population", "N_exit",
    "milk_fresh_kg", "milk_FPCM_kg", "meat_live_weight_kg",
    "meat_carcass_weight_kg", "egg_fresh_kg", "wool_kg",
    "milk_protein_kg", "meat_protein_kg", "egg_protein_kg",
    "total_protein_kg", "total_HDP_kg"
  )

  for (col in expected_cols) {
    expect_true(col %in% colnames(res), info = paste("Missing expected column:", col))
  }

  # 4. Mathematical assertions
  expect_true(all(res$population >= 0, na.rm = TRUE))
  expect_true(all(res$N_exit >= 0, na.rm = TRUE))
  expect_true(all(res$milk_fresh_kg >= 0, na.rm = TRUE))
  expect_true(all(res$meat_live_weight_kg >= 0, na.rm = TRUE))
  expect_true(all(res$meat_carcass_weight_kg >= 0, na.rm = TRUE))
  expect_true(all(res$egg_fresh_kg >= 0, na.rm = TRUE))
  expect_true(all(res$wool_kg >= 0, na.rm = TRUE))
  expect_true(all(res$total_protein_kg >= 0, na.rm = TRUE))

  # Carcass weight must be strictly less than or equal to live weight
  expect_true(all(res$meat_carcass_weight_kg <= res$meat_live_weight_kg + 1e-6, na.rm = TRUE))

  # Total edible protein must match sum of individual protein pools within rounding tolerance
  protein_sum <- round(res$milk_protein_kg + res$meat_protein_kg + res$egg_protein_kg, 2)
  expect_equal(res$total_protein_kg, protein_sum, tolerance = 0.05)

  # Total HDP must exceed total crude protein for producing cohorts (all Ertl 2016b Table 5 animal DIAAS > 100%)
  prod_rows <- res[res$total_protein_kg > 0, ]
  expect_true(all(prod_rows$total_HDP_kg > prod_rows$total_protein_kg))
  cattle_rows <- prod_rows[prod_rows$animal_type == "cattle", ]
  if (nrow(cattle_rows) > 0) {
    exp_cattle_hdp <- cattle_rows$milk_protein_kg * 1.159 + cattle_rows$meat_protein_kg * 1.093
    expect_equal(cattle_rows$total_HDP_kg, exp_cattle_hdp, tolerance = 1e-4)
  }
})

test_that("calculate_production writes output to output/production.csv when saveoutput = TRUE", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  withr::local_dir(temp_test_dir)

  res <- suppressMessages(calculate_production(automatic_cycle = FALSE, saveoutput = TRUE))

  expect_true(file.exists("output/production.csv"))
  saved_df <- readr::read_csv("output/production.csv", show_col_types = FALSE)
  expect_equal(nrow(saved_df), nrow(res))
})

test_that("calculate_production works under automatic_cycle = TRUE", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  withr::local_dir(temp_test_dir)

  res_auto <- suppressMessages(suppressWarnings(
    calculate_production(automatic_cycle = TRUE, saveoutput = FALSE)
  ))

  expect_s3_class(res_auto, "data.frame")
  expect_true("total_protein_kg" %in% names(res_auto))
})

test_that("calculate_production correctly produces N_exit = 0 when replacement_rate is 0", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  # Explicitly set replacement_rate to 0 for mature_dairy_cattle
  rum_file <- file.path(temp_test_dir, "user_data", "ruminant_definitions.csv")
  rum_df <- readr::read_csv(rum_file, show_col_types = FALSE)
  rum_df <- rum_df %>%
    dplyr::mutate(replacement_rate = dplyr::if_else(animal_tag == "mature_dairy_cattle", 0, replacement_rate))
  readr::write_csv(rum_df, rum_file)

  res_zero <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = file.path(temp_test_dir, "user_data")
  ))

  dairy_row <- res_zero %>% dplyr::filter(animal_tag == "mature_dairy_cattle")
  expect_true(nrow(dairy_row) > 0)
  expect_equal(dairy_row$N_exit[1], 0)
  expect_equal(dairy_row$meat_live_weight_kg[1], 0)
  expect_equal(dairy_row$meat_carcass_weight_kg[1], 0)
  # Milk production should still be positive
  expect_gt(dairy_row$milk_fresh_kg[1], 0)
})

test_that("calculate_production succeeds gracefully when optional tables are missing", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  # Remove optional monogastric_definitions
  unlink(file.path(temp_test_dir, "user_data", "monogastric_definitions.csv"))

  res_missing <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = file.path(temp_test_dir, "user_data")
  ))

  expect_s3_class(res_missing, "data.frame")
  expect_true("milk_fresh_kg" %in% names(res_missing))
})

test_that("calculate_production correctly uses protein_content_pct when provided and falls back to IPCC formula when 0", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  source_data <- if (dir.exists(test_path("test_data/user_data"))) {
    test_path("test_data/user_data")
  } else {
    "user_data"
  }
  file.copy(from = source_data, to = temp_test_dir, recursive = TRUE)

  rum_file <- file.path(temp_test_dir, "user_data", "ruminant_definitions.csv")
  rum_df <- readr::read_csv(rum_file, show_col_types = FALSE)

  # Scenario 1: custom protein_content_pct = 4.5%
  rum_df$protein_content_pct <- 4.5
  readr::write_csv(rum_df, rum_file)

  res_custom <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = file.path(temp_test_dir, "user_data")
  ))
  dairy_custom <- res_custom %>% dplyr::filter(animal_tag == "mature_dairy_cattle")
  expected_custom_prot <- round(dairy_custom$milk_fresh_kg[1] * 0.045, 2)
  expect_equal(dairy_custom$milk_protein_kg[1], expected_custom_prot)

  # Scenario 2: protein_content_pct = 0 -> fallback to IPCC (1.9 + 0.4 * fat_content_pct) / 100
  rum_df$protein_content_pct <- 0
  readr::write_csv(rum_df, rum_file)

  res_fallback <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = file.path(temp_test_dir, "user_data")
  ))
  dairy_fallback <- res_fallback %>% dplyr::filter(animal_tag == "mature_dairy_cattle")
  ipcc_prot_pct <- (1.9 + 0.4 * dairy_fallback$fat_content_pct[1]) / 100
  expected_fallback_prot <- round(dairy_fallback$milk_fresh_kg[1] * ipcc_prot_pct, 2)
  expect_equal(dairy_fallback$milk_protein_kg[1], expected_fallback_prot)
})

test_that("calculate_production excludes suckled milk and hatching eggs in meat systems", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  dir.create(file.path(temp_test_dir, "user_data"))

  # 1. Check poultry meat breeders vs layers using Monogastric_Example
  mono_files <- list.files(system.file("Examples", "Monogastric_Example", package = "herdr"), full.names = TRUE)
  if (length(mono_files) == 0) {
    mono_files <- list.files("inst/Examples/Monogastric_Example", full.names = TRUE)
  }
  file.copy(mono_files, file.path(temp_test_dir, "user_data"))

  res_mono <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = file.path(temp_test_dir, "user_data")
  ))

  breeder_meat <- res_mono %>% dplyr::filter(animal_tag == "breeder_meat_hens")
  layers <- res_mono %>% dplyr::filter(animal_subtype == "layer", production_role == "mature")
  expect_equal(breeder_meat$egg_fresh_kg[1], 0)
  expect_equal(breeder_meat$egg_protein_kg[1], 0)
  expect_true(all(layers$egg_fresh_kg > 0))

  # 2. Check suckled milk in meat ruminants is excluded from commercial milk
  temp_rum_dir <- tempfile()
  dir.create(temp_rum_dir)
  source_data <- test_path("test_data/user_data")
  file.copy(from = source_data, to = temp_rum_dir, recursive = TRUE)
  ud <- file.path(temp_rum_dir, "user_data")

  rum_df <- readr::read_csv(file.path(ud, "ruminant_definitions.csv"), show_col_types = FALSE) %>%
    dplyr::mutate(
      region = dplyr::if_else(animal_tag == "mature_sheep_female_meat", "spain", region),
      subregion = dplyr::if_else(animal_tag == "mature_sheep_female_meat", NA_character_, subregion)
    )
  readr::write_csv(rum_df, file.path(ud, "ruminant_definitions.csv"))

  cen_df <- readr::read_csv(file.path(ud, "livestock_census.csv"), show_col_types = FALSE) %>%
    dplyr::bind_rows(tibble::tibble(
      farm_id = "farm_1", animal_tag = "mature_sheep_female_meat",
      region = "spain", subregion = NA_character_, population = 100
    ))
  readr::write_csv(cen_df, file.path(ud, "livestock_census.csv"))

  res_rum <- suppressMessages(calculate_production(
    automatic_cycle = FALSE,
    saveoutput = FALSE,
    data_dir = ud
  ))

  meat_ewe <- res_rum %>% dplyr::filter(animal_tag == "mature_sheep_female_meat")
  dairy_cow <- res_rum %>% dplyr::filter(animal_tag == "mature_dairy_cattle")
  expect_equal(meat_ewe$milk_fresh_kg[1], 0)
  expect_equal(meat_ewe$milk_FPCM_kg[1], 0)
  expect_equal(meat_ewe$milk_protein_kg[1], 0)
  expect_gt(dairy_cow$milk_fresh_kg[1], 0)
})

test_that("calculate_production supports production_role = 'growing' without double-counting beef meat", {
  temp_dir <- tempfile()
  dir.create(temp_dir)

  readr::write_csv(tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_beef_cattle", "spain", "dehesa", 100,
    "farm_1", "mature_beef_bull",   "spain", "dehesa", 4
  ), file.path(temp_dir, "livestock_census.csv"))

  readr::write_csv(tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~animal_type, ~animal_subtype, ~production_role, ~diet_tag, ~cfi, ~ca, ~c, ~a, ~b, ~milk_yield_kg_year, ~fat_content_pct, ~protein_content_pct, ~wool_yield_kg_year, ~work_hours, ~pr_sheep_goat, ~c_pregnancy_cattle, ~pregnancy_rate, ~replacement_rate,
    "farm_1", "mature_beef_cattle",                "spain", "dehesa", "cattle", "meat", "mature",      "d1", "cattle/buffalo", "pasture", "females", NA, NA, 0, 0, 0, 0, 0, 0, "cattle and buffalo", 0.79, 0.15,
    "farm_1", "mature_beef_bull",                  "spain", "dehesa", "cattle", "meat", "mature",      "d1", "cattle_buffalo [bulls]", "pasture", "bulls", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0.125,
    "farm_1", "beef_calves_male_replacement",      "spain", "dehesa", "cattle", "meat", "replacement", "d1", "cattle/buffalo", "pasture", "bulls", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_calves_female_replacement",    "spain", "dehesa", "cattle", "meat", "replacement", "d1", "cattle/buffalo", "pasture", "females", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_yearlings_male_replacement",   "spain", "dehesa", "cattle", "meat", "replacement", "d1", "cattle/buffalo", "pasture", "bulls", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_yearlings_female_replacement", "spain", "dehesa", "cattle", "meat", "replacement", "d1", "cattle/buffalo", "pasture", "females", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_calves_male",                  "spain", "dehesa", "cattle", "meat", "growing",     "d1", "cattle/buffalo", "pasture", "bulls", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_calves_female",                "spain", "dehesa", "cattle", "meat", "growing",     "d1", "cattle/buffalo", "pasture", "females", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_fattening_male",               "spain", "dehesa", "cattle", "meat", "slaughter",   "d1", "cattle/buffalo", "stall",   "bulls", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0,
    "farm_1", "beef_fattening_female",             "spain", "dehesa", "cattle", "meat", "slaughter",   "d1", "cattle/buffalo", "stall",   "females", NA, NA, 0, 0, 0, 0, 0, 0, NA, 0, 0
  ), file.path(temp_dir, "ruminant_definitions.csv"))

  readr::write_csv(tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~adult_weight_kg, ~productive_period_days, ~initial_weight_kg, ~final_weight_kg,
    "farm_1", "mature_beef_cattle",                "spain", "dehesa", 642,    365, 642,    642,
    "farm_1", "mature_beef_bull",                  "spain", "dehesa", 974.67, 365, 974.67, 974.67,
    "farm_1", "beef_calves_male_replacement",      "spain", "dehesa", 974.67, 365, 39.23,  536.07,
    "farm_1", "beef_calves_female_replacement",    "spain", "dehesa", 642,    365, 36.43,  353.1,
    "farm_1", "beef_yearlings_male_replacement",   "spain", "dehesa", 974.67, 365, 536.07, 779.73,
    "farm_1", "beef_yearlings_female_replacement", "spain", "dehesa", 642,    365, 353.1,  513.6,
    "farm_1", "beef_calves_male",                  "spain", "dehesa", 994.33, 183, 39.9,   200,
    "farm_1", "beef_calves_female",                "spain", "dehesa", 642,    183, 37.07,  180,
    "farm_1", "beef_fattening_male",               "spain", "dehesa", 994.33, 182, 200,    500,
    "farm_1", "beef_fattening_female",             "spain", "dehesa", 642,    152, 180,    450
  ), file.path(temp_dir, "livestock_weights.csv"))

  res <- suppressMessages(calculate_production(automatic_cycle = TRUE, saveoutput = FALSE, data_dir = temp_dir))

  growing_rows <- res %>% dplyr::filter(production_role == "growing")
  expect_equal(nrow(growing_rows), 2)
  expect_true(all(growing_rows$N_exit == 0))
  expect_true(all(growing_rows$meat_live_weight_kg == 0))

  fat_m <- res %>% dplyr::filter(animal_tag == "beef_fattening_male")
  fat_f <- res %>% dplyr::filter(animal_tag == "beef_fattening_female")
  expect_equal(fat_m$N_exit[1], 39, tolerance = 1e-4)
  expect_equal(fat_m$meat_live_weight_kg[1], 39 * 500, tolerance = 1e-2)
  expect_equal(fat_f$N_exit[1], 24.5, tolerance = 1e-4)
  expect_equal(fat_f$meat_live_weight_kg[1], 24.5 * 450, tolerance = 1e-2)
})

test_that("calculate_production uses GLEAM species default milk protein for sheep/goats when protein_content_pct is 0", {
  temp_dir <- tempfile()
  dir.create(temp_dir)

  readr::write_csv(tibble::tibble(
    farm_id = "farm_1", animal_tag = c("mature_sheep_female_dairy", "mature_goat_female_dairy"),
    region = "spain", subregion = NA_character_, population = c(100, 100)
  ), file.path(temp_dir, "livestock_census.csv"))

  readr::write_csv(tibble::tibble(
    farm_id = "farm_1", animal_tag = c("mature_sheep_female_dairy", "mature_goat_female_dairy"),
    region = "spain", subregion = NA_character_,
    animal_type = c("sheep", "goat"), animal_subtype = c("dairy", "dairy"),
    production_role = c("mature", "mature"),
    milk_yield_kg_year = c(250, 500), fat_content_pct = c(7.0, 4.5),
    protein_content_pct = c(0, 0), wool_yield_kg_year = c(0, 0), replacement_rate = c(0, 0)
  ), file.path(temp_dir, "ruminant_definitions.csv"))

  res <- suppressMessages(calculate_production(saveoutput = FALSE, data_dir = temp_dir))
  sh <- res[res$animal_type == "sheep", ]
  gt <- res[res$animal_type == "goat", ]
  expect_equal(sh$milk_protein_kg, 25000 * 0.058, tolerance = 1e-4)
  expect_equal(gt$milk_protein_kg, 50000 * 0.034, tolerance = 1e-4)
})

test_that("calculate_production validates production_role and animal_subtype in definitions", {
  tmp <- withr::local_tempdir()
  readr::write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "cow_1", population = 10
  ), file.path(tmp, "livestock_census.csv"))

  base_rum <- tibble::tibble(
    farm_id = "f1", animal_tag = "cow_1", animal_type = "cattle", animal_subtype = "dairy",
    production_role = "mature", milk_yield_kg_year = 8000, fat_content_pct = 3.8,
    wool_yield_kg_year = 0
  )

  # Missing production_role column
  readr::write_csv(dplyr::select(base_rum, -production_role), file.path(tmp, "ruminant_definitions.csv"))
  expect_error(calculate_production(saveoutput = FALSE, data_dir = tmp), "Missing required column 'production_role'")

  # Invalid production_role value
  readr::write_csv(dplyr::mutate(base_rum, production_role = "invalid_role"), file.path(tmp, "ruminant_definitions.csv"))
  expect_error(calculate_production(saveoutput = FALSE, data_dir = tmp), "Invalid 'production_role'")

  # Invalid ruminant subtype
  readr::write_csv(dplyr::mutate(base_rum, animal_subtype = "layer"), file.path(tmp, "ruminant_definitions.csv"))
  expect_error(calculate_production(saveoutput = FALSE, data_dir = tmp), "Invalid 'animal_subtype'")

  # Invalid swine and poultry subtypes
  unlink(file.path(tmp, "ruminant_definitions.csv"))
  readr::write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "pig_1", population = 10
  ), file.path(tmp, "livestock_census.csv"))
  base_mono <- tibble::tibble(
    farm_id = "f1", animal_tag = "pig_1", animal_type = "swine",
    animal_subtype = "dairy", production_role = "mature"
  )
  readr::write_csv(base_mono, file.path(tmp, "monogastric_definitions.csv"))
  expect_error(calculate_production(saveoutput = FALSE, data_dir = tmp), "For swine, 'animal_subtype' must be strictly 'meat'")

  readr::write_csv(dplyr::mutate(base_mono, animal_type = "poultry"), file.path(tmp, "monogastric_definitions.csv"))
  expect_error(calculate_production(saveoutput = FALSE, data_dir = tmp), "For poultry, 'animal_subtype' must be strictly 'meat' or 'layer'")
})
