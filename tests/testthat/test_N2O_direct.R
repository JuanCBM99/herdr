library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)

test_that("calculate_N2O_direct_manure computes direct emissions from nitrogen excretion", {
  # 1. Set test directory in an isolated temporary location
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  # 2. Normalize and prepare input CSVs
  files_to_fix <- c(
    "ruminant_definitions.csv", "livestock_weights.csv",
    "livestock_census.csv", "manure_management.csv",
    "ipcc_mm.csv", "diet_profiles.csv",
    "diet_ingredients.csv", "feed_characteristics.csv",
    "ipcc_coefficients.csv"
  )

  for (f in files_to_fix) {
    path <- file.path("user_data", f)
    if (file.exists(path)) {
      read_csv(path, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
        mutate(across(everything(), trimws)) %>%
        write_csv(path)
    }
  }

  # 3. Execute N2O Direct Manure calculation
  # We use suppressWarnings to skip nutritional alerts during the GE/CP sub-calls
  results <- suppressWarnings(
    calculate_N2O_direct_manure(automatic_cycle = FALSE, saveoutput = FALSE)
  )

  # 4. Assertions: Structure
  expect_s3_class(results, "data.frame")

  # Check for mandatory IPCC columns for Nitrogen reporting
  required_cols <- c("N_intake_kgheadday", "N_retention_kg_day", "N_excreted_kgheadyear",
                     "EF3", "direct_N2O_kgyear")
  expect_true(all(required_cols %in% colnames(results)))

  # 5. Assertions: Biological & Mathematical Logic
  if(nrow(results) > 0) {
    # N_intake must be positive if animal eats (GE > 0 and CP > 0)
    expect_true(all(results$N_intake_kgheadday >= 0))

    # N_retention logic check:
    # For sheep/goats it should be 10% of N intake according to IPCC 2019 Table 10.20
    small_ruminants <- results %>% filter(tolower(animal_type) %in% c("sheep", "goat"))
    if(nrow(small_ruminants) > 0) {
      expect_equal(small_ruminants$N_retention_kg_day, round(0.10 * small_ruminants$N_intake_kgheadday, 4), tolerance = 1e-4)
    }

    # Total N2O must be numeric and not NA
    expect_false(any(is.na(results$direct_N2O_kgyear)))

    # Unit check: direct_N2O_kgyear includes the molecular weight conversion (44/28)
    # If N_excreted and EF3 are > 0, emissions must be > 0
    sample_active <- results %>% filter(N_excreted_kgheadyear > 0 & EF3 > 0) %>% head(1)
    if(nrow(sample_active) > 0) {
      expect_gt(sample_active$direct_N2O_kgyear, 0)
    }
  }
})

test_that("calculate_N2O_direct_manure detects nitrogen retention exceeding intake", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  # Artificially set an extreme milk yield with low protein intake
  rum_path <- "user_data/ruminant_definitions.csv"
  rum <- read_csv(rum_path, show_col_types = FALSE)
  rum$milk_yield_kg_year <- 250000
  write_csv(rum, rum_path)

  diet_path <- "user_data/feed_characteristics.csv"
  feed <- read_csv(diet_path, show_col_types = FALSE)
  feed$CP_pct <- 0.1
  write_csv(feed, diet_path)

  expect_error(
    suppressWarnings(calculate_N2O_direct_manure(automatic_cycle = FALSE, saveoutput = FALSE)),
    "Biological Imbalance Error: Daily nitrogen retention exceeds daily nitrogen intake"
  )
})

test_that("herdr_validate_manure_coverage stops when a populated cohort has no manure system", {
  pop <- data.frame(
    region = "R1", subregion = "S1",
    animal_tag = c("dairy_cows", "beef_cows", "empty_cohort"),
    population = c(100, 50, 0),
    stringsAsFactors = FALSE
  )
  manure <- data.frame(
    region = "R1", subregion = "S1",
    animal_tag = "dairy_cows", system_base = "Lagoon",
    stringsAsFactors = FALSE
  )

  # beef_cows has animals but no manure system -> error naming only that cohort
  expect_error(
    herdr:::herdr_validate_manure_coverage(pop, manure),
    "beef_cows"
  )
  expect_error(
    herdr:::herdr_validate_manure_coverage(pop, manure),
    "no manure management system"
  )

  # Cohort with zero animals does not need a system (empty_cohort is not reported)
  err <- tryCatch(herdr:::herdr_validate_manure_coverage(pop, manure), error = function(e) conditionMessage(e))
  expect_false(grepl("empty_cohort", err))

  # Fully covered herd passes silently
  manure_full <- rbind(manure, transform(manure, animal_tag = "beef_cows"))
  expect_true(herdr:::herdr_validate_manure_coverage(pop, manure_full))

  # Blank system_base must NOT count as covered
  manure_blank <- rbind(manure, data.frame(region = "R1", subregion = "S1", animal_tag = "beef_cows", system_base = "   ", stringsAsFactors = FALSE))
  expect_error(
    herdr:::herdr_validate_manure_coverage(pop, manure_blank),
    "beef_cows"
  )

  # Negative manure allocation must be rejected even if rows sum to 1.0
  alloc_neg <- data.frame(
    farm_id = "f1", region = "R1", subregion = "S1",
    animal_tag = c("dairy_cows", "dairy_cows"),
    system_base = c("Lagoon", "Solid storage"),
    allocation = c(1.2, -0.2),
    stringsAsFactors = FALSE
  )
  expect_error(
    herdr:::herdr_validate_manure_allocation(alloc_neg),
    "Negative manure allocation"
  )
})

test_that("calculate_N2O_direct_manure ignores biological imbalance on zero-population cohorts", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  dir.create(file.path(temp_test_dir, "user_data"))
  dairy_files <- list.files(system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(dairy_files) == 0) {
    dairy_files <- list.files("inst/Examples/Level1_Spain_Dairy_Cattle_2015", full.names = TRUE)
  }
  file.copy(dairy_files, file.path(temp_test_dir, "user_data"))

  withr::with_dir(temp_test_dir, {
    # Set population to 0 and extreme milk yield -> should NOT abort
    census <- read_csv("user_data/livestock_census.csv", show_col_types = FALSE) %>%
      mutate(population = 0)
    write_csv(census, "user_data/livestock_census.csv")

    rum <- read_csv("user_data/ruminant_definitions.csv", show_col_types = FALSE) %>%
      mutate(milk_yield_kg_year = 250000)
    write_csv(rum, "user_data/ruminant_definitions.csv")

    feed <- read_csv("user_data/feed_characteristics.csv", show_col_types = FALSE) %>%
      mutate(CP_pct = 0.1)
    write_csv(feed, "user_data/feed_characteristics.csv")

    res <- suppressWarnings(calculate_N2O_direct_manure(automatic_cycle = FALSE, saveoutput = FALSE))
    expect_s3_class(res, "data.frame")
    expect_true(all(res$direct_N2O_kgyear == 0))
  })
})

test_that("calculate_N2O_direct_manure tolerates minimal ruminant weights and warns on NA EF3", {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  dir.create(file.path(temp_dir, "user_data"))
  dairy_files <- list.files(system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(dairy_files) == 0) dairy_files <- list.files("inst/Examples/Level1_Spain_Dairy_Cattle_2015", full.names = TRUE)
  file.copy(dairy_files, file.path(temp_dir, "user_data"))

  withr::with_dir(temp_dir, {
    w <- read_csv("user_data/livestock_weights.csv", show_col_types = FALSE) %>%
      select(-any_of(c("sows_gestation_days", "sows_lactation_days", "piglet_birth_weight_kg", "piglet_weaning_weight_kg")))
    write_csv(w, "user_data/livestock_weights.csv")

    res <- suppressMessages(calculate_N2O_direct_manure(saveoutput = FALSE))
    expect_gt(sum(res$direct_N2O_kgyear), 0)

    # burned_for_fuel has NA EF3 in ipcc_mm.csv -> explicit warning, 0 direct N2O
    mm <- tibble::tibble(
      farm_id = "farm_1", region = "spain", subregion = NA_character_,
      animal_tag = "mature_dairy_cattle", system_base = "burned_for_fuel",
      system_variant = NA_character_, management_months = NA_character_,
      system_climate = "temperate", system_subclimate = NA_character_,
      climate_zone = NA_character_, climate_moisture = "default",
      b_0 = "dairy cattle_high_productivity", allocation = 1
    )
    write_csv(mm, "user_data/manure_management.csv")
    expect_warning(
      res_bf <- suppressMessages(calculate_N2O_direct_manure(saveoutput = FALSE)),
      "No IPCC default EF3"
    )
    expect_equal(sum(res_bf$direct_N2O_kgyear), 0)
  })
})

