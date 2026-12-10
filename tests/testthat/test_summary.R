library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)

test_that("generate_impact_assessment creates two consistent final reports safely", {
  # 1. CREATE ISOLATED ENVIRONMENT
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)

  # Copy the test data folder to the temporary environment
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)

  # Tell R to work INSIDE the temporary folder
  withr::local_dir(temp_test_dir)

  # 2. ANTI-DOWNLOAD SHIELD
  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_diet)) {
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE)

    if (!"country_of_origin" %in% names(df)) {
      df <- df %>% mutate(country_of_origin = "Spain")
    } else {
      df <- df %>% mutate(country_of_origin = ifelse(is.na(country_of_origin), "Spain", country_of_origin))
    }

    # Overwrite only the ghost copy
    write_csv(df, path_diet)
  }

  # 3. EXECUTE THE MAIN FUNCTION
  results <- suppressWarnings(
    generate_impact_assessment(
      farm_country = "Spain",
      year = 2022,
      saveoutput = TRUE,
      group_by_identification = TRUE
    )
  )

  # 4. STRUCTURE VALIDATIONS
  expect_type(results, "list")
  expect_true(all(c("totals", "intensities") %in% names(results)))
  expect_s3_class(results$totals, "data.frame")
  expect_s3_class(results$intensities, "data.frame")

  # Verify files on disk
  expect_true(file.exists("output/total_emissions_and_land_use.csv"))
  expect_true(file.exists("output/product_intensities.csv"))

  # Verify inventory columns in Table 1
  expected_cols_totals <- c(
    "farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype", "production_role",
    "population", "DMI_kgday", "feed_intake_kg", "feed_CP_total_kg", "feed_CP_human_edible_kg", "feed_HDP_kg",
    "CH4_enteric_Gg", "CH4_manure_Gg", "N2O_direct_Gg", "N2O_vol_Gg", "N2O_lea_Gg", "N2O_indirect_Gg",
    "CO2eq_enteric", "CO2eq_manure", "CO2eq_N2O_direct", "CO2eq_N2O_indirect", "CO2eq_N2O",
    "CO2eq_feed_fossil_Gg", "CO2eq_feed_luc_Gg", "CO2eq_feed_Gg",
    "CO2eq_Total_Gg", "CO2eq_cradle_to_farm_Gg",
    "Land_cropland_m2", "Land_grassland_convertible_m2", "Land_grassland_unconvertible_m2", "Land_other_m2", "Land_m2",
    "potential_crop_HDP_kg",
    "Water_feed_m3",
    "CO2eq_Total_head", "CO2eq_cradle_to_farm_head", "Land_head", "Water_head"
  )
  for (col in expected_cols_totals) {
    expect_true(col %in% colnames(results$totals), info = paste("Missing totals col:", col))
  }

  # Verify product intensity columns in Table 2
  expected_cols_intensities <- c(
    "farm_id", "region", "subregion", "animal_tag", "animal_type", "animal_subtype", "production_role",
    "population",
    "milk_FPCM_kg", "meat_carcass_weight_kg", "egg_fresh_kg", "wool_kg", "total_protein_kg", "total_HDP_kg",
    "GHG_intensity_milk", "GHG_cradle_to_farm_milk", "Land_intensity_milk", "Water_intensity_milk",
    "GHG_intensity_meat", "GHG_cradle_to_farm_meat", "Land_intensity_meat", "Water_intensity_meat",
    "GHG_intensity_egg", "GHG_cradle_to_farm_egg", "Land_intensity_egg", "Water_intensity_egg",
    "GHG_intensity_wool", "GHG_cradle_to_farm_wool", "Land_intensity_wool", "Water_intensity_wool",
    "GHG_intensity_protein", "GHG_cradle_to_farm_protein", "Land_intensity_protein", "Water_intensity_protein",
    "Protein_FCR_total", "Protein_FCR_human_edible", "EPCR_DIAAS", "PQR", "LUR"
  )
  for (col in expected_cols_intensities) {
    expect_true(col %in% colnames(results$intensities), info = paste("Missing intensities col:", col))
  }

  # 5. LOGICAL AND MATHEMATICAL VALIDATION
  totals <- results$totals
  intensities <- results$intensities

  if (nrow(totals) > 0) {
    # Emissions and land use cannot be negative
    expect_true(all(totals$CO2eq_Total_Gg >= 0))
    expect_true(all(totals$Land_m2 >= 0))
    expect_true(all(totals$Land_cropland_m2 >= 0))
    expect_true(all(totals$Land_grassland_convertible_m2 >= 0))
    expect_true(all(totals$Land_grassland_unconvertible_m2 >= 0))
    expect_true(all(totals$Land_other_m2 >= 0))
    expect_equal(totals$Land_m2, totals$Land_cropland_m2 + totals$Land_grassland_convertible_m2 + totals$Land_grassland_unconvertible_m2 + totals$Land_other_m2, tolerance = 1e-4)
    expect_true(all(totals$feed_intake_kg >= 0))
    expect_true(all(totals$DMI_kgday >= 0))

    # Check IPCC CO2eq math on first row
    sample_row <- totals[1, ]
    calculated_co2 <- (sample_row$CH4_enteric_Gg * 28) +
      (sample_row$CH4_manure_Gg * 28) +
      ((sample_row$N2O_direct_Gg + sample_row$N2O_vol_Gg + sample_row$N2O_lea_Gg) * 265)

    expect_equal(sample_row$CO2eq_Total_Gg, calculated_co2, tolerance = 0.01)
  }

  if (nrow(intensities) > 0) {
    mature_rows <- intensities[intensities$production_role == "mature" & intensities$population > 0, ]
    if (nrow(mature_rows) > 0) {
      farm_sample <- mature_rows[1, ]
      if (!is.na(farm_sample$Protein_FCR_total)) {
        expect_true(farm_sample$Protein_FCR_total > 0)
      }
      if (!is.na(farm_sample$Protein_FCR_human_edible)) {
        expect_true(farm_sample$Protein_FCR_human_edible >= 0)
      }
      if (!is.na(farm_sample$GHG_intensity_milk)) {
        expect_true(farm_sample$GHG_intensity_milk > 0)
      }
    }
  }

  # 6. FILTERING AND AGGREGATION OPTIONS
  filtered_res <- suppressWarnings(
    generate_impact_assessment(
      farm_country = "Spain",
      year = 2022,
      animal = "cattle",
      group_by_identification = FALSE,
      saveoutput = TRUE
    )
  )
  expect_type(filtered_res, "list")
  expect_true(all(filtered_res$totals$animal_type == "cattle"))
  expect_true(file.exists("output/total_emissions_and_land_use.csv"))
  expect_true(file.exists("output/product_intensities.csv"))

  # 7. GWP REPORT SELECTION (AR6, AR5, AR4, SAR, CUSTOM)
  res_ar6 <- suppressWarnings(
    generate_impact_assessment(
      farm_country = "Spain",
      year = 2022,
      saveoutput = FALSE,
      ar = "AR6"
    )
  )
  expect_equal(attr(res_ar6, "gwp_report"), "AR6")
  row_ar6 <- res_ar6$totals[1, ]
  exp_ar6 <- (row_ar6$CH4_enteric_Gg * 27) +
    (row_ar6$CH4_manure_Gg * 27) +
    ((row_ar6$N2O_direct_Gg + row_ar6$N2O_vol_Gg + row_ar6$N2O_lea_Gg) * 273)
  expect_equal(row_ar6$CO2eq_Total_Gg, exp_ar6, tolerance = 0.01)

  # Custom GWP vector
  res_custom <- suppressWarnings(
    generate_impact_assessment(
      farm_country = "Spain",
      year = 2022,
      saveoutput = FALSE,
      gwp_report = c(CH4 = 30, N2O = 250)
    )
  )
  row_cust <- res_custom$totals[1, ]
  exp_cust <- (row_cust$CH4_enteric_Gg * 30) +
    (row_cust$CH4_manure_Gg * 30) +
    ((row_cust$N2O_direct_Gg + row_cust$N2O_vol_Gg + row_cust$N2O_lea_Gg) * 250)
  expect_equal(row_cust$CO2eq_Total_Gg, exp_cust, tolerance = 0.01)

  # Invalid GWP should stop with informative error
  expect_error(
    generate_impact_assessment(farm_country = "Spain", year = 2022, gwp_report = "INVALID"),
    "Invalid GWP report"
  )
})

test_that("generate_impact_assessment preserves and filters by farm_id cleanly", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  dir.create(file.path(temp_test_dir, "user_data"))

  # Copy Level2 (farm_north & farm_south) into temp environment
  level2_files <- list.files(system.file("Examples", "Level2_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(level2_files) == 0) {
    level2_files <- list.files("inst/Examples/Level2_Spain_Dairy_Cattle_2015", full.names = TRUE)
  }
  file.copy(level2_files, file.path(temp_test_dir, "user_data"))

  withr::with_dir(temp_test_dir, {
    # 1. Full run across all farms
    all_farms <- suppressWarnings(
      generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_type(all_farms, "list")
    expect_true("farm_id" %in% names(all_farms$totals))
    expect_true("farm_id" %in% names(all_farms$intensities))
    expect_setequal(unique(all_farms$totals$farm_id), c("farm_north", "farm_south"))
    expect_setequal(unique(all_farms$intensities$farm_id), c("farm_north", "farm_south"))

    # 2. Filter by farm_north
    north_only <- suppressWarnings(
      generate_impact_assessment(farm_id = "farm_north", farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_equal(unique(north_only$totals$farm_id), "farm_north")
    expect_equal(unique(north_only$intensities$farm_id), "farm_north")

    # 3. Filter by farm_south
    south_only <- suppressWarnings(
      generate_impact_assessment(farm_id = "farm_south", farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_equal(unique(south_only$totals$farm_id), "farm_south")
    expect_equal(unique(south_only$intensities$farm_id), "farm_south")

    # 4. Aggregated enterprise level (group_by_identification = FALSE) preserves separate farm rows
    enterprise_summary <- suppressWarnings(
      generate_impact_assessment(
        farm_country = "Spain", year = 2022, saveoutput = FALSE, group_by_identification = FALSE
      )
    )
    expect_true("farm_id" %in% names(enterprise_summary$totals))
    expect_setequal(unique(enterprise_summary$totals$farm_id), c("farm_north", "farm_south"))
    expect_equal(nrow(enterprise_summary$intensities), 2)
  })
})

test_that("Table 2 integrates breeding + replacement + slaughter in meat systems while keeping dairy/layer rules", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  dir.create(file.path(temp_test_dir, "user_data"))

  mono_files <- list.files(system.file("Examples", "Monogastric_Example", package = "herdr"), full.names = TRUE)
  if (length(mono_files) == 0) {
    mono_files <- list.files("inst/Examples/Monogastric_Example", full.names = TRUE)
  }
  file.copy(mono_files, file.path(temp_test_dir, "user_data"))

  withr::with_dir(temp_test_dir, {
    path_diet <- "user_data/diet_ingredients.csv"
    if (file.exists(path_diet)) {
      df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE)
      if (!"country_of_origin" %in% names(df)) {
        df <- df %>% mutate(country_of_origin = "Spain")
      } else {
        df <- df %>% mutate(country_of_origin = ifelse(is.na(country_of_origin), "Spain", country_of_origin))
      }
      write_csv(df, path_diet)
    }

    res <- suppressWarnings(
      generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )

    swine_tot <- res$totals %>% filter(animal_type == "swine")
    swine_int <- res$intensities %>% filter(animal_type == "swine")

    # Swine meat enterprise integrates breeding + replacement + slaughter with biophysical allocation
    tot_swine_s1 <- sum(swine_tot$CO2eq_Total_Gg) * 1e6
    fatten_row <- swine_int %>% filter(production_role == "slaughter")
    sows_row <- swine_int %>% filter(animal_tag == "breeder_sows")

    # Both slaughter and cull meat intensities are positive and close mass balance
    expect_true(fatten_row$GHG_intensity_meat > 0)
    expect_true(sows_row$GHG_intensity_meat > 0)

    alloc_fatten_s1 <- fatten_row$GHG_intensity_meat * fatten_row$meat_carcass_weight_kg
    alloc_sows_s1   <- sows_row$GHG_intensity_meat * sows_row$meat_carcass_weight_kg
    expect_equal(alloc_fatten_s1 + alloc_sows_s1, tot_swine_s1, tolerance = 1e-2 * tot_swine_s1)

    # Enterprise-level Protein FCR & DIAAS EPCR: all protein-producing cohorts share whole-herd values
    expect_equal(fatten_row$Protein_FCR_total, sows_row$Protein_FCR_total)
    expect_equal(fatten_row$Protein_FCR_human_edible, sows_row$Protein_FCR_human_edible)
    expect_equal(fatten_row$EPCR_DIAAS, sows_row$EPCR_DIAAS)
    expect_equal(fatten_row$PQR, sows_row$PQR)
    expect_equal(fatten_row$LUR, sows_row$LUR)
    exp_swine_fcr_tot <- round(sum(swine_tot$feed_CP_total_kg) / sum(swine_int$total_protein_kg), 2)
    exp_swine_fcr_he <- round(sum(swine_tot$feed_CP_human_edible_kg) / sum(swine_int$total_protein_kg), 2)
    exp_swine_epcr <- round(sum(swine_tot$feed_HDP_kg) / sum(swine_int$total_HDP_kg), 2)
    exp_swine_lur <- round(sum(swine_tot$potential_crop_HDP_kg) / sum(swine_int$total_HDP_kg), 2)
    exp_swine_pqr <- round(
      (sum(swine_int$total_HDP_kg) / sum(swine_int$total_protein_kg)) /
        (sum(swine_tot$feed_HDP_kg) / sum(swine_tot$feed_CP_human_edible_kg)),
      2
    )
    expect_equal(fatten_row$Protein_FCR_total, exp_swine_fcr_tot)
    expect_equal(fatten_row$Protein_FCR_human_edible, exp_swine_fcr_he)
    expect_equal(fatten_row$EPCR_DIAAS, exp_swine_epcr)
    expect_equal(fatten_row$PQR, exp_swine_pqr)
    expect_equal(fatten_row$LUR, exp_swine_lur)
    expect_true(fatten_row$PQR > 1.0)
    expect_true(fatten_row$LUR > 1.0)
    expect_true(fatten_row$EPCR_DIAAS < fatten_row$Protein_FCR_human_edible)
  })
})

test_that("Table 2 integrates mature dairy + replacement + slaughter calves into a single enterprise pool", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  dir.create(file.path(temp_test_dir, "user_data"))

  dairy_files <- list.files(system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(dairy_files) == 0) {
    dairy_files <- list.files("inst/Examples/Level1_Spain_Dairy_Cattle_2015", full.names = TRUE)
  }
  file.copy(dairy_files, file.path(temp_test_dir, "user_data"))

  withr::with_dir(temp_test_dir, {
    # Add a slaughter calf cohort and a replacement heifer cohort to the dairy farm
    census <- read_csv("user_data/livestock_census.csv", col_types = cols(.default = "c"), show_col_types = FALSE)
    calves_census <- census %>%
      mutate(
        animal_tag = "dairy_calves_fattening",
        population = "50"
      )
    heifers_census <- census %>%
      mutate(
        animal_tag = "dairy_heifers",
        population = "30"
      )
    write_csv(bind_rows(census, heifers_census, calves_census), "user_data/livestock_census.csv")

    defs <- read_csv("user_data/ruminant_definitions.csv", col_types = cols(.default = "c"), show_col_types = FALSE)
    calves_def <- defs %>%
      mutate(
        animal_tag = "dairy_calves_fattening",
        production_role = "slaughter",
        milk_yield_kg_year = "0"
      )
    heifers_def <- defs %>%
      mutate(
        animal_tag = "dairy_heifers",
        production_role = "replacement",
        milk_yield_kg_year = "0"
      )
    write_csv(bind_rows(defs, heifers_def, calves_def), "user_data/ruminant_definitions.csv")

    manure <- read_csv("user_data/manure_management.csv", col_types = cols(.default = "c"), show_col_types = FALSE)
    calves_manure <- manure %>% mutate(animal_tag = "dairy_calves_fattening")
    heifers_manure <- manure %>% mutate(animal_tag = "dairy_heifers")
    write_csv(bind_rows(manure, heifers_manure, calves_manure), "user_data/manure_management.csv")

    weights <- read_csv("user_data/livestock_weights.csv", col_types = cols(.default = "c"), show_col_types = FALSE)
    calves_weights <- weights %>%
      mutate(
        animal_tag = "dairy_calves_fattening",
        initial_weight_kg = "50",
        final_weight_kg = "450",
        adult_weight_kg = "450",
        productive_period_days = "365"
      )
    heifers_weights <- weights %>%
      mutate(
        animal_tag = "dairy_heifers",
        initial_weight_kg = "200",
        final_weight_kg = "550",
        adult_weight_kg = "550",
        productive_period_days = "365"
      )
    write_csv(bind_rows(weights, heifers_weights, calves_weights), "user_data/livestock_weights.csv")

    res <- suppressWarnings(
      generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )

    tot <- res$totals %>% filter(farm_id == "farm_1", animal_type == "cattle", animal_subtype == "dairy")
    inten <- res$intensities %>% filter(farm_id == "farm_1", animal_type == "cattle", animal_subtype == "dairy")

    expect_equal(nrow(inten), 3)

    # All three cohorts exist
    mat_row <- inten %>% filter(production_role == "mature")
    repl_row <- inten %>% filter(production_role == "replacement")
    slau_row <- inten %>% filter(production_role == "slaughter")

    # Replacement has NA commercial intensities
    expect_true(is.na(repl_row$GHG_intensity_milk))
    expect_true(is.na(repl_row$GHG_intensity_meat))

    # Mature has milk and cull meat intensities
    expect_true(!is.na(mat_row$GHG_intensity_milk) && mat_row$GHG_intensity_milk > 0)
    expect_true(!is.na(mat_row$GHG_intensity_meat) && mat_row$GHG_intensity_meat > 0)

    # Slaughter has young meat intensity
    expect_true(!is.na(slau_row$GHG_intensity_meat) && slau_row$GHG_intensity_meat > 0)
    expect_true(is.na(slau_row$GHG_intensity_milk))

    # Verify closed mass balance: total allocated Scope 1 emissions equals total enterprise Scope 1 emissions
    tot_s1 <- sum(tot$CO2eq_Total_Gg) * 1e6
    alloc_milk_s1 <- mat_row$GHG_intensity_milk * mat_row$milk_FPCM_kg
    alloc_cull_s1 <- mat_row$GHG_intensity_meat * mat_row$meat_carcass_weight_kg
    alloc_slau_s1 <- slau_row$GHG_intensity_meat * slau_row$meat_carcass_weight_kg

    sum_alloc <- alloc_milk_s1 + alloc_cull_s1 + alloc_slau_s1
    expect_equal(sum_alloc, tot_s1, tolerance = 1e-2 * tot_s1)

    # Verify unified enterprise-level Protein FCR includes mature + replacement + slaughter
    expect_true(is.na(repl_row$Protein_FCR_total))
    expect_equal(mat_row$Protein_FCR_total, slau_row$Protein_FCR_total)
    expect_equal(mat_row$Protein_FCR_human_edible, slau_row$Protein_FCR_human_edible)
    exp_dairy_fcr_tot <- round(sum(tot$feed_CP_total_kg) / sum(inten$total_protein_kg), 2)
    exp_dairy_fcr_he <- round(sum(tot$feed_CP_human_edible_kg) / sum(inten$total_protein_kg), 2)
    expect_equal(mat_row$Protein_FCR_total, exp_dairy_fcr_tot)
    expect_equal(mat_row$Protein_FCR_human_edible, exp_dairy_fcr_he)
  })
})

test_that("generate_impact_assessment handles leading-zero IDs, NA region, 0-row filter, and single-species folders", {
  # 1. Ruminant-only folder (no monogastric_definitions.csv), leading-zero numeric farm_id/subregion, NA region
  rum_dir <- tempfile()
  dir.create(rum_dir)
  dir.create(file.path(rum_dir, "user_data"))
  dairy_files <- list.files(system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(dairy_files) == 0) {
    dairy_files <- list.files("inst/Examples/Level1_Spain_Dairy_Cattle_2015", full.names = TRUE)
  }
  file.copy(dairy_files, file.path(rum_dir, "user_data"))
  unlink(file.path(rum_dir, "user_data", "monogastric_definitions.csv"))

  withr::with_dir(rum_dir, {
    for (f in c("livestock_census.csv", "ruminant_definitions.csv", "livestock_weights.csv", "manure_management.csv")) {
      p <- file.path("user_data", f)
      df <- read_csv(p, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
        mutate(farm_id = "001", region = NA_character_, subregion = "08019")
      write_csv(df, p)
    }

    res_rum <- suppressWarnings(
      generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_equal(nrow(res_rum$totals), 1)
    expect_equal(nrow(res_rum$intensities), 1)
    expect_identical(res_rum$totals$farm_id, "001")
    expect_identical(res_rum$totals$subregion, "08019")
    expect_true(is.na(res_rum$totals$region))
    expect_gt(res_rum$totals$CO2eq_Total_Gg, 0)
    expect_gt(res_rum$intensities$GHG_intensity_milk, 0)

    # 2. Filtering to nonexistent farm_id returns empty 0-row tibbles cleanly
    res_empty <- suppressWarnings(
      generate_impact_assessment(farm_id = "does_not_exist", farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_equal(nrow(res_empty$totals), 0)
    expect_equal(nrow(res_empty$intensities), 0)
    expect_true("GHG_intensity_milk" %in% names(res_empty$intensities))
    expect_true("LUR" %in% names(res_empty$intensities))
  })

  # 3. Monogastric-only folder (no ruminant_definitions.csv)
  mono_dir <- tempfile()
  dir.create(mono_dir)
  dir.create(file.path(mono_dir, "user_data"))
  mono_files <- list.files(system.file("Examples", "Monogastric_Example", package = "herdr"), full.names = TRUE)
  if (length(mono_files) == 0) {
    mono_files <- list.files("inst/Examples/Monogastric_Example", full.names = TRUE)
  }
  file.copy(mono_files, file.path(mono_dir, "user_data"))
  unlink(file.path(mono_dir, "user_data", "ruminant_definitions.csv"))

  withr::with_dir(mono_dir, {
    path_diet <- "user_data/diet_ingredients.csv"
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      mutate(country_of_origin = ifelse(is.na(country_of_origin) | !nzchar(country_of_origin), "Spain", country_of_origin))
    write_csv(df, path_diet)

    res_mono <- suppressWarnings(
      generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE)
    )
    expect_gt(nrow(res_mono$totals), 0)
    expect_gt(nrow(res_mono$intensities), 0)
    expect_true(all(res_mono$totals$animal_type %in% c("swine", "poultry")))
  })
})

test_that("LUR equals 0 for 100% unconvertible grassland diets and increases when arable cropland is used", {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  dir.create(file.path(temp_dir, "user_data"))
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  dairy_files <- list.files(system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr"), full.names = TRUE)
  if (length(dairy_files) == 0) {
    dairy_files <- list.files("inst/Examples/Level1_Spain_Dairy_Cattle_2015", full.names = TRUE)
  }
  file.copy(dairy_files, file.path(temp_dir, "user_data"))

  # Run baseline (arable cropland diet -> LUR > 0)
  res_arable <- suppressWarnings(suppressMessages(
    generate_impact_assessment(
      automatic_cycle = FALSE, farm_country = "Spain", year = 2015,
      data_dir = file.path(temp_dir, "user_data"), saveoutput = FALSE
    )
  ))
  active_arable <- res_arable$intensities %>% filter(population > 0)
  expect_true(all(!is.na(active_arable$LUR) & active_arable$LUR > 0))

  # Reclassify all ingredients to grassland_unconvertible -> zero arable opportunity cost -> LUR == 0
  fc_path <- file.path(temp_dir, "user_data", "feed_characteristics.csv")
  fc <- read_csv(fc_path, show_col_types = FALSE) %>%
    mutate(land_type = "grassland_unconvertible")
  write_csv(fc, fc_path)

  res_unconv <- suppressWarnings(suppressMessages(
    generate_impact_assessment(
      automatic_cycle = FALSE, farm_country = "Spain", year = 2015,
      data_dir = file.path(temp_dir, "user_data"), saveoutput = FALSE
    )
  ))
  active_unconv_tot <- res_unconv$totals %>% filter(population > 0)
  active_unconv_int <- res_unconv$intensities %>% filter(population > 0)
  expect_equal(sum(active_unconv_tot$potential_crop_HDP_kg), 0)
  expect_equal(active_unconv_int$LUR, 0)

  # Verify Hennessy et al. (2021) 50/50 reference directly via internal helper:
  # same country + same arable area yields identical potential_crop_HDP_kg regardless of ingredient,
  # "Global Mix (Top 3 Producers)" resolves via Top-3 producers of the parent crop,
  # and an unknown country returns NA (no silent global fallback).
  mock_land <- tibble::tibble(
    ingredient = c("corn", "corn_silage_30_35", "palm_kernel_expeller", "barley_2_rows_11_3_cp", "mountain_pasture_fresh"),
    country_of_origin = c("Spain", "Spain", "Global Mix (Top 3 Producers)", "UnknownCountry", "Spain"),
    land_type = c("cropland", "cropland", "cropland", "cropland", "grassland_unconvertible"),
    total_land_use_m2 = c(10000, 10000, 10000, 10000, 50000)
  )
  lur_mock <- herdr:::calculate_lur_potential(
    mock_land,
    data_dir = file.path(temp_dir, "user_data"),
    farm_country = "Spain",
    year = 2015
  )
  expect_gt(lur_mock$potential_crop_HDP_kg[1], 0)
  expect_equal(lur_mock$potential_crop_HDP_kg[1], lur_mock$potential_crop_HDP_kg[2])
  expect_gt(lur_mock$potential_crop_HDP_kg[3], 0)
  expect_true(is.na(lur_mock$potential_crop_HDP_kg[4]))
  expect_equal(lur_mock$potential_crop_HDP_kg[5], 0)

  # Lowercase farm_country with Custom Data must match canonical GAEZ country without returning NA
  mock_custom <- tibble::tibble(
    ingredient = "corn", country_of_origin = "Custom Data",
    land_type = "cropland", total_land_use_m2 = 10000
  )
  lur_lower <- herdr:::calculate_lur_potential(
    mock_custom, data_dir = file.path(temp_dir, "user_data"), farm_country = "spain", year = 2015
  )
  expect_equal(lur_lower$potential_crop_HDP_kg, lur_mock$potential_crop_HDP_kg[1], tolerance = 1e-6)
})

test_that("generate_impact_assessment supports omitted geo columns, mixed-case species, saveoutput, and validates custom GWP", {
  tmp <- withr::local_tempdir()
  ud <- file.path(tmp, "user_data")
  dir.create(ud)
  ex_dir <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")
  file.copy(list.files(ex_dir, full.names = TRUE), ud)
  unlink(file.path(ud, "monogastric_definitions.csv"))

  for (f in c("livestock_census.csv", "ruminant_definitions.csv", "livestock_weights.csv",
              "manure_management.csv", "diet_profiles.csv", "diet_ingredients.csv")) {
    p <- file.path(ud, f)
    df <- read_csv(p, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      select(-any_of(c("region", "subregion")))
    if (f == "ruminant_definitions.csv") {
      df <- mutate(df, animal_type = "Cattle", animal_subtype = "Dairy")
    }
    write_csv(df, p)
  }

  # Negative custom GWP must fail fast
  expect_error(
    generate_impact_assessment(gwp_report = c(CH4 = -10, N2O = 273), saveoutput = FALSE, data_dir = ud),
    "finite and >= 0"
  )

  withr::with_dir(tmp, {
    res <- suppressWarnings(suppressMessages(
      generate_impact_assessment(
        farm_country = "Spain", year = 2022, type = "dairy",
        saveoutput = TRUE, ar = "AR6", data_dir = ud
      )
    ))
    expect_equal(nrow(res$totals), 1)
    expect_gt(res$totals$CO2eq_cradle_to_farm_Gg, 0)
    expect_true(file.exists("output/total_emissions_and_land_use.csv"))
    expect_true(file.exists("output/product_intensities.csv"))
  })
})

test_that("generate_impact_assessment handles wool-only sheep and 100% milk suckling calves without NaN or Inf", {
  ex_dir <- system.file("Examples/Level1_Spain_Dairy_Cattle_2015", package = "herdr")

  # Wool-only sheep (zero edible protein -> protein ratios NA, wool intensity finite)
  ud_w <- file.path(withr::local_tempdir(), "user_data")
  dir.create(ud_w)
  file.copy(list.files(ex_dir, full.names = TRUE), ud_w)
  write_csv(tibble::tibble(farm_id = "f1", animal_tag = "ewes", population = 100), file.path(ud_w, "livestock_census.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "ewes", animal_type = "sheep", animal_subtype = "meat",
    production_role = "mature", diet_tag = "d_grass",
    cfi = "sheep_older_than_1_year_f", ca = "housed ewes",
    c = NA_character_, a = NA_character_, b = NA_character_,
    milk_yield_kg_year = 0, fat_content_pct = 0, protein_content_pct = 0,
    wool_yield_kg_year = 4, work_hours = 0, pr_sheep_goat = 0,
    c_pregnancy_cattle = NA_character_, pregnancy_rate = 0, replacement_rate = 0
  ), file.path(ud_w, "ruminant_definitions.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "ewes", adult_weight_kg = 65,
    productive_period_days = 365, initial_weight_kg = 65, final_weight_kg = 65
  ), file.path(ud_w, "livestock_weights.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "ewes", system_base = "pasture_range_paddock",
    system_variant = NA_character_, management_months = NA_character_,
    system_climate = "cool", system_subclimate = NA_character_,
    climate_zone = NA_character_, climate_moisture = "wet", b_0 = "sheep", allocation = 1
  ), file.path(ud_w, "manure_management.csv"))
  write_csv(tibble::tibble(diet_tag = "d_grass", forage_share = 100, concentrate_share = 0, milk_share = 0, milk_replacer_share = 0),
            file.path(ud_w, "diet_profiles.csv"))
  write_csv(tibble::tibble(diet_tag = "d_grass", ingredient_type = "forage", ingredient = "ryegrass_fresh_second",
                           ingredient_share = 100, country_of_origin = "Spain", custom_yield_kg_ha = NA_real_),
            file.path(ud_w, "diet_ingredients.csv"))

  res_w <- suppressWarnings(suppressMessages(
    generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE, ar = "AR6", data_dir = ud_w)
  ))
  expect_gt(res_w$intensities$GHG_cradle_to_farm_wool, 0)
  expect_true(is.na(res_w$intensities$Protein_FCR_total))
  expect_true(is.na(res_w$intensities$LUR))
  expect_false(any(vapply(res_w$intensities, function(x) is.numeric(x) && any(is.nan(x) | is.infinite(x)), logical(1))))

  # 100% cow breast milk calf (zero land/water, finite DMI & GHG)
  ud_m <- file.path(withr::local_tempdir(), "user_data")
  dir.create(ud_m)
  file.copy(list.files(ex_dir, full.names = TRUE), ud_m)
  write_csv(tibble::tibble(farm_id = "f1", animal_tag = "calves", population = 50), file.path(ud_m, "livestock_census.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "calves", animal_type = "cattle", animal_subtype = "dairy",
    production_role = "replacement", diet_tag = "d_milk",
    cfi = "cattle/buffalo", ca = "stall", c = "females", a = NA_character_, b = NA_character_,
    milk_yield_kg_year = 0, fat_content_pct = 0, protein_content_pct = 0,
    wool_yield_kg_year = 0, work_hours = 0, pr_sheep_goat = 0,
    c_pregnancy_cattle = NA_character_, pregnancy_rate = 0, replacement_rate = NA_real_
  ), file.path(ud_m, "ruminant_definitions.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "calves", adult_weight_kg = 650,
    productive_period_days = 60, initial_weight_kg = 40, final_weight_kg = 82
  ), file.path(ud_m, "livestock_weights.csv"))
  write_csv(tibble::tibble(
    farm_id = "f1", animal_tag = "calves", system_base = "solid_storage",
    system_variant = NA_character_, management_months = NA_character_,
    system_climate = "cool", system_subclimate = NA_character_,
    climate_zone = NA_character_, climate_moisture = "wet",
    b_0 = "dairy cattle_high_productivity", allocation = 1
  ), file.path(ud_m, "manure_management.csv"))
  write_csv(tibble::tibble(diet_tag = "d_milk", forage_share = 0, concentrate_share = 0, milk_share = 100, milk_replacer_share = 0),
            file.path(ud_m, "diet_profiles.csv"))
  write_csv(tibble::tibble(diet_tag = "d_milk", ingredient_type = "milk", ingredient = "cow_breast_milk",
                           ingredient_share = 100, country_of_origin = "Spain", custom_yield_kg_ha = NA_real_),
            file.path(ud_m, "diet_ingredients.csv"))

  res_m <- suppressWarnings(suppressMessages(
    generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE, ar = "AR6", data_dir = ud_m)
  ))
  expect_gt(res_m$totals$DMI_kgday, 0)
  expect_equal(res_m$totals$Land_m2, 0)
  expect_false(any(vapply(res_m$totals, function(x) is.numeric(x) && any(is.nan(x) | is.infinite(x)), logical(1))))
})

test_that("enterprise DIAAS coverage evaluates the 80% threshold at whole-herd level", {
  # Direct helper checks
  expect_equal(herdr:::calc_enterprise_hdp_feed(c(0, 0), c(0, 0), c(0, 0)), 0)
  expect_equal(herdr:::calc_enterprise_hdp_feed(c(990, 10), c(990, 0), c(594, 0)), 600, tolerance = 1e-6)
  expect_true(is.na(herdr:::calc_enterprise_hdp_feed(c(700, 300), c(700, 0), c(420, 0))))

  # End-to-end: main dairy cows have 100% known DIAAS; minor replacement cohort has only an unknown-DIAAS human-edible feed
  temp_test_dir <- withr::local_tempdir()
  ud <- file.path(temp_test_dir, "user_data")
  dir.create(ud)
  ex_dir <- system.file("Examples", "Level1_Spain_Dairy_Cattle_2015", package = "herdr")
  if (!nzchar(ex_dir)) ex_dir <- "inst/Examples/Level1_Spain_Dairy_Cattle_2015"
  file.copy(list.files(ex_dir, full.names = TRUE), ud)

  census <- read_csv(file.path(ud, "livestock_census.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  write_csv(bind_rows(census, mutate(census[1, ], animal_tag = "minor_repl", population = "2")), file.path(ud, "livestock_census.csv"))

  defs <- read_csv(file.path(ud, "ruminant_definitions.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  write_csv(bind_rows(defs, mutate(defs[1, ], animal_tag = "minor_repl", production_role = "replacement", diet_tag = "diet_unk", milk_yield_kg_year = "0", pregnancy_rate = "0")), file.path(ud, "ruminant_definitions.csv"))

  wts <- read_csv(file.path(ud, "livestock_weights.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  write_csv(bind_rows(wts, mutate(wts[1, ], animal_tag = "minor_repl")), file.path(ud, "livestock_weights.csv"))

  mm <- read_csv(file.path(ud, "manure_management.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  write_csv(bind_rows(mm, mutate(mm[1, ], animal_tag = "minor_repl", allocation = "1")), file.path(ud, "manure_management.csv"))

  dp <- read_csv(file.path(ud, "diet_profiles.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  write_csv(bind_rows(dp, mutate(dp[1, ], diet_tag = "diet_unk", forage_share = "95", concentrate_share = "5", milk_share = "0", milk_replacer_share = "0")), file.path(ud, "diet_profiles.csv"))

  di <- read_csv(file.path(ud, "diet_ingredients.csv"), col_types = cols(.default = "c"), show_col_types = FALSE)
  unk_ing <- tibble::tibble(
    diet_tag = c("diet_unk", "diet_unk"),
    ingredient_type = c("forage", "concentrate"),
    ingredient = c("ryegrass_fresh_second", "sweet_potato_dehydrated"),
    ingredient_share = c("100", "100"),
    country_of_origin = c("Spain", "Spain"),
    custom_yield_kg_ha = c(NA_character_, NA_character_)
  )
  write_csv(bind_rows(di, unk_ing), file.path(ud, "diet_ingredients.csv"))

  res_cohort <- suppressWarnings(suppressMessages(
    generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE, group_by_identification = TRUE, data_dir = ud)
  ))
  res_ent <- suppressWarnings(suppressMessages(
    generate_impact_assessment(farm_country = "Spain", year = 2022, saveoutput = FALSE, group_by_identification = FALSE, data_dir = ud)
  ))

  # Minor replacement cohort stays NA in cohort-level totals, while enterprise totals & intensities compute cleanly
  repl_row <- filter(res_cohort$totals, animal_tag == "minor_repl")
  expect_true(is.na(repl_row$feed_HDP_kg))
  expect_false(is.na(res_ent$totals$feed_HDP_kg))
  expect_gt(res_ent$totals$feed_HDP_kg, 0)

  cow_int <- filter(res_cohort$intensities, production_role == "mature")
  expect_false(is.na(cow_int$EPCR_DIAAS))
  expect_false(is.na(cow_int$PQR))
  expect_gt(cow_int$EPCR_DIAAS, 0)
  expect_gt(cow_int$PQR, 0)
})
