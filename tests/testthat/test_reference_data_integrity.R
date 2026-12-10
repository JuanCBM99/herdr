library(testthat)
library(readr)
library(dplyr)
library(arrow)

test_that("bundled reference CSVs are synchronized across Examples and test_data", {
  ex_root <- system.file("Examples", package = "herdr")
  expect_true(nzchar(ex_root) && dir.exists(ex_root))

  ex_dirs <- list.dirs(ex_root, full.names = TRUE, recursive = FALSE)
  expect_gte(length(ex_dirs), 5L)

  all_dirs <- c(ex_dirs, test_path("test_data", "user_data"))
  ref_files <- c(
    "feed_characteristics.csv",
    "mapping.csv",
    "ipcc_coefficients.csv",
    "ipcc_mm.csv"
  )

  for (rf in ref_files) {
    paths <- file.path(all_dirs, rf)
    expect_true(all(file.exists(paths)), info = paste("Missing", rf))
    hashes <- unname(tools::md5sum(paths))
    expect_equal(length(unique(hashes)), 1L, info = paste("Reference file drift detected in", rf))
  }
})

test_that("ipcc_mm.csv has zero duplicate pathway keys and consistent climate_moisture/EF4", {
  ex_root <- system.file("Examples", package = "herdr")
  mm <- read_csv(
    file.path(ex_root, "Blank_IPCC_2019", "ipcc_mm.csv"),
    show_col_types = FALSE
  )

  key_cols <- c(
    "system_base", "system_variant", "management_months",
    "system_climate", "system_subclimate", "climate_zone",
    "climate_moisture", "animal_type", "animal_subtype"
  )
  dups <- mm %>%
    count(across(all_of(key_cols))) %>%
    filter(n > 1L)
  expect_equal(nrow(dups), 0L)

  expect_true(all(mm$EF4[mm$climate_moisture == "default"] == 0.01))
  expect_true(all(mm$EF4[mm$climate_moisture == "dry"] == 0.005))
  expect_true(all(mm$EF4[mm$climate_moisture == "wet"] == 0.014))

  # IPCC 2019 Table 10.17 & Ch. 11 Table 11.1 regression guards (Phase 1.3)
  expect_true(all(mm$MCF_pct[mm$system_base == "composting" & mm$system_variant == "vessel"] == 0.5))
  expect_true(all(mm$MCF_pct[mm$system_base == "daily_spread" & mm$system_climate == "cool"] == 0.1))
  expect_true(all(mm$MCF_pct[mm$system_base == "daily_spread" & mm$system_climate == "temperate"] == 0.5))
  expect_true(all(mm$MCF_pct[mm$system_base == "daily_spread" & mm$system_climate == "warm"] == 1.0))
  expect_true(all(mm$EF3[mm$system_base == "pasture_range_paddock" & mm$animal_type %in% c("sheep", "goat")] == 0.003))

  # Unsupported cross-species rows pruned
  expect_equal(sum(mm$system_base == "poultry_manure" & mm$animal_type != "poultry"), 0L)
  expect_equal(sum(mm$system_base == "dry_lot" & mm$animal_type == "poultry"), 0L)
  expect_equal(sum(mm$system_base == "deep_bedding" & mm$animal_type == "poultry"), 0L)
  expect_equal(sum(mm$system_base == "liquid_slurry" & mm$system_variant == "with_natural_crust_cover" & mm$animal_type == "poultry", na.rm = TRUE), 0L)
})

test_that("feed_characteristics.csv, mapping.csv, and bundled parquets maintain referential integrity", {
  ex_root <- system.file("Examples", package = "herdr")
  ext_root <- system.file("extdata", package = "herdr")

  fc <- read_csv(file.path(ex_root, "Blank_IPCC_2019", "feed_characteristics.csv"), show_col_types = FALSE)
  mp <- read_csv(file.path(ex_root, "Blank_IPCC_2019", "mapping.csv"), show_col_types = FALSE)
  eco <- read_parquet(file.path(ext_root, "ecoalim.parquet"))
  gaez <- read_parquet(file.path(ext_root, "gaez_suitability.parquet"))

  # No duplicate ingredients, strict lowercase without spaces or slashes
  expect_equal(sum(duplicated(fc$ingredient)), 0L)
  expect_equal(sum(duplicated(mp$ingredient)), 0L)
  expect_setequal(fc$ingredient, mp$ingredient)
  expect_false(any(fc$ingredient != tolower(trimws(fc$ingredient)) | grepl("[[:space:]/]", fc$ingredient)))

  # Strict controlled vocabularies and value bounds
  expect_true(all(fc$ingredient_type %in% c("forage", "concentrate", "milk", "milk_replacer")))
  expect_true(all(fc$land_type %in% c("cropland", "grassland_convertible", "grassland_unconvertible", "none", "no_land")))
  forages <- fc %>% filter(ingredient_type == "forage")
  expect_true(all(!is.na(forages$NDF_pct) & forages$NDF_pct > 0))
  expect_true(all(!is.na(forages$ASH_pct) & forages$ASH_pct > 0))
  expect_true(all(is.na(fc$swine_ME_kcal_kg) | is.na(fc$swine_DE_kcal_kg) | fc$swine_ME_kcal_kg <= fc$swine_DE_kcal_kg))
  expect_true(all(is.na(mp$economic_allocation) | (mp$economic_allocation >= 0 & mp$economic_allocation <= 1)))
  expect_true(all(!is.na(mp$human_edible) & mp$human_edible >= 0 & mp$human_edible <= 1))
  expect_true(all(is.na(mp$diaas_pct) | (mp$diaas_pct > 0 & mp$diaas_pct <= 150)))

  # Every non-NA agribalyse_name resolves in ecoalim.parquet
  mapped_eco <- mp$agribalyse_name[!is.na(mp$agribalyse_name) & nzchar(trimws(mp$agribalyse_name))]
  expect_equal(length(setdiff(mapped_eco, eco$`Simapro LCI name`)), 0L)
  expect_equal(sum(duplicated(eco$`Simapro LCI name`)), 0L)

  # GAEZ suitability table uniqueness and non-NA check
  expect_equal(nrow(gaez %>% count(Area, fao_item) %>% filter(n > 1L)), 0L)
  expect_equal(sum(is.na(gaez$pct_cropland_gt55)), 0L)
})

test_that("Blank_IPCC_2019 template includes all canonical beef fattening and free-range layer tags", {
  ex_dir <- file.path(system.file("Examples", package = "herdr"), "Blank_IPCC_2019")
  cen <- read_csv(file.path(ex_dir, "livestock_census.csv"), show_col_types = FALSE)
  rum <- read_csv(file.path(ex_dir, "ruminant_definitions.csv"), show_col_types = FALSE)
  mon <- read_csv(file.path(ex_dir, "monogastric_definitions.csv"), show_col_types = FALSE)
  wts <- read_csv(file.path(ex_dir, "livestock_weights.csv"), show_col_types = FALSE)
  man <- read_csv(file.path(ex_dir, "manure_management.csv"), show_col_types = FALSE)

  expected_new <- c("beef_fattening_male", "beef_fattening_female", "free_range_laying_hens")
  expect_true(all(expected_new %in% cen$animal_tag))
  expect_true(all(expected_new %in% wts$animal_tag))
  expect_true(all(expected_new %in% man$animal_tag))

  expect_equal(rum$production_role[rum$animal_tag == "beef_calves_male"], "growing")
  expect_equal(rum$production_role[rum$animal_tag == "beef_calves_female"], "growing")
  expect_equal(rum$production_role[rum$animal_tag == "beef_fattening_male"], "slaughter")
  expect_equal(rum$production_role[rum$animal_tag == "beef_fattening_female"], "slaughter")
  expect_equal(mon$production_role[mon$animal_tag == "free_range_laying_hens"], "mature")
})
