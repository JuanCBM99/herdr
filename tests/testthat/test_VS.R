library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)

test_that("calculate_vs computes volatile solids using CSV data", {
  # 1. Set test directory
  withr::local_dir(test_path("test_data"))

  # Execute Volatile Solids calculation
  results <- suppressWarnings(
    calculate_vs(urinary_energy = 0.04, saveoutput = FALSE)
  )

  # 4. Assertions
  expect_s3_class(results, "data.frame")

  # Check for mandatory output column
  expect_true("VS_kgday" %in% colnames(results))

  # Basic logic check: VS should be positive and within biological ranges
  # (Standard cow VS is usually between 2 and 8 kg/day)
  if(nrow(results) > 0) {
    expect_true(all(results$VS_kgday >= 0))
    expect_false(any(is.na(results$VS_kgday)))

    # Check that required columns for the formula are present in the final table
    expect_true(all(c("GE_MJday", "DE_pct", "ASH_pct") %in% colnames(results)))
  }
})

test_that("calculate_vs handles different urinary energy factors", {
  withr::local_dir(test_path("test_data"))

  # Comparison between standard (0.04) and high (0.06) urinary energy
  res_low <- suppressWarnings(calculate_vs(urinary_energy = 0.04, saveoutput = FALSE))
  res_high <- suppressWarnings(calculate_vs(urinary_energy = 0.06, saveoutput = FALSE))

  # Higher UE must result in higher VS for active cohorts
  pos <- which(res_low$VS_kgday > 0)
  expect_gt(length(pos), 0)
  expect_true(all(res_high$VS_kgday[pos] > res_low$VS_kgday[pos]))
})

test_that("calculate_vs warns when swine diet lacks both DE and ME and can write output", {
  withr::local_dir(withr::local_tempdir())

  keys <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = "fattening_pigs", animal_type = "swine", animal_subtype = "meat"
  )
  ge_stub <- dplyr::mutate(keys, GE_MJday = 0, DE_pct = 0)
  dmi_stub <- dplyr::mutate(keys, DMI_kgday = 2.5)
  diet_stub <- dplyr::mutate(
    keys, ASH_pct = 5, GE_feed_kcal_kg = 4200,
    poultry_ME_kcal_kg = 0, swine_DE_kcal_kg = 0, swine_ME_kcal_kg = 0
  )

  expect_warning(
    res <- suppressMessages(calculate_vs(
      saveoutput = TRUE, ge_data = ge_stub, dmi_data = dmi_stub, diet_char = diet_stub
    )),
    "Missing both swine_DE_kcal_kg and swine_ME_kcal_kg"
  )
  expect_true(file.exists("output/VS.csv"))
  expect_gt(res$VS_kgday, 0)
})
