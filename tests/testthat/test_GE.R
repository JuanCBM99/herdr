library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)

test_that("calculate_ge computes Gross Energy using CSV test data", {
  # Set test directory
  withr::local_dir(test_path("test_data"))

  # EXECUTE: We use suppressWarnings to keep the test output clean
  # Individual NE components are already tested elsewhere
  results <- suppressWarnings(calculate_ge(saveoutput = FALSE))

  # Assertions
  expect_s3_class(results, "data.frame")
  expect_true("GE_MJday" %in% colnames(results))
  expect_false(any(is.na(results$GE_MJday)))

  if(nrow(results) > 0) {
    expect_true(all(results$GE_MJday >= 0))

    # Biological logic: Gross Energy must be higher than Net Maintenance Energy
    sample_row <- results %>% filter(NEm_MJday > 0) %>% head(1)
    if(nrow(sample_row) > 0) {
      expect_true(sample_row$GE_MJday > sample_row$NEm_MJday)
    }
  }
})

test_that("calculate_ge restricts IPCC REM/REG to ruminants and warns on missing DE_pct", {
  withr::local_dir(test_path("test_data"))

  results <- suppressWarnings(calculate_ge(saveoutput = FALSE))
  is_rum <- tolower(results$animal_type) %in% c("cattle", "sheep", "goat")

  expect_true(all(results$REM[is_rum & results$DE_pct > 0] > 0))
  expect_true(all(results$REG[is_rum & results$DE_pct > 0] > 0))
  expect_true(all(is.na(results$REM[!is_rum])))
  expect_true(all(is.na(results$REG[!is_rum])))
  expect_true(all(results$GE_MJday[!is_rum] == 0))
  expect_true(all(results$DE_pct >= 0))

  # Ruminant with missing/zero DE_pct must warn and return GE_MJday = 0 (not fabricate DE = 60%)
  de_zero <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = "mature_dairy_cattle", animal_type = "cattle", animal_subtype = "dairy",
    DE_pct = 0
  )
  nem_one <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = "mature_dairy_cattle", animal_type = "cattle", animal_subtype = "dairy",
    NEm_MJday = 50
  )
  zero_col <- function(col) {
    df <- nem_one[, 1:6]
    df[[col]] <- 0
    df
  }
  expect_warning(
    res_bad <- calculate_ge(
      saveoutput = FALSE, de_df = de_zero, NEm_df = nem_one,
      NEa_df = zero_col("NEa_MJday"), NEg_df = zero_col("NEg_MJday"),
      NEl_df = zero_col("NEl_MJday"), NE_work_df = zero_col("NEwork_MJday"),
      NE_pregnancy_df = zero_col("NEpregnancy_MJday"), NE_wool_df = zero_col("NEwool_MJday")
    ),
    "Invalid or missing DE_pct"
  )
  expect_equal(res_bad$GE_MJday, 0)
  expect_true(is.na(res_bad$REM))
})
