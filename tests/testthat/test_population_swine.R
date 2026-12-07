library(testthat)
library(herdr)
library(dplyr)
library(readr)
library(tibble)

test_that("calculate_population_swine generates only existing swine tags without extra categories", {
  # Mock definitions matching standard monogastric CSV
  definitions <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~animal_type, ~animal_subtype, ~piglets_born, ~piglets_suckling,
    "farm_1", "breeder_sows", "spain", NA_character_, "swine", "meat", 16.26, 13.05,
    "farm_1", "boars", "spain", NA_character_, "swine", "meat", NA_real_, NA_real_,
    "farm_1", "replacement_sows", "spain", NA_character_, "swine", "meat", NA_real_, NA_real_,
    "farm_1", "fattening_pigs", "spain", NA_character_, "swine", "meat", NA_real_, NA_real_
  )

  census_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_sows", "spain", NA_character_, 1000,
    "farm_1", "boars", "spain", NA_character_, 20
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_sows", "replacement_rate", "0.25",
    "breeder_sows", "farrowing_rate", "2.35",
    "breeder_sows", "piglets_per_litter", "12.0"
  )

  res <- calculate_population_swine(census_swine, rate_parameters, definitions)

  expect_s3_class(res, "data.frame")
  expect_true(nrow(res) > 0)

  # Check that only tags in definitions are returned
  allowed_tags <- c("breeder_sows", "boars", "replacement_sows", "fattening_pigs")
  expect_true(all(res$animal_tag %in% allowed_tags))
  expect_false(any(c("piglets", "weaners", "suckling_piglets") %in% res$animal_tag))

  # Mathematical checks
  sows_res <- res %>% filter(animal_tag == "breeder_sows") %>% pull(population)
  expect_equal(sows_res, 1000)

  boars_res <- res %>% filter(animal_tag == "boars") %>% pull(population)
  expect_equal(boars_res, 20)

  repl_res <- res %>% filter(animal_tag == "replacement_sows") %>% pull(population)
  expect_equal(repl_res, 1000 * 0.25)

  fat_res <- res %>% filter(animal_tag == "fattening_pigs") %>% pull(population)
  # annual piglets = 1000 * 2.35 * 12 = 28200
  # slaughter = 28200 - 250 = 27950
  # standing herd = 27950 * (110 / 365)
  expect_true(fat_res > 0)
  expect_true(all(res$population > 0))
})

test_that("calculate_population_swine respects definitions if replacement_sows is not defined", {
  # Definitions WITHOUT replacement_sows
  definitions_limited <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~animal_type, ~animal_subtype, ~piglets_born, ~piglets_suckling,
    "farm_1", "breeder_sows", "spain", NA_character_, "swine", "meat", 16.26, 13.05,
    "farm_1", "fattening_pigs", "spain", NA_character_, "swine", "meat", NA_real_, NA_real_
  )

  census_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_sows", "spain", NA_character_, 500
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_sows", "replacement_rate", "0.25"
  )

  res <- calculate_population_swine(census_swine, rate_parameters, definitions_limited)

  # Replacement sows MUST NOT be generated because it does not exist in definitions
  expect_false("replacement_sows" %in% res$animal_tag)
  expect_true("breeder_sows" %in% res$animal_tag)
  expect_true("fattening_pigs" %in% res$animal_tag)
})

test_that("calculate_population_swine handles feedlot-only swine farm gracefully", {
  definitions <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~animal_type, ~animal_subtype,
    "farm_1", "fattening_pigs", "spain", NA_character_, "swine", "meat"
  )

  census_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "fattening_pigs", "spain", NA_character_, 5000
  )

  rate_parameters <- tibble::tibble(animal_tag = character(), parameter = character(), value = character())

  res <- calculate_population_swine(census_swine, rate_parameters, definitions)

  expect_equal(nrow(res), 1)
  expect_equal(res$animal_tag, "fattening_pigs")
  expect_equal(res$population, 5000)
})

test_that("calculate_population_swine works standalone when definitions is NULL", {
  census_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_sows", "spain", NA_character_, 1000
  )
  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_sows", "replacement_rate", "0.25",
    "breeder_sows", "farrowing_rate", "2.35",
    "breeder_sows", "piglets_per_litter", "12.0"
  )

  res <- calculate_population_swine(census_swine, rate_parameters, definitions = NULL)
  expect_setequal(res$animal_tag, c("breeder_sows", "replacement_sows", "fattening_pigs"))
  expect_true(all(res$population > 0))
})

test_that("calculate_population_swine scales replacement_sows to IPCC AAP via productive_period_days", {
  census_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_sows", "spain", NA_character_, 1000
  )
  defs_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~animal_type, ~animal_subtype, ~piglets_suckling, ~replacement_rate,
    "farm_1", "breeder_sows",     "spain", NA_character_, "swine", "meat", 12.0,     0.25,
    "farm_1", "replacement_sows", "spain", NA_character_, "swine", "meat", NA_real_, NA_real_,
    "farm_1", "fattening_pigs",   "spain", NA_character_, "swine", "meat", NA_real_, NA_real_
  )
  weights_swine <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~productive_period_days,
    "farm_1", "breeder_sows",     "spain", NA_character_, 146,
    "farm_1", "replacement_sows", "spain", NA_character_, 75,
    "farm_1", "fattening_pigs",   "spain", NA_character_, 110
  )

  res <- calculate_population_swine(census_swine, definitions = defs_swine, weights = weights_swine)

  # Annual piglets = 1000 * (365/146) * 12 = 30,000; Annual repl = 250 -> Annual slaughter = 29,750
  expect_equal(res$population[res$animal_tag == "replacement_sows"], 250 * (75 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "fattening_pigs"], 29750 * (110 / 365), tolerance = 1e-4)
})

test_that("calculate_population_swine preserves independent finishing farms and checks per-sex replacement", {
  census <- tibble::tribble(
    ~farm_id,   ~animal_tag,      ~region, ~subregion,    ~population,
    "f_breed",  "breeder_sows",   "spain", NA_character_, 100,
    "f_finish", "fattening_pigs", "spain", NA_character_, 400
  )
  defs <- tibble::tribble(
    ~farm_id,   ~animal_tag,      ~region, ~subregion,    ~animal_type, ~animal_subtype, ~piglets_suckling, ~replacement_rate,
    "f_breed",  "breeder_sows",   "spain", NA_character_, "swine",      "meat",          1.0,               0.80,
    "f_breed",  "replacement_sows","spain",NA_character_, "swine",      "meat",          NA_real_,          NA_real_,
    "f_breed",  "fattening_pigs", "spain", NA_character_, "swine",      "meat",          NA_real_,          NA_real_,
    "f_finish", "fattening_pigs", "spain", NA_character_, "swine",      "meat",          NA_real_,          NA_real_
  )
  wts <- tibble::tibble(
    farm_id = "f_breed",
    animal_tag = c("breeder_sows", "replacement_sows", "fattening_pigs"),
    region = "spain", subregion = NA_character_,
    productive_period_days = c(365, 365, 110)
  )

  # 100 sows * 1 piglet/yr = 100 total (50 females) < 80 replacement sows -> must warn
  expect_warning(
    res <- calculate_population_swine(census, definitions = defs, weights = wts),
    "Female replacement demand exceeds female piglets"
  )
  expect_equal(res$population[res$farm_id == "f_finish" & res$animal_tag == "fattening_pigs"], 400)
})
