library(testthat)
library(herdr)
library(dplyr)
library(tibble)

test_that("calculate_population_poultry preserves broilers without generating pullets if no mature hens present", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "broilers", "spain", NA_character_, 20000
  )

  rate_parameters <- tibble::tibble(
    animal_tag = character(),
    parameter = character(),
    value = numeric()
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "broilers", "poultry", "meat",
    "replacement_meat_pullets", "poultry", "meat",
    "breeder_meat_hens", "poultry", "meat"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_equal(nrow(res), 1)
  expect_equal(res$farm_id, "farm_1")
  expect_equal(res$animal_tag, "broilers")
  expect_equal(res$population, 20000)
})

test_that("calculate_population_poultry models breeder_meat_hens to replacement_meat_pullets", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", "north", 10000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "breeder_meat_hens", "poultry", "meat",
    "replacement_meat_pullets", "poultry", "meat"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_true("breeder_meat_hens" %in% res$animal_tag)
  expect_true("replacement_meat_pullets" %in% res$animal_tag)

  # Default rearing days: 140 -> 10000 * 1.0 * (140 / 365) = 3835.616
  pullet_pop <- res %>% filter(animal_tag == "replacement_meat_pullets") %>% pull(population)
  expect_equal(round(pullet_pop, 2), 3835.62)
})

test_that("calculate_population_poultry models laying_hens to replacement_layer_pullets", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "laying_hens", "spain", NA_character_, 50000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "laying_hens", "replacement_rate", 1.0
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "laying_hens", "poultry", "layer",
    "replacement_layer_pullets", "poultry", "layer"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_true("laying_hens" %in% res$animal_tag)
  expect_true("replacement_layer_pullets" %in% res$animal_tag)

  # Default rearing days: 119 -> 50000 * 1.0 * (119 / 365) = 16301.37
  pullet_pop <- res %>% filter(animal_tag == "replacement_layer_pullets") %>% pull(population)
  expect_equal(round(pullet_pop, 2), 16301.37)
})

test_that("calculate_population_poultry preserves broilers in mixed farm with breeder hens", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", NA_character_, 10000,
    "farm_1", "broilers", "spain", NA_character_, 30000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "breeder_meat_hens", "poultry", "meat",
    "replacement_meat_pullets", "poultry", "meat",
    "broilers", "poultry", "meat"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_setequal(res$animal_tag, c("breeder_meat_hens", "replacement_meat_pullets", "broilers"))
  broiler_pop <- res %>% filter(animal_tag == "broilers") %>% pull(population)
  expect_equal(broiler_pop, 30000)
})

test_that("calculate_population_poultry strictly respects user definitions", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", NA_character_, 10000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  # Definitions do NOT include replacement_meat_pullets
  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "breeder_meat_hens", "poultry", "meat"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  # Only breeder_meat_hens should be returned
  expect_equal(res$animal_tag, "breeder_meat_hens")
  expect_false("replacement_meat_pullets" %in% res$animal_tag)
})

test_that("calculate_population_poultry automatically estimates replacement rate from laying cycle days when missing", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "laying_hens", "spain", NA_character_, 10000
  )

  rate_parameters <- tibble::tibble(
    animal_tag = character(),
    parameter = character(),
    value = numeric()
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "laying_hens", "poultry", "layer",
    "replacement_layer_pullets", "poultry", "layer"
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  # Estimated rate = 365 / 511 = 0.7142857
  # Annual pullets = 10000 * (365 / 511) = 7142.857
  # Standing AAP = 7142.857 * (119 / 365) = 10000 * (119 / 511) = 2328.767
  pullet_pop <- res %>% filter(animal_tag == "replacement_layer_pullets") %>% pull(population)
  expect_equal(round(pullet_pop, 2), 2328.77)
})

test_that("calculate_population_poultry automatically models broilers from breeder_meat_hens when definitions include broilers", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", NA_character_, 10000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype, ~eggs_per_year, ~egg_weight_g, ~fertility_rate,
    "breeder_meat_hens", "poultry", "meat", 211.7, 64.0, 0.83,
    "replacement_meat_pullets", "poultry", "meat", 0, NA_real_, NA_real_,
    "broilers", "poultry", "meat", 0, NA_real_, NA_real_
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_setequal(res$animal_tag, c("breeder_meat_hens", "replacement_meat_pullets", "broilers"))

  # Broiler AAP check: 10000 * (211.7 / 365) * 0.83 * 42 = 202287.6
  broiler_pop <- res %>% filter(animal_tag == "broilers") %>% pull(population)
  expected_broilers <- 10000 * (211.7 / 365) * 0.83 * 42
  expect_equal(broiler_pop, expected_broilers, tolerance = 1e-2)

  # Replacement pullets check: 10000 * 1.0 * (140 / 365) = 3835.616
  pullet_pop <- res %>% filter(animal_tag == "replacement_meat_pullets") %>% pull(population)
  expect_equal(pullet_pop, 10000 * (140 / 365), tolerance = 1e-2)
})

test_that("calculate_population_poultry works standalone with definitions = NULL and handles multi-farm broilers per stratum", {
  # 1. Standalone definitions = NULL preserves generated replacement pullets
  census_solo <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "laying_hens", "spain", NA_character_, 10000
  )
  rate_empty <- tibble::tibble(animal_tag = character(), parameter = character(), value = numeric())
  res_solo <- calculate_population_poultry(census_solo, rate_empty, definitions = NULL)
  expect_setequal(res_solo$animal_tag, c("laying_hens", "replacement_layer_pullets"))

  # 2. Multi-farm: farm_A supplies manual broilers, farm_B has only breeder_meat_hens -> farm_B still auto-models broilers
  census_multi <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_A", "breeder_meat_hens", "spain", NA_character_, 1000,
    "farm_A", "broilers",          "spain", NA_character_, 5000,
    "farm_B", "breeder_meat_hens", "spain", NA_character_, 2000
  )
  defs_multi <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype,
    "breeder_meat_hens", "poultry", "meat",
    "replacement_meat_pullets", "poultry", "meat",
    "broilers", "poultry", "meat"
  )
  res_multi <- calculate_population_poultry(census_multi, rate_empty, definitions = defs_multi)
  broilers_A <- res_multi %>% filter(farm_id == "farm_A", animal_tag == "broilers") %>% pull(population)
  broilers_B <- res_multi %>% filter(farm_id == "farm_B", animal_tag == "broilers") %>% pull(population)
  expect_equal(broilers_A, 5000)
  expect_gt(broilers_B, 0)
})

test_that("calculate_population_poultry uses default fallbacks for egg_weight_g and fertility_rate when omitted", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", NA_character_, 5000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  # No egg_weight_g or fertility_rate columns provided
  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype, ~eggs_per_year,
    "breeder_meat_hens", "poultry", "meat", 211.7,
    "replacement_meat_pullets", "poultry", "meat", 0,
    "broilers", "poultry", "meat", 0
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_true("broilers" %in% res$animal_tag)
  broiler_pop <- res %>% filter(animal_tag == "broilers") %>% pull(population)
  # Expected with defaults: 64.0g egg weight and 0.83 fertility
  expected_broilers <- 5000 * (211.7 / 365) * 0.83 * 42
  expect_equal(broiler_pop, expected_broilers, tolerance = 1e-2)
})

test_that("calculate_population_poultry accepts eggs_per_year and models broilers correctly", {
  census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "breeder_meat_hens", "spain", NA_character_, 10000
  )

  rate_parameters <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "breeder_meat_hens", "replacement_rate", 1.0
  )

  # Providing eggs_per_year = 211.7 (corresponds to 0.58 eggs/day)
  definitions <- tibble::tribble(
    ~animal_tag, ~animal_type, ~animal_subtype, ~eggs_per_year, ~egg_weight_g, ~fertility_rate,
    "breeder_meat_hens", "poultry", "meat", 211.7, 64.0, 0.83,
    "replacement_meat_pullets", "poultry", "meat", 0, NA_real_, NA_real_,
    "broilers", "poultry", "meat", 0, NA_real_, NA_real_
  )

  res <- calculate_population_poultry(census, rate_parameters, definitions)

  expect_setequal(res$animal_tag, c("breeder_meat_hens", "replacement_meat_pullets", "broilers"))

  # Broiler AAP check: 10000 * (211.7 / 365) * 0.83 * 42 = 202287.6
  broiler_pop <- res %>% filter(animal_tag == "broilers") %>% pull(population)
  expected_broilers <- 10000 * (211.7 / 365) * 0.83 * 42
  expect_equal(broiler_pop, expected_broilers, tolerance = 1e-2)
})

test_that("calculate_population_poultry respects explicit eggs_per_year = 0", {
  census <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = "breeder_meat_hens", population = 100
  )
  defs <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = c("breeder_meat_hens", "replacement_meat_pullets", "broilers"),
    animal_type = "poultry", animal_subtype = "meat",
    eggs_per_year = c(0, 0, 0), fertility_rate = c(0.83, NA_real_, NA_real_)
  )

  res <- calculate_population_poultry(census, definitions = defs)
  expect_false("broilers" %in% res$animal_tag)
})
