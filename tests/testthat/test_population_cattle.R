library(testthat)
library(herdr)
library(readr)
library(dplyr)

path_census <- test_path("test_data", "user_data/livestock_census.csv")
path_defs   <- test_path("test_data", "user_data/ruminant_definitions.csv")

test_that("population math follows biological sex-ratio and replacement rules", {

  mock_census <- read_csv(path_census, show_col_types = FALSE) %>%
    filter(animal_tag == "mature_dairy_cattle") %>%
    mutate(population = 1000)

  mock_defs <- read_csv(path_defs, show_col_types = FALSE) %>%
    filter(animal_tag == "mature_dairy_cattle") %>%
    mutate(
      pregnancy_rate = 1.0,
      replacement_rate = 0.1
    )

  res <- calculate_population_cattle(mock_census, mock_defs)

  males <- res %>% filter(animal_tag == "feedlot_calves_male") %>% pull(population)
  expect_equal(males, 500)

  repl_females <- res %>% filter(animal_tag == "dairy_calves_female_replacement") %>% pull(population)
  expect_equal(repl_females, 100)
})

test_that("region and subregion are preserved from parents for all offspring including feedlot", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_dairy_cattle", "spain", "Gipuzkoa", 100
  )

  mock_rates <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "mature_dairy_cattle", "pregnancy_rate", "0.9",
    "mature_dairy_cattle", "replacement_rate", "0.2"
  )

  res <- calculate_population_cattle(mock_census, mock_rates)

  feedlot_males <- res %>% filter(animal_tag == "feedlot_calves_male")
  expect_equal(feedlot_males$farm_id[1], "farm_1")
  expect_equal(feedlot_males$region[1], "spain")
  expect_equal(feedlot_males$subregion[1], "Gipuzkoa")

  feedlot_females <- res %>% filter(animal_tag == "feedlot_calves_female")
  expect_equal(feedlot_females$farm_id[1], "farm_1")
  expect_equal(feedlot_females$subregion[1], "Gipuzkoa")

  repl_females <- res %>% filter(animal_tag == "dairy_calves_female_replacement")
  expect_equal(repl_females$farm_id[1], "farm_1")
  expect_equal(repl_females$subregion[1], "Gipuzkoa")
})

test_that("demographic warning is triggered and negative populations are prevented when replacement > births", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_dairy_cattle", "spain", NA_character_, 100
  )

  # Calving rate = 0.50 (female calves = 25), replacement rate = 0.40 (demand = 40)
  mock_rates <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "mature_dairy_cattle", "pregnancy_rate", "0.5",
    "mature_dairy_cattle", "replacement_rate", "0.4"
  )

  expect_warning(
    res <- calculate_population_cattle(mock_census, mock_rates),
    "Demographic Warning"
  )

  # Female feedlot must be clamped to 0 rather than negative
  female_feedlot <- res %>% filter(animal_tag == "feedlot_calves_female") %>% pull(population)
  if (length(female_feedlot) > 0) {
    expect_true(female_feedlot >= 0)
  }
})

test_that("feedlot and slaughter calves are scaled to AAP according to productive_period_days", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_dairy_cattle", "spain", NA_character_, 1000
  )

  mock_rates <- tibble::tribble(
    ~animal_tag, ~parameter, ~value,
    "mature_dairy_cattle", "pregnancy_rate", "1.0",
    "mature_dairy_cattle", "replacement_rate", "0.1"
  )

  # Calves fattened for 210 days instead of 365
  mock_weights <- tibble::tribble(
    ~animal_tag, ~productive_period_days,
    "feedlot_calves_male", 210,
    "feedlot_calves_female", 180
  )

  res <- calculate_population_cattle(mock_census, mock_rates, weights = mock_weights)

  males <- res %>% filter(animal_tag == "feedlot_calves_male") %>% pull(population)
  # 500 born * (210 / 365)
  expect_equal(males, 500 * (210 / 365), tolerance = 1e-4)

  females <- res %>% filter(animal_tag == "feedlot_calves_female") %>% pull(population)
  # (500 born - 100 repl = 400 slaughter) * (180 / 365)
  expect_equal(females, 400 * (180 / 365), tolerance = 1e-4)

  # Replacement calves remain full annual cohort (100 head)
  repl_females <- res %>% filter(animal_tag == "dairy_calves_female_replacement") %>% pull(population)
  expect_equal(repl_females, 100)
})

test_that("demographic parameters vary dynamically across strata and years without val[1] lock", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_dairy_cattle", "spain_1990", "north", 1000,
    "farm_1", "mature_dairy_cattle", "spain_2015", "north", 1000
  )

  mock_defs <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~pregnancy_rate, ~replacement_rate,
    "farm_1", "mature_dairy_cattle", "spain_1990", "north", 1.0, 0.19,
    "farm_1", "mature_dairy_cattle", "spain_2015", "north", 1.0, 0.27
  )

  res <- calculate_population_cattle(mock_census, mock_defs)

  repl_1990 <- res %>%
    filter(animal_tag == "dairy_calves_female_replacement", region == "spain_1990") %>%
    pull(population)
  expect_equal(repl_1990, 190)

  repl_2015 <- res %>%
    filter(animal_tag == "dairy_calves_female_replacement", region == "spain_2015") %>%
    pull(population)
  expect_equal(repl_2015, 270)
})

test_that("beef cattle models sequential growing (beef_calves) and fattening (beef_fattening) phases using explicit weights", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_beef_cattle", "spain", "dehesa", 100,
    "farm_1", "mature_beef_bull",   "spain", "dehesa", 4
  )

  mock_defs <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~pregnancy_rate, ~replacement_rate,
    "farm_1", "mature_beef_cattle", "spain", "dehesa", 0.79, 0.15,
    "farm_1", "mature_beef_bull",   "spain", "dehesa", 0,    0.125
  )

  mock_weights <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~productive_period_days,
    "farm_1", "beef_calves_male",      "spain", "dehesa", 183,
    "farm_1", "beef_calves_female",    "spain", "dehesa", 183,
    "farm_1", "beef_fattening_male",   "spain", "dehesa", 182,
    "farm_1", "beef_fattening_female", "spain", "dehesa", 152
  )

  res <- calculate_population_cattle(mock_census, mock_defs, weights = mock_weights)

  # Births per sex = (100 * 0.79) / 2 = 39.5
  # Male repl = 4 * 0.125 = 0.5 -> surplus = 39.0
  # Female repl = 100 * 0.15 = 15.0 -> surplus = 24.5
  expect_equal(res$population[res$animal_tag == "beef_calves_male_replacement"], 0.5, tolerance = 1e-6)
  expect_equal(res$population[res$animal_tag == "beef_yearlings_male_replacement"], 0.5, tolerance = 1e-6)
  expect_equal(res$population[res$animal_tag == "beef_calves_female_replacement"], 15, tolerance = 1e-6)
  expect_equal(res$population[res$animal_tag == "beef_yearlings_female_replacement"], 15, tolerance = 1e-6)

  expect_equal(res$population[res$animal_tag == "beef_calves_male"], 39 * (183 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "beef_calves_female"], 24.5 * (183 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "beef_fattening_male"], 39 * (182 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "beef_fattening_female"], 24.5 * (152 / 365), tolerance = 1e-4)
})

test_that("beef cattle errors when productive_period_days is missing for growing or fattening cohorts", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_beef_cattle", "spain", "dehesa", 100,
    "farm_1", "mature_beef_bull",   "spain", "dehesa", 4
  )

  mock_defs <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~pregnancy_rate, ~replacement_rate,
    "farm_1", "mature_beef_cattle", "spain", "dehesa", 0.79, 0.15,
    "farm_1", "mature_beef_bull",   "spain", "dehesa", 0,    0.125
  )

  incomplete_weights <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~productive_period_days,
    "farm_1", "beef_calves_male",   "spain", "dehesa", 183,
    "farm_1", "beef_calves_female", "spain", "dehesa", 183
  )

  expect_error(
    calculate_population_cattle(mock_census, mock_defs, weights = incomplete_weights),
    "Missing 'productive_period_days'.*beef_fattening_male.*beef_fattening_female"
  )
})

test_that("cattle replacement cohorts scale to IPCC AAP via productive_period_days without distorting slaughter surplus", {
  mock_census <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~population,
    "farm_1", "mature_beef_cattle",  "spain", "dehesa", 100,
    "farm_1", "mature_beef_bull",    "spain", "dehesa", 4,
    "farm_1", "mature_dairy_cattle", "spain", "north",  200
  )

  mock_defs <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~pregnancy_rate, ~replacement_rate,
    "farm_1", "mature_beef_cattle",  "spain", "dehesa", 0.79, 0.15,
    "farm_1", "mature_beef_bull",    "spain", "dehesa", 0,    0.125,
    "farm_1", "mature_dairy_cattle", "spain", "north",  0.90, 0.25
  )

  # Beef female yearlings 639 d (calving at 33 mo), dairy female yearlings 150 d (short rearing),
  # dairy calves 365 d; surplus slaughter phases must still subtract annual replacement flows (15 & 50)
  mock_weights <- tibble::tribble(
    ~farm_id, ~animal_tag, ~region, ~subregion, ~productive_period_days,
    "farm_1", "beef_calves_male",                   "spain", "dehesa", 183,
    "farm_1", "beef_calves_female",                 "spain", "dehesa", 183,
    "farm_1", "beef_fattening_male",                "spain", "dehesa", 183,
    "farm_1", "beef_fattening_female",              "spain", "dehesa", 163,
    "farm_1", "beef_calves_female_replacement",     "spain", "dehesa", 365,
    "farm_1", "beef_yearlings_female_replacement",  "spain", "dehesa", 639,
    "farm_1", "beef_yearlings_male_replacement",    "spain", "dehesa", 150,
    "farm_1", "dairy_calves_female_replacement",    "spain", "north",  365,
    "farm_1", "dairy_yearlings_female_replacement", "spain", "north",  456,
    "farm_1", "feedlot_calves_male",                "spain", "north",  365,
    "farm_1", "feedlot_calves_female",              "spain", "north",  365
  )

  res <- calculate_population_cattle(mock_census, mock_defs, weights = mock_weights)

  # Beef replacement AAP
  expect_equal(res$population[res$animal_tag == "beef_calves_female_replacement"], 15, tolerance = 1e-6)
  expect_equal(res$population[res$animal_tag == "beef_yearlings_female_replacement"], 15 * (639 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "beef_yearlings_male_replacement"], 0.5 * (150 / 365), tolerance = 1e-4)
  # Beef surplus must still subtract annual flow (15 female, 0.5 male), NOT scaled AAP
  expect_equal(res$population[res$animal_tag == "beef_fattening_female"], (39.5 - 15) * (163 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "beef_fattening_male"], (39.5 - 0.5) * (183 / 365), tolerance = 1e-4)

  # Dairy replacement AAP (annual repl = 200 * 0.25 = 50; births/sex = 200 * 0.90 / 2 = 90)
  expect_equal(res$population[res$animal_tag == "dairy_calves_female_replacement"], 50, tolerance = 1e-6)
  expect_equal(res$population[res$animal_tag == "dairy_yearlings_female_replacement"], 50 * (456 / 365), tolerance = 1e-4)
  expect_equal(res$population[res$animal_tag == "feedlot_calves_female"], 90 - 50, tolerance = 1e-6)
})

test_that("calculate_population preserves per-farm subtype on shared custom tags and rejects manual duplicates", {
  td <- withr::local_tempdir()
  readr::write_csv(tibble::tibble(
    farm_id = c("f1", "f2"), animal_tag = c("calves", "calves"),
    region = c("spain", "spain"), subregion = c(NA_character_, NA_character_),
    population = c(100, 200)
  ), file.path(td, "livestock_census.csv"))
  readr::write_csv(tibble::tibble(
    farm_id = c("f1", "f2"), animal_tag = c("calves", "calves"),
    region = c("spain", "spain"), subregion = c(NA_character_, NA_character_),
    animal_type = c("cattle", "cattle"), animal_subtype = c("dairy", "meat")
  ), file.path(td, "ruminant_definitions.csv"))

  res <- calculate_population(automatic_cycle = FALSE, saveoutput = FALSE, data_dir = td)
  expect_equal(res$animal_subtype[res$farm_id == "f1"], "dairy")
  expect_equal(res$animal_subtype[res$farm_id == "f2"], "meat")

  # Duplicate cohort key in manual mode must error
  readr::write_csv(tibble::tibble(
    farm_id = c("f1", "f1"), animal_tag = c("calves", "calves"),
    region = c("spain", "spain"), subregion = c(NA_character_, NA_character_),
    population = c(100, 50)
  ), file.path(td, "livestock_census.csv"))
  expect_error(
    calculate_population(automatic_cycle = FALSE, saveoutput = FALSE, data_dir = td),
    "Duplicate cohort keys"
  )
})

test_that("calculate_population_cattle preserves independent non-breeding farms and warns on ignored custom tags", {
  census <- tibble::tribble(
    ~farm_id,    ~animal_tag,           ~region, ~subregion,    ~population,
    "f_breed",   "mature_dairy_cattle", "spain", NA_character_, 100,
    "f_breed",   "dry_phase",           "spain", NA_character_, 20,
    "f_feedlot", "feedlot_calves_male", "spain", NA_character_, 500
  )
  defs <- tibble::tibble(
    farm_id = "f_breed", animal_tag = "mature_dairy_cattle",
    region = "spain", subregion = NA_character_,
    pregnancy_rate = 0.86, replacement_rate = 0.27
  )

  expect_warning(
    res <- calculate_population_cattle(census, defs),
    "dry_phase"
  )
  expect_equal(res$population[res$farm_id == "f_feedlot" & res$animal_tag == "feedlot_calves_male"], 500)
  expect_false("dry_phase" %in% res$animal_tag)
})


