library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)
library(arrow)

# ==============================================================================
# TEST 1: WITHOUT NAs (Does not trigger the FAO engine)
# ==============================================================================
test_that("calculate_land_use computes m2 safely without triggering FAO engine", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  dummy_crops <- data.frame(Area = "Spain", Item = "Maize", Element = "Yield", Y2022 = 10)
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(Area = "Spain", Item = "Alfalfa", Yield = 5)
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_diet)) {
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE)

    if (!"country_of_origin" %in% names(df)) {
      df <- df %>% mutate(country_of_origin = "Spain")
    } else {
      df <- df %>% mutate(country_of_origin = ifelse(is.na(country_of_origin), "Spain", country_of_origin))
    }

    df <- df %>% mutate(custom_yield_kg_ha = "5000")

    write_csv(df, path_diet)
  }

  results <- suppressWarnings(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))
  expect_s3_class(results, "data.frame")
})

# ==============================================================================
# TEST 2: WITH NAs (Forces the FAO engine using a dynamic Parquet Mock)
# ==============================================================================
test_that("calculate_land_use handles NA origins via FAO engine safely (Parquet Mock)", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_diet)) {
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE)
    df$country_of_origin[1] <- NA

    df <- df %>% mutate(custom_yield_kg_ha = "5000")
    df$custom_yield_kg_ha[1] <- NA

    write_csv(df, path_diet)
  }

  map_path <- "user_data/mapping.csv"
  real_item <- "Maize (corn)"
  if (file.exists(map_path)) {
    map_df <- read_csv(map_path, col_types = cols(.default = "c"), show_col_types = FALSE)
    match_item <- map_df$yield_name[map_df$ingredient == df$ingredient[1]]
    if (length(match_item) > 0 && !is.na(match_item[1])) real_item <- match_item[1]
  }

  dummy_crops <- data.frame(
    Area = c("Spain", "Spain"),
    Item = c(real_item, real_item),
    Element = c("Yield", "Production"),
    Y2022 = c(10, 1000)
  )
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(Area = "Spain", Item = "Alfalfa", Yield = 5)
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  dummy_trade <- data.frame(
    `Reporter Countries` = "Spain",
    `Partner Countries` = "France",
    Item = real_item,
    Element = c("Import quantity", "Export quantity"),
    Y2022 = c(500, 100),
    check.names = FALSE
  )
  arrow::write_parquet(dummy_trade, "user_data/fao_trade_matrix.parquet")

  results <- suppressWarnings(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))

  expect_s3_class(results, "data.frame")
  expect_true("land_use_per_animal_m2" %in% colnames(results))
})

# ==============================================================================
# TEST 3: WARNING DISCLAIMER (Using missing country yields without halting)
# ==============================================================================
test_that("calculate_land_use emits warning disclaimer for missing yields without halting", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  dummy_crops <- data.frame(Area = "Spain", Item = "Maize", Element = "Yield", Y2022 = 10)
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(Area = "Spain", Item = "Alfalfa", Yield = 5)
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_diet)) {
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      mutate(country_of_origin = "Mars")

    if (!"custom_yield_kg_ha" %in% names(df)) {
      df <- df %>% mutate(custom_yield_kg_ha = NA_character_)
    }

    write_csv(df, path_diet)
  }

  warns <- testthat::capture_warnings(
    res <- suppressMessages(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))
  )
  expect_true(any(grepl("Land use disclaimer", warns)))
  expect_s3_class(res, "data.frame")
})

test_that("calculate_land_use uses Spanish forage yield as proxy fallback for other countries with warning", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  dummy_crops <- data.frame(
    Area = rep(c("France", "Spain"), each = 4),
    Item = rep(c("Maize (corn)", "Wheat", "Soya beans", "Rape or colza seed"), 2),
    Element = "Yield",
    Y2022 = 10
  )
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(
    Area = c("Spain", "Spain", "Spain"),
    Item = c("Maize for forage and silage", "Winter cereals, for forage", "Other grasses, for forage"),
    Yield = c(9000, 3000, 4500)
  )
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_diet)) {
    df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      mutate(country_of_origin = "France", custom_yield_kg_ha = NA_character_)
    write_csv(df, path_diet)
  }

  warns <- testthat::capture_warnings(
    suppressMessages(calculate_land_use(farm_country = "France", year = 2022, saveoutput = FALSE))
  )
  expect_true(any(grepl("Forage yields disclaimer", warns)))
})

test_that("calculate_land_use works with normalized diets without region/subregion", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  dummy_crops <- data.frame(Area = "Spain", Item = "Maize", Element = "Yield", Y2022 = 10)
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(Area = "Spain", Item = "Alfalfa", Yield = 5)
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  # Strip geographic columns from diet tables
  path_prof <- "user_data/diet_profiles.csv"
  path_diet <- "user_data/diet_ingredients.csv"
  if (file.exists(path_prof) && file.exists(path_diet)) {
    read_csv(path_prof, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      dplyr::select(-dplyr::any_of(c("region", "subregion"))) %>%
      write_csv(path_prof)

    read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
      dplyr::select(-dplyr::any_of(c("region", "subregion"))) %>%
      mutate(custom_yield_kg_ha = "5000", country_of_origin = "Spain") %>%
      write_csv(path_diet)
  }

  results <- suppressWarnings(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))
  expect_s3_class(results, "data.frame")
  expect_true("land_use_per_animal_m2" %in% names(results))
  expect_true(nrow(results) > 0)
})



test_that("calculate_land_use scales co-product land use by economic_allocation / (kg_coproduct_per_1ton_maincrop / 1000)", {
  temp_test_dir <- tempfile()
  dir.create(temp_test_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_test_dir, recursive = TRUE)
  withr::local_dir(temp_test_dir)

  dir.create("user_data", showWarnings = FALSE)

  dummy_crops <- data.frame(Area = "Spain", Item = "Wheat", Element = "Yield", Y2022 = 5000)
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- data.frame(Area = "Spain", Item = "Alfalfa", Yield = 5000)
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  path_diet <- "user_data/diet_ingredients.csv"
  df <- read_csv(path_diet, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
    mutate(country_of_origin = "Spain", custom_yield_kg_ha = "5000")
  write_csv(df, path_diet)

  map_path <- "user_data/mapping.csv"
  map_df <- read_csv(map_path, show_col_types = FALSE)
  map_df$kg_coproduct_per_1ton_maincrop <- 1000
  write_csv(map_df, map_path)

  res_1000 <- suppressWarnings(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))

  target_ing <- res_1000$ingredient[res_1000$land_use_per_animal_m2 > 0][1]
  map_df$kg_coproduct_per_1ton_maincrop[map_df$ingredient == target_ing] <- 500
  write_csv(map_df, map_path)

  res_500 <- suppressWarnings(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))

  val_1000 <- sum(res_1000$land_use_per_animal_m2[res_1000$ingredient == target_ing])
  val_500  <- sum(res_500$land_use_per_animal_m2[res_500$ingredient == target_ing])
  expect_equal(val_500, val_1000 * 2, tolerance = 1e-6)
})

test_that("calculate_land_use handles net-exporter stock drawdowns, Yield=NA fallback, case-insensitive origins, and skips unnecessary trade tracing", {
  temp_dir <- tempfile()
  dir.create(temp_dir)
  file.copy(from = test_path("test_data/user_data"), to = temp_dir, recursive = TRUE)
  withr::local_dir(temp_dir)

  # 1. Net exporter (Ukraine Maize: AC < 0, Prod > Imp) must resolve to Ukraine, NOT bounce to France;
  #    Re-export hub (Netherlands Soy: Prod = 0, AC < 0) must keep tracing to Brazil;
  #    Resolved country with Production > 0 but Yield = NA (Spain Rapeseed) must fall back to Global Mix.
  dummy_crops <- tibble::tibble(
    Area = c(
      "Spain", "Spain", "Ukraine", "Ukraine", "France", "France",
      "Netherlands", "Brazil", "Brazil",
      "Spain", "Canada", "Canada"
    ),
    Item = c(
      "Maize (corn)", "Maize (corn)", "Maize (corn)", "Maize (corn)", "Maize (corn)", "Maize (corn)",
      "Soya beans", "Soya beans", "Soya beans",
      "Rape or colza seed", "Rape or colza seed", "Rape or colza seed"
    ),
    Element = c(
      "Production", "Yield", "Production", "Yield", "Production", "Yield",
      "Production", "Production", "Yield",
      "Production", "Production", "Yield"
    ),
    Y2022 = c(
      1000, 10000, 26000000, 6000, 12000000, 9200,
      0, 120000000, 3000,
      50000, 18000000, 2200
    )
  )
  arrow::write_parquet(dummy_crops, "user_data/fao_crops.parquet")

  dummy_forages <- tibble::tibble(
    Area = "Spain",
    Item = c("Maize for forage and silage", "Winter cereals, for forage", "Other grasses, for forage"),
    Yield = c(9000, 3000, 4500)
  )
  arrow::write_parquet(dummy_forages, "user_data/forages.parquet")

  dummy_trade <- tibble::tibble(
    `Reporter Countries` = c("Spain", "Ukraine", "Ukraine", "Spain", "Netherlands", "Netherlands"),
    `Partner Countries`  = c("Ukraine", "France", "World_partner", "Netherlands", "Brazil", "World_partner"),
    Item                 = c("Maize (corn)", "Maize (corn)", "Maize (corn)", "Soya beans", "Soya beans", "Soya beans"),
    Element              = c("Import quantity", "Import quantity", "Export quantity", "Import quantity", "Import quantity", "Export quantity"),
    Y2022                = c(4000000, 10000, 29000000, 3000000, 1000000, 1100000)
  )
  arrow::write_parquet(dummy_trade, "user_data/fao_trade_matrix.parquet")

  di <- read_csv("user_data/diet_ingredients.csv", show_col_types = FALSE) %>%
    mutate(
      country_of_origin = ifelse(ingredient %in% c("corn", "soybean_meal_44_cp", "rapeseed_meal_00_33_cp"), NA_character_, "spain"),
      custom_yield_kg_ha = NA_real_
    )
  write_csv(di, "user_data/diet_ingredients.csv")

  res <- suppressWarnings(suppressMessages(
    calculate_land_use(farm_country = "spain", year = 2022, saveoutput = FALSE)
  ))
  act <- res %>% filter(animal_tag == "mature_dairy_cattle")
  expect_equal(act$country_of_origin[act$ingredient == "corn"], "Ukraine")
  expect_equal(act$country_of_origin[act$ingredient == "soybean_meal_44_cp"], "Brazil")
  expect_equal(act$country_of_origin[act$ingredient == "rapeseed_meal_00_33_cp"], "Global Mix (Top 3 Producers)")
  expect_gt(act$land_use_per_animal_m2[act$ingredient == "rapeseed_meal_00_33_cp"], 0)
  # Case-insensitive "spain" normalized to canonical "Spain"
  expect_equal(act$country_of_origin[act$ingredient == "corn_silage_25_30"], "Spain")

  # 2. When only land_type == "none" or 0%-share rows have NA origin, trade tracing must NOT trigger
  fc <- read_csv("user_data/feed_characteristics.csv", show_col_types = FALSE)
  di_no_trace <- read_csv("user_data/diet_ingredients.csv", show_col_types = FALSE) %>%
    left_join(fc %>% select(ingredient, land_type), by = "ingredient") %>%
    mutate(country_of_origin = ifelse(land_type == "none" | ingredient_share == 0, NA_character_, "spain")) %>%
    select(-land_type)
  write_csv(di_no_trace, "user_data/diet_ingredients.csv")

  msgs <- character()
  res_no_trace <- suppressWarnings(withCallingHandlers(
    calculate_land_use(farm_country = "spain", year = 2022, saveoutput = FALSE),
    message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
  ))
  expect_false(any(grepl("Tracing real origin", msgs)))
  expect_gt(res_no_trace$land_use_per_animal_m2[res_no_trace$animal_tag == "mature_dairy_cattle" & res_no_trace$ingredient == "corn"], 0)
})

test_that("calculate_land_use rejects zero or negative custom_yield_kg_ha", {
  tmp <- withr::local_tempdir()
  file.copy(test_path("test_data/user_data"), tmp, recursive = TRUE)
  withr::local_dir(tmp)

  p <- "user_data/diet_ingredients.csv"
  di <- read_csv(p, col_types = cols(.default = "c"), show_col_types = FALSE)

  write_csv(mutate(di, custom_yield_kg_ha = "0"), p)
  expect_error(
    suppressWarnings(suppressMessages(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))),
    "custom_yield_kg_ha.*> 0"
  )

  write_csv(mutate(di, custom_yield_kg_ha = "-500"), p)
  expect_error(
    suppressWarnings(suppressMessages(calculate_land_use(farm_country = "Spain", year = 2022, saveoutput = FALSE))),
    "custom_yield_kg_ha.*> 0"
  )
})
