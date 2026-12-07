library(testthat)
library(herdr)
library(readr)
library(dplyr)
library(withr)
library(ggplot2)

test_that("plot_herdr_results generates dynamic plots from calculated pipeline outputs", {
  # 1. Set test directory
  withr::local_dir(test_path("test_data"))
  # Execute pipeline functions to get real data structures
  ge_results <- suppressWarnings(calculate_ge(saveoutput = FALSE))
  dmi_results <- suppressWarnings(calculate_DMI(saveoutput = FALSE))

  # 4. Assertions: Edge cases
  expect_null(plot_herdr_results(data.frame()))
  expect_null(plot_herdr_results(ge_results, group_cols = c("non_existent_group")))

  # 5. Assertions: Universal plot with dynamic dictionary
  p_ge <- plot_herdr_results(ge_results, group_cols = c("animal_tag", "region"), func_name = "calculate_ge")
  expect_s3_class(p_ge, "ggplot")
  expect_match(p_ge$labels$title, "Results for GE MJday")
  expect_true("plot_label" %in% names(p_ge$data))

  p_dmi <- plot_herdr_results(dmi_results, group_cols = c("animal_tag"), func_name = "calculate_DMI")
  expect_s3_class(p_dmi, "ggplot")
  expect_match(p_dmi$labels$title, "Results for DMI kgday")

  # 6. Assertions: Aggregation logic (sum for totals, mean for per-head rates)
  rep_df <- data.frame(
    animal_tag = c("tag_1", "tag_1"),
    region = c("Europe", "Europe"),
    subregion = c("Spain", "Spain"),
    GE_MJday = c(100, 200),
    DE_pct = c(60, 80),
    total_CH4_mm_kgyear = c(100, 200)
  )
  p_agg <- plot_herdr_results(rep_df, group_cols = "animal_tag", func_name = "calculate_ge")
  expect_s3_class(p_agg, "ggplot")
  expect_equal(nrow(p_agg$data), 1)
  expect_equal(p_agg$data$GE_MJday, 150)
  expect_equal(p_agg$data$DE_pct, 70)
  expect_equal(p_agg$data$total_CH4_mm_kgyear, 300)

  # 8. Assertions: Diet composition profile plot
  diet_df <- data.frame(
    animal_tag = c("cow_1", "cow_2"),
    region = c("spain", "spain"),
    DE_pct = c(70, 75),
    CP_pct = c(16, 18),
    NDF_pct = c(35, 32)
  )
  p_diet <- plot_herdr_results(diet_df, group_cols = "animal_tag")
  expect_s3_class(p_diet, "ggplot")
  expect_equal(p_diet$labels$title, "Diet Composition Profiles")

  # 9. Assertions: Land use breakdown plot
  land_df <- data.frame(
    animal_tag = c("pig_1", "pig_1"),
    region = c("spain", "spain"),
    land_type = c("cropland", "grassland_convertible"),
    total_land_use_m2 = c(50000, 20000)
  )
  p_land <- plot_herdr_results(land_df, group_cols = "animal_tag")
  expect_s3_class(p_land, "ggplot")
  expect_match(p_land$labels$title, "Land Use")

  # 10. Assertions: Edible protein production plot and calculate_production registration
  protein_df <- data.frame(
    animal_tag = c("dairy_cow", "broiler_chicken"),
    region = c("spain", "spain"),
    subregion = c("north", "south"),
    milk_protein_kg = c(2500, 0),
    meat_protein_kg = c(300, 800),
    egg_protein_kg = c(0, 0),
    total_protein_kg = c(2800, 800)
  )
  p_protein <- plot_herdr_results(protein_df, group_cols = "animal_tag", func_name = "calculate_production")
  expect_s3_class(p_protein, "ggplot")
  expect_equal(p_protein$labels$title, "Edible Protein Production")
  expect_true("Protein_kg" %in% names(p_protein$data))

  # 11. Assertions: Environmental Impact Assessment plot (stacked emissions + land footprint)
  impact_df <- data.frame(
    animal_tag = c("dairy_cows", "fattening_pigs"),
    region = c("spain", "spain"),
    subregion = c("north", "south"),
    CH4_enteric_Gg = c(2.5, 0.05),
    CH4_manure_Gg = c(0.6, 0.4),
    N2O_direct_Gg = c(0.03, 0.02),
    N2O_vol_Gg = c(0.01, 0.005),
    N2O_lea_Gg = c(0.005, 0.002),
    Land_m2 = c(5000000, 1500000)
  )
  p_impact <- plot_herdr_results(impact_df, group_cols = "animal_tag", func_name = "generate_impact_assessment")
  expect_s3_class(p_impact, "ggplot")
  expect_equal(p_impact$labels$title, "Environmental Impact Assessment")
  expect_true("Land Footprint (ha)" %in% levels(p_impact$data$panel))
  expect_true("GHG Emissions (Gg CO2e)" %in% levels(p_impact$data$panel))
  expect_true("CH4 Enteric" %in% levels(p_impact$data$component))
  expect_true("Land Use" %in% levels(p_impact$data$component))

  p_impact_ar6 <- plot_herdr_results(impact_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", ar = "AR6")
  expect_s3_class(p_impact_ar6, "ggplot")

  # 11b. Assertions: Environmental Impact Assessment with Land Use breakdown
  impact_breakdown_df <- impact_df %>%
    dplyr::mutate(
      Land_cropland_m2                = c(3000000, 1000000),
      Land_grassland_convertible_m2   = c(1500000, 400000),
      Land_grassland_unconvertible_m2 = c(500000, 100000)
    )
  p_impact_breakdown <- plot_herdr_results(impact_breakdown_df, group_cols = "animal_tag", func_name = "generate_impact_assessment")
  expect_s3_class(p_impact_breakdown, "ggplot")
  expect_true("Cropland" %in% levels(p_impact_breakdown$data$component))
  expect_true("Grassland (Conv.)" %in% levels(p_impact_breakdown$data$component))
  expect_true("Grassland (Unconv.)" %in% levels(p_impact_breakdown$data$component))

  # 12. Assertions: Functional unit plots (protein, product, head)
  impact_fu_df <- impact_df %>%
    dplyr::mutate(
      population = c(1000, 5000),
      milk_FPCM_kg = c(8000000, 0),
      meat_carcass_weight_kg = c(200000, 450000),
      egg_fresh_kg = c(0, 0),
      total_protein_kg = c(260000, 80000)
    )

  p_fu_prot <- plot_herdr_results(impact_fu_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "protein")
  expect_s3_class(p_fu_prot, "ggplot")
  expect_true("GHG Intensity (kg CO2e / kg protein)" %in% levels(p_fu_prot$data$panel))
  expect_true("Land Footprint (m2 / kg protein)" %in% levels(p_fu_prot$data$panel))

  p_fu_head <- plot_herdr_results(impact_fu_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "head")
  expect_s3_class(p_fu_head, "ggplot")
  expect_true("GHG per Head (kg CO2e / head)" %in% levels(p_fu_head$data$panel))
  expect_true("Land per Head (m2 / head)" %in% levels(p_fu_head$data$panel))

  p_fu_prod <- plot_herdr_results(impact_fu_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "product")
  expect_s3_class(p_fu_prod, "ggplot")
  expect_true("GHG Intensity (kg CO2e / kg product)" %in% levels(p_fu_prod$data$panel))
  expect_true("Land Footprint (m2 / kg product)" %in% levels(p_fu_prod$data$panel))

  # 13. Assertions: Protein Feed Efficiency (Mottet FCR)
  impact_fcr_df <- impact_fu_df %>%
    dplyr::mutate(
      feed_CP_total_kg        = c(910000, 320000),
      feed_CP_human_edible_kg = c(650000, 80000)
    )
  p_fu_fcr <- plot_herdr_results(impact_fcr_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "fcr")
  expect_s3_class(p_fu_fcr, "ggplot")
  expect_match(p_fu_fcr$labels$title, "Protein Feed Efficiency")
  expect_true("Human-Edible Protein FCR (Crude Protein)" %in% levels(p_fu_fcr$data$metric))

  # 14. Assertions: Standalone Feed Environmental Footprint plot (calculate_feed_emissions)
  feed_res_df <- data.frame(
    animal_tag = c("dairy_cow", "beef_heifer"),
    region = c("Europe", "Europe"),
    subregion = c("Spain", "Spain"),
    population = c(100, 50),
    feed_dmi_kg_year = c(700000, 150000),
    feed_fresh_kg_year = c(1800000, 350000),
    feed_CO2e_total_kg_year = c(450000, 90000),
    feed_CO2e_fossil_kg_year = c(250000, 60000),
    feed_CO2e_luc_kg_year = c(200000, 30000),
    feed_water_m3_year = c(85000, 12000),
    feed_CO2e_per_head_year = c(4500, 1800),
    feed_water_per_head_year = c(850, 240)
  )
  p_feed <- plot_herdr_results(feed_res_df, group_cols = "animal_tag", func_name = "calculate_feed_emissions")
  expect_s3_class(p_feed, "ggplot")
  expect_match(p_feed$labels$title, "Feed Environmental Footprint")
  expect_true("Feed GHG Emissions (t CO2e)" %in% levels(p_feed$data$panel))
  expect_true("Water Deprivation (m³ depriv.)" %in% levels(p_feed$data$panel))
  expect_true("Fossil & Inputs" %in% levels(p_feed$data$component))
  expect_true("LUC Deforestation" %in% levels(p_feed$data$component))

  p_feed_head <- plot_herdr_results(feed_res_df, group_cols = "animal_tag", func_name = "calculate_feed_emissions", functional_unit = "head")
  expect_s3_class(p_feed_head, "ggplot")
  expect_true("Feed GHG per Head (kg CO2e / head)" %in% levels(p_feed_head$data$panel))

  # 15. Assertions: Cradle-to-Farm-Gate Scope 1 + Scope 3 LCA Breakdown
  cradle_df <- impact_breakdown_df %>%
    dplyr::mutate(
      CO2eq_feed_fossil_Gg = c(0.45, 0.12),
      CO2eq_feed_luc_Gg    = c(0.30, 0.05),
      CO2eq_feed_Gg        = c(0.75, 0.17),
      Water_feed_m3        = c(85000, 15000)
    )
  p_cradle <- plot_herdr_results(cradle_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "cradle_breakdown")
  expect_s3_class(p_cradle, "ggplot")
  expect_match(p_cradle$labels$title, "Cradle-to-Farm-Gate")
  expect_true("Cradle-to-Farm GHG (Gg CO2e)" %in% levels(p_cradle$data$panel))
  expect_true("Land Footprint (ha)" %in% levels(p_cradle$data$panel))
  expect_true("Water Deprivation (Mm³ depriv.)" %in% levels(p_cradle$data$panel))
  expect_true("Feed Fossil GHG" %in% levels(p_cradle$data$component))
  expect_true("Feed LUC Deforestation" %in% levels(p_cradle$data$component))

  # 16. Assertions: Dedicated Water Deprivation Footprint
  p_water_tot <- plot_herdr_results(cradle_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "water")
  expect_s3_class(p_water_tot, "ggplot")
  expect_match(p_water_tot$labels$title, "Water Deprivation Footprint")

  cradle_intensities_df <- cradle_df %>%
    dplyr::mutate(
      Water_intensity_protein = c(0.35, 0.18),
      Water_intensity_head    = c(85.0, 3.0)
    )
  p_water_prot <- plot_herdr_results(cradle_intensities_df, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "water_protein")
  expect_s3_class(p_water_prot, "ggplot")
  expect_match(p_water_prot$labels$x, "Water Intensity")

  # 17. Assertions: Direct Table 2 (list(totals, intensities)) plotting
  sim_list <- list(
    totals = cradle_df %>% dplyr::mutate(
      farm_id = "farm_1",
      animal_type = c("cattle", "swine"),
      animal_subtype = c("dairy", "meat"),
      production_role = c("mature", "slaughter"),
      population = c(1000, 5000),
      CO2eq_enteric = CH4_enteric_Gg * 28,
      CO2eq_manure = CH4_manure_Gg * 28,
      CO2eq_N2O_direct = N2O_direct_Gg * 265,
      CO2eq_N2O_indirect = (N2O_vol_Gg + N2O_lea_Gg) * 265,
      Land_other_m2 = c(0, 0)
    ),
    intensities = tibble::tibble(
      farm_id = c("farm_1", "farm_1"),
      region = c("spain", "spain"),
      subregion = c("north", "south"),
      animal_tag = c("dairy_cows", "fattening_pigs"),
      animal_type = c("cattle", "swine"),
      animal_subtype = c("dairy", "meat"),
      production_role = c("mature", "slaughter"),
      population = c(1000, 5000),
      milk_FPCM_kg = c(8000000, 0),
      meat_carcass_weight_kg = c(200000, 450000),
      egg_fresh_kg = c(0, 0),
      wool_kg = c(0, 0),
      total_protein_kg = c(260000, 80000),
      GHG_intensity_milk = c(1.12, NA_real_),
      GHG_cradle_to_farm_milk = c(1.45, NA_real_),
      Land_intensity_milk = c(0.62, NA_real_),
      Water_intensity_milk = c(0.01, NA_real_),
      GHG_intensity_meat = c(4.50, 2.73),
      GHG_cradle_to_farm_meat = c(5.80, 5.21),
      Land_intensity_meat = c(2.50, 3.33),
      Water_intensity_meat = c(0.04, 0.03),
      GHG_intensity_egg = c(NA_real_, NA_real_),
      GHG_cradle_to_farm_egg = c(NA_real_, NA_real_),
      Land_intensity_egg = c(NA_real_, NA_real_),
      Water_intensity_egg = c(NA_real_, NA_real_),
      GHG_intensity_wool = c(NA_real_, NA_real_),
      GHG_cradle_to_farm_wool = c(NA_real_, NA_real_),
      Land_intensity_wool = c(NA_real_, NA_real_),
      Water_intensity_wool = c(NA_real_, NA_real_),
      GHG_intensity_protein = c(34.5, 15.3),
      GHG_cradle_to_farm_protein = c(44.6, 29.3),
      Land_intensity_protein = c(19.2, 18.7),
      Water_intensity_protein = c(0.32, 0.19),
      Protein_FCR_total = c(3.50, 4.00),
      Protein_FCR_human_edible = c(2.50, 1.00)
    )
  )

  p_t2_milk <- plot_herdr_results(sim_list, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "milk", impact_category = "ghg")
  expect_s3_class(p_t2_milk, "ggplot")
  # Only dairy_cows produces milk (fattening_pigs NA is filtered out)
  expect_equal(length(unique(p_t2_milk$data$plot_label)), 1)

  p_t2_prot_ov <- plot_herdr_results(sim_list, group_cols = "animal_tag", func_name = "generate_impact_assessment", functional_unit = "protein", impact_category = "overview")
  expect_s3_class(p_t2_prot_ov, "ggplot")
  expect_true("GHG Intensity (kg CO2e / kg protein)" %in% levels(p_t2_prot_ov$data$panel))
  expect_true("Land Footprint (m2 / kg protein)" %in% levels(p_t2_prot_ov$data$panel))
  expect_true("Water Intensity (m³ depriv. / kg protein)" %in% levels(p_t2_prot_ov$data$panel))

  # 18. Enterprise-level Table 2 views collapse animal_tag into animal_type + animal_subtype
  multi_cohort_int <- tibble::tibble(
    farm_id = rep("farm_1", 4),
    region = rep("spain_2015", 4),
    subregion = c("north", "north", "south", "south"),
    animal_tag = c("mature_dairy_cattle", "feedlot_calves_male", "mature_dairy_cattle", "feedlot_calves_male"),
    animal_type = rep("cattle", 4),
    animal_subtype = rep("dairy", 4),
    production_role = c("mature", "slaughter", "mature", "slaughter"),
    population = c(100, 30, 200, 80),
    milk_FPCM_kg = c(800000, 0, 1600000, 0),
    meat_carcass_weight_kg = c(10000, 6000, 20000, 16000),
    egg_fresh_kg = rep(0, 4),
    wool_kg = rep(0, 4),
    total_protein_kg = c(30000, 1000, 60000, 3000),
    GHG_intensity_milk = c(0.60, NA_real_, 0.50, NA_real_),
    GHG_cradle_to_farm_milk = c(1.00, NA_real_, 0.90, NA_real_),
    GHG_intensity_meat = c(4.50, 3.30, 4.00, 2.90),
    GHG_cradle_to_farm_meat = c(6.50, 5.00, 6.00, 4.50),
    GHG_intensity_egg = rep(NA_real_, 4),
    GHG_cradle_to_farm_egg = rep(NA_real_, 4),
    GHG_intensity_wool = rep(NA_real_, 4),
    GHG_cradle_to_farm_wool = rep(NA_real_, 4),
    GHG_intensity_protein = c(20.0, 20.0, 15.0, 15.0),
    GHG_cradle_to_farm_protein = c(30.0, 30.0, 25.0, 25.0),
    Land_intensity_protein = c(40.0, 40.0, 35.0, 35.0),
    Water_intensity_protein = c(5.0, 5.0, 4.0, 4.0),
    Protein_FCR_total = c(5.0, 5.0, 4.0, 4.0),
    Protein_FCR_human_edible = c(2.0, 2.0, 1.5, 1.5)
  )

  p_fcr_ent <- plot_herdr_results(
    multi_cohort_int,
    group_cols = c("farm_id", "animal_tag", "region"),
    func_name = "generate_impact_assessment",
    functional_unit = "fcr",
    impact_category = "fcr"
  )
  expect_s3_class(p_fcr_ent, "ggplot")
  expect_equal(length(unique(p_fcr_ent$data$plot_label)), 1)
  expect_equal(as.character(unique(p_fcr_ent$data$plot_label)), "farm_1 - cattle - dairy - spain_2015")
  # Exact enterprise protein-weighted FCR across north (31k kg, FCR=5) and south (63k kg, FCR=4)
  exp_fcr <- (5.0 * 31000 + 4.0 * 63000) / (31000 + 63000)
  fcr_tot_val <- p_fcr_ent$data$value[p_fcr_ent$data$metric_raw == "fcr_total"]
  expect_equal(fcr_tot_val, exp_fcr, tolerance = 1e-6)

  p_meat_ent <- plot_herdr_results(
    multi_cohort_int,
    group_cols = c("farm_id", "animal_tag", "region"),
    func_name = "generate_impact_assessment",
    functional_unit = "meat",
    impact_category = "ghg"
  )
  expect_s3_class(p_meat_ent, "ggplot")
  expect_equal(length(unique(p_meat_ent$data$plot_label)), 1)

  # 19. 3-bar Protein FCR plot with EPCR_DIAAS weighted by total_HDP_kg across cohorts
  multi_cohort_diaas <- multi_cohort_int %>%
    dplyr::mutate(
      total_HDP_kg = total_protein_kg * 1.15,
      EPCR_DIAAS = c(1.10, 1.10, 0.80, 0.80),
      PQR = c(1.82, 1.82, 1.88, 1.88)
    )
  p_fcr_diaas <- plot_herdr_results(
    multi_cohort_diaas,
    group_cols = c("farm_id", "animal_tag", "region"),
    func_name = "generate_impact_assessment",
    functional_unit = "fcr",
    impact_category = "fcr"
  )
  expect_s3_class(p_fcr_diaas, "ggplot")
  expect_setequal(unique(p_fcr_diaas$data$metric_raw), c("fcr_total", "fcr_human_edible", "epcr_diaas"))
  exp_epcr <- (1.10 * (31000 * 1.15) + 0.80 * (63000 * 1.15)) / ((31000 + 63000) * 1.15)
  epcr_val <- p_fcr_diaas$data$value[p_fcr_diaas$data$metric_raw == "epcr_diaas"]
  expect_equal(epcr_val, exp_epcr, tolerance = 1e-6)

  # 19b. 4-bar Protein FCR plot with LUR weighted by total_HDP_kg across cohorts
  multi_cohort_lur <- multi_cohort_diaas %>%
    dplyr::mutate(LUR = c(1.30, 1.30, 0.90, 0.90))
  p_fcr_lur <- plot_herdr_results(
    multi_cohort_lur,
    group_cols = c("farm_id", "animal_tag", "region"),
    func_name = "generate_impact_assessment",
    functional_unit = "fcr",
    impact_category = "fcr"
  )
  expect_s3_class(p_fcr_lur, "ggplot")
  expect_setequal(unique(p_fcr_lur$data$metric_raw), c("fcr_total", "fcr_human_edible", "epcr_diaas", "lur"))
  exp_lur <- (1.30 * (31000 * 1.15) + 0.90 * (63000 * 1.15)) / ((31000 + 63000) * 1.15)
  lur_val <- p_fcr_lur$data$value[p_fcr_lur$data$metric_raw == "lur"]
  expect_equal(lur_val, exp_lur, tolerance = 1e-6)

  # 20. Primary-product selection in functional_unit = "product" respects animal_subtype
  #     (layers use eggs, not cull meat; multi-cohort dairy uses milk only, without mixing milk + meat)
  prod_sub_df <- tibble::tibble(
    animal_tag = c("laying_hens", "mature_dairy_cattle", "dairy_calves"),
    animal_subtype = c("layer", "dairy", "dairy"),
    region = c("spain", "spain", "spain"),
    CH4_enteric_Gg = c(0, 1.0, 0.2),
    CH4_manure_Gg = c(0.1, 0.2, 0.05),
    N2O_direct_Gg = c(0.01, 0.02, 0.005),
    N2O_vol_Gg = c(0.005, 0.01, 0.002),
    N2O_lea_Gg = c(0.002, 0.005, 0.001),
    Land_m2 = c(1000000, 4000000, 1000000),
    milk_FPCM_kg = c(0, 5000000, 0),
    meat_carcass_weight_kg = c(50000, 100000, 80000),
    egg_fresh_kg = c(500000, 0, 0)
  )
  p_prod_sub <- plot_herdr_results(
    prod_sub_df,
    group_cols = "animal_subtype",
    func_name = "generate_impact_assessment",
    functional_unit = "product"
  )
  expect_s3_class(p_prod_sub, "ggplot")
  layer_land <- p_prod_sub$data %>%
    dplyr::filter(as.character(plot_label) == "layer", grepl("Land", as.character(panel))) %>%
    dplyr::pull(value)
  # 1,000,000 m2 / 500,000 kg eggs = 2.0 m2/kg (NOT 1,000,000 / 50,000 cull meat = 20.0)
  expect_equal(sum(layer_land), 2.0, tolerance = 1e-6)
  dairy_land <- p_prod_sub$data %>%
    dplyr::filter(as.character(plot_label) == "dairy", grepl("Land", as.character(panel))) %>%
    dplyr::pull(value)
  # Dairy uses milk_FPCM_kg (5,000,000 kg) with biophysical milk allocation (< 1.0 due to beef co-product)
  nel_d <- herdr:::herdr_energy_coef$milk_other * 5000000
  neg_d <- herdr:::herdr_energy_coef$meat_cull * (180000 / 0.54)
  exp_dairy_land <- (nel_d / (nel_d + neg_d)) * (5000000 / 5000000)
  expect_equal(sum(dairy_land), exp_dairy_land, tolerance = 1e-4)

  # 21. Aggregation regex: sum CO2eq_cradle_to_farm_Gg & feed_dmi_kg_year; mean N_excreted_kgheadyear & DMI_kgday
  agg_regex_df <- data.frame(
    animal_tag = c("cow_a", "cow_a"),
    region = c("spain", "spain"),
    CO2eq_cradle_to_farm_Gg = c(2.0, 3.0),
    feed_dmi_kg_year = c(1000, 2000),
    N_excreted_kgheadyear = c(100, 140),
    DMI_kgday = c(18, 22)
  )
  p_agg_reg <- plot_herdr_results(agg_regex_df, group_cols = "animal_tag", func_name = "calculate_DMI")
  expect_equal(p_agg_reg$data$CO2eq_cradle_to_farm_Gg, 5.0)
  expect_equal(p_agg_reg$data$feed_dmi_kg_year, 3000)
  expect_equal(p_agg_reg$data$N_excreted_kgheadyear, 120)
  expect_equal(p_agg_reg$data$DMI_kgday, 20)
})

test_that("plot_herdr_results returns NULL when no cohort produces the requested product or FCR", {
  no_milk_int <- tibble::tibble(
    farm_id = "f1", region = "spain", subregion = NA_character_,
    animal_tag = "fattening_pigs", animal_type = "swine", animal_subtype = "meat",
    production_role = "slaughter", population = 100,
    milk_FPCM_kg = 0, meat_carcass_weight_kg = 9000, egg_fresh_kg = 0, wool_kg = 0,
    total_protein_kg = 0,
    GHG_intensity_milk = NA_real_, GHG_cradle_to_farm_milk = NA_real_,
    Land_intensity_milk = NA_real_, Water_intensity_milk = NA_real_,
    GHG_intensity_meat = 3.0, GHG_cradle_to_farm_meat = 4.5,
    GHG_intensity_egg = NA_real_, GHG_cradle_to_farm_egg = NA_real_,
    GHG_intensity_wool = NA_real_, GHG_cradle_to_farm_wool = NA_real_,
    GHG_intensity_protein = NA_real_, GHG_cradle_to_farm_protein = NA_real_,
    Protein_FCR_total = NA_real_, Protein_FCR_human_edible = NA_real_
  )

  expect_null(plot_herdr_results(no_milk_int, func_name = "generate_impact_assessment", impact_category = "ghg", functional_unit = "milk"))
  expect_null(plot_herdr_results(no_milk_int, func_name = "generate_impact_assessment", impact_category = "fcr", functional_unit = "fcr"))
})

