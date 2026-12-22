context("test load functions basics")

path_to_fieldmapdb <-
  system.file("example/database/mdb_bosres.sqlite", package = "forrescalc")

test_that("output columns load_data_deadwood()", {
  expect_no_warning(
    data_deadwood <- load_data_deadwood(path_to_fieldmapdb)
  )
  expect_no_message(
    data_deadwood_extra <-
      load_data_deadwood(path_to_fieldmapdb, extra_variables = TRUE)
  )
  expect_equal(
    colnames(data_deadwood),
    c(
      "forest_reserve", "plot_id", "plottype",
      "period", "year", "date_dendro",
      "totalplotarea_ha", "plotarea_ha",
      "lying_deadw_id",
      "species", "decaystage", "intact_fragm",
      "calc_volume_m3", "calc_length_m", "total_length_m",
      "min_diam_mm", "max_diam_mm", "dbh_class_5cm",
      "r_A1", "r_A2", "r_A3", "r_A4",
      "diam_min_a4_log", "diam_min_core_area_log",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
  expect_equal(
    colnames(data_deadwood_extra),
    c(
      "forest_reserve", "plot_id", "plottype",
      "period", "year", "date_dendro",
      "totalplotarea_ha", "plotarea_ha",
      "lying_deadw_id",
      "species", "decaystage", "intact_fragm",
      "calc_volume_m3", "calc_length_m", "total_length_m",
      "min_diam_mm", "max_diam_mm", "dbh_class_5cm",
      "remark", "common_remark",
      "r_A1", "r_A2", "r_A3", "r_A4",
      "diam_min_a4_log", "diam_min_core_area_log",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_data_dendrometry()", {
  expect_no_warning(
    data_dendro <- load_data_dendrometry(path_to_fieldmapdb)
  )
  expect_no_message(
    data_dendro_extra <-
      load_data_dendrometry(path_to_fieldmapdb, extra_variables = TRUE)
  )
  expect_equal(
    colnames(data_dendro),
    c(
      "forest_reserve", "plot_id", "plottype",
      "period", "year", "date_dendro",
      "totalplotarea_ha",
      "tree_measure_id", "old_id", "species",
      "dbh_mm", "height_m", "calc_height_fm",
      "alive_dead", "intact_snag", "ind_sht_cop", "decaystage",
      "crown_volume_reduction", "branch_length_reduction",
      "r_A1", "r_A2", "r_A3", "r_A4",
      "dbh_min_a3_alive", "dbh_min_a3_dead", "dbh_min_a4_alive",
      "dbh_min_a4_dead",
      "dbh_min_core_area", "dbh_min_core_area_dead",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
  expect_equal(
    colnames(data_dendro_extra),
    c(
      "forest_reserve", "plot_id", "plottype",
      "period", "year", "date_dendro",
      "totalplotarea_ha",
      "tree_measure_id", "old_id", "species",
      "dbh_mm", "height_m", "calc_height_fm",
      "alive_dead", "intact_snag", "ind_sht_cop", "decaystage",
      "crown_volume_reduction", "branch_length_reduction",
      "x_local", "y_local", "coppice_id",
      "iufro_hght", "iufro_vital", "iufro_socia",
      "remark", "common_remark",
      "r_A1", "r_A2", "r_A3", "r_A4",
      "dbh_min_a3_alive", "dbh_min_a3_dead", "dbh_min_a4_alive",
      "dbh_min_a4_dead",
      "dbh_min_core_area", "dbh_min_core_area_dead",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_data_herblayer()", {
  expect_no_warning(
    data_herblayer <- load_data_herblayer(path_to_fieldmapdb)
  )
  expect_no_message(load_data_herblayer(path_to_fieldmapdb))
  expect_equal(
    colnames(data_herblayer),
    c(
      "forest_reserve", "plot_id", "plottype", "subplot_id",
      "period", "year", "date_vegetation",
      "totalplotarea_ha", "plotarea_ha",
      "species", "coverage_id",
      "browse_index_id", "coverage_class_average_perc",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_data_regeneration()", {
  expect_no_warning(
    data_regeneration <- load_data_regeneration(path_to_fieldmapdb)
  )
  expect_no_message(load_data_regeneration(path_to_fieldmapdb))
  expect_equal(
    colnames(data_regeneration),
    c(
      "forest_reserve", "plot_id", "plottype", "subplot_id",
      "period", "year", "date_regeneration",
      "totalplotarea_ha", "plotarea_ha",
      "height_class", "species", "number_class",
      "nr_of_regeneration", "approx_nr_regeneration",
      "min_number_of_regeneration", "max_number_of_regeneration",
      "rubbing_damage_number", "rubbing_damage_perc",
      "subcircle", "subcirclearea_ha",
      "r_A1", "r_A2",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_data_shoots()", {
  expect_no_warning(
    data_shoots <- load_data_shoots(path_to_fieldmapdb)
  )
  expect_no_message(
    data_shoots_extra <-
      load_data_shoots(path_to_fieldmapdb, extra_variables = TRUE)
  )
  expect_equal(
    colnames(data_shoots),
    c(
      "plot_id", "period", "tree_measure_id", "shoot_measure_id",
      "dbh_mm", "height_m", "alive_dead_shoots", "intact_snag", "decaystage"
    )
  )
  expect_equal(
    colnames(data_shoots_extra),
    c(
      "plot_id", "period", "tree_measure_id", "shoot_measure_id",
      "dbh_mm", "height_m", "alive_dead_shoots", "intact_snag", "decaystage",
      "iufro_hght_shoots", "iufro_vital_shoots", "iufro_socia_shoots",
      "remark_shoots", "common_remark_shoots"
    )
  )
})

test_that("output columns load_data_vegetation()", {
  expect_no_warning(
    data_vegetation <- load_data_vegetation(path_to_fieldmapdb)
  )
  expect_no_message(load_data_vegetation(path_to_fieldmapdb))
  expect_equal(
    colnames(data_vegetation),
    c(
      "forest_reserve", "plot_id", "plottype", "subplot_id",
      "period", "year", "date_vegetation",
      "totalplotarea_ha", "plotarea_ha",
      "total_moss_cover_id", "total_herb_cover_id", "total_shrub_cover_id",
      "total_tree_cover_id", "total_waterlayer_cover_id",
      "total_soildisturbance_game_id",
      "moss_cover_interval", "moss_cover_min", "moss_cover_max",
      "herb_cover_interval", "herb_cover_min", "herb_cover_max",
      "shrub_cover_interval", "shrub_cover_min", "shrub_cover_max",
      "tree_cover_interval", "tree_cover_min", "tree_cover_max",
      "waterlayer_cover_interval",
      "waterlayer_cover_min", "waterlayer_cover_max",
      "soildisturbance_game_cover_interval",
      "soildisturbance_game_cover_min", "soildisturbance_game_cover_max",
      "moss_cover_mid", "herb_cover_mid", "shrub_cover_mid", "tree_cover_mid",
      "waterlayer_cover_mid", "soildisturbance_game_cover_mid",
      "length_core_area_m", "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_plotinfo()", {
  expect_no_warning(
    plotinfo <- load_plotinfo(path_to_fieldmapdb)
  )
  expect_no_message(load_plotinfo(path_to_fieldmapdb))
  expect_equal(
    colnames(plotinfo),
    c(
      "forest_reserve", "plot_id", "plottype",
      "period", "survey_number", "year_dendro", "date_dendro",
      "survey_trees", "survey_deadw", "survey_lis",
      "survey_veg", "survey_reg",
      "game_impact_veg", "game_impact_reg", "data_processed",
      "r_A1", "r_A2", "r_A3", "r_A4", "dbh_min_a3_alive", "dbh_min_a3_dead",
      "dbh_min_a4_alive", "dbh_min_a4_dead", "dbh_min_core_area",
      "dbh_min_core_area_dead", "diam_min_a4_logs", "diam_min_core_area_logs",
      "diam_min_lis", "length_transect_lis", "length_core_area_m",
      "width_core_area_m", "core_area_ha"
    )
  )
})

test_that("output columns load_height_models()", {
  expect_no_warning(
    height_models <- load_height_models()
  )
  expect_equal(
    colnames(height_models),
    c("forest_reserve", "plottype", "period", "species", "model", "P1", "P2")
  )
})
