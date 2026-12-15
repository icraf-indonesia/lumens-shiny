library(testthat)
library(jsonlite)
library(terra)
library(dplyr)
library(tidyr)
library(plotly)
library(htmltools)

source("../../11_sciendo-simulate/rscript/function_sciendo_simulate.R")

test_that("write_sciendo_metadata writes valid metadata and defaults label to folder name", {
  tmp_dir <- tempfile("sciendo_meta_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  lc_tbl <- data.frame(
    ID_LC = c(1L, 2L),
    LC = c("Forest", "Oil Palm"),
    color_palette = c("#006400", "#D2691E"),
    stringsAsFactors = FALSE
  )

  meta_path <- write_sciendo_metadata(
    output_dir = tmp_dir,
    scenario_label = "",
    initial_year = 2025L,
    projected_years = c(2030L, 2035L),
    lc_lookup_table = lc_tbl,
    lc_t1_path = "init.tif",
    zone_path = "zone.tif"
  )

  expect_true(file.exists(meta_path))
  meta <- jsonlite::fromJSON(meta_path)
  expect_equal(meta$scenario_label, basename(tmp_dir))
  expect_equal(as.integer(meta$initial_year), 2025L)
  expect_equal(as.integer(meta$projected_years), c(2030L, 2035L))
  expect_equal(nrow(meta$lc_lookup_table), 2L)
})

test_that("Default report chart helpers return plotly objects with expected trace counts", {
  luc_wide <- tibble::tribble(
    ~ID, ~Landcover, ~`2025`, ~`2030`, ~`2035`,
    1L, "Forest", 1000, 900, 800,
    2L, "Oil Palm", 500, 600, 700
  )
  cat_tbl <- data.frame(
    ID_LC = c(1L, 2L),
    LC = c("Forest", "Oil Palm"),
    color_palette = c("#006400", "#D2691E"),
    stringsAsFactors = FALSE
  )

  p_traj <- plot_default_trajectory_lines(luc_wide, cat_table = cat_tbl)
  expect_s3_class(p_traj, "plotly")
  p_traj_built <- plotly::plotly_build(p_traj)
  expect_equal(length(p_traj_built$x$data), 2L)

  p_bar <- plot_default_horizontal_composition(luc_wide, cat_table = cat_tbl)
  expect_s3_class(p_bar, "plotly")
  p_bar_built <- plotly::plotly_build(p_bar)
  expect_equal(p_bar_built$x$layout$barmode, "stack")
  expect_equal(p_bar_built$x$data[[1]]$orientation, "h")
})

make_mock_scen_dir <- function(base_dir, name, years, vals_list, crs_str = "EPSG:32748", ext_vec = c(150000, 150400, 9800000, 9800400), with_meta = TRUE, zone_path = NULL, zone_tbl = NULL, color_pal = c("#006400", "#D2691E")) {
  d <- file.path(base_dir, name)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  for (i in seq_along(years)) {
    r <- terra::rast(nrows = 4, ncols = 4, xmin = ext_vec[1], xmax = ext_vec[2], ymin = ext_vec[3], ymax = ext_vec[4], crs = crs_str)
    terra::values(r) <- vals_list[[i]]
    terra::writeRaster(r, file.path(d, sprintf("landscape%d.tif", years[i])), overwrite = TRUE)
  }
  if (with_meta) {
    lc_tbl <- data.frame(ID_LC = c(1L, 2L), LC = c("Forest", "Oil Palm"), color_palette = color_pal, stringsAsFactors = FALSE)
    write_sciendo_metadata(d, scenario_label = name, initial_year = 2025L, projected_years = years, lc_lookup_table = lc_tbl, zone_path = zone_path, zone_lookup_table = zone_tbl)
  }
  d
}

test_that("validate_and_load_scenarios handles valid, partial-year warning, geometry mismatch, and zero overlap", {
  root <- tempfile("sciendo_val_")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  v1 <- rep(c(1L, 2L), each = 8)
  v2 <- rep(c(1L, 1L, 2L, 2L), each = 4)
  d_bau <- make_mock_scen_dir(root, "BAU", c(2030L, 2035L, 2040L), list(v1, v1, v1))
  d_grn <- make_mock_scen_dir(root, "Green", c(2030L, 2035L), list(v2, v2))
  d_dif <- make_mock_scen_dir(root, "DiffExt", c(2030L, 2035L), list(v1, v1), ext_vec = c(150000, 150800, 9800000, 9800800))
  d_zro <- make_mock_scen_dir(root, "NoOverlap", c(2045L), list(v1))
  d_old <- make_mock_scen_dir(root, "LegacyNoMeta", c(2030L, 2035L), list(v2, v2), with_meta = FALSE)

  # 1. Partial year overlap -> warning + intersected years
  res_warn <- validate_and_load_scenarios(list(
    list(label = "BAU", dir = d_bau),
    list(label = "Green", dir = d_grn)
  ))
  expect_equal(res_warn$status, "warning")
  expect_equal(res_warn$common_years, c(2030L, 2035L))

  # 2. Geometry mismatch -> error
  res_geom <- validate_and_load_scenarios(list(
    list(label = "BAU", dir = d_bau),
    list(label = "DiffExt", dir = d_dif)
  ))
  expect_equal(res_geom$status, "error")

  # 3. Zero overlapping years -> error
  res_zero <- validate_and_load_scenarios(list(
    list(label = "Green", dir = d_grn),
    list(label = "NoOverlap", dir = d_zro)
  ))
  expect_equal(res_zero$status, "error")

  # 4. Best-effort fallback when metadata is absent + aggregation works
  res_fallback <- validate_and_load_scenarios(list(
    list(label = "Green", dir = d_grn),
    list(label = "Legacy", dir = d_old)
  ))
  expect_equal(res_fallback$status, "warning")
  agg <- build_comparison_data(res_fallback)
  expect_true(nrow(agg$landscape_df) > 0)
  expect_equal(sort(unique(agg$landscape_df$Year)), c(2030L, 2035L))
})

test_that("generate_sciendo_compare_report renders standalone HTML in EN and ID with PU tables", {
  root <- tempfile("sciendo_rep_")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  zone_r <- terra::rast(nrows = 4, ncols = 4, xmin = 150000, xmax = 150400, ymin = 9800000, ymax = 9800400, crs = "EPSG:32748")
  terra::values(zone_r) <- rep(c(1L, 2L), each = 8)
  zone_f <- file.path(root, "zone.tif")
  terra::writeRaster(zone_r, zone_f, overwrite = TRUE)
  zone_tbl <- data.frame(ID = c(1L, 2L), PU = c("Watershed A", "Buffer B"), stringsAsFactors = FALSE)

  v1 <- rep(c(1L, 2L), each = 8)
  v2 <- rep(c(1L, 1L, 2L, 2L), each = 4)
  d1 <- make_mock_scen_dir(root, "BAU", c(2030L, 2035L), list(v1, v1), zone_path = zone_f, zone_tbl = zone_tbl, color_pal = c("#006400", NA))
  d2 <- make_mock_scen_dir(root, "Green", c(2030L, 2035L), list(v2, v2), zone_path = zone_f, zone_tbl = zone_tbl)
  out_dir <- file.path(root, "compare_out")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  # Duplicate labels are disambiguated with warning and valid colors preserved
  val_dup <- validate_and_load_scenarios(list(
    list(label = "SameName", dir = d1),
    list(label = "SameName", dir = d2)
  ))
  expect_equal(val_dup$status, "warning")
  expect_equal(length(unique(vapply(val_dup$scenarios, `[[`, character(1), "label"))), 2L)
  expect_equal(val_dup$lc_lookup$color_palette[1], "#006400")
  expect_true(grepl("^#[0-9A-Fa-f]{6}$", val_dup$lc_lookup$color_palette[2]))

  val <- validate_and_load_scenarios(list(
    list(label = "BAU", dir = d1),
    list(label = "Green", dir = d2)
  ))
  agg <- build_comparison_data(val)
  expect_true(nrow(agg$pu_df) > 0)

  html_en <- generate_sciendo_compare_report(val, output_dir = out_dir, lang = "en")
  expect_true(file.exists(html_en))
  expect_gt(file.info(html_en)$size, 10000)

  html_id <- generate_sciendo_compare_report(val, output_dir = out_dir, lang = "id")
  expect_true(file.exists(html_id))
})

test_that("validate_and_load_scenarios enforces require_t1_pu and validates T1/PU geometry", {
  root <- tempfile("sciendo_t1pu_")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  v1 <- rep(c(1L, 2L), each = 8)
  d1 <- make_mock_scen_dir(root, "BAU", c(2030L, 2035L), list(v1, v1))
  d2 <- make_mock_scen_dir(root, "Green", c(2030L, 2035L), list(v1, v1))

  # Missing T1/PU when require_t1_pu = TRUE -> error
  res_missing <- validate_and_load_scenarios(
    list(list(label = "BAU", dir = d1), list(label = "Green", dir = d2)),
    require_t1_pu = TRUE
  )
  expect_equal(res_missing$status, "error")

  # Valid T1 + mismatched PU geometry -> error
  r_good <- terra::rast(nrows = 4, ncols = 4, xmin = 150000, xmax = 150400, ymin = 9800000, ymax = 9800400, crs = "EPSG:32748")
  terra::values(r_good) <- v1
  t1_f <- file.path(root, "t1.tif")
  terra::writeRaster(r_good, t1_f, overwrite = TRUE)

  r_bad <- terra::rast(nrows = 4, ncols = 4, xmin = 150000, xmax = 150800, ymin = 9800000, ymax = 9800800, crs = "EPSG:32748")
  terra::values(r_bad) <- v1
  pu_bad_f <- file.path(root, "pu_bad.tif")
  terra::writeRaster(r_bad, pu_bad_f, overwrite = TRUE)

  res_bad_pu <- validate_and_load_scenarios(
    list(list(label = "BAU", dir = d1), list(label = "Green", dir = d2)),
    override_lc_t1_path = t1_f,
    override_zone_path = pu_bad_f,
    require_t1_pu = TRUE
  )
  expect_equal(res_bad_pu$status, "error")

  # Valid T1 + valid PU -> ok
  pu_good_f <- file.path(root, "pu_good.tif")
  terra::writeRaster(r_good, pu_good_f, overwrite = TRUE)
  res_good <- validate_and_load_scenarios(
    list(list(label = "BAU", dir = d1), list(label = "Green", dir = d2)),
    override_lc_t1_path = t1_f,
    override_zone_path = pu_good_f,
    require_t1_pu = TRUE
  )
  expect_equal(res_good$status, "ok")
})

test_that("Shared comparison widget helpers build valid htmltools tags and reuse cached comp_data", {
  root <- tempfile("sciendo_widgets_")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  v1 <- rep(c(1L, 2L), each = 8)
  v2 <- rep(c(1L, 1L, 2L, 2L), each = 4)
  d1 <- make_mock_scen_dir(root, "BAU", c(2030L, 2035L), list(v1, v1))
  d2 <- make_mock_scen_dir(root, "Green", c(2030L, 2035L), list(v2, v2))
  val <- validate_and_load_scenarios(list(list(label = "BAU", dir = d1), list(label = "Green", dir = d2)))
  agg <- build_comparison_data(val)

  maps_ui <- build_compare_maps_widget(agg, legend_title = "Legend")
  expect_true(inherits(maps_ui, "shiny.tag.list") || inherits(maps_ui, "shiny.tag"))

  charts_ui <- build_compare_charts_widget(agg, lang = "id")
  expect_true(inherits(charts_ui, "shiny.tag.list") || inherits(charts_ui, "shiny.tag"))

  lbls <- get_compare_report_labels("id")
  tbl_ui <- build_compare_dt_with_year_filter(agg$landscape_df, "test-wrap", "test-sel", agg$scenarios, agg$years, lbls)
  expect_true(inherits(tbl_ui, "shiny.tag.list") || inherits(tbl_ui, "shiny.tag"))

  pu_ui <- build_compare_pu_tables_widget(agg$pu_df, agg$scenarios, agg$years, lbls)
  expect_true(inherits(pu_ui, "shiny.tag.list") || inherits(pu_ui, "shiny.tag"))

  pu_empty_ui <- build_compare_pu_tables_widget(agg$pu_df[0, , drop = FALSE], agg$scenarios, agg$years, lbls)
  expect_true(inherits(pu_empty_ui, "shiny.tag"))

  out_dir <- file.path(root, "out")
  html_cached <- generate_sciendo_compare_report(val, output_dir = out_dir, lang = "id", comp_data = agg)
  expect_true(file.exists(html_cached))
})
