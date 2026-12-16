testthat::local_edition(3)

## A 1 x 4 landscape: time since fire with a gap (no fire) and a cell burned this year, stand age
## with a gap, and a layer no rule fills that is missing in the last cell (outside the landscape).
fill_land <- function() {
  r <- terra::rast(nrows = 1, ncols = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 1, crs = "EPSG:3154")
  list(
    ts_fire_90 = terra::rast(r, vals = c(NA, 0, 50, NA)),
    forest_age_90 = terra::rast(r, vals = c(100, NA, 80, NA)),
    elev_90 = terra::rast(r, vals = c(1, 1, 1, NA))
  )
}

## as hsaCEtool's <model>_fill.csv, read back with fread (indicator empty where none)
fill_rules <- function() {
  data.table::data.table(
    covariate = c("ts_fire_90_end", "forest_age_90_end"),
    layer = c("ts_fire_90", "forest_age_90"),
    value = c(200, 180),
    indicator = c(NA, "forest_age_90_end_na"),
    source = c("ts_nodata", "na_fill")
  )
}

vals <- function(r) as.vector(terra::values(r))

test_that("applyModelFill() fills gaps where the landscape has data, and makes the 0/1 layer", {
  out <- applyModelFill(fill_land(), fill_rules())
  expect_identical(vals(out$ts_fire_90), c(200, 0, 50, NA))
  expect_identical(vals(out$forest_age_90), c(100, 180, 80, NA))
  expect_identical(vals(out$forest_age_90_na), c(0, 1, 0, NA))
  expect_identical(names(out$forest_age_90_na), "forest_age_90_na")
  expect_identical(vals(out$elev_90), c(1, 1, 1, NA))
})

test_that("applyModelFill() takes and gives one multi-layer SpatRaster too", {
  land <- fill_land()
  out <- applyModelFill(terra::rast(unname(land)) |> setNames(names(land)), fill_rules())
  expect_s4_class(out, "SpatRaster")
  expect_identical(names(out), c("ts_fire_90", "forest_age_90", "elev_90", "forest_age_90_na"))
  expect_identical(vals(out$ts_fire_90), c(200, 0, 50, NA))
})

test_that("applyModelFill() skips rules for layers the landscape lacks, and NULL changes nothing", {
  fill <- rbind(fill_rules(), data.table::data.table(
    covariate = "x_end", layer = "x", value = 1, indicator = NA, source = "na_fill"
  ))
  expect_false("x" %in% names(applyModelFill(fill_land(), fill)))
  land <- fill_land()
  expect_identical(applyModelFill(land, NULL), land)
  expect_error(applyModelFill(fill_land(), fill_rules()[, .(layer, value)]), "indicator")
})

test_that("timeSinceFill() gives each layer's first fill value, or NULL without rules", {
  fill <- rbind(fill_rules(), data.table::data.table(
    covariate = "ts_fire_90_start", layer = "ts_fire_90", value = 1, indicator = NA, source = "ts_nodata"
  ))
  expect_identical(timeSinceFill(fill), c(ts_fire_90 = 200, forest_age_90 = 180))
  expect_null(timeSinceFill(NULL))
})

test_that("fillModelLand() warns without fill rules only when the models read a time since", {
  expect_warning(fillModelLand(fill_land(), NULL, c("ts_fire_90", "elev_90")), "ts_fire_90")
  expect_no_warning(fillModelLand(fill_land(), NULL, "elev_90"))
})

test_that("with the fill rules, a cell with no fire scores as 200 years, not as burned this year (#31)", {
  coefs <- data.table::data.table(term = c("I(log(ts_fire_90_end + 1))", "elev_90_end"), estimate = c(0.5, 1))
  area <- terra::as.polygons(terra::ext(0, 4, 0, 1), crs = "EPSG:3154")
  u <- function(land) {
    vals(make_pde(coefs, list2env(land, parent = baseenv()), area, normalize = FALSE))
  }
  before <- u(fill_land())
  after <- u(applyModelFill(fill_land(), fill_rules()))
  expect_equal(before[1], before[2]) # the bug: no fire = burned this year
  expect_equal(after[1], exp(2 * (0.5 * log(201) + 1)))
  expect_equal(after[2], before[2])
})

test_that("readModelTerms() reads _start variables and fill indicators as layers", {
  coefs <- data.table::data.table(
    term = c(
      "prop_rock_90_end:prop_rock_4950_start", "forest_age_90_end_na",
      "prop_harv_regen_90_end:I(prop_harv_regen_4950_start + prop_harv_regrown_4950_start)",
      "x_start"
    ),
    estimate = 1:4 / 10
  )
  terms <- readModelTerms(coefs)
  expect_identical(
    terms$layers,
    c("prop_rock_90", "prop_rock_4950", "forest_age_90_na", "prop_harv_regen_90", "prop_harv_regen_4950",
      "prop_harv_regrown_4950")
  )
  expect_length(terms$other, 0)
  expect_identical(nrow(terms$categorical), 0L)
})

test_that("make_pde() reads a _start variable from the same cell's layer", {
  env <- fixture_envlayers()
  area <- fixture_area()
  start <- data.table::data.table(term = "x_end:y_start", estimate = 0.5)
  end <- data.table::data.table(term = "x_end:y_end", estimate = 0.5)
  expect_equal(
    vals(make_pde(start, env, area, normalize = FALSE)),
    vals(make_pde(end, env, area, normalize = FALSE))
  )
})

test_that("checkModelLayers() says a missing _na layer comes from the fill rules", {
  mods <- list(global = data.table::data.table(term = c("x_end", "forest_age_90_end_na"), estimate = 1:2))
  expect_error(checkModelLayers(mods, "x"), "fill rules")
})

test_that("readZipTable() reads <model>_fill.csv from the model's zip, or gives NULL without one", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "m_fill.csv")
  data.table::fwrite(fill_rules(), f)
  withr::with_dir(dir, utils::zip("with.zip", "m_fill.csv", flags = "-q"))
  expect_equal(readZipTable(file.path(dir, "with.zip"), "m", "_fill.csv")$layer, fill_rules()$layer)
  expect_null(readZipTable(file.path(dir, "with.zip"), "other", "_fill.csv"))
  expect_null(readZipTable(file.path(dir, "absent.zip"), "m", "_fill.csv"))
})
