test_that("reportFigures arranges time series in rows and single figures on pages", {
  skip_if_not_installed("png")
  testInit()

  sim <- simInit(times = list(start = 2020, end = 2040), paths = list(outputPath = tmpdir))
  savePng <- function(name, time) {
    f <- file.path(tmpdir, paste0(name, ".png"))
    grDevices::png(f, width = 100, height = 100)
    grid::grid.newpage()
    grDevices::dev.off()
    sim@outputs <<- outputsAppend(sim@outputs, saveTime = time, objectName = name, file = f)
  }
  for (yr in c(2020, 2030, 2040)) {
    savePng(paste0("biomass_year_", yr), yr)
    savePng(paste0("ANPP_year_", yr), yr)
  }
  savePng("summary_by_species", 2040)
  savePng("oldest_cohorts", 2040)

  sim <- reportFigures(sim, panelSize = 1, res = 50) |>
    suppressMessages()
  files <- attr(sim, "files")
  expect_identical(basename(files), c("reportFigures_timeSeries_1.png", "reportFigures_1.png"))
  expect_true(all(file.exists(files)))

  # time series page: 2 rows (biomass, ANPP) by 3 columns (2020, 2030, 2040)
  dims <- dim(png::readPNG(files[1]))
  expect_identical(dims[1:2], c(2L, 3L) * 50L)
  # single figures: 2 figures, so 1 row by 2 columns
  dims <- dim(png::readPNG(files[2]))
  expect_identical(dims[1:2], c(1L, 2L) * 50L)

  # pages are recorded, and not arranged again by a second call
  expect_true(all(files %in% outputs(sim)$file))
  sim <- reportFigures(sim, panelSize = 1, res = 50) |>
    suppressMessages()
  expect_identical(basename(attr(sim, "files")), basename(files))

  # figures selects and orders the rows
  sim <- reportFigures(sim, figures = c("ANPP"), panelSize = 1, res = 50, prefix = "onlyANPP") |>
    suppressMessages()
  expect_identical(basename(attr(sim, "files")), "onlyANPP_timeSeries_1.png")
  dims <- dim(png::readPNG(attr(sim, "files")))
  expect_identical(dims[1:2], c(1L, 3L) * 50L)
})

test_that("reportFigures splits rows over pages, and says when there is nothing to arrange", {
  skip_if_not_installed("png")
  testInit()

  sim <- simInit(times = list(start = 1, end = 2), paths = list(outputPath = tmpdir))
  expect_message(sim <- reportFigures(sim), "no saved .png figures")
  expect_identical(attr(sim, "files"), character(0))

  for (i in 1:5) {
    f <- file.path(tmpdir, paste0("fig", letters[i], ".png"))
    grDevices::png(f, width = 100, height = 100)
    grid::grid.newpage()
    grDevices::dev.off()
    sim@outputs <- outputsAppend(sim@outputs, saveTime = 1, objectName = paste0("fig", letters[i]),
                                 file = f)
  }
  sim <- reportFigures(sim, ncol = 2, nrow = 2, panelSize = 1, res = 50) |>
    suppressMessages()
  files <- attr(sim, "files")
  expect_identical(basename(files), c("reportFigures_1.png", "reportFigures_2.png"))
  expect_identical(dim(png::readPNG(files[2]))[1:2], c(1L, 1L) * 50L)
})

test_that(".figureName removes only a save time at the end of a name", {
  expect_identical(
    .figureName(c("vegAttr_Biomass_year_2030", "map_11", "plot_time5", "speciesEcoregion_2020_maxB"),
                c(2030, 1, 5, 2020)),
    c("vegAttr_Biomass", "map_11", "plot", "speciesEcoregion_2020_maxB")
  )
})
