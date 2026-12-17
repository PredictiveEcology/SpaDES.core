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

  # time series page: 2 rows (biomass, ANPP) by 3 columns (2020, 2030, 2040),
  # plus a 0.5 inch column of row labels
  dims <- dim(png::readPNG(files[1]))
  expect_equal(dims[1:2], c(100, 175))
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
  expect_equal(dims[1:2], c(50, 175))

  # rowLabels = FALSE leaves out the label column
  sim <- reportFigures(sim, rowLabels = FALSE, panelSize = 1, res = 50, prefix = "noLabels") |>
    suppressMessages()
  dims <- dim(png::readPNG(attr(sim, "files")[1]))
  expect_identical(dims[1:2], c(2L, 3L) * 50L)

  expect_error(reportFigures(sim, rowLabels = "Biomass"), "named character vector")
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

test_that(".rowLabels renames rows by exact name, then by pattern", {
  series <- c("vegAttr_Biomass", "vegAttr_ANPP", "Biomass")
  expect_identical(.rowLabels(series, TRUE), series)
  expect_null(.rowLabels(series, FALSE))
  # "Biomass" matches one name exactly, so only that row is renamed
  expect_identical(.rowLabels(series, c(Biomass = "B")), c("vegAttr_Biomass", "vegAttr_ANPP", "B"))
  # "ANPP" matches no name exactly, so it is used as a pattern
  expect_identical(.rowLabels(series, c(ANPP = "Net growth")),
                   c("vegAttr_Biomass", "Net growth", "Biomass"))
})

test_that(".rowLabels drops the prefix all rows share", {
  series <- c("vegAttr_Biomass", "vegAttr_ANPP", "vegAttr_Leading vegetation")
  stripped <- c("Biomass", "ANPP", "Leading vegetation")
  expect_identical(.rowLabels(series, TRUE), stripped)                    # (a)
  expect_identical(.rowLabels("vegAttr_Biomass", TRUE), "vegAttr_Biomass") # (b)
  expect_identical(.rowLabels(c("abcX", "abcY"), TRUE), c("abcX", "abcY")) # (c) no separator
  expect_identical(.rowLabels(c("veg_a", "vegetation_b"), TRUE), c("veg_a", "vegetation_b")) # partial word
  expect_identical(.rowLabels(c("a_", "a_b"), TRUE), c("a_", "a_b"))     # would leave empty labels
  # (d) names match the original series; unmatched rows get the stripped name
  expect_identical(.rowLabels(series, c(Biomass = "Aboveground biomass")),
                   c("Aboveground biomass", "ANPP", "Leading vegetation"))
  expect_identical(.rowLabels(series, c("vegAttr_ANPP" = "Net growth")),
                   c("Biomass", "Net growth", "Leading vegetation"))
  expect_null(.rowLabels(series, FALSE))                                   # (e)
})

test_that("reportFigures removes its earlier pages, or stops with overwrite = FALSE", {
  skip_if_not_installed("png")
  testInit()

  sim <- simInit(times = list(start = 1, end = 2), paths = list(outputPath = tmpdir))
  for (i in 1:3) {
    f <- file.path(tmpdir, paste0("fig", letters[i], ".png"))
    grDevices::png(f, width = 100, height = 100)
    grid::grid.newpage()
    grDevices::dev.off()
    sim@outputs <- outputsAppend(sim@outputs, saveTime = 1, objectName = paste0("fig", letters[i]),
                                 file = f)
  }
  path <- file.path(tmpdir, "report")
  # 3 figures, 1 per page: 3 pages
  sim <- reportFigures(sim, path = path, ncol = 1, nrow = 1, panelSize = 1, res = 20) |>
    suppressMessages()
  expect_length(list.files(path), 3)
  # now 1 page: the 2 pages from before are gone
  sim <- reportFigures(sim, path = path, ncol = 3, nrow = 1, panelSize = 1, res = 20) |>
    suppressMessages()
  expect_identical(list.files(path), "reportFigures_1.png")

  expect_error(reportFigures(sim, path = path, overwrite = FALSE), "pages already exist")
})
