## Modules that call quickPlot functions without listing quickPlot in reqdPkgs: SpaDES.core used to
## attach quickPlot, so they worked. Now "quickPlot" is added to their reqdPkgs, with a warning.

writeShimModule <- function(dir, name, reqdPkgs, body, helper = NULL) {
  d <- file.path(dir, name)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  writeLines(c(
    "defineModule(sim, list(",
    paste0("  name = '", name, "', description = '', keywords = '', authors = person('A', 'B'),"),
    "  childModules = character(0), version = list(SpaDES.core = '1.0.0'),",
    "  spatialExtent = terra::ext(0, 1, 0, 1), timeframe = as.POSIXlt(c(NA, NA)),",
    "  timeunit = 'year', citation = list(), documentation = list(),",
    paste0("  reqdPkgs = list(", paste0("'", reqdPkgs, "'", collapse = ", "), "),"),
    "  parameters = rbind(), inputObjects = bindrows(), outputObjects = bindrows()",
    "))",
    "doEvent.x <- function(sim, eventTime, eventType) {",
    body,
    "  invisible(sim)",
    "}"), file.path(d, paste0(name, ".R")))
  if (!is.null(helper)) {
    dir.create(file.path(d, "R"), showWarnings = FALSE)
    writeLines(helper, file.path(d, "R", "helpers.R"))
  }
  file.path(d, paste0(name, ".R"))
}

reqd <- function(f) unlist(.parseModulePartial(filename = f, defineModuleElement = "reqdPkgs"))

test_that("a module calling Plot() without quickPlot in reqdPkgs gets it added, with one warning", {
  dir <- withr::local_tempdir()
  .pkgEnv$quickPlotUndeclaredWarned <- NULL
  f <- writeShimModule(dir, "usesPlot", "terra",
                       c("  # Plot(sim$commented) does not count", "  Plot(sim$map)", "  clearPlot()"))
  expect_warning(out <- reqd(f), "uses Plot, clearPlot from quickPlot")
  expect_true("quickPlot" %in% out)
  expect_no_warning(out2 <- reqd(f)) # once per module per session
  expect_true("quickPlot" %in% out2)
})

test_that("calls in the module's R/ folder count; setColors<- counts", {
  dir <- withr::local_tempdir()
  .pkgEnv$quickPlotUndeclaredWarned <- NULL
  f <- writeShimModule(dir, "usesHelper", "terra", "  sim <- plotIt(sim)",
                       helper = c("plotIt <- function(sim) {", "  setColors(sim$r) <- 'Reds'", "  sim", "}"))
  expect_warning(out <- reqd(f), "setColors")
  expect_true("quickPlot" %in% out)
})

test_that("quickPlot::fn counts; no change when quickPlot is declared, defined, or only in text", {
  dir <- withr::local_tempdir()
  .pkgEnv$quickPlotUndeclaredWarned <- NULL
  cases <- list(
    declared  = writeShimModule(dir, "declared", c("terra", "PredictiveEcology/quickPlot@development"),
                                "  Plot(sim$map)"),
    ownPlot   = writeShimModule(dir, "ownPlot", "terra",
                                c("  Plot <- function(x) plot(x)", "  Plot(sim$map)")),
    textOnly  = writeShimModule(dir, "textOnly", "terra",
                                "  message('a Sample Plot (PSP) and clearPlot() in a string')"))
  qualified <- writeShimModule(dir, "qualified", "terra",
                               c("  quickPlot::Plot(sim$map)", "  cols <- quickPlot:::.makeColors"))
  expect_warning(out <- reqd(qualified), "uses quickPlot:::.makeColors, quickPlot::Plot from quickPlot")
  expect_true("quickPlot" %in% out)
  for (nm in names(cases)) {
    expect_no_warning(out <- reqd(cases[[nm]]))
    expect_identical(sum(Require::extractPkgName(out) == "quickPlot"), as.integer(nm == "declared"),
                     info = nm)
  }
})

test_that("simInit() and spades() run such a module, attached or through module imports", {
  skip_if_not_installed("quickPlot")
  for (attach in c(TRUE, FALSE)) {
    withr::local_options(spades.reqdPkgsAttach = attach, spades.useRequire = FALSE,
                         spades.moduleCodeChecks = FALSE)
    if ("package:quickPlot" %in% search()) detach("package:quickPlot", unload = FALSE)
    dir <- withr::local_tempdir()
    .pkgEnv$quickPlotUndeclaredWarned <- NULL
    name <- paste0("callsFns", attach)
    f <- writeShimModule(dir, name, "terra",
                         c("  if (eventType == 'init') {",
                           "    if (FALSE) clearPlot() # a call, so the module uses quickPlot; never run",
                           "    sim$found <- is.function(clearPlot) && is.function(Plot)",
                           "  }"))
    writeLines(sub("doEvent.x", paste0("doEvent.", name), readLines(f)), f)
    expect_warning(
      mySim <- simInit(times = list(start = 0, end = 1), modules = name, paths = list(modulePath = dir)),
      "does not list \"quickPlot\"")
    mySim <- spades(mySim, debug = FALSE)
    expect_true(isTRUE(mySim$found), info = paste("attach =", attach))
  }
})

test_that("code with empty arguments (x[, 1]) is scanned", {
  expect_identical(.quickPlotCallsIn(list(quote(dt[, x := Plot(1)]), quote(m[1, ]))), "Plot")
  expect_identical(.quickPlotCallsIn(list(quote(quickPlot::clearPlot()))), "quickPlot::clearPlot")
})
