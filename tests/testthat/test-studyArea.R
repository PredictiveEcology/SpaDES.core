## studyAreaFromReporting() and simInit(objects = list(studyAreaReporting = ...)) (#550)

writeSAModule <- function(modPath, name, buffer = NULL, spatialExtent = "terra::ext(rep(0, 4))",
                          childModules = "character(0)", createsStudyArea = FALSE) {
  dir.create(file.path(modPath, name), recursive = TRUE, showWarnings = FALSE)
  par <- if (is.null(buffer)) "" else
    sprintf('defineParameter(".studyAreaExpectsBuffer", "numeric", %s, 0, NA, "")', buffer)
  cat(file = file.path(modPath, name, paste0(name, ".R")), sprintf('
defineModule(sim, list(
  name = "%1$s", description = "", keywords = "", authors = person("A", "B"),
  childModules = %4$s, version = list(%1$s = "0.0.1"), spatialExtent = %3$s,
  timeframe = as.POSIXlt(c(NA, NA)), timeunit = "year", citation = list(),
  documentation = list(), reqdPkgs = list("terra"),
  parameters = bindrows(%2$s),
  ## "notSupplied": .inputObjects is skipped when the user supplies every input
  inputObjects = bindrows(expectsInput("studyArea", "SpatVector", ""), expectsInput("notSupplied", "numeric", "")),
  outputObjects = bindrows(createsOutput("%5$s", "numeric", ""))
))
doEvent.%1$s <- function(sim, eventTime, eventType) invisible(sim)
.inputObjects <- function(sim) {
  ## what this module sees of studyArea while preparing its defaults
  sim$%5$s <- if (is.null(sim$studyArea)) NA else sum(terra::expanse(sim$studyArea))
  sim
}
', name, par, spatialExtent, childModules,
     if (createsStudyArea) "studyArea" else paste0("seen_", name)))
}

## a 50 km square in BC Albers (metres), well inside Canada
saSquare <- function(x0 = 1200000, y0 = 600000, side = 50000)
  terra::vect(sprintf("POLYGON ((%1$s %2$s, %3$s %2$s, %3$s %4$s, %1$s %4$s, %1$s %2$s))",
                      x0, y0, x0 + side, y0 + side), crs = "EPSG:3005")

test_that("studyAreaFromReporting: largest buffer, computed defaults, parent expands children", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "fireMod", 20000)
  writeSAModule(modPath, "vegMod", 5000)
  writeSAModule(modPath, "dataMod")                       # declares nothing
  writeSAModule(modPath, "naMod", "NA")                   # declares NA
  writeSAModule(modPath, "callMod", "sqrt(5e5 * 1e4)")    # a call: the side of a 500,000 ha fire, ~70.7 km
  writeSAModule(modPath, "badMod", "c(1, 2)")             # not one number
  writeSAModule(modPath, "grp", childModules = 'c("vegMod", "dataMod")')
  sar <- saSquare()

  sa <- studyAreaFromReporting(sar, c("fireMod", "vegMod", "dataMod", "naMod"), path = modPath)
  expect_identical(attr(sa, "buffer"), 20000)
  expect_identical(attr(sa, "bufferFrom"), "fireMod")
  expect_true(inherits(sa, "SpatVector"))
  ## a 50 km square buffered by 20 km: 90 km wide, rounded corners
  expect_equal(sum(terra::expanse(sa)), 50000^2 + 4 * 50000 * 20000 + pi * 20000^2, tolerance = 0.01)

  sa <- suppressMessages(studyAreaFromReporting(sar, c("fireMod", "callMod"), path = modPath))
  expect_identical(attr(sa, "bufferFrom"), "callMod")
  expect_equal(attr(sa, "buffer"), sqrt(5e9))

  expect_warning(sa <- suppressMessages(studyAreaFromReporting(sar, c("vegMod", "badMod"), path = modPath)),
                 "badMod.*one number")
  expect_identical(attr(sa, "buffer"), 5000)

  sa <- studyAreaFromReporting(sar, "grp", path = modPath)   # children of the parent
  expect_identical(attr(sa, "buffer"), 5000)

  ## a module that leaves spatialExtent out of its metadata (moduleMetadata() gives list())
  bareDir <- file.path(modPath, "bareMod"); dir.create(bareDir)
  writeLines('defineModule(sim, list(name = "bareMod", version = list(bareMod = "0.0.1"),
    parameters = bindrows(defineParameter(".studyAreaExpectsBuffer", "numeric", 3000, 0, NA, "")),
    inputObjects = bindrows(), outputObjects = bindrows(), reqdPkgs = list()))', file.path(bareDir, "bareMod.R"))
  sa <- suppressMessages(studyAreaFromReporting(sar, "bareMod", path = modPath))
  expect_identical(attr(sa, "buffer"), 3000)

  ## studyAreaBuffer(): the value alone; modules found across several module paths
  modPath2 <- file.path(tmpdir, "modules2")
  writeSAModule(modPath2, "otherMod", 7000)
  b <- studyAreaBuffer(c("vegMod", "otherMod"), path = c(modPath, modPath2))
  expect_equal(as.numeric(b), 7000)
  expect_identical(attr(b, "bufferFrom"), "otherMod")
  expect_error(studyAreaBuffer("noSuchMod", path = modPath), "noSuchMod is not in")

  sa <- studyAreaFromReporting(sar, c("dataMod", "naMod"), path = modPath)   # nothing needs a buffer
  expect_identical(attr(sa, "buffer"), 0)
  expect_equal(sum(terra::expanse(sa)), sum(terra::expanse(sar)))

  skip_if_not_installed("sf")
  sa <- suppressMessages(studyAreaFromReporting(sf::st_as_sf(sar), "fireMod", path = modPath))
  expect_true(inherits(sa, "sf"))
})

test_that("studyAreaFromReporting clips to spatialExtent and says what was lost", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  ## north of the 49th parallel only
  writeSAModule(modPath, "northMod", 20000, spatialExtent = "terra::ext(-180, 180, 49, 90)")
  writeSAModule(modPath, "anyMod", 20000)
  ll <- function(ymin, ymax)
    terra::vect(sprintf("POLYGON ((-120.5 %1$s, -119.5 %1$s, -119.5 %2$s, -120.5 %2$s, -120.5 %1$s))",
                        ymin, ymax), crs = "EPSG:4326")

  ## the reporting area is all north of 49; the 20 km buffer reaches south of it
  expect_message(sa <- studyAreaFromReporting(ll(49.1, 49.6), "northMod", path = modPath),
                 "removed [0-9]+% of the buffer")
  expect_gte(terra::ext(sa)$ymin, 49 - 1e-6)
  expect_no_warning(suppressMessages(studyAreaFromReporting(ll(49.1, 49.6), "northMod", path = modPath)))

  ## part of the reporting area itself is south of 49
  expect_warning(suppressMessages(studyAreaFromReporting(ll(48.8, 49.6), "northMod", path = modPath)),
                 "of studyAreaReporting is outside")

  ## a module with no spatialExtent does not clip
  sa <- suppressMessages(studyAreaFromReporting(ll(49.1, 49.6), "anyMod", path = modPath))
  expect_lt(terra::ext(sa)$ymin, 49)

  ## spatialExtents that do not overlap
  writeSAModule(modPath, "southMod", 0, spatialExtent = "terra::ext(-180, 180, -90, 0)")
  expect_error(suppressMessages(studyAreaFromReporting(ll(49.1, 49.6), c("northMod", "southMod"),
                                                       path = modPath)),
               "do not overlap")
})

test_that("spatialExtent accepts country codes", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "canMod", 0, spatialExtent = '"CAN"')
  md <- moduleMetadata(module = "canMod", path = modPath)
  expect_identical(md$spatialExtent, "CAN")

  skip_on_cran()
  skip_if_not_installed("geodata")
  skip_if_not_installed("curl") # skip_if_offline() needs it
  skip_if_offline()
  ## straddles the 49th parallel at the BC-Washington border
  sar <- terra::vect("POLYGON ((-120.5 48.8, -119.5 48.8, -119.5 49.4, -120.5 49.4, -120.5 48.8))",
                     crs = "EPSG:4326")
  expect_warning(sa <- suppressMessages(studyAreaFromReporting(sar, "canMod", path = modPath,
                                                               destinationPath = tmpdir)),
                 "outside")
  expect_gt(terra::ext(sa)$ymin, 48.95)
})

test_that("simInit builds studyArea from studyAreaReporting before .inputObjects", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "fireMod", 20000)
  writeSAModule(modPath, "vegMod", 5000)
  sar <- saSquare()

  sim <- simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                 objects = list(studyAreaReporting = sar))
  expect_true(!is.null(sim$studyArea))
  expect_identical(attr(sim$studyArea, "buffer"), 20000)
  ## both modules' .inputObjects saw the buffered area, not NULL
  expect_equal(sim$seen_fireMod, sum(terra::expanse(sim$studyArea)))
  expect_equal(sim$seen_vegMod, sum(terra::expanse(sim$studyArea)))
  expect_true(!is.null(sim$studyAreaReporting))

  ## the same when some init events run during simInit
  withr::with_options(list(spades.allowInitDuringSimInit = TRUE), {
    sim <- simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                   objects = list(studyAreaReporting = sar))
  })
  expect_identical(attr(sim$studyArea, "buffer"), 20000)
  expect_equal(sim$seen_vegMod, sum(terra::expanse(sim$studyArea)))

  ## read-only for users: a value in a module's params or in .globals is dropped, with a warning
  expect_warning(sim <- simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                params = list(fireMod = list(.studyAreaExpectsBuffer = 1000)),
                                objects = list(studyAreaReporting = sar)),
                 "ignoring it in params\\$fireMod")
  expect_identical(attr(sim$studyArea, "buffer"), 20000)
  expect_identical(params(sim)$fireMod$.studyAreaExpectsBuffer, 20000)

  expect_warning(sim <- simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                params = list(.globals = list(.studyAreaExpectsBuffer = 1)),
                                objects = list(studyAreaReporting = sar)),
                 "ignoring it in params\\$.globals")
  expect_identical(attr(sim$studyArea, "buffer"), 20000)
  expect_identical(params(sim)$vegMod$.studyAreaExpectsBuffer, 5000)
})

test_that("simInit with studyArea only says what buffer it needs; with both, checks coverage", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "fireMod", 20000)
  writeSAModule(modPath, "dataMod", 0)
  sar <- saSquare()

  expect_message(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                         objects = list(studyArea = sar)),
                 "buffer of 20,000 m.*fireMod.*studyAreaReporting")
  ## no message when no module needs a buffer
  msgs <- capture_messages(simInit(modules = "dataMod", paths = list(modulePath = modPath),
                                   objects = list(studyArea = sar)))
  expect_false(any(grepl("You supplied studyArea", msgs)))

  ## both: a studyArea with no buffer does not cover the reporting area plus 20 km
  expect_warning(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                         objects = list(studyArea = sar, studyAreaReporting = sar)),
                 "does not cover")
  expect_no_warning(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                            objects = list(studyArea = terra::buffer(sar, 25000),
                                           studyAreaReporting = sar)))
})

test_that("simInit warns when a module also creates studyArea", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "makerMod", 1000, createsStudyArea = TRUE)
  expect_warning(simInit(modules = "makerMod", paths = list(modulePath = modPath),
                         objects = list(studyAreaReporting = saSquare())),
                 "also create studyArea")
})
