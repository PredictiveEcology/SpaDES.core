## independent of reproducible.verbose, which testInit() sets to FALSE
withr::local_options(list(spades.verboseStudyArea = 1))

## studyAreaFromReporting() and simInit(objects = list(studyAreaReporting = ...)) (#550)

writeSAModule <- function(modPath, name, buffer = NULL, spatialExtent = "terra::ext(rep(0, 4))",
                          childModules = "character(0)", createsStudyArea = FALSE) {
  dir.create(file.path(modPath, name), recursive = TRUE, showWarnings = FALSE)
  ## simInit() rejects an empty `parameters`, so every module has "dummy"
  par <- paste(c('defineParameter("dummy", "numeric", 1, NA, NA, "")', if (!is.null(buffer))
    sprintf('defineParameter(".studyAreaExpectsBuffer", "numeric", %s, 0, NA, "")', buffer)), collapse = ", ")
  cat(file = file.path(modPath, name, paste0(name, ".R")), sprintf('
defineModule(sim, list(
  name = "%1$s", description = "", keywords = "", authors = person("A", "B"),
  childModules = %4$s, version = list(%1$s = "0.0.1"), spatialExtent = %3$s,
  timeframe = as.POSIXlt(c(NA, NA)), timeunit = "year", citation = list(),
  documentation = list(), reqdPkgs = list("terra"),
  parameters = bindrows(%2$s),
  ## "notSupplied": .inputObjects is skipped when the user supplies every input
  inputObjects = bindrows(expectsInput("studyArea", "SpatVector", ""), expectsInput("notSupplied", "numeric", "")),
  outputObjects = bindrows(createsOutput("%5$s", "%6$s", ""))
))
doEvent.%1$s <- function(sim, eventTime, eventType) invisible(sim)
.inputObjects <- function(sim) {
  %7$s
  sim
}
', name, par, spatialExtent, childModules,
     if (createsStudyArea) "studyArea" else paste0("seen_", name),
     if (createsStudyArea) "SpatVector" else "numeric",
     if (createsStudyArea) ## its own studyArea, a 150 km square, as e.g. fireSense_ELFs makes one
       'if (is.null(sim$studyArea)) sim$studyArea <- terra::vect(terra::ext(1150000, 1300000, 550000, 700000), crs = "EPSG:3005")'
     else ## what this module sees of studyArea while preparing its defaults
       sprintf('sim$seen_%s <- if (is.null(sim$studyArea)) NA else sum(terra::expanse(sim$studyArea))', name)))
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
  writeSAModule(modPath, "infMod", "max(numeric(0))")     # a data-driven default that gives -Inf
  writeSAModule(modPath, "emptyMod", "numeric(0)")        # ... or nothing
  writeSAModule(modPath, "grp", childModules = 'c("vegMod", "dataMod")')
  sar <- saSquare()

  ## buffers are 20000, 5000, and NA
  ## Expect a 50 km square buffered by 20 km: 90 km wide, rounded corners
  ## Message (not warning) that NA buffer is unknown
  sa <- studyAreaFromReporting(sar, c("fireMod", "vegMod", "naMod"), path = modPath)
  expect_identical(attr(sa, "buffer"), 20000)
  expect_identical(attr(sa, "bufferFrom"), "fireMod")
  expect_true(inherits(sa, "SpatVector"))
  expect_equal(sum(terra::expanse(sa)), 50000^2 + 4 * 50000 * 20000 + pi * 20000^2, tolerance = 0.01)

  ## buffers are 20000 and `sqrt(5e5 * 1e4)`
  sa <- suppressMessages(studyAreaFromReporting(sar, c("fireMod", "callMod"), path = modPath))
  expect_identical(attr(sa, "bufferFrom"), "callMod")
  expect_equal(attr(sa, "buffer"), sqrt(5e9))

  ## buffers are 5000 and `c(1, 2)`
  ## Expect warning due to invalid buffer with length > 1
  expect_warning(sa <- suppressMessages(studyAreaFromReporting(sar, c("vegMod", "badMod"), path = modPath)),
                 "badMod.*one number")
  expect_identical(attr(sa, "buffer"), 5000)

  ## buffers are 5000, `max(numeric(0))`, absent, and NA
  ## Expect that an invalid or empty declared value, or NA, is unknown, not 0
  b <- suppressWarnings(studyAreaBuffer(c("vegMod", "infMod", "emptyMod", "naMod"), path = modPath))
  expect_identical(as.numeric(b), 5000)
  expect_identical(attr(b, "unknown"), c("infMod", "emptyMod", "naMod"))

  ## buffer is `max(numeric(0))` (-Inf)
  ## Expect warning due to invalid buffer with value <0
  expect_warning(studyAreaBuffer("infMod", path = modPath), "infMod.*buffer is unknown")

  ## buffer is `numeric(0)`
  ## Expect warning due to invalid buffer with length <0
  expect_warning(studyAreaBuffer("emptyMod", path = modPath), "emptyMod.*buffer is unknown")

  ## buffer is NA; expect no warning
  expect_silent(studyAreaBuffer("naMod", path = modPath))

  ## buffer is absent; expect no warning
  expect_silent(studyAreaBuffer("dataMod", path = modPath))

  ## buffers are taken from child modules with buffers of 5000 and absent
  expect_message(sa <- studyAreaFromReporting(sar, "grp", path = modPath),
                 "5,000 m buffer.*vegMod.*dataMod is unknown")
  expect_identical(attr(sa, "buffer"), 5000)
  b <- studyAreaBuffer("grp", path = modPath)
  expect_identical(attr(b, "unknown"), "dataMod")

  ## module has buffer of 3000 and leaves spatialExtent out of its metadata (moduleMetadata() gives list())
  ## Expect buffer without clipping
  bareDir <- file.path(modPath, "bareMod"); dir.create(bareDir)
  writeLines('defineModule(sim, list(name = "bareMod", version = list(bareMod = "0.0.1"),
    parameters = bindrows(defineParameter(".studyAreaExpectsBuffer", "numeric", 3000, 0, NA, "")),
    inputObjects = bindrows(), outputObjects = bindrows(), reqdPkgs = list()))', file.path(bareDir, "bareMod.R"))
  sa <- suppressMessages(studyAreaFromReporting(sar, "bareMod", path = modPath))
  expect_identical(attr(sa, "buffer"), 3000)

  ## modules can be found across several module paths
  modPath2 <- file.path(tmpdir, "modules2")
  writeSAModule(modPath2, "otherMod", 7000)
  b <- studyAreaBuffer(c("vegMod", "otherMod"), path = c(modPath, modPath2))
  expect_equal(as.numeric(b), 7000)
  expect_identical(attr(b, "bufferFrom"), "otherMod")

  ## expect error if module is not found
  expect_error(studyAreaBuffer("noSuchMod", path = modPath), "noSuchMod is not in")

  ## buffers are 20000 and 5000; user overrides module's 5000 buffer with value of 30000
  expect_equal(as.numeric(studyAreaBuffer(c("fireMod", "vegMod"), path = modPath,
                                          params = list(vegMod = list(.studyAreaExpectsBuffer = 30000)))), 30000)

  ## buffers are 20000 and 5000; user overrides all buffers with global parameter
  expect_equal(as.numeric(studyAreaBuffer(c("fireMod", "vegMod"), path = modPath,
                                          params = list(.globals = list(.studyAreaExpectsBuffer = 1000)))), 1000)

  ## buffers are 20000 and absent; user overrides 20000 buffer with 8000; global buffer is set to 1000
  ## the user's value for fireMod (8000) beats the user's .globals (1000);
  ## .globals doesn't reach dataMod, which doesn't declare the parameter.
  b <- studyAreaBuffer(c("fireMod", "dataMod"), path = modPath,
                       params = list(.globals = list(.studyAreaExpectsBuffer = 1000),
                                     fireMod = list(.studyAreaExpectsBuffer = 8000)))
  expect_equal(as.numeric(b), 8000)
  expect_identical(attr(b, "unknown"), "dataMod")

  # Test: buffers are 20000 and 5000; larger buffer of 20000 is manually set to 0
  sa <- suppressMessages(studyAreaFromReporting(sar, c("fireMod", "vegMod"), path = modPath,
                                                params = list(fireMod = list(.studyAreaExpectsBuffer = 0))))
  expect_identical(attr(sa, "buffer"), 5000)

  # Test: buffer is NA
  ## Expect buffer of 0 with message (not warning) that buffer is unknown
  sa <- studyAreaFromReporting(sar, c("naMod"), path = modPath)
  expect_identical(attr(sa, "buffer"), 0)
  expect_equal(sum(terra::expanse(sa)), sum(terra::expanse(sar)))

  # Test: if studyAreaReporting is an sf object, studyArea will return as an sf object
  skip_if_not_installed("sf")
  sa <- suppressMessages(studyAreaFromReporting(sf::st_as_sf(sar), "fireMod", path = modPath))
  expect_true(inherits(sa, "sf"))
})

test_that("studyArea is always one dissolved feature, also with a 0 m buffer", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "zeroMod", 0)
  writeSAModule(modPath, "fireMod", 20000)
  two <- rbind(saSquare(side = 25000), saSquare(x0 = 1225000, side = 25000))
  two$unit <- c("A", "B")
  for (m in c("zeroMod", "fireMod")) {
    sa <- suppressMessages(studyAreaFromReporting(two, m, path = modPath))
    expect_equal(nrow(sa), 1)
    expect_equal(ncol(sa), 0)
  }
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
                 "removed [0-9.]+% of the buffer")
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
  ## (or the area is outside them all): a warning, and studyArea is the buffered area, unclipped
  expect_warning(sa <- suppressMessages(studyAreaFromReporting(ll(49.1, 49.6), c("northMod", "southMod"),
                                                             path = modPath)),
                 "No part of studyAreaReporting.*not clipped")
  expect_lt(terra::ext(sa)$ymin, 49.1)
})

test_that("spatialExtent accepts country codes", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "canMod", 0, spatialExtent = '"CAN"')
  md <- moduleMetadata(module = "canMod", path = modPath)
  expect_identical(md$spatialExtent, "CAN")

  ## no outline (offline, nothing on disk): an error, as spatialExtent is a hard limit
  skip_if_not_installed("geodata")
  sar <- terra::vect("POLYGON ((-120.5 48.8, -119.5 48.8, -119.5 49.4, -120.5 49.4, -120.5 48.8))",
                     crs = "EPSG:4326")
  local({
    local_mocked_bindings(world = function(...) NULL, .package = "geodata")
    expect_error(suppressMessages(studyAreaFromReporting(sar, "canMod", path = modPath,
                                                         destinationPath = file.path(tmpdir, "offline"))),
                 "Could not get the outline of country 'CAN'")

    ## studyArea supplied too: nothing is built, so the coverage check uses the unclipped buffer
    writeSAModule(modPath, "fireMod", 20000)
    local_mocked_bindings(.studyAreaOutlinePath = function() file.path(tmpdir, "offline2"))
    sarA <- terra::project(sar, "EPSG:3005")
    expect_message(simInit(modules = c("canMod", "fireMod"), paths = list(modulePath = modPath),
                           objects = list(studyArea = terra::buffer(sarA, 25000), studyAreaReporting = sarA)),
                   "Could not get the outline.*without clipping")
  })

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

  ## entirely in the United States: a warning, not an error
  us <- terra::shift(sar, 0, -3)
  expect_warning(sa <- suppressMessages(studyAreaFromReporting(us, "canMod", path = modPath,
                                                               destinationPath = tmpdir)),
                 "No part of studyAreaReporting")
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

  ## automatic creation turned off: no studyArea, and no message about it
  withr::with_options(list(spades.studyAreaFromReporting = FALSE), {
    expect_no_message(sim <- simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                     objects = list(studyAreaReporting = sar)),
                      message = "studyArea")
  })
  expect_null(sim$studyArea)
  expect_true(is.na(sim$seen_fireMod))

  ## a user may change it: in a module's params, or for all modules in .globals
  sim <- suppressMessages(simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                  params = list(fireMod = list(.studyAreaExpectsBuffer = 1000)),
                                  objects = list(studyAreaReporting = sar)))
  expect_identical(attr(sim$studyArea, "buffer"), 5000)
  expect_identical(attr(sim$studyArea, "bufferFrom"), "vegMod")

  sim <- suppressMessages(simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                  params = list(.globals = list(.studyAreaExpectsBuffer = 30000)),
                                  objects = list(studyAreaReporting = sar)))
  expect_identical(attr(sim$studyArea, "buffer"), 30000)

  ## a module's own value wins over .globals, as in studyAreaBuffer(params = )
  sim <- suppressMessages(simInit(modules = c("fireMod", "vegMod"), paths = list(modulePath = modPath),
                                  params = list(.globals = list(.studyAreaExpectsBuffer = 1000),
                                                fireMod = list(.studyAreaExpectsBuffer = 8000)),
                                  objects = list(studyAreaReporting = sar)))
  expect_identical(attr(sim$studyArea, "buffer"), 8000)
  expect_identical(as.numeric(studyAreaBuffer(c("fireMod", "vegMod"), path = modPath,
                                              params = list(.globals = list(.studyAreaExpectsBuffer = 1000),
                                                            fireMod = list(.studyAreaExpectsBuffer = 8000)))),
                   8000)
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


  ## spades.verboseStudyArea = 0: no message, no warning, no check
  withr::with_options(list(spades.verboseStudyArea = 0), {
    msgs <- capture_messages(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                                     objects = list(studyArea = sar)))
    expect_false(any(grepl("You supplied studyArea", msgs)))
    expect_no_warning(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                              objects = list(studyArea = sar, studyAreaReporting = sar)))
    expect_no_message(studyAreaFromReporting(sar, "fireMod", path = modPath), message = "studyArea")
  })

  ## reproducible.verbose = 0 does not turn the check off
  withr::with_options(list(spades.verboseStudyArea = NULL, reproducible.verbose = 0), {
    expect_warning(simInit(modules = "fireMod", paths = list(modulePath = modPath),
                           objects = list(studyArea = sar, studyAreaReporting = sar)),
                   "does not cover")
  })
})

test_that("simInit: a module that creates studyArea, or declares no buffer", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "makerMod", 1000, createsStudyArea = TRUE)   # e.g. fireSense_ELFs
  writeSAModule(modPath, "fireMod", 20000)
  writeSAModule(modPath, "oldMod")                                    # declares nothing
  sar <- saSquare()

  expect_message(sim <- simInit(modules = c("makerMod", "fireMod"), paths = list(modulePath = modPath),
                                objects = list(studyAreaReporting = sar)),
                 "not built from studyAreaReporting: module\\(s\\) makerMod create studyArea")
  expect_null(attr(sim$studyArea, "buffer"))       # the module's, not one built by simInit

  ## a module that declares nothing: built with the largest declared buffer, and named
  expect_message(sim <- simInit(modules = c("fireMod", "oldMod"), paths = list(modulePath = modPath),
                                objects = list(studyAreaReporting = sar)),
                 "20,000 m buffer.*fireMod.*oldMod is unknown")
  expect_identical(attr(sim$studyArea, "buffer"), 20000)

  ## nothing known above 0: still says it built studyArea, and names the unknown module
  writeSAModule(modPath, "zeroMod", 0)
  expect_message(sim <- simInit(modules = c("zeroMod", "oldMod"), paths = list(modulePath = modPath),
                                objects = list(studyAreaReporting = sar)),
                 "plus a 0 m buffer \\(no module declares a buffer above 0\\).*oldMod is unknown")
  expect_identical(attr(sim$studyArea, "buffer"), 0)

  ## no module declares a buffer (an existing project): nothing built, nothing said
  msgs <- capture_messages(sim <- simInit(modules = "oldMod", paths = list(modulePath = modPath),
                                          objects = list(studyAreaReporting = sar)))
  expect_false(any(grepl("studyArea", msgs)))
  expect_null(sim$studyArea)

  ## studyArea only, with a module of unknown buffer: "at least"
  expect_message(simInit(modules = c("fireMod", "oldMod"), paths = list(modulePath = modPath),
                         objects = list(studyArea = sar)),
                 "at least 20,000 m.*oldMod is unknown")
})

test_that("simInit keeps a studyArea that comes through inputs or alreadyRun", {
  testInit("terra")
  modPath <- file.path(tmpdir, "modules")
  writeSAModule(modPath, "fireMod", 20000)
  sar <- saSquare()
  mine <- terra::buffer(sar, 30000)

  f <- file.path(tmpdir, "studyArea.gpkg")
  terra::writeVector(mine, f, overwrite = TRUE)
  sim <- simInit(modules = "fireMod", paths = list(modulePath = modPath),
                 objects = list(studyAreaReporting = sar),
                 inputs = data.frame(objectName = "studyArea", file = f, fun = "terra::vect",
                                     stringsAsFactors = FALSE))
  expect_null(attr(sim$studyArea, "buffer"))
  expect_equal(sum(terra::expanse(sim$studyArea)), sum(terra::expanse(mine)), tolerance = 1e-6)

  ## an earlier run whose module made studyArea (a 150 km square)
  writeSAModule(modPath, "makerMod", createsStudyArea = TRUE)
  prev <- spades(simInit(modules = "makerMod", paths = list(modulePath = modPath)))
  mine <- prev$studyArea
  sim <- simInit(modules = "fireMod", paths = list(modulePath = modPath),
                 objects = list(studyAreaReporting = sar), alreadyRun = list(sim = prev))
  expect_null(attr(sim$studyArea, "buffer"))
  expect_equal(sum(terra::expanse(sim$studyArea)), sum(terra::expanse(mine)), tolerance = 1e-6)
})

test_that("simInit with no modules accepts studyAreaReporting and studyArea", {
  ## simInit() with no modules leaves sim@depends@dependencies as list(NULL)
  testInit("terra")
  sar <- saSquare()
  sim <- simInit(objects = list(studyAreaReporting = sar))
  expect_true(is(sim, "simList"))
  expect_null(sim$studyArea)
  expect_true(is(simInit(objects = list(studyArea = sar)), "simList"))
  expect_no_warning(sim <- simInit(objects = list(studyArea = sar, studyAreaReporting = sar)))
  expect_true(is(sim, "simList"))
})
