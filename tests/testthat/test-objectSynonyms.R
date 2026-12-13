skip_on_cran() # slow: keeps the CRAN check under its 10-minute limit

test_that("test objectSynonyms", {
  testInit(sampleModReqdPkgs, opts = list(spades.useRequire = FALSE))
  sim <- simInit()

  sim$age <- 1:10
  sim <- objectSynonyms(sim, list(c("age", "ageMap", "age2")))

  expect_true(identical(sim$ageMap, sim$age))
  sim$age <- 4
  expect_true(identical(sim$ageMap, sim$age))
  sim$ageMap <- 2:5
  sim$ageMap[3] <- 11
  expect_true(identical(sim$ageMap, sim$age))

  # Check maintenance
  set.seed(123)
  times <- list(start = 1, end = 2)
  params <- list(
    .globals = list(burnStats = "npixelsburned", stackName = "landscape"),
    caribouMovement = list(N = 3),
    randomLandscapes = list(inRAM = TRUE, nx = 15, ny = 15)
  )
  modules <- list("randomLandscapes", "caribouMovement")
  paths <- list(modulePath = getSampleModules(tmpdir))

  sim <- simInit(times, params, modules, objects = list(), paths)
  sim <- objectSynonyms(sim, list(c("caribou", "caribouObj")))

  simOut <- spades(sim, .plots = NA, debug = FALSE)
  expect_true(identical(simOut$caribou, simOut$caribouObj))
  simOut$caribou$x1[2] <- 20
  expect_true(identical(simOut$caribou, simOut$caribouObj))
  expect_true(bindingIsActive("caribouObj", simOut))
  expect_false(bindingIsActive("caribou", simOut))

  # Test more complex "merge"
  sim <- simInit()
  os <- list(c("age", "ageMap"), c("vegMap", "veg"), c("studyArea", "studyArea2"))
  os2 <- list(c("ageMap", "timeSinceFire", "tsf"),
              c("systime", "systime2"),
              c("vegMap", "veg"))
  sim <- objectSynonyms(sim, os)
  expect_true(length(sim[[objSynName]]) == length(os))
  sim <- objectSynonyms(sim, os2)

  expect_true(length(sim[[objSynName]]) == 4)
  expect_true(identical(sim[[objSynName]][[2]], unique(c(os[[1]], os2[[1]]))))

  e <- new.env(parent = emptyenv())
  e <- objectSynonyms(e, list(c("age", "ageMap")))
  expect_true(is.null(e$age))
  rm("age", envir = e)
  expect_true(is.null(e$age))
  expect_warning(e$ageMap)

  # Test simInit for .inputObjects
  newModule("test", tmpdir, open = FALSE)
  cat(file = file.path(tmpdir, "test", "test.R"), '
      defineModule(sim, list(
      name = "test",
      description = "insert module description here",
      keywords = c("insert key words here"),
      authors = person(c("Eliot", "J", "B"), "McIntire", email = "eliot.mcintire@nrcan-rncan.gc.ca", role = c("aut", "cre")),
      childModules = character(0),
      version = list(SpaDES.core = "0.1.0", test = "0.0.1"),
      spatialExtent = terra::ext(rep(0, 4)),
      timeframe = as.POSIXlt(c(NA, NA)),
      timeunit = "second",
      citation = list("citation.bib"),
      documentation = list("README.md", "test.Rmd"),
      reqdPkgs = list(),
      parameters = rbind(
        defineParameter(".useCache", "character", ".inputObjects", NA, NA, "")
      ),
      inputObjects = bindrows(
        expectsInput("age", "numeric", ""),
        expectsInput("ageMap", "numeric", ""),
        expectsInput("worked", "numeric", ""),
        expectsInput("age2", "numeric", "") # need a dummy one that isn not supplied in simInit below
      ),
      outputObjects = bindrows(
      )
      ))

      doEvent.test = function(sim, eventTime, eventType, debug = FALSE) {
      switch(
      eventType,
      init = {
      #sim$dp <- dataPath(sim)
      sim <- scheduleEvent(sim, sim@simtimes$current+1, "test", "event1")
      },
      event1 = {
      sim <- scheduleEvent(sim, sim@simtimes$current+1, "test", "event1")
      })
      return(invisible(sim))
      }

      .inputObjects <- function(sim) {
        if (suppliedElsewhere("ageMap", sim)) {
                sim$worked <- TRUE
        }
        sim
      }
      ', fill = TRUE)
  modules <- "test"
  sim <- simInit(times, params, modules = modules,
                 objects = list(age = 1, vegMap = 2, studyArea = 3, objectSynonyms = os),
                 paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_true(isTRUE(sim$worked))

  sim <- Cache(simInit, times, params, modules = modules,
               objects = list(age = 1, vegMap = 2, studyArea = 3, objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_true(isTRUE(sim$worked))

  sim <- Cache(simInit, times, params, modules = modules,
               objects = list(age = 1, vegMap = 2, studyArea = 3, objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_true(isTRUE(sim$worked))

  # test simInitAndSpades with Caching/memoising with objects
  sim <- Cache(simInitAndSpades, times, params, modules = modules,
               objects = list(age = 1, vegMap = 2, studyArea = 3, objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_true(isTRUE(sim$worked))

  sim <- Cache(simInitAndSpades, times, params, modules = modules,
               objects = list(age = 1, vegMap = 2, studyArea = 3, objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_true(isTRUE(sim$worked))

  # On June 20, 2023, the final expectation was changed to false from true because it seems
  #   correct that sim$worked should not be TRUE -- ageMap is not going to suppliedElsewhere
  # test simInitAndSpades with Caching/memoising with NULL objects in the active bindings
  sim <- Cache(simInitAndSpades, times, params, modules = modules,
               objects = list(objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_false(isTRUE(sim$worked))

  sim <- Cache(simInitAndSpades, times, params, modules = modules,
               objects = list(objectSynonyms = os),
               paths = list(modulePath = tmpdir))
  expect_equal(sim$age, sim$ageMap)
  expect_equal(sim$veg, sim$vegMap)
  expect_equal(sim$studyArea, sim$studyArea2)
  expect_false(isTRUE(sim$worked))
})

test_that("a synonym added by a cached event survives a cache hit", {
  ## the sim already has a synonym (from simInit); a module's cached init adds another
  testInit(opts = list(spades.useRequire = FALSE))
  modPath <- file.path(tmpdir, "modules")
  dir.create(file.path(modPath, "synmod"), recursive = TRUE)
  cat(file = file.path(modPath, "synmod", "synmod.R"), '
defineModule(sim, list(
  name = "synmod", description = "", keywords = "", authors = person("A", "B"),
  childModules = character(0), version = list(synmod = "0.0.1"),
  timeframe = as.POSIXlt(c(NA, NA)), timeunit = "year", citation = list(),
  documentation = list(), reqdPkgs = list(),
  parameters = bindrows(defineParameter(".useCache", "character", "init", NA, NA, "")),
  inputObjects = bindrows(expectsInput("canon", "numeric", ""), expectsInput("alias", "numeric", "")),
  outputObjects = bindrows(createsOutput("other", "numeric", ""))
))
doEvent.synmod <- function(sim, eventTime, eventType) {
  if (eventType == "init") {
    sim <- objectSynonyms(sim, list(c("canon", "alias")))
    sim$other <- 1
  }
  invisible(sim)
}
')
  for (i in 1:2) { # 1: cache miss; 2: cache hit
    sim <- simInit(times = list(start = 0, end = 1), modules = "synmod",
                   objects = list(canon = 5, x = 1, objectSynonyms = list(c("x", "y"))),
                   paths = list(modulePath = modPath, cachePath = tmpCache))
    sim <- spades(sim)
    expect_identical(sim$alias, 5)
    expect_true(bindingIsActive("alias", envir(sim)))
    expect_identical(sim$y, 1)
  }
})
