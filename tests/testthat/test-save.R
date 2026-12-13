skip_on_cran() # slow: keeps the CRAN check under its 10-minute limit

test_that("saving files (and memoryUse)", {
  skip_on_cran()
  # skip_on_os("windows") ## TODO: memoryUse() hanging on windows
  skip_on_covr() ## issue with memoryUseSetup

  testInit(smcc = FALSE, opts = list("spades.memoryUseInterval" = 0.1),
           c(sampleModReqdPkgs, "future", "future.callr"))

  origPlan <- future::plan()
  if (is(origPlan, "sequential")) {
    pl <- suppressWarnings(future::plan("multisession", workers = 2)) ## suppressed for checks in Rstudio
  }

  on.exit({
    future::plan(origPlan)
  }, add = TRUE)

  times <- list(start = 0, end = 6, "month")
  parameters <- list(
    .globals = list(stackName = "landscape"),
    caribouMovement = list(
      .plotInitialTime = NA, torus = TRUE, .saveObjects = "caribou",
      .saveInitialTime = 1, .saveInterval = 1
    ),
    randomLandscapes = list(.plotInitialTime = NA, nx = 5, ny = 5)
  )

  outputs <- data.frame(
    expand.grid(objectName = c("caribou", "landscape"),
                saveTime = 1:1,
                stringsAsFactors = FALSE)
  )

  modules <- list("randomLandscapes", "caribouMovement")
  paths <- list(
    modulePath = getSampleModules(tmpdir),
    outputPath = tmpdir
  )

  mySim <- simInit(times = times, params = parameters, modules = modules,
                   paths = paths, outputs = outputs)

  mess <- capture_messages({
    mySim <- spades(mySim)
  })

  cc <- ongoingMemoryThisPid(0.2, interval = 0.1)
  expect_true(file.exists(cc))
  ff <- fread(cc)
  expect_true(NROW(ff) > 0)

  options("spades.memoryUseInterval" = 0)
  outputFile <- mySim$.memoryUse$filename
  expect_false(file.exists(outputFile))
  obj <- mySim$.memoryUse$obj
  expect_true(NROW(obj) > 0)
  aa <- memoryUse(mySim)
  expect_true(NROW(aa) > 0)

  a <- memoryUseThisSession()
  expect_true(is.numeric(a))

  # test spades-level mechanism
  expect_true(file.exists(file.path(tmpdir, "caribou_month1.rds")))
  expect_false(file.exists(file.path(tmpdir, "landscape_month2.rds")))

  # test module-level mechanism
  expect_true(file.exists(file.path(tmpdir, "caribou_month3.rds")))
  expect_true(file.exists(file.path(tmpdir, "caribou_month5.rds")))

  outputs <- data.frame(
    expand.grid(objectName = c("caribou", "landscape")),
    stringsAsFactors = FALSE
  )
  times <- list(start = 0, end = 1, "month")
  parameters <- list(
    .globals = list(stackName = "landscape"),
    caribouMovement = list(.plotInitialTime = NA),
    randomLandscapes = list(.plotInitialTime = NA, nx = 5, ny = 5)
  )
  mySim <- simInit(times = times, params = parameters, modules = modules,
                   paths = paths, outputs = outputs)

  mySim <- spades(mySim)

  # test that if no save times are stated, then it is at end time
  expect_true(file.exists(file.path(tmpdir, "caribou_month1.rds")))
  expect_true(file.exists(file.path(tmpdir, "landscape_month1.rds")))
  rm(mySim)

  # test when filename has a dot
  tmpdir <- paste0(tmpdir, ".sdfd.lkjlll")

  outputs <- data.frame(
    expand.grid(objectName = c("caribou", "landscape")),
    stringsAsFactors = FALSE
  )
  paths$outputPath <- tmpdir

  times <- list(start = 0, end = 1, "month")
  parameters <- list(
    .globals = list(stackName = "landscape"),
    caribouMovement = list(.plotInitialTime = NA),
    randomLandscapes = list(.plotInitialTime = NA, nx = 5, ny = 5)
  )
  mySim <- simInit(times = times, params = parameters, modules = modules,
                   paths = paths, outputs = outputs)

  mySim <- spades(mySim)

  # test that if no save times are stated, then it is at end time
  expect_true(file.exists(file.path(tmpdir, "caribou_month1.rds")))
  expect_true(file.exists(file.path(tmpdir, "landscape_month1.rds")))
  rm(mySim)
})

test_that("saving csv files works correctly", {
  testInit(smcc = FALSE)

   tempObj <- 1:10
   tempObj2 <- paste("val", 1:10)
   df1 <- data.frame(col1 = tempObj, col2 = tempObj2)
   sim <- simInit(objects = c("tempObj", "tempObj2", "df1"),
                  paths = list(outputPath = tmpdir))
   outs <- data.frame(
        objectName = c(rep("tempObj", 2), rep("tempObj2", 3), "df1"),
        saveTime = c(c(1, 4), c(2, 6, 7), end(sim)),
        eventPriority = c(2:7),
        fun = c(rep("saveRDS", 5), "write.csv"),
        package = c(rep("base", 5), "utils"),
        stringsAsFactors = FALSE)
   outputs(sim) <- outs
   # since write.csv has a default of adding a column, x, with rownames, must add additional
   #   argument for 6th row in data.frame (corresponding to the write.csv function)
   sim2 <- Copy(sim)
   outputArgs(sim2)[[6]] <- list(row.names = FALSE)
   sim2 <- spades(sim2)
   outputs(sim2)
   completes <- completed(sim2)
   expect_true("eventPriority" %in% colnames(completes))
   expect_true(all(
     completes[eventType != "init"]$eventPriority == outs[order(outs$saveTime), ]$eventPriority
   ))

   # read one back in just to test it all worked as planned
   newObj <- read.csv(dir(tmpdir, pattern = "year10.csv", full.name = TRUE))
   expect_true(identical(df1, newObj))

   # Confirm that arguments are actually being passed in by changing row.names to TRUE
   sim2 <- Copy(sim)
   outputArgs(sim2)[[6]] <- list(row.names = TRUE)
   sim2 <- spades(sim2)
   outputs(sim2)
   # read one back in just to test it all worked as planned
   newObj <- read.csv(dir(tmpdir, pattern = "year10.csv", full.name = TRUE))
   expect_false(identical(df1, newObj))
})

test_that("saveSimList works correctly", {
  skip_if_not_installed("archive")

  testInit(
    sampleModReqdPkgs,
    tmpFileExt = c("grd", "qs2", "qs2", "tif", "", "", "grd", "rds"),
    opts = list(reproducible.verbose = 0)
  )
  unlink(tmpfile[5])
  unlink(tmpfile[6])
  mapPath <- getMapPath(tmpdir)
  modules <- getSampleModules(tmpdir)

  modulePath <- checkPath(file.path(tmpdir, "modules"), create = TRUE)
  inputPath <- checkPath(file.path(tmpdir, "inputs"), create = TRUE)
  outputPath <- checkPath(file.path(tmpdir, "outputs"), create = TRUE)
  cachePath <- checkPath(file.path(tmpdir, "cache"), create = TRUE)

  linkOrCopy(dir(mapPath, full.names = TRUE), file.path(modulePath, dir(mapPath)))
  linkOrCopy(dir(modules, recursive = TRUE, full.names = TRUE),
             file.path(modulePath, dir(modules, recursive = TRUE)))

  times <- list(start = 0, end = 1)
  parameters <- list(
    .globals = list(stackName = "landscape"),
    caribouMovement = list(.plotInitialTime = NA_integer_),
    randomLandscapes = list(.plotInitialTime = NA_integer_, nx = 20, ny = 20)
  )

  modules <- list("randomLandscapes", "caribouMovement")
  paths <- list(
    cachePath = cachePath,
    modulePath = modulePath,
    inputPath = inputPath,
    outputPath = outputPath
  )

  mySim <- simInit(
    times = times,
    params = parameters,
    modules = modules,
    paths = paths,
    outputs = data.frame(objectName = "landscape", saveTime = times$end)
  ) |>
    spades()
  mySim$landscape[] <- round(mySim$landscape[], 3) # after saving, these come back different, unless rounded
  mySim$landscape <- terra::writeRaster(mySim$landscape, filename = tmpfile[1], overwrite = TRUE, datatype = "FLT4S")
  mySim$habitatQuality <- terra::writeRaster(mySim$landscape, filename = tmpfile[7], overwrite = TRUE)

  ## test using qs2
  saveSimList(mySim, filename = tmpfile[2]) ## keeps file-backings

  sim <- loadSimList(file = tmpfile[2], projectPath = tmpCache)
  expect_true(all(basename(Filenames(sim)) %in% basename(Filenames(mySim))))

  expect_true(is.numeric(sim$landscape$DEM[]))

  ## test using rds
  saveSimList(mySim, filename = tmpfile[8])
  fnsOrig <- Filenames(mySim)
  pthsOrig <- paths(mySim)
  rm(mySim)
  unlink(fnsOrig)
  ## `paths = pthsOrig` points the sim back at tmpdir, so the backing files that
  ## `unlink(fnsOrig)` just removed have to be restored there too -- i.e.
  ## projectPath must agree with the paths being supplied. This used to pass with
  ## projectPath = tmpCache only because archiveExtract() ignored its `exdir` and
  ## extracted into the working directory, which happened to be tmpdir.
  sim <- loadSimList(file = tmpfile[8], projectPath = tmpdir, paths = pthsOrig)
  expect_true(is.numeric(sim$landscape$DEM[]))
  expect_true(all(Filenames(sim) %in% fnsOrig))
  sim$landscape[] <- sim$landscape[]
  sim$habitatQuality[] <- sim$habitatQuality[]

  ## Now put it back to disk for subsequent test
  # sim$landscape[] <- sim$landscape[]
  # sim$habitatQuality[] <- sim$habitatQuality[]
  unlink(c(tmpfile[1], paste0(tools::file_path_sans_ext(tmpfile[1]), ".gri"))) ## needed because of hardlink shenanigans
  unlink(c(tmpfile[7], paste0(tools::file_path_sans_ext(tmpfile[7]), ".gri"))) ## needed because of hardlink shenanigans
  sim$landscape <- terra::writeRaster(sim$landscape, filename = tmpfile[1])
  sim$habitatQuality <- terra::writeRaster(sim$habitatQuality, filename = tmpfile[7])
  ## grd format doesn't get minmax right especially with terra -- can't fix it with terra

  ## The terra pointers with grd files make comparisons wrong
  # mySim$habitatQuality <- rasterToMemory(mySim$habitatQuality)
  # mySim$landscape <- rasterToMemory(mySim$landscape)
  # sim$habitatQuality <- rasterToMemory(sim$habitatQuality)
  # sim$landscape <- rasterToMemory(sim$landscape)
  #
  # expect_true(all.equal(mySim, sim, check.environment = FALSE))

  ## Now try to keep filename intact
  # mySim$landscape <- writeRaster(mySim$landscape, filename = tmpfile[1], overwrite = TRUE)
  # mySim$habitatQuality <- writeRaster(mySim$landscape, filename = tmpfile[7], overwrite = TRUE)

  ## loses the raster landscape
  saveSimList(sim, filename = tmpfile[3])
  simLoaded <- loadSimList(file = tmpfile[3])
  expect_equivalent(
    gsub("\\_[[:digit:]]{1,2}$", "", checkPath(Filenames(simLoaded$landscape, allowMultiple = FALSE))),
    tmpfile[1])
  expect_true(bindingIsActive("mod", simLoaded@.xData[[dotMods]]$caribouMovement)) ## TODO: fails?

  mySim <- simLoaded
  # Now keep as file-backed, but change name
  saveSimList(mySim, filename = tmpfile[3])

  sim <- loadSimList(file = tmpfile[3])
  fns <- Filenames(sim, allowMultiple = FALSE)
  # different filenames
  expect_false(identical(gsub("\\_.", "", checkPath(fns)), tmpfile[c(7, 1)]))
  #  but same basenames
  expect_true(identical(basename(gsub("\\_.", "", checkPath(fns))), basename(tmpfile[c(7, 1)])))

  # delete all grd/gri files
  file.remove(dir(dirname(tmpfile[c(1)]), pattern = ".gr.$", full.names = TRUE))
  # rm(mySim)

  assign("a", 1, envir = mySim@.xData[[dotObjs]]$caribouMovement)
  assign("a", 2, envir = sim@.xData[[dotObjs]]$caribouMovement)

  expect_true(bindingIsActive("mod", sim@.xData[[dotMods]]$caribouMovement)) ## TODO: fails?
  # test file-backed raster is gone
  expect_error(mySim$landscape$DEM[])
})

test_that("saveSimList with file backed objs", {
  skip_if_not_installed("archive")

  testInit(sampleModReqdPkgs, tmpFileExt = c("zip", "grd", "tif", "tif", "tif", "grd", "qs2"))
  mapPath <- getMapPath(tmpdir)
  modules <- getSampleModules(tmpdir)

  modulePath <- checkPath(file.path(tmpdir, "modules"), create = TRUE)
  inputPath <- checkPath(file.path(tmpdir, "inputs"), create = TRUE)
  outputPath <- file.path(tmpdir, "outputs") ## don't create; will symlink on Unix-alike

  tmpfile[-1] <- file.path(outputPath, basename(tmpfile[-1]))

  if (identical(tolower(.Platform$OS.type), "windows")) {
    ## don't use symlink on Windows
    checkPath(outputPath, create = TRUE)
    expect_true(dir.exists(outputPath))
  } else {
    ## use symlink if not Windows
    linkedDir <- checkPath(file.path(tempdir(), "SpaDES.core_tests", .rndstr(1)), create = TRUE)
    file.symlink(linkedDir, outputPath)
    expect_true(dir.exists(outputPath))
    expect_identical(Sys.readlink(outputPath), linkedDir)
  }

  expect_true(
    all(linkOrCopy(dir(mapPath, full.names = TRUE), file.path(modulePath, dir(mapPath))))
  )
  expect_true(
    all(linkOrCopy(dir(modules, recursive = TRUE, full.names = TRUE),
                   file.path(modulePath, dir(modules, recursive = TRUE))))
  )

  times <- list(start = 0, end = 5)
  parameters <- list(
    .globals = list(stackName = "landscape"),
    caribouMovement = list(.plotInitialTime = NA_integer_),
    randomLandscapes = list(.plotInitialTime = NA_integer_, nx = 20, ny = 20)
  )

  modules <- list("randomLandscapes", "caribouMovement")
  ## Set cachePath explicitly, inside tmpdir. Without it the `simList` inherits
  ## the global `reproducible.cachePath`, which points outside `projectPath`
  ## (at another test's temp dir). saveSimList() then stores it as "../../..",
  ## and because this test reloads under a *different* projectPath (newTmpdir),
  ## that walks back out and loadSimList() creates a stray directory there --
  ## which R CMD check reports as "detritus in the temp directory".
  paths <- list(
    cachePath = checkPath(file.path(tmpdir, "cache"), create = TRUE),
    modulePath = modulePath,
    inputPath = inputPath,
    outputPath = outputPath
  )

  mySim <- simInit(times = times, params = parameters, modules = modules, paths = paths,
                   outputs = data.frame(objectName = "landscape",
                                        saveTime = seq(times$start, times$end)))
  mySim <- spades(mySim, debug = FALSE)

  Map(nam = names(mySim$landscape), i = seq(nlyr(mySim$landscape)), function(nam, i) {
    coltab(mySim$landscape[[nam]]) <- NULL ## can't use colour table with FLT4S (#261)
    mySim$landscape[[nam]] <- terra::writeRaster(mySim$landscape[[nam]], tmpfile[i + 1], datatype = "FLT4S")
  })

  ## with file backed
  if (identical(tolower(.Platform$OS.type), "windows")) {
    ## don't use symlink on Windows
    saveSimList(mySim, filename = tmpfile[1], verbose = FALSE)
  } else {
    saveSimList(mySim, filename = tmpfile[1], verbose = FALSE, symlinks = list(outputPath = "outputs"))
  }

  newTmpdir <- normPath(withr::local_tempdir(file.path("newTmp")))
  withr::local_dir(newTmpdir)
  mySimOut <- loadSimList(tmpfile[1])

  ## all files except .grd.aux.xml files are copied
  expect_true(all(grep("[.]grd[.]aux[.]xml$", dir(outputPath), invert = TRUE, value = TRUE) %in%
                    dir(outputPath(mySimOut))))
  expect_true(all(grep("[.]grd[.]aux[.]xml$", dir(outputPath(mySim)), invert = TRUE, value = TRUE) %in%
                    dir(outputPath(mySimOut))))

  # convert to matrix for all.equal --> the two objects have different paths now
  mySim$landscape <- mySim$landscape[]
  mySimOut$landscape <- mySimOut$landscape[]
  expect_equivalent(mySim, mySimOut)

  if (exists("linkedDir"))
    unlink(linkedDir, recursive = TRUE)
})

test_that("registerOutputs", {
  testInit()
  sim <- simInit()
  tf <- reproducible::tempfile2(fileext = ".tif")
  tf2 <- reproducible::tempfile2(fileext = ".tif")
  sim <- registerOutputs(sim, filename = c(tf, tf2))
  odf <- outputs(sim)
  expect_true(all(odf$file %in% c(tf, tf2)))

  newModule("test", tmpdir, open = FALSE)
  cat(file = file.path(tmpdir, "test", "test.R"),'
      defineModule(sim, list(
      name = "test",
      description = "insert module description here",
      keywords = c("insert key words here"),
      authors = person(c("Eliot", "J", "B"), "McIntire", email = "eliot.mcintire@nrcan-rncan.gc.ca", role = c("aut", "cre")),
      childModules = character(0),
      version = list(SpaDES.core = "0.1.0", test = "0.0.1"),
      spatialExtent = terra::ext(rep(0, 4)),
      timeframe = as.POSIXlt(c(NA, NA)),
      timeunit = "year",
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

      tf <- tempfile2(tempdir = outputPath(sim), fileext = ".rds")
      tf2 <- tempfile2(tempdir = outputPath(sim), fileext = ".rds")
      tf3 <- tempfile2(tempdir = outputPath(sim), fileext = ".rds")

      sim <- saveRDS(sim$age, file = tf) |> registerOutputs(filename = tf)
      sim <- registerOutputs(filename = saveRDS(sim$age, file = tf2))
      sim <- saveRDS(sim$age, file = tf3) |> registerOutputs()

      sim <- scheduleEvent(sim, time(sim) + 1, "test", "event1")
      },
      event1 = {
      tf4 <- tempfile2(tempdir = outputPath(sim), fileext = ".qs2")
      sim <- qs2::qs_save(sim$age, file = tf4) |> registerOutputs()

      tf5 <- tempfile2(tempdir = outputPath(sim), fileext = ".png")
      png(tf5)
      plot(1:10, runif(10))
      dev.off()
      sim <- registerOutputs(tf5)

      sim <- scheduleEvent(sim, time(sim)+1, "test", "event1")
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

  # Error in `grepl(pattern = paste0("^", outputPath(sim)), sim@outputs$file)`: invalid regular expression '^D:\temp\2026_01_08_20_10_17_18332\RtmpW6Jgha/SpaDES/outputs', reason 'Invalid back reference'
  sim <- simInit(times = list(start = 0, end = 2, timeunit = "year"),
                 modules = modules,
                 objects = list(age = 1, vegMap = 2, studyArea = 3),
                 outputs = data.frame(
                   objectName = "vegMap",
                   saveTime = 2,
                   fun = "saveRDS",
                   package = "base",
                   file = "vegMap.rds",
                   stringsAsFactors = FALSE
                  ),
                 paths = list(modulePath = tmpdir))
  sim <- spades(sim)
  expect_equal(NROW(outputs(sim)$file), 8)
  expect_true(all(file.exists(outputs(sim)$file)))
})

## ---------------------------------------------------------------------------
## outputs<- appends "_<timeunit><saveTime>" to filenames it generates. Two ways
## that used to go wrong, both silent:
##
##   * a row registered by registerOutputs() names a file the module has ALREADY
##     written; renaming it left outputs(sim)$file pointing at nothing;
##   * "already stamped?" was grepl(unit, file) over the WHOLE path, so any
##     directory containing the unit (".../1991-2020_yearly/") suppressed the
##     stamp, while a plain basename got stamped regardless.
## ---------------------------------------------------------------------------

test_that("outputs<- still stamps a filename it generates itself", {
  td <- normPath(withr::local_tempdir())
  sim <- suppressMessages(simInit(times = list(start = 0, end = 3020),
                                  paths = list(outputPath = td)))
  outputs(sim) <- data.frame(objectName = "cohortData", saveTime = 3020)
  expect_identical(basename(outputs(sim)$file), "cohortData_year3020.rds")
})

test_that("registerOutputs() rows all survive an event cache hit", {
  skip_on_cran()
  testInit("terra")
  modName <- "regOutsCached"
  dir.create(file.path(tmpdir, modName), recursive = TRUE, showWarnings = FALSE)
  writeLines(con = file.path(tmpdir, modName, paste0(modName, ".R")), '
defineModule(sim, list(name = "regOutsCached", description = "", keywords = "",
  authors = person("A", "B", email = "a@b.com", role = c("aut", "cre")),
  childModules = character(0), version = list(regOutsCached = "0.0.1"),
  spatialExtent = terra::ext(rep(0, 4)), timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year", citation = list(), documentation = list(), reqdPkgs = list(),
  parameters = rbind(defineParameter(".useCache", "character", "init", NA, NA, "")),
  inputObjects = bindrows(), outputObjects = bindrows()))

doEvent.regOutsCached <- function(sim, eventTime, eventType, debug = FALSE) {
  switch(eventType, init = {
    cat("ran\\n", file = file.path(outputPath(sim), "ranCount.txt"), append = TRUE)
    for (nm in c("first", "second")) {
      f <- file.path(outputPath(sim), paste0(nm, ".rds"))
      saveRDS(nm, f)
      sim <- registerOutputs(filename = f, sim = sim)
    }
  })
  invisible(sim)
}
')
  outPath <- file.path(tmpdir, "out")
  runIt <- function() simInitAndSpades(times = list(start = 0, end = 0), modules = modName,
    paths = list(modulePath = tmpdir, cachePath = tmpCache, outputPath = outPath))
  cold <- runIt()
  warm <- runIt()
  ## the second run really was a cache hit: init did not run again
  expect_length(readLines(file.path(outPath, "ranCount.txt")), 1L)
  expect_setequal(basename(outputs(cold)$file), c("first.rds", "second.rds"))
  ## both rows are restored, although they differ only by `file`
  expect_setequal(basename(outputs(warm)$file), c("first.rds", "second.rds"))
})

test_that(".mergeCachedOutputs() keeps rows that differ by file, and one row per file across outputPaths", {
  testInit()
  empty <- simInit()@outputs
  local <- outputsAppend(empty, saveTime = 1, file = "/local/out/a.rds")
  cached <- outputsAppend(outputsAppend(empty, saveTime = 1, file = "/other/out/a.rds"),
                          saveTime = 1, file = "/other/out/b.rds")
  merged <- .mergeCachedOutputs(local, cached)
  ## a.rds once (the same file under another outputPath), b.rds kept
  expect_equal(sort(basename(merged$file)), c("a.rds", "b.rds"))
  ## the local copy of a.rds wins
  expect_true(any(grepl("^/local/", merged$file[basename(merged$file) == "a.rds"])))
  expect_false(any(grepl("^/other/out/a", merged$file)))
})

test_that("outputs<- does not rename a file registerOutputs() already wrote", {
  td <- normPath(withr::local_tempdir())
  sim <- suppressMessages(simInit(times = list(start = 0, end = 3020),
                                  paths = list(outputPath = td)))
  f <- file.path(outputPath(sim), "fireSense_burnSummary.csv")
  writeLines("a,b", f)
  sim <- registerOutputs(f, sim)

  ## the row must name the file that exists, not a synthesised one
  expect_identical(basename(outputs(sim)$file), "fireSense_burnSummary.csv")
  expect_true(all(file.exists(outputs(sim)$file)))
})

test_that("outputs<- does not double-stamp an already-stamped basename", {
  td <- normPath(withr::local_tempdir())
  sim <- suppressMessages(simInit(times = list(start = 0, end = 3020),
                                  paths = list(outputPath = td)))
  outputs(sim) <- data.frame(objectName = "burnMap", saveTime = 3020,
                             file = file.path(td, "burnMap_year3020.tif"),
                             fun = "writeRaster", package = "terra")
  expect_identical(basename(outputs(sim)$file), "burnMap_year3020.tif")
})

test_that("the timeunit appearing in a DIRECTORY does not suppress the stamp", {
  ## the old grepl(unit, <whole path>) test made this a false positive
  td <- normPath(withr::local_tempdir())
  d <- file.path(td, "1991-2020_yearly"); dir.create(d, recursive = TRUE)
  sim <- suppressMessages(simInit(times = list(start = 0, end = 3020),
                                  paths = list(outputPath = d)))
  outputs(sim) <- data.frame(objectName = "cohortData", saveTime = 3020)
  expect_true(grepl("year", dirname(outputs(sim)$file)))       # unit is in the dir
  expect_identical(basename(outputs(sim)$file), "cohortData_year3020.rds")
})

test_that("saveFiles() writes terra objects to .rds that can be read back", {
  skip_if_not_installed("terra")
  testInit(smcc = FALSE)

  r <- terra::rast(terra::ext(0, 3, 0, 2), res = 1, vals = 1:6)
  v <- terra::vect(cbind(x = 1:3, y = 3:1))
  tif <- file.path(tmpdir, "rOnDisk.tif")
  terra::writeRaster(r, tif)
  rDisk <- terra::rast(tif)
  lst <- list(r = r, v = v, n = 1)
  sim <- simInit(times = list(start = 0, end = 1),
                 objects = list(r = r, v = v, lst = lst, rDisk = rDisk),
                 paths = list(outputPath = tmpdir))
  outputs(sim) <- data.frame(objectName = c("r", "v", "lst", "rDisk"), saveTime = 1,
                             fun = "saveRDS", package = "base")
  sim <- spades(sim, .plots = NA)

  files <- outputs(sim)$file
  expect_true(all(file.exists(files)))
  expect_true(all(grepl("\\.rds$", files)))
  readBack <- function(f) reproducible::.unwrap(readRDS(f), filebackedPath = dirname(f))

  rBack <- readBack(files[1])
  expect_s4_class(rBack, "SpatRaster")
  expect_equal(terra::values(rBack)[, 1], 1:6)
  vBack <- readBack(files[2])
  expect_s4_class(vBack, "SpatVector")
  expect_equal(terra::crds(vBack)[, "x"], 1:3, ignore_attr = TRUE)
  lstBack <- readBack(files[3])
  expect_equal(terra::values(lstBack$r)[, 1], 1:6)
  expect_s4_class(lstBack$v, "SpatVector")
  expect_identical(lstBack$n, 1)

  unlink(tif) ## file-backed: the saved .rds must not depend on the original file
  rDiskBack <- readBack(files[4])
  expect_equal(terra::values(rDiskBack)[, 1], 1:6)

  ## and they load as inputs, unwrapped
  sim2 <- simInit(inputs = data.frame(file = files[1:3], objectName = c("rIn", "vIn", "lIn"),
                                      loadTime = 0),
                  paths = list(outputPath = tmpdir))
  expect_equal(terra::values(sim2$rIn)[, 1], 1:6)
  expect_s4_class(sim2$vIn, "SpatVector")
  expect_equal(terra::values(sim2$lIn$r)[, 1], 1:6)
})

test_that("saveFiles() replaces a raster output a previous run wrote", {
  skip_if_not_installed("terra")
  testInit(smcc = FALSE)

  r <- terra::rast(terra::ext(0, 3, 0, 2), res = 1, vals = 1:6)
  runOnce <- function(r) {
    sim <- simInit(times = list(start = 0, end = 1), objects = list(r = r),
                   paths = list(outputPath = tmpdir))
    outputs(sim) <- data.frame(objectName = "r", saveTime = 1, fun = "writeRaster", package = "terra")
    spades(sim, .plots = NA)
  }
  sim <- runOnce(r)
  expect_equal(terra::values(terra::rast(outputs(sim)$file))[, 1], 1:6)
  sim <- runOnce(r * 10) # the same file again, as a rerun into the same outputPath does
  expect_equal(terra::values(terra::rast(outputs(sim)$file))[, 1], (1:6) * 10)
})
