## simInit(objects = list(sourceURL = list(<objectName> = <url>))) replaces the sourceURL in the
## modules' expectsInput() metadata (#239)

test_that("objects$sourceURL replaces a module's expectsInput() sourceURL", {
  testInit()
  modPath <- file.path(tmpdir, "modules")
  writeMod <- function(name, xURL) {
    dir.create(file.path(modPath, name), recursive = TRUE, showWarnings = FALSE)
    cat(file = file.path(modPath, name, paste0(name, ".R")), sprintf('
defineModule(sim, list(
  name = "%1$s", description = "", keywords = "", authors = person("A", "B"),
  childModules = character(0), version = list(%1$s = "0.0.1"), spatialExtent = terra::ext(rep(0, 4)),
  timeframe = as.POSIXlt(c(NA, NA)), timeunit = "year", citation = list(),
  documentation = list(), reqdPkgs = list(),
  parameters = bindrows(defineParameter("dummy", "numeric", 1, NA, NA, "")),
  inputObjects = bindrows(
    expectsInput("x", "character", "", sourceURL = "%2$s"),
    expectsInput("y", "character", "", sourceURL = "https://module.example/y")),
  outputObjects = bindrows(createsOutput("seen_%1$s", "character", ""))
))
doEvent.%1$s <- function(sim, eventTime, eventType) invisible(sim)
.inputObjects <- function(sim) {
  sim$seen_%1$s <- c(x = extractURL("x"), y = extractURL("y"))
  sim
}
', name, xURL))
  }
  writeMod("modA", "https://moduleA.example/x")
  writeMod("modB", "https://moduleB.example/x")
  run <- function(objects = list())
    simInit(modules = c("modA", "modB"), paths = list(modulePath = modPath), objects = objects)

  ## nothing given: each module's own URLs
  sim <- run()
  expect_identical(sim$seen_modA, c(x = "https://moduleA.example/x", y = "https://module.example/y"))
  expect_identical(sim$seen_modB[["x"]], "https://moduleB.example/x")

  ## given: every module that expects x gets the new URL; y keeps the module's
  sim <- run(list(sourceURL = list(x = "https://user.example/x")))
  expect_identical(sim$seen_modA, c(x = "https://user.example/x", y = "https://module.example/y"))
  expect_identical(sim$seen_modB[["x"]], "https://user.example/x")
  ## in the metadata, not an object
  expect_null(sim$sourceURL)
  expect_false("sourceURL" %in% sim$.userSuppliedObjNames)
  io <- moduleInputs("modA", modPath)  # the module file is unchanged
  expect_identical(io$sourceURL[io$objectName == "x"], "https://moduleA.example/x")
  expect_identical(sim@depends@dependencies[["modA"]]@inputObjects$sourceURL[1], "https://user.example/x")

  ## a cached .inputObjects re-runs when the URL changes: the metadata is in its cache key
  cached <- function(url)
    simInit(modules = "modA", paths = list(modulePath = modPath, cachePath = file.path(tmpdir, "cache")),
            params = list(modA = list(.useCache = ".inputObjects")),
            objects = list(sourceURL = list(x = url)))$seen_modA[["x"]]
  expect_identical(cached("https://one.example/x"), "https://one.example/x")
  expect_identical(cached("https://two.example/x"), "https://two.example/x")

  ## a name no module expects: a warning
  expect_warning(run(list(sourceURL = list(z = "https://user.example/z"))), "no module expects")

  ## an object that happens to be called sourceURL, a single unnamed string, is still an object
  sim <- run(list(sourceURL = "just a string"))
  expect_identical(sim$sourceURL, "just a string")
  expect_identical(sim$seen_modA[["x"]], "https://moduleA.example/x")
})
