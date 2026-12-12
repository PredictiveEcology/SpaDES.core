## simInit(objects = list(<objectName> = sourceURL(<url>))) replaces the sourceURL in the
## modules' expectsInput() metadata (#239)

test_that("sourceURL() in objects replaces a module's expectsInput() sourceURL", {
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
  sim <- run(list(x = sourceURL("https://user.example/x")))
  expect_identical(sim$seen_modA, c(x = "https://user.example/x", y = "https://module.example/y"))
  expect_identical(sim$seen_modB[["x"]], "https://user.example/x")
  ## in the metadata, not an object: x is still the module's to make
  expect_false("x" %in% sim$.userSuppliedObjNames)
  expect_false(inherits(sim$x, "spadesSourceURL"))

  io <- moduleInputs("modA", modPath)  # the module file is unchanged
  expect_identical(io$sourceURL[io$objectName == "x"], "https://moduleA.example/x")
  expect_identical(sim@depends@dependencies[["modA"]]@inputObjects$sourceURL[1], "https://user.example/x")

  ## through `...`, and alongside an ordinary object
  sim <- simInit(modules = c("modA", "modB"), paths = list(modulePath = modPath),
                 x = sourceURL("https://dots.example/x"), objects = list(y = "given"))
  expect_identical(sim$seen_modA[["x"]], "https://dots.example/x")
  expect_identical(sim$y, "given")

  ## a cached .inputObjects re-runs when the URL changes: the metadata is in its cache key
  cached <- function(url)
    simInit(modules = "modA", paths = list(modulePath = modPath, cachePath = file.path(tmpdir, "cache")),
            params = list(modA = list(.useCache = ".inputObjects")),
            objects = list(x = sourceURL(url)))$seen_modA[["x"]]
  expect_identical(cached("https://one.example/x"), "https://one.example/x")
  expect_identical(cached("https://two.example/x"), "https://two.example/x")

  ## a name no module expects: a warning
  expect_warning(run(list(z = sourceURL("https://user.example/z"))), "no module expects")

  ## an object called sourceURL is just an object
  sim <- run(list(sourceURL = "just a string"))
  expect_identical(sim$sourceURL, "just a string")
  expect_identical(sim$seen_modA[["x"]], "https://moduleA.example/x")

  ## one URL, as a string
  expect_error(sourceURL(c("a", "b")), "one URL")
  expect_error(sourceURL(NA_character_), "one URL")
})
