test_that("studyAreasDefined and rasterToMatchDefined report metadata and .inputObjects assignments", {
  testInit()
  modPath <- file.path(tmpdir, "modules")
  dir.create(file.path(modPath, "saMod", "R"), recursive = TRUE)
  cat(file = file.path(modPath, "saMod", "saMod.R"), '
defineModule(sim, list(
  name = "saMod", description = "", keywords = "", authors = person("A", "B"),
  childModules = character(0), version = list(saMod = "0.0.1"),
  timeframe = as.POSIXlt(c(NA, NA)), timeunit = "year", citation = list(),
  documentation = list(), reqdPkgs = list(),
  parameters = bindrows(defineParameter(".useCache", "logical", FALSE, NA, NA, "")),
  inputObjects = bindrows(
    expectsInput("studyArea", "SpatVector", "the area simulated"),
    expectsInput("studyAreaLarge", "SpatVector", "for fitting"),
    expectsInput("rasterToMatch", "SpatRaster", "template")),
  outputObjects = bindrows(createsOutput("studyAreaReporting", "SpatVector", "reported area"))
))
doEvent.saMod <- function(sim, eventTime, eventType) invisible(sim)
.inputObjects <- compiler::cmpfun(function(sim) {
  if (!suppliedElsewhere("studyArea", sim)) {
    sim$studyArea <- makeArea(10)
  }
  if (!suppliedElsewhere("studyAreaLarge", sim)) {
    if (is.null(sim$big)) sim$studyAreaLarge <- sim$studyArea else sim[["studyAreaLarge"]] <- sim$big
  }
  sim$studyAreaUndeclared <- 1
  helper <- function() sim$studyAreaInsideHelper <- 2 # not .inputObjects own code
  sim
})
')
  ## code in R/ is read too
  cat(file = file.path(modPath, "saMod", "R", "other.R"), 'makeArea <- function(n) n\n')

  ## a parent module brings in its child
  dir.create(file.path(modPath, "grp"))
  cat(file = file.path(modPath, "grp", "grp.R"), '
defineModule(sim, list(name = "grp", description = "", keywords = "", authors = person("A", "B"),
  childModules = c("saMod"), version = list(grp = "0.0.1"), timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year", citation = list(), documentation = list(), reqdPkgs = list()))
')

  x <- list(modules = c(grp = "grp"), paths = list(modulePath = c(tempdir(), modPath)))
  sa <- studyAreasDefined(x)
  expect_true(all(sa$module == "saMod"))
  expect_setequal(unique(sa$objectName),
                  c("studyArea", "studyAreaLarge", "studyAreaReporting", "studyAreaUndeclared"))
  expect_false("studyAreaInsideHelper" %in% sa$objectName)

  r <- sa[objectName == "studyArea"]
  expect_identical(r$declared, "expectsInput")
  expect_identical(r$assignedIf, '!suppliedElsewhere("studyArea", sim)')
  expect_identical(r$assignedCode, "makeArea(10)")
  expect_match(r$where, "^saMod\\.R:[0-9]+$")

  r <- sa[objectName == "studyAreaLarge"]
  expect_identical(nrow(r), 2L)  # assigned in both branches of an if/else
  expect_identical(r$assignedCode, c("sim$studyArea", "sim$big"))
  expect_match(r$assignedIf[2], "!\\(is.null\\(sim\\$big\\)\\)")

  expect_identical(sa[objectName == "studyAreaReporting"]$declared, "createsOutput")
  expect_true(is.na(sa[objectName == "studyAreaReporting"]$assignedCode))
  expect_identical(sa[objectName == "studyAreaUndeclared"]$declared, "not declared")

  rtm <- rasterToMatchDefined(x)
  expect_identical(rtm$objectName, "rasterToMatch")
  expect_identical(rtm$objectClass, "SpatRaster")

  ## a .md report
  f <- file.path(tmpdir, "studyAreas.md")
  out <- studyAreasDefined(x, file = f)
  md <- readLines(f)
  expect_true(any(md == "## saMod"))
  expect_true(any(grepl("`makeArea(10)`", md, fixed = TRUE)))
  expect_identical(nrow(out), nrow(sa))

  ## from a simList
  sim <- simInit(modules = "saMod", paths = list(modulePath = modPath))
  expect_identical(nrow(studyAreasDefined(sim)), nrow(sa))

  expect_error(studyAreasDefined(list(a = 1)), "must be a simList")
})
