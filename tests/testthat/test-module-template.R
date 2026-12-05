test_that("module templates work", {
  testInit(c("knitr", "rmarkdown"), smcc = FALSE)

  expect_true(dir.exists(tmpdir))
  moduleName <- "myModule"

  newModule(moduleName, tmpdir, open = FALSE, unitTests = TRUE, useGitHub = TRUE)

  mpath <- file.path(tmpdir, moduleName)

  expect_true(file.exists(mpath))
  expect_true(file.exists(file.path(mpath, "citation.bib")))
  expect_true(file.exists(file.path(mpath, "LICENSE.md")))
  expect_true(file.exists(file.path(mpath, paste0(moduleName, ".R"))))
  expect_true(file.exists(file.path(mpath, paste0(moduleName, ".Rmd"))))
  expect_true(file.exists(file.path(mpath, "NEWS.md")))
  if (getRversion() > "4.1.3") {
    expect_true(
      utils::file_test("-h", file.path(mpath, "README.md")) |
        file.exists(file.path(mpath, "README.md"))
    )
  }

  ghaWorkflowFile <- file.path(mpath, ".github", "workflows", "render-module-rmd.yaml")
  expect_true(dir.exists(dirname(dirname(ghaWorkflowFile))))
  expect_true(dir.exists(dirname(ghaWorkflowFile)))
  expect_true(file.exists(ghaWorkflowFile))
  expect_false(
    sapply(readLines(ghaWorkflowFile), grepl, pattern = "[[name]]", fixed = TRUE) |> any()
  )

  expect_true(dir.exists(file.path(mpath, "data")))
  expect_true(file.exists(file.path(mpath, "data", "CHECKSUMS.txt")))
  expect_true(file.exists(file.path(mpath, "data", ".gitignore")))

  expect_true(dir.exists(file.path(mpath, "tests")))
  expect_true(dir.exists(file.path(mpath, "tests", "testthat")))
  expect_true(file.exists(file.path(mpath, "tests", "unitTests.R")))
  expect_true(file.exists(file.path(mpath, "tests", "testthat", "test-template.R")))

  utils::capture.output(
    zipModule(name = moduleName, path = tmpdir, version = "0.0.2", flags = "-q -r9X")
  )

  skip_if_not(nzchar(Sys.which("zip")))
  expect_true(file.exists(file.path(mpath, paste0(moduleName, "_0.0.2.zip"))))

  ## Test that the .Rmd file actually can run with knitr
  expect_equal(
    knitr::knit(
      input = file.path(mpath, paste0(moduleName, ".Rmd")),
      output = file.path(mpath, paste0(moduleName, ".md")),
      quiet = TRUE
    ),
    file.path(mpath, paste0(moduleName, ".md"))
  )
  expect_true(file.exists(file.path(mpath, "README.md"))) ## file should exist now, post-knit

  ## Test that the dummy unit tests work
  # test_file(file.path(mpath, "tests", "testthat", "test-template.R")) # TODO: make it work
})

test_that("newModule writes a NEWS.md heading that agrees with the version it declares", {
  testInit(smcc = FALSE)

  moduleName <- "myModule"
  newModule(moduleName, tmpdir, open = FALSE, unitTests = FALSE, useGitHub = FALSE)

  declared <- moduleMetadata(module = moduleName, path = tmpdir)[["version"]]
  heading <- grep("^# ", readLines(file.path(tmpdir, moduleName, "NEWS.md")), value = TRUE)[1]

  ## an unreleased version (x.y.z.9000) takes usethis' development heading
  expected <- if (length(unclass(declared)[[1]]) > 3L) {
    "(development version)"
  } else {
    as.character(declared)
  }
  expect_identical(heading, paste("#", moduleName, expected))
})

test_that("newModule gives a child module the same starting version as its parent", {
  testInit(smcc = FALSE)

  newModule("myChild", tmpdir, open = FALSE, unitTests = FALSE, useGitHub = FALSE)
  newModule("myParent", tmpdir, open = FALSE, unitTests = FALSE, useGitHub = FALSE,
            type = "parent", children = "myChild")

  ## moduleMetadata() collapses `version` to the module's own, so read it unparsed
  versions <- .parseModulePartial(
    filename = file.path(tmpdir, "myParent", "myParent.R"),
    defineModuleElement = "version"
  )

  expect_identical(versions[["myChild"]], versions[["myParent"]])
})

test_that("empty defineModule", {
  testInit()

  sim <- simInit()
  sim <- expect_warning(defineModule(sim, list()))
  b <- depends(sim)
  out <- lapply(names(moduleDefaults), function(modDef) {
    if (modDef != "version") {
      if (all(!(c("extent", "timeframe") %in% modDef))) {
        expect_identical(slot(b@dependencies[[1]], modDef), moduleDefaults[[modDef]])
      } else if (modDef == "extent") {
        expect_equivalent(
          slot(b@dependencies[[1]], "spatialExtent"),
          eval(moduleDefaults[[modDef]])
        )
      } else if (modDef == "timeframe") {
        expect_identical(slot(b@dependencies[[1]], "timeframe"), eval(moduleDefaults[[modDef]]))
      }
    }
  })
})

test_that("newModule with events and functions", {
  testInit("ggplot2")
  nm <- "test"
  unlink(dir(Require::tempdir2(), pattern = nm, full.names = TRUE), recursive = TRUE)
  hello <- "__.H._.E._.L._.L._.O.__"
  newModule(
    nm,
    path = Require::tempdir2(),
    open = FALSE,
    events = list(
      init = {
        sim <- Init(sim)
        sim <- scheduleEvent(sim, start(sim) + 1, moduleName = "test", eventType = "next1")
        sim <- scheduleEvent(sim, start(sim) + 1, moduleName = "test", eventType = "plot")
      },
      plot = {
        sim$d <- 33
        plotFun(sim)
        func()
        sim <- scheduleEvent(sim, time(sim) + 1, moduleName = "test", eventType = "plot")
      },
      next1 = {
        sim$b <- 2
        sim$a <- sim$a + 1
        sim <- Init2(sim)
      }
    ),
    func = function(x) {
      message("__.H._.E._.L._.L._.O.__")
      # message(hello)
    },
    Init = function(sim) {
      sim$dd <- "no way"
      sim$a <- 1
      return(sim)
    },
    Init2 = function(sim) {
      a <- 1
      sim$dd <- "no way 2"
      sim$b <- max(sim$b, a) + 1
      return(sim)
    }
  )

  pdfFile <- tempfile(fileext = ".pdf")
  pdf(pdfFile)
  mess <- capture_messages(
    out <- simInitAndSpades(
      modules = nm,
      times = list(start = 0, end = 2),
      paths = list(modulePath = Require::tempdir2())
    )
  )
  dev.off()
  expect_true(file.exists(pdfFile))
  expect_true(file.size(pdfFile) > 0)
  unlink(pdfFile)

  expect_is(out, "simList")
  expect_true(out$a == 2)
  expect_true(out$b == 3)
  yrsSimulated <- (end(out) - start(out))
  expect_true(sum(grepl(hello, mess)) == yrsSimulated)
  expect_true(NROW(completed(out)) == yrsSimulated +
                (NROW(.coreModules()) - 1) + length(c(".inputObjects", "next1", "init")))
  expect_true(NROW(events(out)) == 1)
  expect_true(NROW(completed(out)[eventType == "next1"]) == 1)
  expect_true(NROW(completed(out)[eventType == "plot"]) == yrsSimulated)
})

test_that("newModule without path specified as arg", {
  testInit("ggplot2", opts = list(spades.debug = 0))
  nm <- "test"
  setPaths(modulePath = file.path(Require::tempdir2(), "lolololo"))
  unlink(dir(getPaths()$modulePath, pattern = nm, full.names = TRUE), recursive = TRUE)
  expect_false(file.exists(file.path(getPaths()$modulePath, nm, paste0(nm, ".R"))))
  newModule(
    nm,
    open = FALSE,
    events = list(
      init = {
        sim <- Init(sim)
      }
    ),
    Init = function(sim) {
      sim$dd <- "no way"
      sim$a <- 1
      return(sim)
    }
  )
  expect_true(file.exists(file.path(getPaths()$modulePath, nm, paste0(nm, ".R"))))

  mess <- capture_messages(
    out <- simInitAndSpades(module = "test", times = list(start = 0, end = 2))
  )
  expect_is(out, "simList")
  expect_identical(out$dd, "no way")
  expect_true(sum(grepl("init", mess)) == length(modules(out, hidden = TRUE)))

  unlink(dir(getPaths()$modulePath, pattern = nm, full.names = TRUE), recursive = TRUE)
  expect_false(file.exists(file.path(getPaths()$modulePath, nm, paste0(nm, ".R"))))
  newModule(nm, open = FALSE)
  expect_true(file.exists(file.path(getPaths()$modulePath, nm, paste0(nm, ".R"))))
})

test_that("moduleReqdPkgs returns a module's declared packages, with versions split out", {
  testInit()

  path <- getSampleModules(tempdir())
  pkgs <- moduleReqdPkgs("caribouMovement", path)

  expect_s3_class(pkgs, "data.frame")
  expect_identical(names(pkgs), c("packageName", "minVersion"))
  expect_true(all(c("grid", "terra", "stats", "SpaDES.tools") %in% pkgs$packageName))
  ## a version constraint is split off its package name ...
  expect_identical(pkgs$minVersion[pkgs$packageName == "SpaDES.tools"], "2.0.0")
  ## ... and a package declared without one gets an empty string, not NA
  expect_identical(pkgs$minVersion[pkgs$packageName == "grid"], "")
})

test_that("moduleReqdPkgs returns an empty data.frame for a module with no reqdPkgs", {
  testInit()

  mp <- file.path(tempdir(), "noPkgsMod")
  newModule("noPkgs", path = mp, open = FALSE, unitTests = FALSE)
  f <- file.path(mp, "noPkgs", "noPkgs.R")
  writeLines(sub("reqdPkgs = list(.*)", "reqdPkgs = list(),", readLines(f)), f)

  pkgs <- moduleReqdPkgs("noPkgs", mp)

  expect_s3_class(pkgs, "data.frame")
  expect_identical(nrow(pkgs), 0L)
  expect_identical(names(pkgs), c("packageName", "minVersion"))
})

test_that("newModule() writes no absolute paths into the generated module", {
  testInit(smcc = FALSE)

  moduleName <- "myModule"
  newModule(moduleName, tmpdir, open = FALSE, unitTests = TRUE, useGitHub = FALSE)
  mpath <- file.path(tmpdir, moduleName)

  ## a generated module is committed to its own repository and built on a machine
  ## that is not the author's, so no file in it may name the directory it was
  ## created in
  generated <- list.files(mpath, recursive = TRUE, full.names = TRUE, all.files = TRUE,
                          no.. = TRUE)
  generated <- generated[!dir.exists(generated)]
  offenders <- Filter(
    function(f) any(grepl(basename(tmpdir), readLines(f, warn = FALSE), fixed = TRUE)),
    generated
  )
  expect_identical(basename(offenders), character(0))

  rmd <- readLines(file.path(mpath, paste0(moduleName, ".Rmd")))

  ## the four metadata tables resolve the module from beside it, matching the
  ## subtitle and authors lines. This is the form moduleRmdToVignette() repoints
  ## to "../.." and SpaDES.docs::prepManualRmds() sets `root.dir` for; neither
  ## can do anything with an absolute path
  expect_length(
    grep(paste0('<- SpaDES.core::module[A-Za-z]+\\("', moduleName, '", "\\.\\."\\)'), rmd),
    4
  )
  expect_length(grep("path = '..')", rmd, fixed = TRUE), 2)

  ## the prose advises the reader with the same relative path the code uses
  expect_length(
    grep(paste0('`downloadData("', moduleName, '", "..")`'), rmd, fixed = TRUE), 1
  )

  ## the generated unit test resolves modulePath from tests/testthat/
  tmpl <- readLines(file.path(mpath, "tests", "testthat", "test-template.R"))
  expect_length(grep('modulePath = file.path("..", "..", "..")', tmpl, fixed = TRUE), 1)
})

test_that("the module Rmd template has the generated event sections", {
  testInit(smcc = FALSE)
  newModule("efTmpl", tmpdir, open = FALSE)
  rmd <- readLines(file.path(tmpdir, "efTmpl", "efTmpl.Rmd"))
  expect_true(any(grepl("SpaDES.core::includeModuleEventFlow(ef, \"figures/efTmpl_eventFlow.png\")", rmd, fixed = TRUE)))
  expect_true(any(grepl("SpaDES.core::kableModuleObjects(ef", rmd, fixed = TRUE)))
  ## the metadata tables continue across PDF pages rather than being cut off
  for (df in c("df_inputs", "df_params", "df_pkgs", "df_outputs")) {
    expect_true(any(grepl(paste0("SpaDES.docs::moduleTable(", df, ","), rmd, fixed = TRUE)))
  }
  expect_false(any(grepl("scale_down", rmd, fixed = TRUE)))
  ## the sentence that refers to the table is passed as `lead`, so it comes only with a table
  expect_true(any(grepl('lead = "Table \\\\@ref(tab:eventObjects-efTmpl)', rmd, fixed = TRUE)))
  expect_false(any(grepl("^Table \\\\@ref\\(tab:eventObjects", rmd)))
  expect_true(any(grepl("SpaDES.core::moduleEventFigures(ef", rmd, fixed = TRUE)))
  chunks <- grep("^```\\{r event(Flow|Objects|Figures)-", rmd, value = TRUE)
  expect_length(chunks, 3)
  expect_true(all(grepl("cache = FALSE", chunks, fixed = TRUE)))
})

test_that("a new module's Rmd knits with the event flow, index and figures", {
  testInit(c(efPkgs, "rmarkdown", "bookdown", "knitr", "kableExtra", "ggplot2", "ragg", "systemfonts",
             "textshaping"), smcc = FALSE)
  skip_on_cran(); skip_if_offline()  # the template's setup chunk downloads a badge
  skip_if_not_installed("SpaDES.docs", "0.6.5.9000")  # the template's tables
  newModule("efKnit", tmpdir, open = FALSE)
  rmd <- file.path(tmpdir, "efKnit", "efKnit.Rmd")
  rmarkdown::render(rmd, quiet = TRUE)
  md <- readLines(file.path(tmpdir, "efKnit", "efKnit.md"))
  expect_true(file.exists(file.path(tmpdir, "efKnit", "figures", "efKnit_eventFlow.png")))
  expect_true(any(grepl("figures/efKnit_eventFlow.png", md, fixed = TRUE)))
  ## a new module's code touches none of the template's placeholder objects, so the index
  ## is the note and there are no per-event figures
  expect_true(any(grepl("No objects in this module's metadata are read or written by its code", md, fixed = TRUE)))
  expect_false(any(grepl("Error|Warning", md)))
  expect_false(any(grepl("NA\\.$", md)))
  ## no sentence refers to the table that is not there; bookdown writes <strong>??</strong>
  ## for a reference it cannot resolve
  expect_false(any(grepl("@ref(tab:eventObjects", md, fixed = TRUE)))
  html <- readLines(file.path(tmpdir, "efKnit", "efKnit.html"), warn = FALSE)
  expect_false(any(grepl("<strong>??</strong>", html, fixed = TRUE)))
})

test_that("newModule creates the bibliography file its Rmd names, and keeps an existing one", {
  testInit(smcc = FALSE)
  newModule("efRefs", tmpdir, open = FALSE)
  rmd <- readLines(file.path(tmpdir, "efRefs", "efRefs.Rmd"))
  bib <- sub("^bibliography:[[:space:]]*", "", grep("^bibliography:", rmd, value = TRUE))
  expect_identical(bib, "citations/references_efRefs.bib")
  refs <- file.path(tmpdir, "efRefs", bib)
  expect_true(file.exists(refs))
  ## written again, the module's own references stay
  writeLines("@misc{a, title = {A}}", refs)
  newModuleDocumentation("efRefs", tmpdir, open = FALSE)
  expect_identical(readLines(refs), "@misc{a, title = {A}}")
})

test_that("newModule() defines doEvent with `<-`", {
  testInit()
  newModule("eqTpl", tmpdir, open = FALSE)
  newModule("eqTplEv", tmpdir, open = FALSE, events = list(init = {
    sim <- Init(sim)
  }))
  ## with `events`, each event gets its own doEvent.<module>.<event> function
  fns <- c(eqTpl = "doEvent.eqTpl", eqTplEv = "doEvent.eqTplEv.init")
  for (nm in names(fns)) {
    code <- readLines(file.path(tmpdir, nm, paste0(nm, ".R")))
    expect_true(any(startsWith(code, paste0(fns[[nm]], " <- function("))), info = nm)
    expect_false(any(grepl("^[.A-Za-z_][.A-Za-z0-9_]* *= *function", code)), info = nm)
  }
})
