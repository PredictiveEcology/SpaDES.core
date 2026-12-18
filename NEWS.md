# SpaDES.core (development version)

## New features

* `setPaths()`, `getPaths()`, `simInit(paths = )` and `paths(sim)` keep `projectPath` and `packagePath` (e.g., from `SpaDES.project::setupProject()`), and any other named path, e.g., `figurePath`. SpaDES.core does not create or use these; a path not set is left out. A name within 2 letters of a known path name (`innputPath`, `cachepath`) is an error that names the likely path. Before, `simInit()` stopped on an unknown path name, and `paths(sim) <-` put it in place of an unnamed built-in path (#279).

* New `reportFigures()` arranges the figures that `Plots()` saved during a run on report pages, using the record in `outputs(sim)`. A figure saved at more than one time (e.g., a map every 10 years) gets a row, with one column per time; figures saved once go on pages of `nrow` by `ncol`. Time-series rows are labelled on the left with the figure name, which `rowLabels` can rename (`c(Biomass = "Aboveground biomass")`) or turn off. The pages are `.png` files, added to `outputs(sim)`; by default (`overwrite = TRUE`) pages from an earlier call in the same folder are removed first.

* New `studyAreaFromReporting()` and `studyAreaBuffer()`, and `simInit()` support for `objects$studyAreaReporting`: `studyArea` is the area results are wanted for, buffered by the largest `.studyAreaExpectsBuffer` (metres) the modules declare and clipped to their `spatialExtent`, which may now be country codes (`"CAN"`). `spatialExtent` is a hard limit, where a module's code and science are valid whatever data it is given, not the extent of its default data. Each module sets its `.studyAreaExpectsBuffer`; a user may change it like any parameter, and `studyAreaFromReporting(params = )` and `studyAreaBuffer(params = )` take the user's values as `simInit()` does. `simInit()` builds `studyArea` only when nothing supplies it (`objects`, `inputs`, `alreadyRun` or a module that creates it) and at least one module declares a buffer; it uses the largest declared one and names the modules that declare none, or a value that is not one number >= 0 such as `NA` or `-Inf` (their buffer is unknown, not 0). `studyArea` is always one dissolved feature. Country outlines come from `geodata::world()` at its coarsest resolution (one 0.7 MB download for every country, kept once per user), so the clip takes well under a second; if the outline cannot be had (offline with nothing on disk, or no `geodata`), building `studyArea` is an error, and the coverage check uses the unclipped buffer with a message. `simInit()` always says when it builds `studyArea`, including with a 0 m buffer. With `studyArea` alone, `simInit()` says what buffer it must already have. `options(spades.studyAreaFromReporting = FALSE)` turns the automatic creation off; `options(spades.verboseStudyArea = 0)` (default 1, independent of `reproducible.verbose`) turns the study-area messages, warnings and coverage check off (#550).

* A user can give a module a different `sourceURL` without editing it, with the new `sourceURL()`: `simInit(objects = list(ecoregionLayer = sourceURL("https://...")))` replaces the `sourceURL` in the `expectsInput()` of every module that expects `ecoregionLayer`, so `extractURL()` returns it (#239). Such an element is not put in the `simList` as an object; a name no module expects gives a warning. A changed URL is in the cache key, so a cached `.inputObjects` re-runs. `extractURL()` now reads the parsed metadata instead of re-reading the module file.

* `reportFigures()` row labels (`rowLabels = TRUE`) now drop the prefix all the rows share, e.g. `vegAttr_` (cut after its last `_`, `.`, `-` or space); a named `rowLabels` still matches the full figure names.

## Bug fixes

* Reading an entry's tags for event chaining no longer waits for other readers: it takes the tag lock shared, not exclusive. With `reproducible` 3.3.0.9004 a cache hit also no longer grows the entry's tag file, so on a shared cluster jobs no longer wait minutes for the lock of a much reused entry.

* The example of `studyAreaFromReporting()` and `studyAreaBuffer()` needed modules `scfm` and `Biomass_core` in `./modules`, so `R CMD check` failed with "Module scfm is not in modules". It now makes two modules with `newModule()` in `tempdir()`.

* `setPaths(scratchPath = X)` (and so `simInit(paths = list(scratchPath = X))`) now puts the default `terraPath` and `rasterPath` under `X`. They were built from the scratch path in place before the call, so terra kept writing its temporary files to the old location (by default `tempdir()/SpaDES/scratch/terra`) and `X/terra` stayed empty. An explicit `terraPath` or `rasterPath` is used as given.

# SpaDES.core 3.3.0

## Dependency changes

* `reproducible` now needs to be at least version 3.3.0.
* SpaDES.core needs R >= 4.3, as before; a check on R 4.3 now runs on every change. The code used base R's `%||%`, which only exists from R 4.4, so the code checks, event flow and `Plots()` failed on R 4.3 with "could not find function \"%||%\"" (the released version too). It now imports `%||%` from rlang, which is the same function.
* `Require` now needs to be at least version 2.2.0 (was 1.0.1). Older versions fail with "object 'pkgDT' not found" when `simInit()` has no packages to load beyond SpaDES.core.
* `quickPlot` is no longer a dependency (only in Suggests, for a test). `library(SpaDES.core)` no longer attaches it, so a module or script that calls `Plot()` or `clearPlot()` must list `quickPlot` in its `reqdPkgs` or load it itself. For now, `simInit()` does this for a module that uses quickPlot (calls `Plot()`, `clearPlot()`, `setColors<-` and others, or anything as `quickPlot::`) without listing it: it adds `quickPlot` to that module's `reqdPkgs` and warns once per module per session. This will be removed in a future version. The `.parseElems()` method for `simList` is removed. A new, simple `Plot()` draws every spatial object in a `simList` with `terra::plot()`; for any other object it passes the call to `quickPlot::Plot()` (if installed) or `terra::plot()`. `Plots(usePlot = TRUE)` and `options(spades.PlotsUsePlot = TRUE)` are deprecated and ignored, with a warning; `Plots()` draws spatial objects with `terra::plot()`. `moduleDiagram()` and `moduleGraph()` draw with `plot()` (`title` becomes `main`). `getMapPath()` now copies sample maps shipped with SpaDES.core.

## New features

* New `studyAreasDefined()`, `rasterToMatchDefined()` and `objectsDefined(x, pattern)`: for a `simList` or a `setupProject()` result, a table (or, with `file`, a `.md` report) of every module's `studyArea*` / `rasterToMatch*` objects, as declared in its metadata and as assigned in its `.inputObjects`, with the conditions and the code.

* `dirnamesFromSet()` names its result by replicate id, so `as.integer(names(x))` gives the replicate numbers (`"rep01"` is named `"1"`), instead of each caller parsing them from the folder names. The values are unchanged; a test comparing them with `expect_identical()` needs `unname()`.

* New `repFiles()`: the file of each replicate directory, matched by directory and name exactly, so `rep1` does not also pick up `rep10`'s file. A replicate with no such file, or more than one, is an error.

* New `tagReplicate()`: sets the replicate column of a table read from one replicate's outputs to that replicate, filling missing values, and stops on rows naming another replicate (a run told the wrong replicate).

* New option `spades.cacheKeyReachable` (default `FALSE`): a cached event's key holds only what its code can reach, the module parameters it reads and the module functions it calls (its branch of `doEvent.<module>`, then everything those call), instead of every parameter, every module function, the module version and `reqdPkgs`. A parameter that only labels a run (`.runName`, `.rep`, a file suffix) or an edit to a function the event never calls no longer recomputes it, and such parameters keep their current values after a hit. When the code does something that cannot be read statically (`eval()`, `get()` of a computed name, `P(sim)[[nm]]`, `params(sim)` or `Par` used whole, a function taken from an object), the event keeps its full key. `.inputObjects` and cache chaining use the same rule. With `showSimilar`, each event reports what its key was narrowed to, or why not. Four idioms that are not dynamic code narrow rather than fall back: a parameter named through a local string constant assigned once (`k <- "x"; Par[[k]]`, `P(sim)[[k]]`), `eval(col)` as a data.table column name inside `DT[...]` (like `get(col)`), `eval()` of a package function's formal default (`eval(formals(pkg::f)$x)`) or of a parameter whose declared class is not code (`eval(P(sim)$x)` with `x` declared `numeric`; a parameter declared `call`, `function`, ... still falls back, since its value is run), and a module function whose code `deparse()`, `body()` or `formals()` read (as in a `.cacheExtra`), which is reached, not passed around. Supersedes the per-module `omitParams` list of #499.
* Two ways to keep a module parameter out of a cache key, one helper (`.paramsNotCachedOn()`, R/helpers.R) deciding it for events, `.inputObjects` and the cacheChaining jump, and in both cases the parameter keeps its current value after a cache hit. Every module parameter used to be in every key of the module. (1) `defineParameter()` gains `cacheKey` (default `TRUE`, given by name): with `cacheKey = FALSE` a parameter is left out of all of the module's keys, for a parameter that changes only how the module does its work, not its result -- the hosts or cores a cluster may use (fireSense_spreadFit's `cores`, where adding a host re-ran every cached spreadFit event). Set by the module author; on an older SpaDES.core the argument is harmless (appended to the description), so a module using it should set `SpaDES.core (>= 3.2.1.9047)` in its `reqdPkgs`. (2) `.useCacheArgs` takes `omitParams` for one event, e.g. `.useCacheArgs = list(init = list(omitParams = c(".runName", ".rep")))`: this module's parameters left out of that event's key, for parameters that label a run (a run name, a replicate number, a ledger file-name suffix) and so change some events' results but not this one's. Set per event, by the module's defaults or by the run; not passed to `Cache()`. A module using neither has exactly the keys it had: the parameter definition table is not digested, and the fixed list already left out (`.useCache`, `.useCacheArgs`, `.useCloud`, `.neverCache`) is unchanged.

* New module parameter `.neverCache`: a character vector of event names (possibly `".inputObjects"`)
  that are never cached, even when `.useCache` asks for them (`TRUE`, event names or a time), whoever
  set `.useCache`. For events that run for their side effects. It is declared-only (`.globals` sets it
  only in modules that declare it) and is left out of event cache keys. One message per module and
  event says when it overrides `.useCache`. One helper, `.eventIsCached()` (R/helpers.R), now makes the
  decision for events and for `.inputObjects`. The row in `?dotParameters` is to follow once #482 merges.

* `urlLog(sim)` (a method of `reproducible::urlLog()`, which needs reproducible >= 3.2.1.9054) returns the
  per-run download ledger -- every `prepInputs()`/`preProcess()` URL access made during `simInit()`/`spades()`
  with the module and event that made it -- as a `data.table`, with the same column names as
  `urlLog()` on a cache path.

* New option `spades.reqdPkgsAttach` (default `TRUE`, i.e., no change). With `FALSE`, a module's
  `reqdPkgs` are loaded, and installed if needed, but no longer attached to the search path for every
  module and the user's session. Instead each module's function environment gets a parent "imports"
  environment holding the exports of that module's `reqdPkgs` and of the packages they `Depends` on,
  built as R builds a package's `@import`s (bindings, not copies), so a package listed by one module
  (e.g., an unused `snow`, which printed partial-match warnings and masked `parallel`'s cluster
  functions) no longer affects other modules or the session. Where two packages export the same name,
  the one listed later in `reqdPkgs` is used. Modules with the same packages share one imports
  environment, and event cache keys do not change. Module code that relied on packages attached by
  another module, or by the user, must list them in its own `reqdPkgs` or use `pkg::fn`. `FALSE` is
  intended to become the default after further testing.

* A parent module's `childModules` may list GitHub specs (`"owner/repo@branch"`, `"owner/repo"`,
  `"name@branch"`) as well as plain names, so a parent can say where each child comes from
  (`SpaDES.project::setupProject()` fetches them). SpaDES.core uses the module name, i.e. the
  repository name (`Require::extractPkgName()`), wherever it uses a child: `simInit()`'s expansion of
  a parent (`.identifyChildModules()`), `defineModule()`'s check that each child exists,
  `moduleMetadata()` on a parent, `newModule(type = "parent")`'s `version` list, and
  `downloadModule()`'s child lookups. Plain names behave as before.

* `cacheChaining` now follows a recorded chain to its end. When the previous event was recovered
  from the cache and the chain recorded from there matches several consecutive cached events, the
  run lands directly on the last entry and loads each object once, from the last event that
  produced it, instead of recovering the simList event by event. Per skipped event the module's
  code and parameters are still digested, and any of its `expectsInput`s that the chain did not
  produce must digest to what the entry recorded (so a new object supplied at `simInit()` stops
  the jump at the module that reads it). The skipped events appear in `completed(sim)`. A jump
  stops at any event that a `.stopBefore` or `.stopAfter` barrier, the `events` whitelist or
  `end(sim)` would act on, and does not happen while `spades.evalPostEvent` is set. No new
  option: it is part of `spades.cacheChaining = TRUE`.

* New option `spades.useCache` chooses how caching applies inside `simInit()` and `spades()`
  without touching module code: `"all"` (the default, and the previous behaviour), `"eventsOnly"`
  (the modules' `.useCache` events and `.inputObjects` are cached, including in a `simInit()`
  nested inside an event, while `Cache()` calls inside module code are skipped), `"off"` (no
  caching), or `2`, `1`, `0` for the same three. Measured on a
  fireSense fitting campaign, `Cache()` calls inside module code wrote 74 GB in 2 hours of which
  57 GB (the per-ELF cohort-building chain) was never read back, while the event caches were
  19 GB and are what makes a retry after a failure resume rather than restart.

* New `moduleRmdToVignette()` adds a module's `<module>.Rmd` to its package rendition
  as `vignettes/<module>.Rmd`, so a pkgdown site built from
  `convertToPackage(destinationPath = )` can publish the module's documentation as an
  article. It repoints the template's `".."` module path in R code (not in prose), adds
  `pkgdown: as_is: true` so bookdown's table cross-references still resolve, and copies
  `citations/` and `figures/` alongside. See PredictiveEcology/SpaDES-modules#40.

* `moduleCoverage()` reports a module's test coverage against `<module>.R`. It replaces a
  stub whose body began `stop("This is a stub that is not intended for use")` -- while the
  `test-template.R` that `newModule()` generates has always told users to call it. It
  converts the module into a temporary directory (via the new
  `convertToPackage(destinationPath = )`, so the module is not touched), runs
  `covr::package_coverage()` there, and maps the result back onto the module file.

  The mapping is the point. `covr` attributes coverage to
  `R/READONLYFromMainModuleFile.R`, the file `convertToPackage()` generates -- which
  exists in no repository. Unmapped, a coverage report names a file nobody can open and
  shows nothing at all for `<module>.R`, the file people actually edit and the one a
  coverage badge is read as describing. The alternative would have been to require modules
  to keep their functions in `R/`; that changes how modules are written for the
  convenience of the tooling, so the coverage is moved instead.

  The result is uploadable. `covr` reports every filename relative to
  `attr(cov, "root")` (via `covr:::display_name()`, and so via `to_cobertura()` and
  `codecov()`), and `to_cobertura()` takes its `<sources>` from
  `attr(cov, "package")$path`; both otherwise still point at the throwaway directory
  the rendition was built in, which would upload absolute temporary paths matching
  nothing in the repository. They are repointed at the module directory, so a module
  repository reports `<module>.R` at its root exactly as a package reports `R/*.R`.
  Paths are recorded with forward slashes: `covr:::to_relative_path()` strips `root`
  followed by a `"/"`, so a backslashed Windows path never matches its own root and
  covr reports the whole absolute path.


* `convertToPackage()` gains `destinationPath`. Without it the function rewrote the
  module in place and, as its own documentation says, not reversibly -- so there was no
  way to build the package rendition of a module (to run `devtools::test()` or measure
  coverage) without permanently altering the module. With it, the module directory is
  copied first and the rendition is built in the copy. The whole directory is copied,
  not just `<module>.R`, because `documentModule()` re-derives the main module file from
  the destination and `tests/` and `data/` have to travel with it for the result to be a
  working package. The function now returns the path holding the rendition, and rejects
  more than one module rather than silently converting only the first. That argument
  check runs before the `pkgload`/`roxygen2` `stopifnot()`, so a caller who passes two
  modules is told that rather than that a suggested package is missing.

* `convertToPackage()`'s documentation described behaviour it does not have, and now
  describes what it does. It *copies* the module's functions into
  `R/READONLYFromMainModuleFile.R`; it does not move them, and the main module file
  still defines them afterwards -- the docs claimed `defineModule()` would be left
  "with all other content removed". Neither the function copies nor `NAMESPACE` are
  written when `buildDocuments = FALSE`, which is not enough for `devtools::test()` or
  `covr::package_coverage()` to work; that was not stated either. A new section also
  records why the conversion cannot be driven from `tests/testthat/setup.R`
  (`devtools::test()` and `check()` both need a `DESCRIPTION` before `testthat` ever
  sources `setup.R`), and the two module-inherited things that block `R CMD INSTALL` on
  the result: an `authors` field written as `structure(list(...), class = "person")`,
  which R rejects in `Authors@R` as an unsafe call, and the `tests/unitTests.R` that
  `newModule()` leaves behind, which `R CMD check` runs and which fails with
  `No test files found`.

* `DESCRIPTIONfromModule()` writes a `DESCRIPTION` from a module's `defineModule()`
  metadata. This is what `convertToPackage()` needs to turn a module into an R
  package, and what `SpaDES.project::makeDESCRIPTION()` uses to give a project a
  single dependency manifest for `pak`/`renv`. (Module CI does not need it: the
  shared `render-module-rmd` workflow resolves dependencies with `packages()` and
  `Require::Require()`.) `Imports` comes from `reqdPkgs` with version inequalities
  preserved, GitHub specs also become `Remotes` so the result is installable by
  `pak`, and `(HEAD)` resolves to `>= <version on repos>`. Handles several modules
  at once, and `singleDESCRIPTION = TRUE` aggregates them into one file with
  redundancies trimmed.

* `startEnd()` returns a `simList`'s `start` and `end` times as a single named
  numeric of length 2.
* `resolveSimYears()` resolves a module's `simYears` parameter against the
  simulation clock: an all-`NA` parameter means "use `startEnd(sim)`". Gives the
  summary modules one unvarying statement, so they cannot drift apart.
* `dirnamesFromSet()` returns the `rep<n>` directories occurring in a set of
  output file paths, restricted to the ids asked for. Purely textual; sorts
  numerically, so `rep10` no longer lands between `rep1` and `rep2`.
* `padYears()` is re-exported from `reproducible`.

* `loadSimList()` gains `fetch`, letting a lazily saved `simList` keep its objects
  somewhere other than a local directory. The function is called with the path of an
  absent sidecar object and must place the bytes there; `$`, `[[` and `get()` are
  unchanged, and an object is transferred only when something touches it.
* `$`-completion on a lazily saved `simList` no longer materialises every object:
  a new `.DollarNames.simList` method supplies completion types so RStudio does
  not evaluate each member to choose an icon.
* `loadSimList()` gains `parse`; `parse = FALSE` skips restoring module source
  code, which dominates the load time of a lazily saved `simList`. The result is
  inspect-only: objects (including `mod`) are still bound lazily, but it cannot be
  passed to `spades()`.

* `saveSimList(lazy = TRUE)` now defers module (`mod`) objects as well as user
  objects, and writes each object to its own file under a sibling
  `<filename>_lazy/` directory instead of to a lazy-load database.
  [loadSimList()] binds each as a promise, into `sim@.xData` or into
  `.modObjs[[module]]` as appropriate, so a module reaches its `mod` objects
  exactly as before but pays for them only on first access.

  A lazy-load database cannot hold a value larger than 2 GB at all (`long
  vectors not supported yet`), which ruled it out for `mod` objects; one file per
  object also lets a reader take only what it touches. On a real 2.7 GB
  simulation whose `mod` held an 8.7 GB `data.table`, the `simList` file itself
  drops to a few MB, and reading `outputs()` and parameters from a reloaded run
  no longer materializes any object.

  Note that promises are forced by whole-environment operations -- `as.list()`,
  `get()`, `mget()`, `eapply()`, and therefore anything that deep copies a
  `simList`, such as `Copy()` -- but not by `ls()`, `exists()`, or reading
  metadata such as `outputs()`.

  The previous `<filename>_xData.rdx`/`.rdb` layout is gone; `lazy = TRUE` was
  never released, so nothing on disk depends on it.

## Enhancements

* A new module's `.Rmd` (from `newModule()`) draws its inputs, parameters, required-packages and outputs tables with `SpaDES.docs::moduleTable()` (SpaDES.docs 0.6.6 or later, now in Suggests). In a PDF they continue across pages with their header repeated; a float shrunk with `scale_down` was cut off at the bottom of the page or, when long enough, stopped LaTeX.

* `Plots()` saves `"png"`, `"jpeg"` and `"tiff"` figures with `ragg::agg_png()`, `ragg::agg_jpeg()` and `ragg::agg_tiff()` when ragg is installed: directly for a base-graphics figure, and as the `device` of `ggplot2::ggsave()` for a ggplot unless `ggsaveArgs` names one. ragg is faster than the cairo and Xlib devices that `png()` uses, and `ggsave()` already chose it for these types. `outputs(sim)` records the device that wrote a base-graphics figure (`package = "ragg"`, `fun = "agg_png"`). `deviceArgs` and `ggsaveArgs` written for `png()` still work: `type` and `antialias` are dropped, and any other argument a ragg device does not take is dropped with a warning. Without ragg (a Suggests), the figures are saved as before. `test-Plots.R`.

* `newModule()` defines `doEvent.<module>` with `<-`; it wrote `=`. The module code checks (`options(spades.moduleCodeChecks = TRUE)`) note a top-level function defined with `=`, e.g. "doEvent.m (line 40) is defined with `=`; use `<-`"; in the v2 engine this is the rule `fn_defined_with_equals`. `test-simulation.R`, `test-codecheck.R`, `test-module-template.R`.
* `simInit()`, `spades()` and `simInitAndSpades()` (so `simInit2()` and `simInitAndSpades2()`) cache the whole call with `cache = TRUE`, or with `.useCache = TRUE` in `...` (e.g. `out$.useCache <- TRUE; simInitAndSpades2(out)`). The cache key includes the content of the modules' code files (child modules and non-R files too), so editing a module reruns. Wrapping the call in `Cache()` did not: there the modules are only names, so it returned the stale result. `cache = "portable"` also saves the run's input and output files into the cache with `saveSimList()`, and a hit unpacks them with `loadSimList()` into the working directory, so the entry can be used on another machine. A local hit whose output files are gone warns and returns the `simList`. `moduleCodeFiles()` has new arguments `childModules` and `nonR`. `test-cacheWholeRun.R`.

* `Plots()` has a new argument, `.cacheExtra`, for `useCache`. When given, the figure's cache record is keyed on it instead of on `data`, and is checked before `data` is evaluated, so a hit does not build `data`; the saved files are still checked and added to `outputs(sim)`. It replaces wrapping `Plots()` in `Cache()` to skip a costly `data`, which lost the figure's `outputs(sim)` row on every hit because `Plots()` did not run (FireSense: `fireSense_dataPrepFit`'s "Historical Fire Maps"). `test-Plots.R`.

* New `moduleEventFlow()` reads a module's events from its code without running it: which events it has, which of them schedule which, when, and at what priority. `eventDiagram()` and `objectDiagram()` accept a module and path instead of a `simList`: `eventDiagram()` draws the module's event flow, and `objectDiagram()` the objects that each event and `.inputObjects` read and write, and the parameters they use. `moduleObjects(byEvent = TRUE)` lists the code that writes and the code that reads each object. New knit helpers `includeModuleEventFlow()`, `kableModuleObjects()` and `moduleEventFigures()` put these in a module's Rmd; new module Rmds (`newModule()`) show the event flow, the object index and per-event figures, generated at knit time. `test-module-template.R`.
* `createsOutput()` now has `events` as a named argument (`createsOutput(objectName, objectClass, desc, ..., events = NULL)`), documented under its own `@param`, instead of being picked out of `...`. It must be character (an error otherwise) and is added as a column only when not `NULL`, so a call without it returns the same `data.frame` as before. Positional calls are unchanged. `test-createsOutputEvents.R`.
* `simInit(alreadyRun = )` takes several runs, a list of runs (each `list(sim, fetch)`), for modules that summarise replicates (NRV_summary, burnSummaries with `mode = "multi"`). Nothing is replayed. `outputsDF` is the saved rows of every run's `outputs()`, bound, with a column `run`; a run with `fetch` is fetched first. An object a module expects and the user did not supply is taken from the runs' simLists (whichever module or user made it there, e.g. `studyAreaReporting`, `sppEquiv`) only when every run has it with the same value; a message names the others. One run works as before. `test-alreadyRun.R`.
* A saved `simList` carries its modules' source: `saveSimList()` keeps the text of each module's code files (`<module>.R` and `R/*`, as `moduleCodeFiles()` lists them), the folder they came from, the module version and, for a git checkout, its commit and branch, in `sim$.mods[[module]]$._source`; new `moduleSource(sim)` returns it. `loadSimList()` parses a module that is not on `modulePath` from that text, so the `simList` runs without its modules; a module on `modulePath` is still parsed from there, the copy the user has. The text is added after `.wrap()`, the step `Cache()` also uses, so Cache entries never carry module source or functions and cache keys are unchanged (`._`-prefixed objects are not digested). `simInit()` also records the modules as given, with their names (e.g. `"account/repo@ref"`), and each parent module's children in `sim$._modulesGiven`; parents are not in `modules(sim)`, so a saved run did not say which it used. `test-saveModuleSource.R`.
* `simInit(alreadyRun = )` replays a run already done: a simulation of new modules gets, as `inputs`, the outputs the run saved of each object a new module expects and a module of the run created, without the run's modules' code being read or their events run. `alreadyRun` is `list(sim = <the run's saved simList, or its shell>, fetch = <optional function making its output files local>)`, as `SpaDES.project::setupProject(alreadyRun = )` returns it in `out$alreadyRun`, so `simInitAndSpades2(out)` works. The latest save at or before `start` loads at `start`, each later save up to `end` at its `saveTime`, and only those files are fetched. An expected object the run's modules created but did not save stops `simInit()`, naming it. `sim$._alreadyRun` records the run's modules and the replayed `inputs`. The default `alreadyRun = NULL` changes nothing. `test-alreadyRun.R`.
* A cacheChaining jump no longer loads a skipped cache entry for a declared output its event did not change. A hit restores only the objects its event changed (`lsObjectsChanged()`), but the jump loaded a skipped entry whenever it declared an output no later step restored. Each new entry now records those names in an `eventObjectsChanged` tag, and `.chainJumpFinish()` loads an entry only for a declared output the tag names. On a FireSense cache about three quarters of the bytes jumps loaded were such entries (`fireSense_spreadFit estimateThreshold`, `fireSense_dataPrepPredict .inputObjects`). An entry saved without the tag is loaded as before. `test-cacheChainingJump.R`.
* A cacheChaining jump no longer stops at an event that changed its own parameters (`P(sim, "x") <- ...`; Biomass_core init, canClimateData, fireSense_spreadFit). Stopping there started a new chain, so the next events digested again inputs the first chain hit had already digested. A jump now restores such a parameter like an object a skipped event produced: from the last skipped entry whose `eventParamsChanged` tag names it (`.chainJumpFinish()`). Entries written by 3.2.1.9050 carry that tag and work as they are; an entry without it restores no parameters, as a hit on it does. A jump also no longer loads a skipped entry that has nothing left to give: an empty list of changed `mod` objects was read as one blank name still to restore (`.chainNameKeys()`). `test-cacheChainingJump.R`.
* A cacheChaining jump no longer digests the same input twice, and no longer loads the same cache entry twice. The external inputs of each skipped event (those the chain did not produce) are checked against the entry's `preDigest` tags; the chain hit's own check and every link of the walk each digested them afresh, so a module's inputs were digested once per link (twice for a two-event jump of one module), and a shared input once per module of a long jump. The digests are now memoised for one hit and its walk (`cacheChainingSetup()` makes the memo, `.chainExternalInputsMatch()` fills and reads it). `.chainJumpFinish()` loaded a skipped entry a second time to read its object synonyms and outputs rows when the entry lacked the tags that record them; it now keeps what its first pass loaded. Measured on a FireSense phase-1 run (ELF 6.4, every event cached, 33 events restored by 8 jumps): the time before the "restored N cached events" messages fell from 48.7 s to 36.6 s and the restores after them from 42.4 s to 37.1 s; the two-link jump through `fireSense_dataPrepFit prepEscapeFitData` fell from 11.6 s to 5.6 s. What remains is each module's inputs digested once per jump (serialising in-memory rasters and tables) and the entry loads themselves. `test-cacheChainingDigestMemo.R`.
* A module's `version` is no longer part of the cache key of its `.inputObjects`, its events, cacheChaining or a whole-`simList` call. A code change is already in the key through the bodies of the module's functions, so the version only made a version bump with no code change (`Bump to x.y.z`) re-run every cached event of the module. The version stays in `@depends`, and a cache hit returns the current module's version. The `reqdPkgs` strings are still in the key. Cache entries made by earlier versions of SpaDES.core are missed once, because their keys change. `test-cacheChainingMetadata.R` now expects a version-only change to keep a chain, and a function-body or `reqdPkgs` change to break it.

* `.globals` now sets only the universal dot parameters (`.plots`, `.seed`, `.showSimilar`, `.useCache`, `.useCacheArgs`) in modules that do not declare them; `.knownDotParams` is that list. `.plotInterval`, `.saveInitialTime`, `.saveInterval`, `.useCloud` and `.useParallel` (and `.plotInitialTime`, already excluded) now reach only modules that declare them, as does `.rep`. `.seed` and `.showSimilar` now reach every module. `?dotParameters` states the rule.

## Minor improvements

* `citation("SpaDES.core")` now gives the PERFICT paper (McIntire et al. 2022, Ecology Letters)
  and the package itself (#487).

* A cacheChaining jump's message now lists the events it skipped, numbered in the order they
  would have run, each with its cache ID (`.chainJumpPrepare()`), so a reader can see what
  was recovered instead of just the count.

## Changes

* `copyModule()` now makes a working copy under the new name (#194). It copies every file in the module except `.git` (before, only the top folder, `data/` and `tests/`, so a module's `R/` folder was left behind), renames files that contain the module's name, and replaces the name inside the module's `.R`, `.Rmd`, `.qmd`, `.md`, `.bib` and `.yaml` files (before, `defineModule()`'s `name`, `doEvent.<name>` and the rest still named the original). It no longer copies the module's data, only `data/CHECKSUMS.txt` and `data/.gitignore`; `data = TRUE` copies it all.

* The cacheChaining jump message now says what happened: "Using cacheChaining: restored 2 events from
  the cache (NRV_summary init, Biomass_summary init); continuing with the next scheduled event".
  It lists every restored event, including the one the jump lands on; the old text ("skipping ahead
  over 1 cached event to Biomass_summary init") read as if the last event would run next. Behaviour
  is unchanged.

## Bug fixes

* `moduleRmdToVignette()` copies `.bib` files kept beside the module's `.Rmd` into `vignettes/`, as well as the `citations/` and `figures/` folders. A module whose header names a root-level bibliography (the MPB modules use `bibliography.bib`) failed to build its pkgdown site with "File bibliography.bib not found in resource path".

* `simInit()` no longer fails with "argument 1 is not a vector" (or "names(x) must be a character vector") when an object a module expects comes through `inputs` rather than `objects`, and that module's `.inputObjects` runs. `objects` was subset by every user-supplied name, including those from `inputs`.

* `P()` works when a calling function's source file no longer exists. Outside an event, `P()` looks for the calling module through the source files of the functions on the stack, and stopped with "Specified path ... does not exist" on the first one missing: a package installed with source references points at its install-time temporary folder (testthat's and rlang's, in a test). Such files are now skipped.

* A future started inside a module's event no longer carries the whole `simList` to its worker. `spades()` keeps the running `simList` in `savedSimEnv()`, an environment that was built into the package's lazy-load database. With SpaDES.core installed with source references, every call of its code on the stack reaches those environments when serialized, and future (1.82.0) sends `sys.calls()` with every future: a module running futures on a cluster sent the whole `simList` once per SpaDES.core frame, about 3 GB per future in one LandWeb summary. The environment is now made when the package loads.

* `moduleObjects(sim)` reports each module's outputs. Given a `simList`, it built the outputs table from `inputObjects()`, so it listed every input twice and no outputs.

* A module's `loadOrder` metadata is kept when it contradicts a dependency inferred from objects. One such contradiction made `simInit()` drop every module's `loadOrder` and run the modules in an arbitrary order ("Could not automatically determine module order"), e.g. `Biomass_core` before `Biomass_borealDataPrep`. Now only the contradicted object dependencies are dropped, and a message names them.

* `repFiles()` finds each replicate's file on Windows when the replicate folder's path holds backslashes, e.g. a `tempdir()` with `/rep1` appended. It compared `dirname()` of the files, which gives forward slashes on Windows, with the folder as written, so every replicate stopped with "found 0" (PredictiveEcology/fireSenseUtils#267). Both sides now go through `fs::path_tidy()` before they are compared. It is textual (forward slashes for backslashes, `//` collapsed, no trailing `/`), so nothing is resolved as `normalizePath()` would, and a folder written `out//rep1` or `out/rep1/` also matches. `dirnamesFromSet()` matches on the paths with each backslash replaced by a forward slash, so it also finds replicate folders in backslash-only paths, and returns them as spelled in `files`.
* `simInit()` now stops, naming the package and the reason, when a module's `reqdPkgs` entry is installed but cannot be attached (e.g. its namespace is already loaded from another library at another version). It used to carry on and fail later with "could not find function". A `reqdPkgs` entry that is not installed still only warns, as before.
* The event-flow figure (`eventDiagram()`, `includeModuleEventFlow()`) draws the module functions that `init` calls only where they run. It drew every call in `init`'s code in the set-up of every run mode, one after the other, even calls in alternative branches or switched off by default (e.g. fireSense_summary's `hindcastFigures()` and `InitMulti()`, which run only in multi mode). Calls that run in every mode stay in the set-up, the others are drawn in their modes' frames, and calls off in every mode are listed with the events that are off. In `moduleEventFlow()`, `initCalls` keeps only the calls that run (or may), and the new `initCallStatus` gives each call's status and condition; the per-event figures and the object index follow them. `test-eventflow.R`, `test-eventflow-plot.R`, `test-eventflow-objects.R`.
* The v2 code checker (`codeCheckModule()`, `options(spades.codeCheckEngine = "v2")`) and the event-flow reader (`moduleEventFlow()`, `moduleObjects(byEvent = TRUE)`) read `=` as they read `<-`. A `=` statement parses as `expr_or_assign_or_help`, not `expr`, so a function defined as `f = function(sim)` (as `newModule()` wrote `doEvent.<module>`) was attributed to no function, and `sim$x = value` counted as a read of `x`, `sim = scheduleEvent(...)` as not assigned to `sim`, and `x = 1` as no local assignment. The event-flow object table and per-event figures therefore left out what each event's own code reads and writes. `test-codecheck.R`, `test-eventflow-objects.R`.
* SpaDES.core defined `%||%` four times, with three meanings of "missing"; the one in effect, from the last file collated, also took a left side of length 0 as missing. All four are gone and base R's `%||%` (R >= 4.4) is used (#530). No caller depended on the difference except event-flow evaluation, which still treats a parameter of length 0 as unknown, now explicitly.
* `newModule()` creates `citations/references_<name>.bib`, the bibliography the new module's Rmd names; without it the Rmd did not knit ("File citations/references_<name>.bib not found") (#529). The file is empty, for the module's references, and an existing one is kept.

* `Cache()` of a `simList` no longer fails with "is.list(x) is not TRUE" when an object has the same name as a module, e.g. `sim$climateYear` from the climateYear module. Hashing tried to merge the object with the module's entry; it now keeps them apart.

* `Plots()` no longer prints what a base-graphics `fn` returns. It printed any return value of an `fn` other than `plot`/`terra::plot`, so a function returning its data (even invisibly) dumped it to the console, e.g. every raster of fireSense_ELFs' ELF list. Only an object that draws when printed (ggplot, patchwork, lattice, a recorded plot) is printed.

* A new module's `.Rmd` (from `newModule()`) knits without internet. Its setup chunk downloaded the "Made with Markdown" badge from img.shields.io on every knit, so knitting failed offline (e.g. on a cluster) or when the site did not answer; the badge is now linked, not downloaded. `test-module-template.R` failed on CI this way (SpaDES.core#535).
* The `save` module no longer schedules a save from an `outputs(sim)` row that is already saved (`saved = TRUE`, e.g. a `Plots()` figure). Such a row records a file already written, and a cache hit restores it with the `saveTime` of the run that made the entry; when that run started earlier, the run stopped with "You have tried to schedule an event before start(sim) ... (spades event in save module)" (FireSense hindcasts: `.inputObjects` registering a `Plots()` row). Only rows still to be saved are scheduled. `test-cacheHitOutputsOwnRows.R`.
* `inputs(sim)$loadTime` is in the simulation's time unit for every row. Objects passed to `simInit(objects = )` (or set with `objs<-`) were given in seconds (e.g. 85836672000 for year 2720) beside rows in years, so a module reading it (canClimateData, for the years a rerun serves) got wrong times. The table now stores `loadTime` in seconds (attribute `unit = "second"`), as the simulation clock does, and `inputs()` converts it to the simulation's unit; `inputs<-` takes the simulation's unit (or the unit in a `unit` attribute). A `simList` saved before, without the attribute, reads as before. `test-load.R`.
* `moduleObjects()` with neither `sim` nor `module` no longer stops in `browser()`.

* An error in a module's `defineModule()` call (e.g. a parameter default that fails) is now reported once, as itself. `.parseModule()` also printed "Error in .parseModule(...) : object 'mess' not found" from a leftover `on.exit(try(mess))`, whose `mess` does not exist yet when `defineModule()` fails; on the first `simInit()` of a run it printed that line six times or more and hid which module failed. `test-defineModuleError.R`.

* The "done! took: ..." message that reproducible prints after "cropping...", "projecting..." and the like (`postProcessTo()`, so `prepInputs()`) no longer has a blank line after it when it is printed during an event. The `spades()` message handler wrapped it in a second `\b`, which `loggingMessage()` did not strip, so each one printed as `\b` on a line of its own. The `\b` handling now lives in `loggingMessage()`, so the `simInit()` and `spades()` message handlers cannot differ; a `\b` message in `simInit()` now also reads `\b done!` (a space after the `\b`), as it did in events. `test-progressThrottle.R`.

* A file-backed object (e.g. a `SpatRaster`) in a `simList` saved with `saveSimList(lazy = TRUE)` now loads anywhere like any other object. Its files are kept with it, in the sidecar directory (`<file>_lazy/cacheOutputs/`), and restored where its paths say when it is first used. A file in a temporary place (`cachePath`, `scratchPath`, `terraPath`, `rasterPath`, `tempdir()`, terra's temporary folder) or under none of the `simList`'s other paths, `projectPath` or `getwd()`, is restored only in the sidecar directory, never into a cache or scratch folder; `loadSimList(fetch = )` fetches them as it does the object. Before, only its path was kept (`files = FALSE`, as `SpaDES.project::outSave()` saves), so an object whose file was in a cache, scratch or temporary folder loaded as `NULL` on another machine. A list of file-backed objects (e.g. `historicalClimateRasters`) loaded elsewhere also failed with "replacement has length zero"; each element is now remapped by its own paths. `test-saveLoadLazy.R`.
* On an event cache hit, a file the cached event wrote and added to `outputs(sim)` (e.g. a `Plots()` figure) is now copied to this run's `outputPath`, and its row points there. It kept the path in the `outputPath` of the run that made the entry, so a saved run's archive held another run's figure. `test-cacheHitOutputsOwnRows.R`.
* On an event cache hit, a row the cached event added to `outputs(sim)` for one of its own module's outputs (e.g. `registerOutputs(filename = f, objectName = "pde")`) is now restored. It was dropped, though its file was kept, so a run that hit the entry did not list that file in its outputs. Rows naming the module's own outputs are now left out only for an entry saved before the `eventOutputsAdded` tag, whose rows are the saving run's whole table. `test-cacheHitOutputsOwnRows.R`.
* A cached event no longer has to put back old copies of objects it never makes. Its cache entry kept, and its cache hit restored, every `createsOutput` of its module that is not also an `expectsInput`, whether or not the event wrote it, so a later event's hit put an old copy back over an object an earlier event had just remade (FireSense: `fireSense_dataPrepFit`'s `prepIgnitionFitData` restored an old `fireBufferedListDT` after `prepSpreadFitData` had rebuilt it). A module can now say which events write an output: `createsOutput("x", "data.table", "...", events = "prepSpreadFitData")` (one or more event types; `".inputObjects"` for the module's `.inputObjects`). An event's entry then keeps, and its hit or a cacheChaining jump restores, only the outputs declared for its event type, plus those that declare no `events`. Entries saved before a module declared `events` are restored the same way. A module that declares no `events` behaves, and is keyed, exactly as before; adding `events` changes the cache keys of the module's events (the `outputObjects` metadata is in them), not those of its `.inputObjects`. Older versions of SpaDES.core accept and ignore the column. `createsOutput()` called with an argument that is not character (e.g. `desc = NA`) dropped its named arguments, `events` included; it now keeps them. `test-cacheOutputsEvents.R`.
* A message printed during `spades()` no longer hangs the run at 100% CPU when the code running at the time has its own variable `sim` that is not a `simList`: `loggingMessage()` restarted `.whereInStack("sim")` from the same frame forever. It now takes the innermost `simList` named `sim` on the call stack in one pass. `test-loggingMessageNonSimList.R`.
* `simInit()` now widens `spades.messagingNumCharsModule` for the children of a parent module, not only the modules the user named, so child modules such as `fireSense_ELFs` and `fireSense_burn` no longer print under the same shortened name in log lines. `test-childModuleNameWidth.R`.
* `simInit(alreadyRun = )` now also gives the new modules an object the run created but never saved as a file, when the run's `simList` has it (e.g. `studyArea`, `climateYearRecord`), with its value at the end of that run; a message names them and `sim$._alreadyRun$objects` records them. It stopped on them before.

* The `moduleCoverage()` test in `test-DESCRIPTIONfromModule.R` is skipped inside a covr run. With covr 4.0.0 its nested coverage run made the enclosing one fail at the end with "Can't read coverage trace file .../modE2E/R/covr_counters.rds": the module's test process also loads the outer run's instrumented SpaDES.core, and covr now keeps one counters file per process, so the outer trace pointed at modE2E's counters, deleted when the inner run ended. The test still runs in `R CMD check` and `devtools::test()`.
* `test-wrapSimListTags.R` no longer expects `clearCache()` to delete an entry's `.lock` files, which `reproducible` no longer removes (a lock may be held by another process).
* An error while evaluating a module's `defineModule` (e.g. a parameter default that calls a function that fails) now stops `simInit()` with the module name and the original message. It was turned into a warning, so `simInit()` then failed with "no applicable method for `@` applied to an object of class character" and the real message was lost among the warnings. `test-defineModuleError.R`.
* An object whose name starts with `.` (declared by a module, e.g. fireSense's `.ELFind`) that a module sets in an `init` run during `simInit()` (`spades.allowInitDuringSimInit`) now reaches the `simList`: only `objs()`, which leaves such names out, was copied back. `test-nestedAndEarlyInit.R`.
* A `simInit()` inside an event of `simInitAndSpades()` (a nested simulation, as `Biomass_borealDataPrep` runs `Biomass_core`) loads its modules' `reqdPkgs` again. `simInitAndSpades()` and `restartSpades()` set `options(spades.loadReqdPkgs = FALSE)` for their `spades()` call, so the option stayed `FALSE` while the events ran; `Biomass_core`'s `%>>%` (`fpCompare`) was then "not found" unless another module of the outer simulation listed `fpCompare`. They now mark the `simList` instead, and only that `spades()` call skips the reload. A `spades.loadReqdPkgs = FALSE` set by the user is unchanged. `test-nestedAndEarlyInit.R`.
* `dirnamesFromSet()` now finds replicate folders named by the bare number (`out/370/16/x.tif`, as `SpaDES.project::pathBuild()` writes them with the field label off). Before, only `<prefix><N>` folders (`rep16`) were recognised, so multi-mode summaries found no replicates. The bare-number fallback applies only when no `<prefix><N>` folder occurs in `files`; for each file the deepest all-digit directory with an id in `set` is used. Results for `<prefix><N>` layouts are unchanged. `test-dirnamesFromSet.R`.
* A simulation no longer stops with "missing value where TRUE/FALSE needed" when the `.Cache` attribute of an event's result has no `newCache` entry. `.chainRan()` and `restartOrSimInitAndSpades()` now count that as 'not newly computed'. The reads of `attr(, ".Cache")$newCache` now all go through `.newlyCached()` / `.loadedFromCache()` (`.chainRan()`, `restartOrSimInitAndSpades()`, `Plots()`), so a missing entry cannot yield `NA` or `logical(0)` again. `test-cacheChainingRan.R`.
* `saveSimList()` now archives the files in `outputs(sim)` and `inputs(sim)` when the `simList` has no file-backed object. It archived only when there was one, so a `simList` of plain objects was saved without its output files. `test-cacheWholeRun.R`.

* A cacheChaining jump over a skipped entry saved without the `eventObjectsChanged` tag (any entry made before 9c8f6e3e) restored every object its module declares, an `expectsInput` its `.inputObjects` only read included, from the entry's own copy over the live one. The live copy, restored by an earlier step, was replaced by an old one, so every later event digested a stale object and missed or hit the wrong entries (FireSense: `ignitionFirePoints` in `fireSense_summary .inputObjects`). `.chainJumpFinish()` now reads what such an entry's event changed (`attr(, ".Cache")$changed`) from the loaded entry, before restoring, and restores only those objects, as an entry with the tag and a plain hit do. `test-cacheChainingJump.R`.
* A run whose `outputs` save a raster with `fun = "writeRaster"` stopped with "[writeRaster] file exists" when rerun into the same `outputPath`. `saveFiles()` now passes `overwrite = TRUE` unless the `outputs` row sets `overwrite` itself, so a rerun replaces its own files, as it already did for `saveRDS`. `test-save.R`.
* After a cacheChaining jump, the module the jump landed on kept the values its cache entry was saved with for parameters that are not part of the key (`cacheKey = FALSE`, `.useCacheArgs` `omitParams`, or not read by the event under `spades.cacheKeyReachable`), so a run label set through `.globals` came back from an older run (FireSense: `fireSense_spreadFit` got `fitFileSuffix = ""`). A hit restored all of a module's parameters from the entry, and `simInit()` and `.runEvent()` then put back the live values for the module the call started from, which in a jump is not the one restored. A hit now decides once, in `.prepareOutput()`, for the module whose entry it is: it takes from the entry the parameters in the key and those the event itself changed, and keeps the live value of every other one; the two put-backs are gone. An event that changes its own parameters (`P(sim, "x") <- ...`) now keeps the change for a parameter outside the key, run fresh or from the cache (the put-back reverted it); the change is recorded in a new `eventParamsChanged` tag, and a jump may land on such an entry but not skip past it. `test-cacheHitParams.R`, `test-cacheChainingJump.R`.
* A plain (non-chaining) cache hit on an event collapsed a duplicate the run had really scheduled. `.prepareOutput()` merged the queue stored in the entry with the live queue and called `unique()` on the union (`.mergeEventQueues()`, added in #457 to stop a hit duplicating an event the live run already had), so two identical queued events (a module calling `scheduleEvent()` twice with the same time, priority and type: fireSense_spreadFit init, burnSummaries init, NRV_summary init) became one. The queue is part of every later event's cacheId, so after the hit every later event missed and was re-saved with the collapsed queue; the next identical run collapsed one step further, and a fully cached run was reached only after one run per such hit. The doubled event also ran once instead of twice. A hit now replays the entry's own `eventQueueDelta` tag onto the live queue, as a cacheChaining jump does (`.chainReadDelta()`, `.chainApplyDelta()`), so the queue after a hit is the one the real run had. An entry saved before the tag existed still uses `.mergeEventQueues()`, which now adds a cached event once per copy the cached queue has beyond the live queue: #457's case (an event in both queues, not added by the cached event) still comes out once. `test-cacheHitEventQueueMultiplicity.R`, `test-prepareOutputEventDedupe.R`.
* A cacheChaining jump stopped at any event of a module whose earlier, skipped event had created a `mod` object, and the run started a second jump at the next event (FireSense: `fireSense_dataPrepFit prepIgnitionFitData` sets `mod$allYears`, so a 3-event jump was followed by a 2-event jump; `fireSense_spreadFit spreadFitPrepare` sets `mod$covsX1000`, so two consecutive chained events were each restored on their own). The chain digest (`nonObjectsForCacheChaining()`) looked up the module's `mod` object names in the module's function environment, where they are not, so each became an NA-named `NULL` and the digest changed with the set of `mod` objects present; a jump rebuilds that digest before the skipped events are restored, so it never matched. The digest now takes only names bound in the function environment. A jump also restores the `mod` objects every skipped event changed (a hit restores only its own event's changes, so one made by a skipped event of the landing module was lost), read from a new `eventModObjectsChanged` tag; an entry without the tag is loaded to find out. The `eventQueueDelta` and `eventObjectSynonyms` tags are now written on every new entry, not only on one with a previous entry to chain from. One-time cost: the recorded chain links of a module that had `mod` objects when its events ran have a new digest, so the first run after this change takes ordinary cache hits at those events and re-records the links; the next run chains and jumps as before. `test-cacheChainingJumpModObjects.R`.
* Caching the `.inputObjects` of a module that calls `compiler::cmpfun()` at top level (Biomass_core) ran for minutes at full CPU and then stopped with "C stack usage ... is too close to the limit". Since the `globalVariables()` fix below, module code was evaluated in an environment holding `.packageName`, where `compiler::cmpfun()` fails ("namespace found within global environments"); `evalWithActiveCode()` then reran the expression as active code in an environment holding the caller's `sim`, and copied that `sim` into the module environment. The simList then contained itself, and its digest recursed without end. `.packageName` is now set only for the `globalVariables()` calls themselves, the active-code pass no longer leaves `sim` in the module environment, and the `simList` method of `.robustDigest()` skips a simList already being digested further up (as reproducible's environment method does), so a self-referencing simList digests in finite time. Digests of other simLists are unchanged.
* A cacheChaining jump lost an object a skipped event had produced when a later module in the jump declared it as a `createsOutput` but did not write it (Biomass_core declares `speciesLayers`, which `Biomass_borealDataPrep`'s `.inputObjects` makes): the jump took the later module's declaration as that object already restored, but a cache entry restores only the objects its event changed, so nothing supplied it and the FireSense run stopped in `Biomass_borealDataPrep` init with "'speciesLayers' are missing". A jump now decides what a later step restored from what that entry's event changed (`.chainRestored()`), as a cache hit does.
* A cache hit on an event (or `.inputObjects`) merged every `outputs(sim)` row of the cached simList into the live run, including rows the run that saved the entry already had from other modules (e.g. a `Plots()` figure). When a run with a later `start(sim)` hit such an entry, the foreign row's `saveTime` fell before its start and `spades()` stopped with "You have tried to schedule an event before start(sim)". A hit (and a cacheChaining jump) now restores only the rows the cached event itself added, read from the `eventOutputsAdded` tag, which is now written on every new entry rather than only on entries that chain from a previous one. Entries saved without the tag restore all their rows, as before.
* A module whose `R/` files call `globalVariables()` at top level (the `R CMD check` idiom, and the normal one once `convertToPackage()` makes the module a package) failed in `simInit()` with "The namespace for package "SpaDES.core" is locked; no changes in the global variables list may be made". Module code is evaluated in an environment whose top-level environment was the SpaDES.core namespace, so `globalVariables()` tried to change it. That environment is now its own top-level environment while the module code is evaluated, so the call succeeds and changes nothing outside the module.

* `convertToPackage()` imported every package in `reqdPkgs` whole, so two packages exporting the same name (`Require` and `SpaDES.core`, `data.table` and `purrr`) made installing the converted module warn "replacing previous import", and `R CMD check` report a WARNING. A name exported by several packages is now imported only from the package that already won it, with `import(pkg, except = ...)` for the others, so no name is bound to a different function than before.

* `convertToPackage()` skipped packages named in an explicit `importFrom()` by matching their names as an unanchored regular expression, so `importFrom(sp, ...)` also dropped `spatstat.geom`, and a `.` in a name matched any character. Package names are now extracted from the `importFrom()` line (quoted or not) and compared exactly.

* `dirnamesFromSet()` returned the wrong folder in two cases. With `leafOnly = FALSE`, a file in a subfolder of a replicate (`out/rep1/figures/plot.png`) gave `out/rep1/figures` instead of `out/rep1`. With `leafOnly = TRUE`, a zero-padded folder (`rep01`) came back as `rep1`. It now returns the replicate directory, with its padding as on disk.

* `time(sim) <- value` failed with "unable to find an inherited method" when terra was attached after SpaDES.core, because SpaDES.core defined its own `time<-` generic next to terra's. SpaDES.core now adds its `simList` method to terra's generic and re-exports it, so it works in either attach order.

* With `spades.cacheChaining = TRUE`, a run that read a cache entry while another process was recording a chain link on it failed with `argument specifying columns received non-existing column(s): cols[4]='event'`. A link is now recorded as one tag (`eventChainLink_<postCacheId>`), so one locked write records all of it; the entry's tags are read under that lock; and an incomplete or unreadable link means no jump, never an error. Links recorded as six `cacheChaining_*` tags are still read when complete.

* With `spades.cacheChaining = TRUE`, a chained event or `.inputObjects` cache hit ignored changes to the module's metadata values (`version`, `reqdPkgs`, ...), which the ordinary event cache key does digest, so it restored the entry recorded before the change. The chain key now includes those values. Existing chains are broken once.

* `loadSimList()` reads a `.zip` archive on Linux and macOS again. `archiveExtract()` renamed every archive to `.tar.gz` before reading it, so a simList saved on Windows failed with "cannot open file '<name>.tar.gz'".

* The `simList` methods of `.wrap()` and `.unwrap()` (R/cache.R) take `filebackedPath` instead of `cachePath`,
  following reproducible, where the first path argument is not only a cache location. `cachePath` still works,
  silently for now. Calls inside SpaDES.core use the new name. Needs reproducible >= 3.2.1.9062.
* `saveFiles()` saved `.rds` outputs with `base::saveRDS`, which keeps only the external pointer of a
  terra `SpatRaster`/`SpatVector`, so `readRDS()` returned an unusable object ("external pointer is not
  valid"). `saveFiles()` now passes the object through `reproducible::.wrap()` before `saveRDS`, `qs::qsave`
  and `qs2::qs_save`, and `inputs` applies `.unwrap()` after `readRDS`, `qs::qread` and `qs2::qs_read`
  (also for terra objects inside a list). A file-backed `SpatRaster` is wrapped with
  `copyFiles = TRUE`, so its file is copied next to the `.rds` (in `cacheOutputs/`) and the output
  is self-contained; this needs reproducible >= 3.2.1.9062. Read such a file manually with
  `reproducible::.unwrap(readRDS(f), filebackedPath = dirname(f))`.

* A synonym that a cached event adds with `objectSynonyms()` (e.g., in a module's `init`) was lost on a
  cache hit when the `simList` already had synonyms: the change was not recorded, so only the pre-event
  synonyms were rebuilt. `.prepareOutput()` now rebuilds the synonyms of both the live `simList` and the
  cache entry. A cacheChaining jump applies the synonyms of each event it skips as well (the
  `eventObjectSynonyms` tag on the entry, or the entry itself if it has no tag), so the `simList` after a
  jump has the synonyms a non-jumping run has. The same holds for `outputs(sim)` rows a skipped event
  added: a skipped entry that added rows (`eventOutputsAdded` tag, or no tag) is loaded and merged as a hit would.
* cacheChaining jumps almost never engaged in the `.inputObjects` phase. `.chainWalk()`
  (R/cacheChainingJump.R) stopped at any entry without a recorded `eventQueueDelta`, and
  `.inputObjects` entries saved before the delta existed are cache hits that never re-run, so they never
  gained one. An `.inputObjects` event schedules nothing and runs at `start(sim)`, so its delta is known:
  the walk now uses that implied delta. Event-phase entries without a delta still stop the jump.

* The ledger (`envir(sim)$._urlLog`) lost records in three places. `simInit()` with
  `spades.allowInitDuringSimInit = TRUE` replaced the outer sim's ledger with that of the second sim that ran
  the early `init` events (R/simulation-simInit.R); the two are now merged. A cacheChaining jump never
  recorded the URLs of the events it skipped, and tagged the landing event's URLs with the module and event
  the jump started from (R/cacheChainingJump.R); each skipped entry's URL tags are now replayed with that
  event's own module and event. `spades(cache = TRUE)` collected the run's URLs in the outer `Cache()`, which
  wrote them to the session log instead of the sim (R/simulation-spades.R). A whole-`spades()` cache hit now
  merges the entry's records into the live ledger, and an event hit never takes `._urlLog` from the entry
  (`lsObjectsChanged()`, R/cache.R). The ledger is still kept out of `.robustDigest()`.

* A cacheChaining jump installed the event queue stored in the entry it landed on
  (`.prepareOutput()`, R/cache.R). That queue belongs to the run that saved the entry, and
  `.inputObjects` entries are shared by runs with different module sets, so a run whose modules had
  been renamed queued the old names and failed in `.runModuleInputObjects()` ("attempt to select less
  than one element in get1index"); a module present only in the live run could also lose its events.
  The queue after a jump is now the live queue with the skipped events removed and what each of them
  scheduled added. Each cached event stores its own queue change (an `eventQueueDelta` tag, written
  when the event runs), the walk replays those link by link, and it only skips an event that is next
  in the live queue as replayed so far. An entry saved before this change has no delta: a jump stops
  before it and that event is an ordinary single-event cache hit. The delta also records the event's
  own time in seconds, which replaces the `eventTime` tag (in the simList's unit at record time) as the
  time a jump reports for a skipped event.

* A cacheChaining jump over several cached events announced its events three times, and the `Cache()`
  messages named the event the jump started from. It now prints one line, "cacheChaining: restored
  <n> cached events in one step", followed by the numbered list of events; "Using cacheChaining ..."
  is left to a chain of one event. The "Object to retrieve" and "Loaded!" lines name the landing
  event's function, and the "cacheId passed to override automatic digesting" message is suppressed
  for a chained call (with reproducible >= 3.2.1.9051; older versions still print it).
* "New objects created:" no longer prints `<char>` above the names and the `newObjects` header again
  below them when there are more than 20 names.

* `moduleMetadata()` on a parent module whose children are on disk returned `NULL`/`NA` for the parent's
  own `name`, `version`, `description`, `authors` etc., because `simInit()` expands the parent and drops
  its row. Those fields now come from the parent's file; the children's `parameters`, `inputObjects`,
  `outputObjects` and `reqdPkgs` are aggregated as before.

* `newModule(type = "parent")` wrote an unparseable module file when the `children` (or the
  resulting `version` list) were long enough for `dput()`/`deparse()` to wrap over several lines.
* `downloadModule()` could not check a local module's version when `version` is a named list (the
  format since SpaDES 1.3.1.9044), so it errored on any parent whose children are already local.

* With `spades.cacheChaining = TRUE`, a module with a list-valued `expectsInput` never chained, even
  when nothing had changed. `.chainExternalInputsMatch()` (`R/cacheChainingJump.R`) looked the
  input's recorded digest up under its bare name (`sim..list.<object>`), but `Cache()` records a
  list element by element (`sim..list.<object>.<element>`), so the input always read as "not
  recorded" and the run printed "an input ... has changed; not chaining". It now flattens the
  current digest the way `Cache()` names the tags and compares the two as multisets.

* Regression test for a memoised cached event (`reproducible.useMemoise = TRUE`, `.useCache =
  "init"`) that writes a file-backed raster: `makeMemoisable.simList()` (`R/cache.R:1308`) calls
  `Copy(sim)` on the unwrapped simList, and until reproducible's `fix/cache-file-copies` branch
  (`>= 3.2.1.9050`, now the `Imports` floor) that `Copy()` wrote a "<name>_1.tif" beside the
  original file, so two processes sharing an output folder overwrote each other's copy.

* With `spades.cacheChaining = TRUE`, a jump landing on a module's `.inputObjects` could drop an
  `expectsInput` that a skipped module in between had produced, when the landing module only read
  that object and never reassigned it. The landing entry's own cache hit only restores objects it
  actually changed (`.prepareOutput()`'s `lsObjectsChanged()`, `R/cache.R`), so an unchanged,
  merely-read `expectsInput` is not among them; a normal (non-jumped) run never shows this because
  the live simList already has that object, supplied by whichever module produced it, running just
  before -- a jump skips that module, so nothing else supplies it. `.chainJumpFinish()`
  (`R/cacheChainingJump.R`) treated every one of the landing module's declared `expectsInput`s as
  already restored; it now only assumes that for the module's own `createsOutput`s
  (new `.chainCreates()`), so a merely-read input is still recovered from the skipped module that
  actually produced it. Only `.inputObjects` jumps were affected; the event-jump path already
  used `createsOutput` only.

* With `spades.cacheChaining = TRUE`, `cacheChainingPost()` added EVERY cached event's outputs
  to `produced` -- the set of objects a later chain link may trust without re-digesting --
  including events that were not themselves restored from the recorded chain (a fresh
  recompute, or an ordinary digest-based cache hit). A downstream module's genuine chain hit
  could then skip re-digesting an object that a fresh recompute upstream had actually changed,
  and silently return a stale cached result. `cacheChainingPost()` now only adds an event's
  outputs to `produced` when that event was itself a chain hit or was jumped over/landed on by
  a jump; any other cached event's outputs are removed from `produced` instead.

* A cache HIT on a module's `.inputObjects` no longer drops an object that module set but
  declared only via `createsOutput` (not also `expectsInput`). `.runModuleInputObjects()`
  passed only the module's own declared `expectsInput` names as the `outputObjects` argument
  to the `Cache()` call wrapping `.inputObjects`, which decides what a cache hit restores; an
  output-only object was never in that set and silently vanished from the simList on reload (a
  cache miss never showed this, since it returns the live, freshly computed sim). A separate
  `moduleSpecificOutputObjects`, the union of the module's own inputs and outputs, is now used
  for that argument; the cache key itself is unaffected.

* A cached `.inputObjects` entry no longer saves `simInit()`'s transient resume state
  (`sim@.xData[["._simInitContext"]]`, `._rmo`). `.wrap.simList()` copied it into the saved
  `simList` raw, without `.wrap()`ing it, so a terra object passed to `simInit()` via
  `objects =`/`inputs =` was saved unwrapped and came back with a dead pointer
  ("external pointer is not valid") the next time the entry was loaded. `.unwrap.simList()`
  also drops the state if a pre-existing cache entry still has it, and `.runEvent()` restores
  the live `sim`'s own `._simInitContext` if a cache hit replaces `sim`'s environment.

* With `reproducible.useMemoise = TRUE`, a `cacheChaining` jump followed by a plain cached event on the same entry,
  in the same session, failed with "did not return a simList (got an object of class "list")". The jump reads
  skipped entries with `reproducible::loadFromCache()`, which memoised them in a form `Cache()` did not read back.
  Fixed in reproducible; requires reproducible >= 3.2.1.9044. The cacheChaining jump tests now run with memoise off
  and on.
* With `reproducible.useMemoise = TRUE`, a later event could change the memoised copy of a cached event, so the next
  run in the same session got wrong values from that cached event, with no error. `makeMemoisable.simList()` now
  `Copy()`s the `simList`, so objects changed in place (e.g. a `data.table` with `:=`) are copied too; reproducible
  3.2.1.9044 now memoises every entry through `makeMemoisable()`.

* A cached `simList` now names its files in the cache entry's tags, as a cached list does. `.wrap.simList()` wraps
  its objects with reproducible's `.wrap()`, which collects the tags of what it wraps (a file-backed raster's
  `origFilename`, `filenamesInCache`, ...), but `list2env()` then dropped them, so `showCache()`, `clearCache()` and
  the cloud cache could not see the files of, e.g., a cached `.inputObjects`. Existing cache entries still load.

* `suppliedElsewhere()` now reads `where` by value. It took it from `match.call()`, unevaluated, so
  `where = c("sim", "user")` was read as "c", "sim", "user": the "c" matched "cyclic", and the future-init
  check the caller had left out ran anyway. A module then saw an object as supplied by another module's init
  event and skipped its own default. `where = <a variable>` stopped with "where must be ...".

* The `.seed` module parameter now restores the session's random number stream after the seeded
  event, including when the event errors, as `?simInit` documents. `doEvent()` assigned the saved `.Random.seed` to a local variable,
  so every later event, and the session after `spades()`, kept drawing from the event's fixed seed.
* An event's cacheId no longer depends on whether `outputs(sim)$arguments` is an `AsIs` column or a
  plain list. `.robustDigest()`'s `simList` method drops the outputs *rows* for a module-level call
  and then digests what survives -- the column structure: names, order and class. `arguments` is
  `AsIs` when rows were added through `outputsAppend()`, which wraps the column with `I()` so
  `rbindlist()` will bind it, and a plain list otherwise, so with the rows gone that class was
  essentially all the digest saw. The same event consequently got two different cacheIds depending
  only on how its outputs happened to be built. Seen in a FireSense run: across 2395 cache entries
  the `sim.outputs` component took exactly two values, `5d0cef838b366d87` and `fd0dc16cc74b5a3c`,
  spread across unrelated modules, so warm caches missed and events re-ran. The class is now
  normalised before digesting; the outputs' contents still affect the cacheId as before.
* `newModule()` no longer writes a `NEWS.md` whose heading contradicts the version it declares. The
  generated file said `# <moduleName> 0.0.1 (<date>)` -- a released version, and a release date --
  while the generated module code declared `version = list(<moduleName> = "0.0.0.9000")`.
  `defineModule(version = ...)` is a module's only version record, so every new module started out of
  step with itself. The heading is now `# <moduleName> (development version)`, the convention
  `usethis::use_news_md()` uses for packages, and takes a version and a date when the module is first
  released.

* `newModule(type = "parent")` now gives its children the same starting version it gives itself.
  Children were hard-coded to `"0.0.1"` while the parent took `moduleDefaults[["version"]]`
  (`"0.0.0.9000"`), so a new parent's metadata disagreed with each child's own module file.

* `newModule()` no longer writes absolute paths into a generated module. Three templates
  interpolated the path the module was created at, which `checkPath()` returns absolute: the four
  metadata table chunks and the `downloadData()` advice in `module.Rmd.template`, the `cd` line in
  `README.template`, and `modulePath` in `test-template.R.template`. Those paths resolved nowhere but
  the machine that ran `newModule()`, so a generated module's own `render-module-rmd` CI, the pkgdown
  site built by `moduleRmdToVignette()`, any manual assembled by `SpaDES.docs::prepManualRmds()`, and
  its own unit tests all read a directory that was not there. The `.Rmd` now uses `".."` throughout,
  matching the subtitle and authors lines that already did; the unit test template uses
  `file.path("..", "..", "..")`, relative to `tests/testthat/`.

* Recovering an event from the cache no longer leaves a duplicated event in the queue. When
  `.prepareOutput()` merged the queue the cached run had with the live one, it first wrote a sort key
  into every event -- `2` on the cached events, `1` on the live ones -- and only then called
  `unique()`, stripping the key again after sorting. An event sitting in both queues was therefore not
  identical at the moment `unique()` ran, survived as a duplicate, and re-emerged with the key removed:
  two byte-identical events. The merge now de-duplicates before any sort key exists and takes the
  tie-break from provenance instead of from a field written into the event.

  The effect compounded, because the event queue is part of an event's cacheId: a warm hit on one event
  returned a queue with a duplicate, so the next event digested a different `sim.events`, got a
  different cacheId, and missed. A warm cache turned itself cold. Measured on a FireSense cache, of the
  entries identical in every digest component except the event queue, 17 of 17 differed by exactly one
  event and in every case it was a duplicate of one already queued -- never a new event -- across
  `burnSummaries`, `Biomass_summary`, `Biomass_speciesData`, `Biomass_speciesParameters`, `NRV_summary`,
  `fireSense_dataPrepFit`, `fireSense_dataPrepPredict`, `fireSense_IgnitionFit` and
  `fireSense_IgnitionPredict`.

* `cacheChaining` stopped chaining for good once a link had been recorded twice under the same
  cache entry -- e.g. first by an earlier version, whose digest differs. The reader flattened a
  link's recordings into one row, so the repeated tags were renamed (`digestNonObjects.1`, ...)
  and only the oldest was compared, and the writer then appended another copy on every run. A
  link's tags are now replaced rather than appended, and its newest recording is the one read, so
  a cache left in that state chains again after its next run.

* `cacheChaining` keyed a chain link on the previous entry plus the module's code and
  parameters only. That fixes every input the chain produced, but not an input the module
  reads from outside the chain -- an object supplied at `simInit()`, or written by an uncached
  event -- so the same chain followed by a different such object returned the entry computed
  from the old one. Those inputs are now digested and compared with what the entry recorded
  before a link is used.
* The chain digest (`digestNonObjects`) is now computed from the deparsed module functions
  and unnamed atomic values. Digesting the closures folded in the module environment, whose
  contents change during a run, and `setDT()` stripped names from a shared vector by reference,
  so the same code could digest differently at record time and at replay time. Chains recorded
  by earlier versions do not match the new digest and are re-recorded on the next run.

* On an event cache hit, outputs recorded with `registerOutputs()` were lost except one per
  save time: merging the cached `outputs(sim)` dropped duplicates while ignoring `file`, and
  those rows differ only by `file`. Duplicates are now matched on the file's basename, so
  the same file saved under a different `outputPath` is still recorded once.
* The `moduleRmdToVignette()` example no longer carries a `\dontrun{}` block that installs the
  package rendition and builds its \pkg{pkgdown} site. Run under `--run-dontrun` (as
  \pkg{reproducible}'s downstream check does), it failed: the runner has no \pkg{pkgdown}, and the
  rendition does not install anyway because its `Authors@R` is written as
  `structure(..., class = "person")`, which R rejects (see `?convertToPackage`). Those two lines
  are now shown in the function's description instead.

* `Plots(useCache = TRUE)` failed with "argument is of length zero" when caching was switched off
  (`reproducible.useCache = FALSE`, which `spades.useCache = "eventsOnly"` sets inside `spades()`): the
  cache record it consults does not exist then. It now simply plots. Its exit handler also ran
  `clearCache(cacheId = NULL)` in that case, which empties the whole cache; the handler is now only
  registered when there is a record to clear.

* The progress-tick handler no longer fails with "argument is of length zero" when a
  non-dynamic progress frame follows a dynamic (`\r`) one -- e.g. a Google Drive download
  inside an event followed by an extraction. The dynamic frame now records
  `.progressLastShown` as well, and the throttle tolerates it being unset.

* With `options(spades.cacheChaining = TRUE)`, an event could skip straight to the cacheId
  recorded after the previous event even when its `.useCacheArgs` had changed. A chained
  cacheId bypasses Cache()'s digest, so a `.cacheExtra` (or `omitArgs`) meant to change the
  key had no effect: the event kept returning the entry recorded before the change. The
  `.useCacheArgs` that affect the key are now part of what the chain matches on, for events
  and `.inputObjects`.

* After a Cache hit on `.inputObjects` or an event, the params that are not cached on
  (`.useCache`, `.useCacheArgs`, `.useCloud`) were put back by position, using an index
  built on the module's current param names but applied to the cached param list. Adding
  or removing one of those params does not change the cacheId, so an older cache entry
  still hits, and its values shifted: a module that gained `.useCloud` ahead of
  `.useCacheArgs` got `.useCacheArgs = TRUE` and the next cached event stopped with
  "subscript out of bounds"; the reverse handed `.useCloud` the `.useCacheArgs` list.
  They are now put back by name.

* `moduleCoverage()` did not measure a module's tests, and its result could not be
  tallied. It ran covr's default `type = "tests"`, i.e. only the top-level `tests/*.R`;
  a module has no `tests/testthat.R`, so its testthat suite never ran, while a stale
  top-level script (such as an old `tests/Test_<module>.R`) did, and failed the whole
  run. It now runs `tests/testthat/` against the instrumented package. Separately, the
  remapped coverage carried a plain `srcfile`, which `covr::percent_coverage()` cannot
  read ("vector size cannot be infinite"); it now carries a `srcfilecopy`. And coverage
  on a module's own `R/*.R` files kept the temporary build directory's path, which
  nothing in the repository matches; it is now mapped to the module's `R/` directory.
  Only code the tests call directly is counted: `simInit()`/`spades()` evaluate a
  module's functions from `<module>.R`, not from the instrumented package.

* `documentModule()` wrote the header of `R/READONLYFromMainModuleFile.R` without a
  trailing newline, so the first line of the module file was welded onto the last `#%`
  comment line. Harmless when that line is itself a comment, which is why it went
  unnoticed; a module whose first line is code lost that line into a comment.

* `documentModule()` located the `defineModule()` block to cut with
  `grep("defineModule", gpd$text)`, which matches every mention rather than the call, so
  the result can have more than one row. `a:b` on the two-column result then used only
  the first element of each and warned (`numerical expression has 2 elements: only the
  first used`). It happened to produce the right range; it was not choosing it. The
  widest spanning row is now selected explicitly, and the cut range is recorded in the
  generated file's header as `#% removedLines: <start>-<end>` so coverage can be mapped
  back from it.


* the cache chain is now RECORDED whether or not `options(spades.cacheChaining = )` is
  set; the option decides only whether a recorded chain is USED. Recording used to be
  gated too, so a pass run with the option off left no tags behind and the later pass --
  the one that would actually benefit -- had nothing to chain from. That required knowing
  in advance, on the first pass, that chaining would be wanted later. Recording costs a
  `CacheDigest()` of the module's functions plus one tag write: measured at about 4 ms per
  event (2.7 ms + 1.1 ms), against events that run for seconds or longer.

* `spades(events = )` also accepts two reserved entries, `.stopBefore` and
  `.stopAfter`, which specify a *barrier* rather than a whitelist: every event the
  modules schedule runs as usual and the call ends at the named event. Each takes
  the same form as `events` itself, e.g.
  `events = list(.stopBefore = list(myModule = "run"))`. This is for the case a
  whitelist cannot express -- "run whatever is scheduled, but do not cross this
  line" -- since the schedule of a discrete event simulation is emergent and so
  cannot be enumerated in advance. A `.stopBefore` event does not run and stays on
  the queue, so the returned `simList` resumes from exactly that point.
* `stoppedAt()` reports whether a `spades()` call ended at such a barrier, and
  which one. Needed because a barrier stop is otherwise hard to distinguish from a
  completed run: `.stopBefore` leaves the clock and queue untouched, so calling
  again with the same barrier returns an equivalent object, and `.stopAfter` leaves
  the `simList` reporting itself finished with events still queued. The record's
  `time` is the barrier event's own scheduled time, in the `simList`'s time units, so
  it is comparable with `time()` and `end()`; `moduleName` and `eventType` are plain
  unnamed scalars.
* `options(spades.cacheChaining = TRUE)` fixes: an uncached `.inputObjects` no
  longer leaves the previous module's `cacheId` on the `simList`, which could
  chain a later module off a state that no longer described it; and all chains
  recorded against one cache entry are now found, not only the first.
* a module's `.inputObjects` now runs when the module declares no `expectsInput`.
  It was skipped, because `all(logical(0))` is `TRUE` and so a module declaring
  nothing fell into the "user already supplied everything needed" case.

* `convertToPackage()` wrote `Description: paste <text>` whenever a module's
  `description` was a `paste()` call -- metadata is captured unevaluated, and the
  call was being deparsed into the field. Module metadata fields are now
  evaluated.
* `convertToPackage()` read a module's version as `eval(md$version[[2]])`, which
  assumes the metadata's `version = list(<module> = "x.y.z")` has exactly that
  shape. It now looks the module up by name and falls back safely.

* `outputs<-` no longer renames a file that `registerOutputs()` recorded, and no
  longer treats the time unit appearing anywhere in a *path* as meaning the
  filename is already time-stamped. Both left `outputs(sim)$file` naming files that
  do not exist.

* `saveSimList()`/`loadSimList()`: the warning for a file-backed object whose
  backing file is inaccessible no longer prefixes the underlying message with
  `Error:`, which read as a failure when the load in fact continued.
* `loadSimList()` is now much faster for simulations that carry large module
  objects (`mod`). Reparsing module source code copied the `.mods` environment
  with `Copy()`, which forced each module's `mod` and `Par` active bindings;
  forcing `mod` materializes `.modObjs[[currentModule(sim)]]`, so the entire
  per-module object store was deep copied once per module environment, for every
  parsed file of every module. It is now copied with `.cloneEnvDeep()`, which
  re-attaches active bindings instead of evaluating them. On a `simList` holding
  a 9.5 GB `mod` object, a single `.mods` copy went from 174 s to under 0.01 s,
  and the whole `loadSimList()` call from 627 s to 152 s.

* `saveSimList(lazy = TRUE)` no longer loses module (`mod`) objects.
  `loadSimList()` deleted every `.modObjs` binding when it detected a lazy save,
  on the assumption that they were per-module copies of file-backed objects that
  `spades()` would rebuild. Any `mod` state a module was keeping was therefore
  silently dropped on a lazy round trip.

## Deprecated

* `downloadData()` is deprecated (#315). A module should get its data in `.inputObjects` with `reproducible::prepInputs()`, which `simInit()` runs; `downloadData()` only gets the files listed in the module's `CHECKSUMS.txt`, so it cannot promise to get everything a module needs. It still works, with one deprecation warning per call (none inside `downloadModule(..., data = TRUE)`, which warns itself). The module templates no longer suggest it.

* `downloadModule()` is deprecated in favour of `SpaDES.project::getModule()`, which fetches a module from its own GitHub repository at a branch, a version tag or its latest release, with its child modules. `downloadModule()` reads `.zip` files from `PredictiveEcology/SpaDES-modules`, which holds a few older modules and has had no new module `.zip` files since 2022, so current modules (fireSense, LandR Biomass) could not be downloaded with it. It still works for those older modules, with one deprecation warning per call.

## Documentation

* New help topic `?dotParameters` lists every "dot" module parameter (`.plots`, `.useCache`, `.seed`, ...)
  with its default and effect, including `.studyAreaName` and `.rep`, which SpaDES.project sets. It is linked from
  `defineParameter()`, `newModule()` and the package overview.

## Internal

* `convertToPackage()`'s DESCRIPTION half was an independent second implementation
  of the same translation carried by `SpaDES.project::makeDESCRIPTION()`. It now
  delegates to `DESCRIPTIONfromModule()`, keeping only the NAMESPACE `@import`
  stub (`writeImportSpadesCore()`) that is genuinely its own concern.
  `SpaDES.project::makeDESCRIPTION()` delegates to the same function.

## Continuous integration

* `use_gha()` now writes a short workflow that calls the shared
  `render-module-rmd` workflow in `PredictiveEcology/actions`, instead of a
  77-line copy of the job itself. New modules therefore reference one thing that
  can be updated centrally, rather than freezing four action versions into the
  repository on the day it is created. A survey of the 74 module repositories
  carrying the old file (PredictiveEcology/actions#36) found them split across
  two generations that had drifted apart, pinning those actions at `v0`,
  `v0.0.1` or `v0.2`; those pins are the main obstacle to retiring the old tags.
  The shared workflow also fixes four things that were wrong in every generated
  copy: the `[skip-ci]` guard read the oldest commit of a push and was absent
  entirely on pull requests; there was no setting to cancel superseded runs; the
  `apt-get` step had no update, retries or timeout; and the commit step ran on
  pull requests, where it could not succeed and failed silently every time.

# SpaDES.core 3.2.1

## New features

* Cached file-backed objects (e.g. `terra` `SpatRaster`) are now portable across
  machines and user accounts. Backing files are recorded relative to the
  simulation's paths instead of as absolute locations, so a cache written on one
  machine can be reused on another. If you set `reproducible.fileBackedAnchors`
  yourself, your setting is respected.

* If setting up a simulation fails partway through, you no longer have to start
  over. Fix the module that failed, then call `restartSimInit()` to pick up where
  it left off. On by default. See `?restartSimInit`.

* SpaDES.core now records every file and URL that modules download during a
  simulation, tagged with the module and event that asked for it, so you can see
  where a simulation's inputs came from. Turn it off with
  `options(spades.urlLog = FALSE)`. See `?spadesOptions`.

* New `findProjectPath()` finds a project's root directory by looking for an
  RStudio project file or a git repository. See `?findProjectPath`.

* New `codeCheckModules()` checks several modules in one call, or every module in
  your module folder when called with no arguments. See `?codeCheckModule`.

* You can now tell the module code checker to ignore a finding: add a `# nolint`
  comment to a line of module code, or set `options(spades.codeChecksIgnore = ...)`.
  Use `# nolint: vars a, b` to declare objects the checker cannot see being
  created. See `?codeCheckModule`.

* The code checker gained checks on a module's `reqdPkgs`: packages listed more
  than once, and `package::function()` calls for packages the module never
  declared. See `?codeCheckModule`.

## Enhancements

* Code-check reports group repeats of an issue under one heading, tag each finding
  with its check name so it can be pasted into a `# nolint` comment, and say how to
  silence the finding.

* `restartSpades()` remembers the `events` filter from the original `spades()`
  call. Pass `events` to override it. See `?restartSpades`.

* `saveSimList()` documentation now describes its two modes -- portable (bundle
  everything) and in place (metadata only) -- with worked examples. See
  `?saveSimList`.

## Behaviour changes

* `spades.moduleCodeChecks` now defaults to `FALSE`, so module code checks no
  longer run on every `simInit()`. Run them with `codeCheckModule()` or
  `codeCheckModules()` instead, or set the option to `TRUE` to restore the old
  behaviour. See `?spadesOptions`.

* Event and `.inputObjects` `cacheId`s change once with this release, because
  module paths and the parameter-definition table no longer contribute to them.
  After the one-time recompute, identical runs on different machines share a cache
  as intended.

* Figures cached by `Plots(useCache = TRUE)` are redrawn once, because the check
  for whether a plot has changed now covers more of the plot.

## Dependency changes

* `simInit()` no longer installs or loads the `box` package. The
  `spades.reqdPkgsDontLoad` option now defaults to `NULL`, and the unused
  `spades.useBox` option has been removed.

* The `caribouMovement` sample module no longer requires `sf`, which it never
  used.

* `Require` now needs to be at least version 2.0.0. The previous minimum
  (1.0.1) was long out of date with the functions actually used.

## Bug fixes

* A `simList` saved with `saveSimList()` can now be run after `loadSimList()`.
  Module functions were lost in the round trip, so a reloaded simulation could be
  inspected but not run. If the module source cannot be found, or needs a package
  that is not installed, loading now warns instead of failing. (#388)

* `saveSimList(projectPath = )` no longer fails for a simulation holding
  file-backed objects. Such objects are also re-rooted correctly on load when they
  live under `projectPath`, and saving now warns when a backing file sits
  somewhere it cannot be re-rooted from, instead of producing an archive that
  fails to reload. (#389)

* `saveSimList()` and `loadSimList()` no longer create a stray `cache/` directory
  in the caller's working directory, and archive extraction uses the directory
  it was given instead of extracting into the working directory.

* `saveSimList(fileBackedDir = )` is accepted instead of causing an error.

* `saveSimList()` no longer errors when `outputs(sim)` has rows.

* `Plots(useCache = TRUE)` now redraws when a plot's facets, coordinate limits,
  theme, or position adjustments change. Such plots were previously treated as
  identical and the redraw was skipped.

* `scheduleConditionalEvent()` works with a non-zero `minEventTime`. Such events
  previously never fired, one that re-armed itself could loop forever at a single
  timestep, and adding one could error.

* `defineEvent()` now always registers the event function, which could previously
  be defined where nothing could find it. See `?defineEvent`.

* Module metadata no longer errors with "external pointer is not valid" under
  `terra` >= 1.9-34.

* `simInit()` and `spades()` no longer error when `debug` is given as a
  multi-element list, and the usual `.inputObjects` and code-check messages are no
  longer suppressed in that case. (#322)

* `simInit(objects = )` again loads all user-supplied objects when
  `options(spades.allowInitDuringSimInit = TRUE)`.

* `simInit()` no longer errors when given `params = list(.globals = ...)` but no
  modules.

* A module's `.inputObjects` cache is invalidated when you edit a helper function
  it calls, not only when you edit `.inputObjects` itself.

* Quoted `.useCacheArgs` entries such as `useCloud = quote(P(sim)$.useCloud)` are
  evaluated in the module's own context on the `.inputObjects` path, so they now
  resolve to the right module's parameters.

* `restartSimInit()` restarts the module that actually failed, even when an
  earlier module's `.inputObjects` was cached. It also clears objects the
  interrupted run created, so a resume starts clean, and prefixes its messages the
  way `simInit()` does.

* Progress bars from `archive::archive_extract()` (e.g. via `prepInputs()`) no
  longer flood the log. They are throttled to one line per
  `getOption("spades.progressInterval", 2)` seconds on Windows, on non-dynamic
  terminals, and in logged or non-interactive runs.

* `writeRNGInfo()` records the RNG state instead of writing only `"."`, and
  `writeEventInfo()` writes to the full path it computed.

* Deprecation messages name the package to install, instead of reading "has been
  moved to .".

* `convertTimeunit()` returns the right value for whole-number conversions between
  units other than seconds.

* `checkParams()` returns `NA` when a simulation has no user modules, since
  nothing was checked.

* `copyModule()` creates its destination correctly and copies files sitting
  directly in the module's `tests/` folder.

* The code checker no longer warns that an input has no default when it is guarded
  by `suppliedElsewhere()`, understands `params(sim)[[currentModule(sim)]]$x` as
  the current module's parameter, and no longer reports outputs assigned inside
  `Cache()` or `compiler::cmpfun()` wrappers as unused.

* The warning about giving an object the same name as a module explains why the
  clash matters.

* SpaDES.core loads cleanly when no cache location has been set, falling back to a
  temporary folder the way `reproducible` does. See `?setPaths`.

# SpaDES.core 3.1.2

## Bug fixes

* Test fix only (no user-visible changes). The 3-level parent/child module
  community-count assertion in `test-module-deps-methods.R` (using
  `igraph::cluster_optimal()`) is fragile across `igraph` versions and
  GLPK link configurations. Despite existing platform-specific skips,
  individual Linux configurations on the CRAN check farm still triggered
  the assertion. The test now unconditionally `skip_on_cran()`, while
  retaining the existing platform skips for local/CI runs.

# SpaDES.core 3.1.1

## Bug fixes

* Fix CRAN check ERRORs in 3.1.0 (r-devel-fedora-gcc, macOS, M1mac): the
  `randomLandscapes` sample module called `SpaDES.tools::neutralLandscapeMap()`
  via a path that required `NLMR` whenever the installed `SpaDES.tools` was
  the CRAN version (2.1.1, which lacks the built-in `gaussian` generator).
  CRAN's check machines do not install `NLMR` (it is not on a mainstream
  repository, and `Additional_repositories` is not used to install Suggests
  during routine checks), so every test that ran `spades()` with this
  module errored with "Package 'NLMR' not available".
* `randomLandscapes`'s `makeNLM()` helper now degrades gracefully with no
  hard dependency: (1) `SpaDES.tools (>= 2.1.2)` -> built-in `gaussian`
  generator; (2) older `SpaDES.tools` with `NLMR` installed -> NLMR's
  `nlm_mpd` (unchanged behaviour for users who have `NLMR`); (3) otherwise
  -> a zero-dependency `terra` fallback (smoothed i.i.d. normal noise), so
  the module never errors.
* `NLMR` fully removed as a declared dependency: dropped from `Suggests`,
  `Additional_repositories`, and the `Description` field. It is now used
  only opportunistically by the `randomLandscapes` sample module when the
  user happens to have it installed. Closes #334.

# SpaDES.core 3.1.0

## Breaking changes

* **Per-event cache keys change.** `.robustDigest()` for `simList` no longer
  contributes the `@inputs` and module-scoped `@outputs` data.frames to the
  cache digest. The rationale: if an object affects the event, it is already
  digested directly via the module's expected inputs; whether it arrived
  through `simInit(inputs = ...)` should not change the cache key. The visible
  effect is that **cached events written by SpaDES.core < 3.0.4.9020 will not
  be found** by ≥ 3.0.4.9020 — the digest changed, so the next call to
  `spades()` recomputes (and re-caches) those events. Cloud caches keyed on
  the old digest are similarly invisible to the new code. No data is lost;
  the cache simply rebuilds.
* `restartSpades()` now defaults to `numEvents = 1L` (previously `Inf`).
  Callers that relied on the old default to replay every saved event must
  pass `numEvents = Inf` explicitly.
* Requires `reproducible` ≥ 3.0.0.
  See the `reproducible` NEWS for migration notes.

## Enhancements and fixes

* Documentation: rewrite of the categorized package overview (`?SpaDES.core`).
  Restructured into 14 sections, simpler language, every user-facing export
  is now linked, and the inlined options table is replaced with a pointer to
  `?spadesOptions` (which is the single source of truth). New sections cover
  code checking, persistence/recovery, memory monitoring, and conditional
  events.
* New code-checking engine v2 (opt-in; `options(spades.codeCheckEngine = "v2")`),
  built on `xmlparsedata` + `xml2`. Adds: parameter-use checks (`Par$x`,
  `P(sim)$x`, `P(sim, module = "other")$x`, `params(sim)$mod$x`,
  `params(sim)[["m"]][["x"]]`), broader `sim` accessor coverage
  (`get`/`assign`/`exists`/`mget` against `envir(sim)`), accurate
  source-position reporting (`file:line:col`), structured `data.frame` of
  findings (stashed on `sim@.xData$.codeCheck`), one suggestion per finding,
  and grouped `cli` table output. v1 (`code-checking.R`) remains the default
  and is selectable via `options(spades.codeCheckEngine = "v1")`. New
  standalone API `codeCheckModule(path)` runs the checks against a module
  directory without requiring `simInit()`.
* New module parameter `.useCacheArgs`: optional named list (keyed by event name) of extra arguments spliced into the per-event `reproducible::Cache()` call. Lets a developer pin a fixed `cacheId` so a pre-seeded cloud folder (`useCloud = TRUE`, `cloudFolderID = ...`) can short-circuit a deterministic event to a download. Falls through to existing defaults when absent. The `newModule()` template emits a commented-out opt-in example.
* `saveSimList`: resilient to individual file-backed objects whose backing files are inaccessible at save time; such objects are saved as `NULL` with a warning rather than aborting the entire save.
* `loadSimList`: mirror-image resilience on the load side via `.unwrapResiliently()` — file-backed objects that cannot be `.unwrap()`ped (e.g. backing files missing on this machine) are loaded as `NULL` with a warning instead of aborting the load.
* `loadSimList`: path-remap loops now skip non-character / `NULL` list elements (left behind by `.wrapResiliently` having nulled an object at save time), preventing `dirname(fileHere)` from aborting with "a character vector argument expected".
* `saveSimList`: new `lazy = TRUE` option saves each user object individually into a `<filename>_xData/` directory; `loadSimList` auto-detects this layout and loads objects lazily via `delayedAssign`, materialising each only on first access. During lazy load, `.modObjs` (per-module object copies held in the shell simList) is cleared before `.unwrap()` so that missing backing files do not cause a load failure; `.modObjs` is rebuilt by `spades()` on the next run.
* `saveSimList(lazy = TRUE)`: restrict `tools::makeLazyLoadDB` to user objects (`variables = userObjNames`) so dot-prefixed internals (`.mods`, `.modObjs`, ...) are not bundled into the lazy DB. Without this, `makeLazyLoadDB`'s `envhook` collapses each nested env's bindings into a single serialized blob, and `.mods` alone can blow R's 2 GB single-value lazyLoadDB limit (`Error in lazyLoadDBinsertValue ... long vectors not supported yet: connections.c:6552`).
* `saveSimList`: remove `sim@.xData$._sim` (circular reference) before saving to avoid redundant data in the saved file.
* .prepareOutput -- if outputPath was different, but cachePath is same between 2 simInit/spades calls, then outputs will get a file that is not available because it was in the outputPath of the first one; fixed
* cli progress bars from any package (e.g., `archive::archive_extract`) no longer flood
  the console during `simInit`/`spades`. Progress output is throttled to one line per
  `getOption("spades.progressInterval", 2)` seconds. Set
  `options(spades.progressInterval = N)` to change the interval.
* `suppliedElsewhere` now treats both types of NULL as equal: list(a = 1)$b and list(a = NULL)$a were seen as different; now they are the same
* New: detection of malformed module metadata at the start of the parsing
  sequence (`R/module-malformed.R`). A small registry of detectors
  (`.CC_MALFORMED_CHECKS`) catches common authoring mistakes and emits a
  clear, actionable error message instead of R's cryptic parse-error or
  the deep failures that used to surface only inside `defineModule()`.
  Initial detectors: trailing comma in `defineModule(sim, list(...))`,
  missing comma between metadata rows inside `rbind()`/`bindrows()`,
  unquoted parameter name in `defineParameter()`, and unquoted
  `objectName` in `expectsInput()`/`createsOutput()`. New exported
  function `checkModuleMetadata()` runs the checks on a module file
  on disk (no `simInit()` needed). Adding a new check is one entry
  in the registry — no surgery elsewhere. Closes #325.
* Sample module `randomLandscapes` (`inst/sampleModules/randomLandscapes`)
  now calls `SpaDES.tools::neutralLandscapeMap()` in a version-adaptive
  way: with `SpaDES.tools (>= 2.1.2)` it uses the new built-in
  `type = "gaussian"` generator (dependency-free) and the per-layer
  `smooth` argument to control autocorrelation length; with the current
  CRAN `SpaDES.tools` (2.1.1) it falls back to the `nlm_mpd` generator,
  which requires `NLMR`. `NLMR` is not in the module's `reqdPkgs`; the
  `SpaDES.tools` requirement is relaxed to `>= 2.1.1`. Step toward
  closing #334.
* `NLMR` is no longer a hard dependency, but it is **not** fully removed.
  It remains a Suggested package, available from the additional
  repository <https://predictiveecology.r-universe.dev> (declared via
  `Additional_repositories`, with installation instructions in the
  `DESCRIPTION` `Description` field). It is needed only when
  neutral-landscape generation runs against `SpaDES.tools` < 2.1.2;
  it can be dropped entirely once `SpaDES.tools` 2.1.2 reaches CRAN. The
  `Remotes` entry for `NLMR` was removed (no longer needed). Partial
  progress on #334.
* Documentation: vignette accuracy pass. Fixed: typo `SpaDES.taols` →
  `SpaDES.tools` (in `i-introduction` and `ii-modules`); wrong option name
  `spades.modulesPath` → `spades.modulePath` (three places); broken sentence
  about the `simList`'s environment; stale `raster::Extent` reference in the
  module-metadata table → `terra::SpatExtent` (with `Extent` kept for
  back-compat); stale `sim$myFunction()` call style — modules now use
  namespaced calls; wrong event name `"save"` in a plot `scheduleEvent()`
  example → `"plot"`; stale `getOption("spades.cachePath")` →
  `reproducible.cachePath`; stale `SpaDES::setPaths()` →
  `SpaDES.core::setPaths()`; Ubuntu 18.04 in `v-automated-testing` → 24.04.
  Modernized `SpatialPoints*` / `Raster*` mentions to `SpatVector` / `sf` /
  `SpatRaster` (older `sp`/`raster` classes still work). The Advanced
  vignette is rewritten and gains a section documenting the static code
  checker.
* `Plots`: refactor for stability, robustness, and expanded coverage.
  - **Stable filenames**: saved files now use `<dataObjName>_time<simTime>.<ext>`
    (e.g. `myStack_time1.tif`) rather than a `tempfile()`-based suffix, so
    repeated runs at the same sim time produce the same filename — making
    outputs deterministic and easier to diff/version.
  - **Base-R save errors surface**: if a base-R device save (`png`, `pdf`,
    `tiff`, ...) fails inside `fn(data, ...)`, the device is still closed,
    a warning is emitted, and the offending file is recorded in a local
    `failedFiles` set so it is skipped when appending to `sim@outputs`.
    Previously, failures could leave an `outputs` row pointing at a missing
    file.
  - **New `useCache` argument**: `TRUE` (or a character vector of `types`)
    enables `reproducible::Cache()`-style memoization of the file-producing
    branch; the cached `needNewPlot` flag controls whether the plot is
    regenerated. Only relevant for non-screen `types`.
  - **`data` may now be a `ggplot` object directly** (in addition to a
    `quote()`d expression or a raw value); detection moved to a single
    `is(data, "gg")` check, so passing `Plots(data = myGgplot, ...)` works.
  - **Internal refactor**: filenames and save-function names are computed
    once up front into `filenamesForSave` / `funsUsed` (keyed by type),
    and a single `isBaseFormat` flag selects the base-R vs `ggplot2::ggsave`
    path — replacing two parallel, partly-overlapping code paths.
  - **Tests** (`tests/testthat/test-Plots.R`) grow from 5 to 8 `test_that`
    blocks (PASS 37 → 51): base-R plotting function (`hist`) saving png +
    raw `qs2`, `terra::SpatRaster` saving `tif` raw, `terra::SpatVector`
    saving `qs2` raw, named `...` args without `data =`, and ggplot passed
    directly as `data`.
* `restartSpades` now has default `numEvents = 1L` instead of `Inf`
* if `options(spades.dotInputObjects = FALSE)`, then it will not do `.inputObjects` even 
  if `options(spades.allowInitDuringSimInit = TRUE)`; previously, this was not respected.
* update `reproducible` dependency version to 3.0.0;
* Issue #311: remove duplication that was due to failed merge
* Tests: end-to-end automated coverage for `spades.recoveryMode` (previously
  zero — the only exercise was gated behind `if (interactive())` in
  `test-mod.R` and never ran in CI). Three new `test_that()` blocks cover the
  default 1-event recovery, the 2-event case (`spades.recoveryMode = 2L`,
  asserting `length(.recoverableObjs) == 2L`, most-recent-first ordering, and
  full rewind+replay via `restartSpades(numEvents = 2L)`), and the off case
  (`spades.recoveryMode = FALSE` leaves `.recoverableObjs` NULL while the
  sim is still stashed by `saveSimOnExit`).
* `restartSpades()`: drop unreachable "Cannot replay N events as requested"
  message — `numMods` is pre-clipped via `min(length(.recoverableObjs),
  numEvents)`, so the gating condition could never be true. Silent clipping
  is the documented contract when `numEvents` exceeds available state.
* Tests: drop stale `if (interactive())` guards that produced silent
  coverage gaps or "empty test" skips, and widen the known igraph
  `cluster_optimal()` community-count fragility skip to Linux (previously
  Windows-only).

# SpaDES.core 3.0.3

* minor changes for CRAN submission

# SpaDES.core 3.0.0

## Dependency changes

* use `qs2` package instead of `qs` (being removed from CRAN) for improved object serialization (#291; #316);
  This may cause `qs` based event caching to fail and will have to be re-run/re-cached;

## Bug fixes

* fix a memory leak associated with `simList`'s `mod` object:
  The `mod` object was previously placed in `sim@.xData[[moduleName]]$.objects`;
  even though it had `parent.env` that was `emptyenv()`, because it was attached to the
  environment `sim@.xData[[moduleName]]`, this meant that the objects in `mod` would become
  part of the environment where the functions were defined. This created a memory leak,
  resulting in inflated caches when events for that module were cached.
  It is now in `sim@.xData$.modObjs`, which appears to no longer suffer from the memory leak.
  This change in location required many changes throughout all exported `reproducible` functions
  that had `simList` methods, e.g., `.robustDigest`, etc.
* several corrections to messaging when there are nested `simList` objects, i.e., when `simInit` is called within a module; 
* fix warning capture in `spades()` debug logging;
* fix use of `debug` as `verbose` when caching (#322);
* several small bugfixes, including in `.robustDigest.simList`, `Plots`, 
  `allowInitDuringSimInit`, `.prepareOutput`, `defineParameter`;
* fix for `moduleVersion` when there are many paths
* small changes to caching of `simList` during event caching; missing ability to pass explicit classOptions for params

## Enhancements

* This is primarily a large update to address changes in `reproducible::Cache` and its many
  exported methods;
* `cacheChaining`: a new experimental feature that will reduce time spent on digesting objects when
  there is an unbroken sequence of cached events. Event level caching will assess whether
  the most recent event was Cached. If it was, then the current cache will skip digesting
  and use only the functions (and parameters) and the previous event's `cacheId` 
  to assess whether the `sim` can recover the current event from the cache repository.
  Turned on via `options(spades.cacheChaining = TRUE)`
* many changes to accommodate updates to `reproducible` package, specifically the `Cache` function;
* `clearCacheEventsOnly` is a convenience wrapper that will remove all event-level cached 
  objects in the cache repository;
* two internal helpers, `dotObjs` and `dotMod` which create a canonical pointer in the `simList`
  to these two parts of module-specific objects or functions, respectively;
* messaging updates when Caching events and `.inputObjects`;
* `Plots` can now have a `quote(data)` argument, allowing the whole call to be `Cache`d more easily;
* new function `doCallSafe` that can be used for `doCallSafe(simInitAndSpades, out)`,
  and it does not suffer from the slow downs of `do.call`; 
* `.depsEdgeList` gains a new argument, `outputObjects`, which will return "hanging" outputs
  as `_OUTPUTS_`, analogous to the hanging inputs as `_INPUTS_`.
  This is needed to address a new case of `suppliedElsewhere` where the object is contained within
  an `objectSynonym`, and has not yet been made, but is only listed as an `outputObject` in a module;
* `evalPostEvent` and `options(spades.evalPostEvent)`, where a user can pass `quote`d code that will be evaluated at the end of each event and `.inputObject` call;
* documentation improvements;

# SpaDES.core 2.1.8

* changes to a sporadically failing test;

# SpaDES.core 2.1.6

* drop support for R 4.2;
* fix edge case with caching of events; `outputs` would create false positives
  (i.e., a change, when there wasn't one); this meant that caching would only be successful
  after the 2nd time running the event, if another module had put objects in the `outputs` list, 
  especially by using `Plots`.
* fix issue with `Plots()` where plots were discarded if no filename was specified;
* fixed timeunit test failures (#297);
* add package anchors to Rd links (#300);
* minor documentation improvements;
* new option: `spades.reqdPkgsDontLoad`, a character vector. If anything is specified, 
then it will not be loaded with `require` or `library`, but it will be installed, if needed,
and if `spades.useRequire = TRUE`, which is the default. Default for this new option is
"box", which is one of potentially many in the R universe that throws an error if it is 
loaded.

# SpaDES.core 2.1.5

* fix issue with Windows short paths in tests;
* improved documentation;
* removal of `globals(sim)` in Sample modules

# SpaDES.core 2.1.2

* fixed bug in `restartSpades()`;

# SpaDES.core 2.1.1

## Bugfixes
* `newModule`, new `events` argument bugs that caused unwanted objects to be put in the module. Fixed.
* `.wrap.simList` did not anticipate objects with pointers in the metadata, so recovery from Cache failed if there was, e.g., a `SpatExtent` object in the metadata. Fixed.
* improved loading of `simList` objects, when loading e.g., lists of lists;

# SpaDES.core 2.1.0

* "sequential caching" can now be turned on with `options("spades.allowSequentialCaching" = TRUE)`. When a series of events of events in sequence are cached, setting this option will treat them as a single Cache, so it may be much faster. Experimental and should be used with caution.
* fix issue with event queue `colnames` in `completed<-` and `all.equal.simList` (#272);
* fixed issue saving `simList` objects when multiple paths were used (e.g., `length(modulePath) > 1`);
* events can be defined directly in calls to `newModule()`;
* checkpoints are assumed to be used locally, and no longer invoke simulation file archiving and re-extraction of files (i.e., uses `saveSimList(..., inputs = FALSE, outputs = FALSE, cache = FALSE, files = FALSE)`);
* improved recovery of interrupted simulations via `savedSimEnv()$.sim` -- `savedSimEnv()` is now exported for easier discovery -- an internal package environment is used, unless the user specifies `options(reproducible.memoisePersist = TRUE)`, which will use the global environment to store the `.sim` object;
* switch from `crayon` (superseded) to `cli` for message colours;

## Dependency changes

* require `reproducible` v2.1.0 or higher;

## Breaking changes

* due to upstream changes in `reproducible`, `loadSimList()` is incompatible with `simList` objects saved with earlier versions of `SpaDES.core`.

# SpaDES.core 2.0.5

* fix a failing test on R-devel and latest R-release (#275)

# SpaDES.core 2.0.4

* drop support for R 4.1 due to changes in dependency packages;
* improve `saveSimList` documentation (#260);
* `newModule` now correctly defaults to current working directory (#273);

# SpaDES.core 2.0.3

## Enhancements
* new accessor function `figurePath()` to get the directory of a module's output figures, which is now uses a separate subdirectory per module (i.e., `file.path(outputPath(sim), "figures", <moduleName>)`); `Plots()` defaults to using this path, and module developers are encouraged to update their module code to use `figurePath(sim)` where `Plots()` is not being used.
* re-Caching of a `simList` no longer triggers on changes to `.useCache` parameter, when it doesn't pertain to the event or module in question.
* many historical modules used `bind_rows` from `dplyr` within `expectsInput` or `createsOutput`. Now, if a module uses `bind_rows` and doesn't have `dplyr` installed, `SpaDES.core` will intercept and use `SpaDES.core::bindrows`.
* `saveSimList()` better handles relative paths and symbolic links (#263)
* `saveSimList()` does an improved job at handling file-backed objects (previously, tests were passing because object was still there; now object is deleted, `simList` reloaded, and file-backed objects put back into place)
* deal with upstream `reproducible` changes to `.wrap` 
* deal with upstream `reproducible` changes to `Cache` messaging, specifically, remove cases where `function` was a `userTag` for an outer function call. Now these will display as `otherFunction`, so that individual functions can be more easily isolated.
* overhaul of messaging during `simInit` and `spades` that allows for nested calls to `simInit` and/or `spades`
* elapsed time during `simInit` is now reported
* `elapsedTime` now displays the largest time unit, which may not be `secs`
* some parts of any warning messages are now muffled for clarity: e.g., `In modCall...` is removed.
* `options` that are either `RequireOptions()`, `spadesOptions()` or `reproducibleOptions()` can now be set during the `simInit` by passing them as arguments, e.g., `simInit(useMemoise = FALSE)`. See `?simInit`, specifically the `...` parameter description. This is not passed as an argument named `options`: these are just options. For convenience, user can omit the package prefix, e.g., `useMemoise` for `reproducible.useMemoise`
* all necessary updates to deal with `reproducible` updates to exported methods
* new function: `dmin` to go with the other `d*` SpaDES times.
* updates to unit tests to accommodate all these changes.

## Dependency Changes
* `dplyr` is removed (again)

## Bug fixes
* `coltab<-` from `terra` changed how it deals with multi-layer `SpatRasters`. Two sample modules have been modified to set colours on these multi-layer `SpatRasters`
* loading of `asc` raster-type files using `inputs` did not work; fixed.
* fixed bug in `simInit` parameter checking
* A number of new edge cases dealt with for reducing false positive and false negative `Cache`ing of events and modules. Now, for example, a change to the parameter `.useCache = c("init")` to `.useCache = c("init", ".inputObjects")` will not trigger a rerun of the `init` event. Also, `.inputObjects` is no longer evaluated for `Cache`ing of `doEvent`
* `Error in if (is.na(sim@params[[m]][[x]]))` fixed.
* `asc` spatial map files were incorrectly loaded by `terra` package: fixed.

# SpaDES.core 2.0.2

## Enhancements
* none

## Dependency Changes
* none

## Bug fixes
* new helpers for getting copies of sample files (`getSampleModules()` and `getMapPath()` ) now used throughout examples, vignettes, and tests to avoid writing files in package installation directories.

# SpaDES.core 2.0.0

## Enhancements
* `options(spades.futureEvents = TRUE)` has been reworked and now works under a wider array of conditions. 
* `Copy`, `.wrap`, `wrap` and `unwrap` all have fairly robust methods for `simList` class. The generics are in `reproducible` or `terra`
* updated `sampleModules` to use `Plots` and `.plot` parameter.
* new function: `registerOutputs` can be used by a developer to add saved files to the `outputs(sim)` data.frame.
* messaging during nested `simInit` or `spades` calls will now not duplicate time prefix
* `params` and `.globals` were previously not expected to change during `Cache`d events. Thus returned cached values were always the same as input as `params` and `.globals`. They are now assessed and returned as part of the `Cache`, as expected.
* updates to handle upstream changes in `Require` and `reproducible`, including renaming `cacheRepo` to `cachePath` in some inherited functions.
* updates to sample modules to use `SpaDES.tools::neutralLandscapeMap` instead of `NLMR` package directly
* migration complete to use `terra` and `sf` instead of `raster`, `sp`, `rgeos`, and `rgdal` as defaults. Attempts have been made to maintain backwards compatibility in all cases.
* `moduleMetadata` now handles multiple module paths
* updates to `memoryUse`
* new option: setting `options("spades.allowInitDuringSimInit" = TRUE)`, a user will have `init` events of *one ore more* modules run during the `simInit` call, but only if they have no upstream dependencies, i.e., their `expectsInputs` cannot be supplied by another module's `createsOutputs`. `simInit` will determine which modules have no upstream dependencies and *only* these will be selected for running *only* their `init` events. This can be useful e.g., if there is a module that `createsOutputs` for a `studyArea`.
* `.plots` arg in `spades` can be set to `NA` to turn of all plotting. This can also be set with `option(spades.plots = NA)`, 
* minor bugfixes
* `moduleMetadata` no longer runs `.inputObjects`. In addition to being unnecessary and slow, it was also failing with `reproducible (==1.2.16)` because it was trying to run `Cache`, which had a bug for this case. Now, `moduleMetadata` no longer runs the `.inputObjects` internally, so this bug is no longer relevant.
* two new options -- `spades.loadReqdPkgs`, so a user can turn off loading of packages, and `spades.dotInputObjects`, so a user can omit running of the `.inputObjects` function in modules during `simInit`. These are updated in `spadesOptions`.
* some tests and examples have been shortened, to fit within the CRAN guidelines
* improved documentation
* new hidden function `runScheduleEventsOnly` will extract only the `scheduleEvents` call; needed for `options(spades.futureEvents = TRUE)`
* new option: `spades.saveFileExtensions` which allows users to use the `outputs(sim)` mechanism for saving, for file extensions that are not already supported by `.saveFileExtensions()`
* many issues addressed and closed

## Dependency Changes
* drop support for R 4.0 as dependency packages no longer support it;
* require `reproducible` v2.0.5 or higher;
* require `quickPlot` v1.0.2 or higher;
* removed `googledrive` from Suggests.

## Bug Fixes
* several minor, e.g., `Plots` when not specifying `fn`, but `usePlot = FALSE`
* many examples that were protected behind `\dontrun` or `\donttest` were stale; these have been updated
* `saveFiles` bugfix: multiple objects names can now be passed to `.saveOutputs` module parameters.

## Deprecated, Defunct, and Removed Features
* several previously-deprecated functions have been made defunct: `remoteFileSize()`, `updateList()`. These will be removed by mid-2023.

# SpaDES.core 1.1.0

## Enhancements
* messaging in a module can now handle "same line" messages --> simply use the standard `"\b"` in the message, and it will occur on same line as previous message
* `Plots` now appends the filename any file saved during `Plots` to the `outputs` slot of the `sim`, i.e., it will show up in `outputs(sim)`
* `logPath` is now a function that points to a sub-folder of `file.path(outputPath(sim), "log")`
* `defineEvent` is a new function that allows a different way of specifying events than the `doEvent` function. This is not yet being used in the module templates, so does not appear with `newModule`.
* `spades` can now run correctly, with "incomplete" modules that don't have metadata or even a module file. Now, a "module" will work with `simInit` and `spades` if a `doEvent.XXX` exists somewhere e.g., in the `.GlobalEnv`. `spades` will find it through inheritance and no longer complain if specific structures are absent. This may make it easier to learn how to use `SpaDES` as it mimics a more normal user experience where functions are all in the `.GlobalEnv`.
* new option `spades.DTthreads` to limit the number of threads used by `data.table` (default 1).
  Users can override this default if needed; modules can `setDTthreads()` as needed,
  but should restore the original value `on.exit`.
* `saveSimList()` and `loadSimList()` accept `.qs` or `.rds` files
* `spades` and `simInit` now force UTF-8 encoding; this is reset `on.exit`. If a module needs a different character encoding, then it can be set within the module code.
* `.studyAreaName` parameter added to default module metadata when using `newModule`.
* changes to template module documentation - removal of "module usage" as it is not relevant *within* a module, and minor restructuring
* new option `spades.scratchPath`, to be used for e.g., temporary raster files and temporary SpaDES recovery mode objects.
* The default temporary `rasterTmpDir` has changed to be a subdirectory of `scratchPath`.
  **`rasterPath` will be deprecated in a future release.**
* New default temporary `terraTmpDir` set as a subdirectory of `scratchPath`.
* Old way of naming module functions with full module name plus "Init" ('non namespaced') no longer works. Message now converted to `stop`.
* use `README.md` instead of `README.txt` in new modules.

## Dependency Changes

* removed `RandomFields` dependency, as that package is no longer maintained;
* added `NLMR` to Suggests to provide random landscape generation capabilities previously provided by `RandomFields`.

## Bug Fixes

* `memoryUse` was not correctly handling timezones; if the system call to get time stamps was in a different timezone compared to the internal SpaDES event queue, then the memory stamps were not correctly associated with the correct events.
* improved handling of `data.table` objects using `loadSimList()`
* Fixed caching of `.inputObjects` to correctly capture objects that were assigned to `mod$xxx`.
* Fixed caching of `simList` objects where changes to functions appeared to be undetected, and so a Cache call would return a stale module with function code from the Cached `simList`, which was incorrect.
* fix recovery mode bug: use scratch directory specified by the user via `options(spades.scratchPath)` (see above).
* `objSize` could have infinite recursion problem if there are `simList` objects inside `simList` objects. Fixed with new `reproducible::objSize`, which uses `lobstr::obj_size`.
* several minor fixes, including in `Plots`
* fixes to `saveFiles` related to `data.table` assignment and use in `outputs(sim)`
* fix to `paramCheckOtherMods` to deal with `call` parameters

# SpaDES.core 1.0.10

## Enhancements

* **experimental new feature** `SpaDES` modules can now be R packages.
  The simplest way to convert a module to a package is using the new function `convertToPackage`.
  Benefits of doing this are so that a SpaDES module can benefit from the infrastructure of an R package (e.g., `devtools::document`, `devtools::check`, setting up Continuous Integration systems etc.).
  Any documentation written using `#'` i.e., `roxygen2` will be copied immediately above the function where it was sitting. 
* `newModule` now correctly places the `SpaDES.core` package dependency in the `reqdPkgs` element of the metadata, instead of `# SpaDES.core`. It will put the full GitHub reference if SpaDES.core was installed directly from GitHub.
* There is a bug in `qs` package: either `qsave` or `qread` converts `data.table` objects to `list` objects. `loadSimList` has a work around internally to convert these objects back to `data.table`, if the metadata indicate that the objects should be `data.table` objects.
* new function: `paramCheckOtherMods`.
  Can be used within a module to assert that a parameter has the same value as the same parameter in other modules.
  This is therefore a check of a parameter that might be considered a `.global` and passed within `simInit(..., params = list(.globals = list(someParam = "someValue")))`, but the user did not do that.
* now `spades` messaging when e.g., `debug = 1` can correctly accommodate nested `spades` calls, i.e., a SpaDES module calling `spades` internally.
* `newModule` now puts `SpaDES.core` dependency in the correct `reqdPkgs` instead of `# SpaDES.core` metadata element
* to further the transition to using `.plots` instead of `.plotInitialTime`, `Plots` will check whether `.plotInitialTime` is actually set in the module metadata first.
  Only if it is there, will it evaluate its value. Currently, modules get default values for `.plotInitialTime` even if the module developer did not include it in the module metadata. 

## Dependency Changes

* drop support for R 3.6 (#178)

## Bug Fixes

* minor bugfix when `debug` arg of `spades` is set to an event type that is also in the core modules (e.g., save, load), such as "init"
* `Cache`-ing of a `simList`, when `quick` is a character vector, errored. Now fixed.
* `moduleMetadata` incorrectly dropped `defineModuleListItems` under certain signatures.

# SpaDES.core 1.0.9

## Enhancements

* `moduleCoverage` has been rewritten to estimate code coverage of a module using `covr` package.
* `P` now has a replacement method. So, to update a parameter within a module (where it is namespaced, i.e., don't have to specify the module name): `P(sim, "paramName") <- 1`. If using this outside a module, then `module` (3rd argument) will have to be specified.
* `P` argument order changed to accommodate the fact that namespacing is used to detect module name: the user does not need to supply `module`, so it should not be second. This is for the normal `P` method and the new replace method above: it is now `P(sim, param, module)`; there are attempts to capture errors (i.e., parameter supplied that matches a module, but not a parameter; vice versa) and give a warning for user to change code. This may have little downstream effect as all known cases use the `P(sim)$paramName`, which will still work fine, instead of `P(sim, "paramName")`.
* `Plots` does a better job with `RasterStack` objects plotted to screen without `ggplot2`
* removed `.isFALSE`: use `base::isFALSE` now
* `Plots` can now omit the `data` argument; just use the named arguments in ...
* `defineParameter` now allows multi-line `desc` or multiple strings; `paste` is no longer needed for long `desc`
* `moduleCodeFiles` a new function that identifies all the code files in a collection of modules
* `.globals` functionality is modified. If a user specifies a `.globals` in the parameters object (passed into `simInit`), then all identical parameters in all modules will be overridden with these `.global` values
* `defineParameter`, `expectsInput` and `createsOuptut` can all now have multi-line `desc`, without needing to use `paste` or `paste0`. Extraneous spaces and carriage returns will all be stripped. This can either be using a single multi-line quote or via multiple lines, each with its own `""`. 
* the module environment in the `simList` is no longer "locked" with `lockBinding`. It is already hidden in `sim$.mods`, and since `sim$.mods` can be modified, this was a weak caution against user modification. Further, for `moduleCoverage`, the module environment needed to be unlocked, which is not allowed by CRAN.

## Dependency Changes
* no changes

## Bug Fixes
* When `.inputObjects` was cached (via setting `useCache = '.inputObjects'` parameter), it was "too sensitive". Changes to any module's parameters, not just the current module, would cause rerun of `.inputObjects`. Now it correctly identifies parameter changes only in the current module. THIS WILL CAUSE some existing caches to trigger a rerun once; after this, it will be less sensitive
* `restartSpades` did not correctly deal with objects that did not yet exist prior to the event. Fixed with: 24b9cd12973aa81a9a4923a02225e095fa28f77a.
* `restartSpades` was losing the previous completed events list. This has been fixed; it is now kept after `restartSpades`
* Plots - fixed issues with plot layer names and plot overlaying when passing `data` only (e.g. `quickPlot::Plot`-like behaviour)
* `simInitAndSpades` now has `.plots` arg to match `spades`
* fix raster file name query for GDAL 3.3.2 (#174; @rsbivand)

# SpaDES.core 1.0.8

## Enhancements
* `Plots` function can be used like `Plot`, but with `types` specified.
  The devices to save on disk will have some different behaviours to the screen representation, since "wiping" an individual plot on a device doesn't exist for a file device.

# SpaDES.core 1.0.7

## Enhancements
* `Plots` function that will produce zero to 4 types of items that are relevant for plotting: 1) Visual on screen, 2) The plot object saved to disk, 3) The raw data that went into the plot and 4) The plot as one or more image files, e.g., `.png` or `.pdf` via `ggsave`
* `spades` now accepts an `events` argument, which will limit the events that are run to those specified in the argument. This seems to be most useful for the `init` case, e.g., `spades(sim, events = "init")`. See `?spades`.
* messaging during `simInit` now is prefixed with `Sys.time()` and `"simInit`"
* messaging during `spades` is simplified to take up fewer characters: `INFO::` has been removed
* `simInit` now checks for minimum # SpaDES.core of `SpaDES.core` needed in a module and stops if it fails, giving instructions how to upgrade.
* several human-readable only elements of a module metadata are no longer enforced, including `spatialExtent`, as they are not used by the spades algorithms
* new function: `anyPlotting` to test whether plotting of one form or another should occur
* line-by-line messaging during `spades` call is now more informative, including module name (by default shortened -- can be changed with `options("spades.messagingNumCharsModule"))`) 
* `defineParameter` can now accept a vector of "class", so a parameter can be more than one class.
  Presumably this should generally not be used, but a good reason could be, say, `c("numeric", "function")`, where the use can pass either a numeric or a function that would calculate that numeric.
* new helper function `simFile` to generate file names for use with e.g., `saveSimList`
* `zipSimList` is now exported
* `spades` will now attempt to load `reqdPkgs`, which is already done in `simInit`.
  In cases where `simInit` was not run, e.g., `Cache(simInitAndSpades, ..., events = "init")`, then modules will not have access to packages.
  For cases where `simInit` was called, then this should add very little overhead.
* `saveSimList` will now convert file-backed `Raster*` class objects to memory if `fileBackend = 0`.
  Previously, it left them as is (on disk if on disk, in memory if in memory).
* For code/documentation contributors, markdown syntax is now turned on and can be used when writing function documentation  
* The first event will now run if it is scheduled to be prior to `time(sim)` in the case where it is equal to or after `end(sim)`. Previously, this would not run any events if `time(sim)` >= `end(sim)` && `events(sim)[[1]] < time(sim)`.
* minor documentation modifications
* Add optional `.seed` parameter for modules (#163)

## Bugfixes
* `defineParameter` was throwing `is.na(default)` warning when a parameter was not an atomic.
* recovery mode did not work correctly if the file-backed rasters were in the temporary directory, as it would collide with the temporary directory of the recovery mode mechanism. Now recovery mode uses a dedicated temporary directory
* other minor bugfixes, 

# SpaDES.core 1.0.6

## Enhancements
* more informative message re: module package # SpaDES.cores when `spades.useRequire = FALSE` (#141)
* now detects user-created memory leaks when a user adds a closure or formula to the `sim`; user informed with a `warning`

## Dependency Changes
* no changes

## Bug Fixes
* use `try()` with `communities()` to skip tests on systems without `igraph` GLPK support.
* prevent package (re)installation during examples, tests, vignettes.
* fix failures on R-devel caused by `RandomFields` being unavailable.
* minor bug fixes

# SpaDES.core 1.0.5

## Enhancements
* New experimental `spades.futureEvents` option. If set to `TRUE`, spades will run module events in a "future" (see `future` package), if they do not produce outputs for other modules.
* enable automated module code checking with GitHub Actions (`use_gha()` and corresponding vignette; #74)
* `newProject` creates Rstudio `.Rproj` file if invoked in Rstudio
* moved `paddedFloatToChar` to reproducible; but re-exported here, so still usable.
* modules can now use a parameter called `.seed` which is a named list where names are the events and the elements are the seed with which to run the event. During `doEvent`, `SpaDES.core` will now `set.seed(P(sim)$.seed[[currentEvent]])` and reset to random number stream afterwards.

## Dependency Changes
* completely removed `dplyr`, `lubridate`, `R.utils`, `tools`, `backports` and `rlang` from dependencies
* move `tcltk` to `Suggests`
* remove `devtools`, `microbenchmark` from `Suggests`

## Bug Fixes
* minor bug fixes
* use new `all.equal(..., check.environment = FALSE)` for internal testing 

# SpaDES.core 1.0.3

## Enhancements
* none

## Dependency Changes
* completely removed `RCurl` dependency (#120)
* Suggests `sp` because it's linked in documentation (#120)

## Bug Fixes
* fix `pkgDeps` example for new # SpaDES.core of `Require`
* minor bug fixes

# SpaDES.core 1.0.2

## Enhancements
* `desc` argument in `defineParameter`, `expectsInput`, and `createsOutput` can now have extraneous spaces and End-of-Line characters.
  This means that they can now be written more easily with a single set of quotes, without needing `paste`.
  The accessor functions, `moduleParams`, `moduleInputs`, and `moduleOutputs` all will strip extraneous spaces and End-of-Line characters.
* new helper functions for debugging: `writeEventInfo()` and `writeRNGInfo()` to write info to file.

## Dependency Changes
* drop support for R < 3.6
* removed imports from `stringi`

## Bug Fixes

* minor bug fixes in sample modules
* module template has full path instead of `..` for `moduleParams` etc. This is more accurate. 
* address changes to active bindings in R-devel
* fix CRAN check errors
* reduced the number of tests run on CRAN (extended tests still run on GitHub Actions)

# SpaDES.core 1.0.1

## Enhancements

* `Par` is now an `activeBinding` (similar to `mod`) pointing to `P(sim)`; this allows for tab autocomplete to function correctly.
* new helper functions to extract parameters, inputs, and outputs tables from module metadata:
  `moduleParams()`, `moduleInputs()`, `moduleOutputs()`. These are now used in default `.Rmd` template.
* better testing of `memoryUse` functionality
* A pointer to `sim` is now created at `.pkgEnv$.sim` at the start of `spades` call, rather than `on.exit`; failures due to "out of memory" were not completing the `on.exit`
* improved templating of new modules, including support for automated module code checking using GitHub Actions (`newModule()` sets `useGitHub = TRUE` by default).

## Dependency Changes
* add `usethis` to Suggests for use with GitHub Actions

## Deprecated, Defunct, and Removed Features
* none

## Bug Fixes
* tests for `Filenames` function coming from `reproducible` package
* `options('spades.recoverMode')` was creating temp folders every event and not removing them; now it does.

# SpaDES.core 1.0.0

## Enhancements

* several efforts made to reduce memory leaks over long simulations; if memory leaks are a problem, setting `options('spades.recoveryMode' = 0)` may further help
* Updates to deal with new backend with `reproducible`
* better assertions inside list elements of `simInit`, e.g., `simInit(times = list(start = "test"))` now fails because times must be a list of 2 `numeric` objects
* messaging is now all with `message` instead of a mixture of `message`, `cat` and `print`.
  This allows for easier suppressing of messaging, e.g., via `suppressMessages`.
  This was requested in a downstream package, `SpaDES.experiment` that was submitted to CRAN but rejected due to the now former inability to suppress messages.
* `restartR` saves simulation objects using `qs::qsave()` which is faster and creates smaller file sizes.

## Dependency Changes

* moved packages from Imports to Suggests: `codetools`, `future`, `httr`, `logging`, and `tcltk`
* removed `archivist`
* `qs` now used for improved object serialization to disk

## Deprecated, Defunct, and Removed Features

`.objSizeInclEnviros` and removed

## Bug Fixes

* removed mention of 'demo' from intro vignette (#110)
* `objectSynonyms` caused a breakage under some conditions related to recovering a module from `Cache`.

# SpaDES.core 0.2.8

## Enhancements

* Changed all internal `print` and `cat` statements to message to allow use of `suppressMessages`, as recommended by CRAN
* added file based logging via `logging` package, invoked by setting `debug` argument in `spades` function call to a `list(...)`. `?spades` describes details

## Bug Fixes

* `restartR` minor bug fixes

# SpaDES.core 0.2.7

## Dependency Changes

* Removed dependency packages `DEoptim`, `future.apply`, `Matrix`, `parallel`, `pryr`, `purrr`, and `rgenoud`, which are no longer required.
  See "deprecated" info below.
* added `whisker` to Imports to facilitate module file templating (#100)

## Enhancements

* memory and peak memory estimation is now available for *nix-type systems, when `future` is installed.
  See new vignette `iv-advanced` and `?memoryUse`.
* new function and capacity: `restartR`.
  Restarts R mid-stream to deal with apparent memory leaks in R.
  In our experience with large projects that have long time horizons, there appears to be a memory leak at a low level in R (identified here: <https://github.com/r-lib/fastmap>).
  This has prevented projects from running to completion. Without diagnosing the root cause of the memory inflation, we have noticed that interrupting a simulation, saving the `simList`, restarting R, resets the memory consumption back to levels near the start of a simulation.
  The new functionality allows a user who is hitting this memory leak issue to restart R as a work around.
  See `?restartR` for instructions.
* new function `newProject` to initialize a SpaDES project with subdirectories `cache/`, `inputs/`, `modules/`, and `outputs/`, and `setPaths()` accordingly.

## Bug Fixes

* `newModule()` now uses `open = interactive()` as default to prevent files being left open during tests.
* various bug fixes and improvements.

## Deprecated, Defunct, and Removed Features

* `experiment()`, `experiment2()`, and `POM()` have been moved to the `SpaDES.experiment` package

# SpaDES.core 0.2.6

## Dependency Changes

* R 3.5.0 is the minimum # SpaDES.core required for `SpaDES.core`.
  Too many dependency packages are not maintaining their backwards compatibility.
* added `backports` to Imports for R-oldrel support
* removed `googledrive` dependency (this functionality moved to `reproducible`)

## documentation

* improved documentation for `P`, `params`, and `parameters`, thanks to Louis-Etienne Robert.

## Enhancements

* update `objSize.simList` method with 2 new arguments from `reproducible` package
* `.robustDigest` method for `simList` class objects now does only includes parameters that are listed within the module metadata, if `Cache` or `.robustDigest` is called within a module. This means that changes to parameter values in "other" modules will not affect the Caching of "the current" module.
* New function `outputObjectNames` will extract just the object names of all `outputObjects` across modules
* New function `restartSpades` and its associated `options(spades.recoveryMode = 1)`, the new default, which is still experimental. Its purpose is to be able to restart a simulation in the case of an error or interruption. 
* Now gives better errors if modules are missing main .R file or if they are missing entirely 
* More silent tests
* `mod` is now an active binding to `sim[[currentModule(sim)]]$.objects` (move from `sim[[currentModule(sim)]]`) and its parent environment is `emptyenv()`. This should cause no changes to users who use `mod$...`, but it will cause a change if user was calling objects directly via `sim[[currentModule(sim)]]$...`. This change is to separate the function enclosing environments and object enclosing environments, which should be different.
* `sim@completed` is now an environment instead of a list. Of the three event queues, this one can become the largest. The `list` would get increasingly slow as the number of completed events increased. There should be no user visible changes when using `completed(sim)`

## User visible changes to default options

`spades.debug` is now set to 1
`spades.recoveryMode` is new and set to 1 (i.e., the current event will be kept at its initial state)

## Bug Fixes

* Internal bugs during `simInit` especially in some weird cases of `childModules`.
* packages listed in `reqdPkgs` not being loaded when only listed in child modules. Fixed in `5cd79ac95bc8d190e954313f125928458b0108d2`.
* fixed issue with saving simulation outputs at simulation end time.

# SpaDES.core 0.2.5

* improved messaging and fixed test failures when GLPK installed but not used by `igraph`
* compatibility with `RandomFields` >= 3.3.4

# SpaDES.core 0.2.4

## package dependencies

* `archivist` and `devtools` added to Suggests because they are used in vignettes
* minimum `reproducible`

# SpaDES.core 0.2.6

## Enhancements

* new vignette on caching `SpaDES` simulations moved from `SpaDES` package.
* `simList` environment now has `emptyenv()` as its `parent.env`. The biggest user-facing changes are:
  
    - functions placed in the `envir(sim)` (unusual, but may occur) won't find objects in the `.GlobalEnv`;
    - lighter memory footprint, as functions take RAM due to the objects in the `parent.env` in which they are defined (little know fact identified here: http://adv-r.had.co.nz/memory.html#gc identified as a possible source of memory leaks).

* module's function environment in the `simList` now has its parent `asNamespace("SpaDES.core")` instead of the `envir(sim)` (as mentioned above), i.e,. `parent.env(sim[[currentModule(sim)]])` is `asNamespace("SpaDES.core")`. The main user-noticeable changes of this are that module functions will not accidentally find objects in the `simList` unless they are actually passed in explicitly as arguments.
* New active binding, `mod` that works as a module-specific variable, similar to a private object, *i.e.*, `mod$a` is a local object inside the module that persists across events. It is a pointer to `sim[[currentModule(sim)]]$a`
* New function `scheduleConditionalEvent`, which allows an event to be scheduled based on a condition. Still experimental.
* An experimental new function and feature, `objectSynonyms`, which will create active bindings of two names to a single object
* User can now specify `modulePath` as a character vector, e.g., `simInit(..., paths = list(modulePath = c(".", "test")))`. This means that a user can organize the modules in different locations.
* `modulePath` now has a new argument, `module`, where user can specify (a) specific module(s)'s path. Modifications were implemented to `dataPath` to utilize this new feature
* `simInit` and `spades` now call `setPaths(paths)` or `setPaths(sim$paths)`, unsetting them `on.exit` internally to make the paths used for functions e.g., `reproducible::Cache` to use the correct path
* under-the-hood speed improvements for the DES (about 20% faster) -- 38 microseconds per event under ideal conditions
* improved default path settings in `.inputObjects` (#83)
* following `reproducible` package updates, now uses `data.table::setattr` internally to avoid copying of
objects (this may have very little/no effect on `simList` objects)
* `suppliedElsewhere` has a new argument, `returnWhere`, a logical which will cause a logical of length 3 to be returned, indicating in which of the 3 other places the object may have been supplied, instead of length 1, still the default.

## Bug Fixes

* fix to work with latest `data.table` v1.12.0 (#85, @mattdowle)
* several minor, including to `Copy` (error existed because function inheritance persisted even though the location of the function was moved)

# SpaDES.core 0.2.3

## package dependencies

* add `RandomFields` to Suggests, as it is in the Suggests of `SpaDES.tools` and used in examples/tests.

## Enhancements

* new option and default setting: `options("spades.saveSimOnExit" = TRUE)`. This will save the state of the `simList` to an object as `SpaDES.core:::.pkgEnv$.sim`, with a message, if there is a hard exist. There is virtually no computational cost to this, as the object is already in RAM.
* `simList` internals changed. It now inherits from `environment`. Amongst other things, this means that tab autocomplete in RStudio now works for objects in the `simList`. Also, we removed several associated methods, `$`, `[[`, `ls`, `ls.str`, `objects`, as the defaults for environments work correctly with the `simList` now
* `debug` arg in `spades` call can now take numeric, currently 1 or 2, giving a few pre-packaged informative messaging each event
* new function `elapsedTime` which gives a summary of the clock time used by each module or event
* most metadata entries now have accessor of same name, e.g., `inputObjects(sim)` returns the `inputObjects` data.frame.
* new function `citation` replaces `utils::citation` with an S4 generic. If `package` arg is a `character`, it dispatches `utils::citation`; if a `simList`, it gives the citation for the module(s)
* improved messaging when GLPK not installed (*e.g.*, on macOS)
* `downloadModule()` now prints the module # SpaDES.core downloaded (#77)
* 

## Bug Fixes

* resolved `.inputObjects()` name conflict (internal `.inputObjects` renamed to `._inputObjectsDF`; `.outputObjects` renamed to `._outputObjectsDF`)
* module `.inputObjects` evaluated based on module load order (#72)
* `.robustDigest` fix for `simList` objects -- needed to omit `._startClockTime` and `.timestamp`

# SpaDES.core 0.2.2

## package dependencies

* remove `sp` from imports

## Enhancements

* none

## Bug Fixes

* fix issues with failing tests on macOS

# SpaDES.core 0.2.1

## package dependencies

* requires new # SpaDES.core of `reproducible` (>=0.2.2)

## Enhancements

* new option `spades.useRequire`: a logical which causes `simInit` to load packages with `Require` or `require`. Lower case is generally faster, but will not handle the case of uninstalled packages, so should only be used once all packages are installed.
*    - * new option `spades.keepCompleted`: a logical which causes `spades()` to keep (`TRUE`) or not keep a record of completed events. Keeping track of completed events when they are many (>1e5) gets slow enough that it may be worth turning it off.

* more robust and faster tests are used now, care of helper functions in `tests`
* `all.equal.simList` now removes all time dependent attributes, *e.g.*, `._startClockTime` and `.timestamp`
* speed enhancements for Discrete Event Simulator; now overhead is 1.3 seconds for 5000 events or, per event, 260 microseconds (185 microseconds if `options("spades.keepCompleted" = FALSE)`

## Bug Fixes

* Improvements to caching of functions with `simList` objects:

    - Cached functions with a `simList` in the arguments would erroneously return cached copies of functions. These now are copied through from argument `simList`, rather than cached `simList`. This means that changes to the function definitions in a module will persist (e.g., debugging via `browser()` will work correctly)
    - functions with `simList` in arguments that return a `simList` will now do a post digest of the output. This will be compared with the predigest, and only those object which changed in the `simList` will be modified.
    - caching of `.inputObjects` function was incorrect. Fixed.

# SpaDES.core 0.2.0

## Enhancements

* module metadata now in *named* lists inside `depends(sim)`
* new debugging -- if debug is not `FALSE`, then any error will trigger a `browser()` call inside the event function. User can continue (`c`) or quit (`Q`) as per normal. `c` will trigger a reparse and events will continue as scheduled.
* introduction of code checking for modules, currently turned on or off by an option `spades.moduleCodeChecks`, which is `TRUE` by default. Code checking includes various types:
    
    - use `codetools` to check for various code problems
    - detects conflicts with known common functions (`raster::level`, `raster::scale`, `quickPlot::Plot`)
    - use `checkCodeEnv` on every function inside a module
    - checking for `sim$xxx` occurrences in modules, comparing to `outputObjects` in metadata if used in assignment (i.e., left hand side of assign operator), or comparing to `inputObjects` if used on the right hand side
    - check that all objects declared in `inputObjects` have default values assigned in the `.inputObjects` function
    - messages colour coded, and separated by file with absolute path explicit
    
* option `spades.debug` set to `TRUE` by default, instead of `FALSE`. This is better for new users.
* `moduleMetadata` argument order changed, so `sim` is first, more consistent with all other `simList` accessors.
* `downloadData` has changed dramatically, now it is a wrapper around `reproducible::prepInputs` which does more checking.
* `extractURL` will extract the `sourceURL` from metadata, given an object name.
* `makeMemoiseable` and `unmakeMemoisable`, new methods, each the inverse of the other, to deal with imperfect memoised returns under some cases of `simList`.
* new option, `spades.keepCompleted`, `TRUE` by default, which can be useful for dramatically speeding up the DES when there are many (>10,000) events.

## Deprecated, Defunct, and Removed Features

* remove `fileExt` -- use `tools::file_ext` instead

## Bug Fixes

* fix tests based on `data.table` changes (@mattdowle, #64).
* re-export `start` and `end`.
* `newModule` template modified slightly based on workshop feedback.
* `setPaths` now only sets the directories that are passed into it.
* `all.equal.simList` method strips a small number of attributes that are used internally that create false failures.
* speed enhancements.
* other minor bug fixes.

## Dependency Changes

* add package imports `tools`, `pryr`.
* removed package imports `rgeos`, `RCurl` and `googledrive`.

# SpaDES.core 0.1.1

* uses `reproducible::Require` instead of `SpaDES.core::loadPackages` to load required packages. Currently, does not use SpaDES.core control for packages, but does use installing (from CRAN or GitHub), and loading (via require). This means a module can indicate a GitHub package, e.g,. `achubaty/amc@development`
* environments in modules are now as follows: 
    
    - Functions defined in a module are sourced into an environment located here: `sim@.envir$<moduleName>`, and it is a is a child of `sim@.envir`. Functions can be found in this environment, but prefixing functions is not necessary, because modules functions are within this environment already. 
    - `sim@.envir` is a child of `SpaDES.core`
    
* scoping from within a function that is defined in a module is thus: 

    - `sim@.envir$<moduleName>` --> `sim@.envir` --> `SpaDES.core` --> all imported packages including `base` --> `.GlobalEnv` --> `search()`

* speed improvements:

    - the core DES is now built around lists, rather than `data.table` objects. For small objects (e.g., the event queue) that have fewer than 200 objects, lists are faster. Accessors (e.g., `events(sim)`, `completed(sim)`) of the event queues still show `data.table` objects, but these are made on the fly.
    - `.parseModule` and `.parseModuePartial` now put their parsed content into a temporary environment (`sim@.envir$.parsedFiles$<Full Filename>)` during the `simInit`, which gets re-used. Previously, files were parsed multiple times in a given `simInit` call. Several functions now have `envir` argument to pass this through (including `module# SpaDES.core`, `packages`, `checkParams`)

* parsing of modules is now more intelligent, allowing for modules to contain functions (the current norm) and but they can also create objects at the module level. These can use the `sim` object in their definition. These objects can, for example, be used to help define parameters, for example, e.g., `startSimPlus1 <- start(sim) + 1` can be defined in the module and used in `defineModule`
* remove `grDevices` from Imports as it was not used (#1)
* remove `chron` and `CircStats` dependencies
* remove functions `dwrpnorm2` and move to package `SpaDES.tools`
* remove unused function `F()` due to conflicts with `F`/`FALSE`.
* improved download of module data: added new `quickCheck` argument
* improved download of modules: use fuzzy matching
* new option: `spades.switchPkgNamespaces` which allows the user to turn off the `SpaDES` feature that loads and unloads libraries specific to each module. While useful, it slows down computations, in some cases, by a lot.
* bug fixes:

    - in `zipModule` that omitted the checksum file from being included when `data = FALSE` (#3)
    - caching of `.inputObjects` functions was evaluating `outputObjects` instead of `inputObjects`. Now corrected.

* If `.inputObjects` contains arguments other than just `sim`, these will be evaluated as function inputs by the Cache mechanism (via `.useCache`), therefore correctly assessing when those inputs changed, e.g., if they are files and the arg is wrapped in `asPath`, then any change to the underlying file will cause a re-cache.  e.g., `.inputObjects <- function(sim, importantFile = asPath(file.path(inputPath(sim), "theFile.rdata"))) { ... }`
* default `debug` option in `spades()` now uses the package option `spades.debug` and default is set to `FALSE` (#5)
* various other speed improvements and bug fixes
* convert `P` to a function, rather than S4 generic and method, for speed.
* `@importFrom` only used functions from `utils` due to name conflicts with `raster::stack` and `utils::stack`
* new function `remoteFileSize` to check the size of remote files
* new namespaced function `dataPath` will return `file.path(modulePath(sim), currentModule(sim), "data")`, which will return a different path, depending on which module it is placed inside.
* add `crayon` to Imports -- now messages are more colour-coded;
* bug fix in 'inputs' for the case of loading objects from the global environment, either from the same object to the same object, or from different global objects overwriting on the same `simList` object;


# SpaDES.core 0.1.0

* A new package, which takes all core DES functionality out of the `SpaDES` package:

    - see `?SpaDES.core` for an overview

* various speed improvements and bug fixes
