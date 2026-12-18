utils::globalVariables(c(".", "Package", "hasVersionSpec"))

#' Initialize a new simulation
#'
#' Create a new simulation object, the `sim` object (a `simList`).
#' This object is implemented using an `environment` where all objects and functions are placed.
#' Since environments in `R` are pass by reference, "putting" objects in
#' the `sim` object does no actual copy.
#' The `simList` also stores all parameters, and other important simulation
#' information, such as times, paths, modules, and module load order.
#' See more details below.
#'
#' \subsection{Calling this `simInit` function does the following:}{
#'   \tabular{lll}{
#'   **What** \tab **Details** \tab **Argument(s) to use** \cr
#'   fills `simList` slots \tab places the arguments `times`,
#'     `params`, `modules`, `paths` into equivalently named
#'     `simList` slots \tab `times`,
#'     `params`, `modules`, `paths`\cr
#'   sources all module files \tab places all function definitions in the
#'     `simList`, specifically, into a sub-environment of the main
#'     `simList` environment: e.g., `sim$<moduleName>$function1`
#'     (see section on **Scoping**) \tab `modules` \cr
#'   copies objects \tab from the global environment to the
#'     `simList` environment \tab `objects` \cr
#'   loads objects \tab from disk into the `simList` \tab `inputs` \cr
#'   schedule object loading/copying \tab Objects can be loaded into the
#'     `simList` at any time during a simulation  \tab `inputs` \cr
#'   schedule object saving \tab Objects can be saved to disk at any arbitrary
#'     time during the simulation. If specified here, this will be in addition
#'     to any saving due code inside a module (i.e., a module may manually
#'     run `write.table(...)` \tab `outputs` \cr
#'   schedules "init" events \tab from all modules (see [events()])
#'        \tab automatic  \cr
#'   assesses module dependencies \tab via the inputs and outputs identified in their
#'     metadata. This gives the order of the `.inputObjects` and `init`
#'     events. This can be overridden by `loadOrder`. \tab automatic \cr
#'   determines time unit \tab takes time units of modules
#'       and how they fit together \tab `times` or automatic \cr
#'   runs `.inputObjects` functions \tab from every module
#'     *in the module order as determined above* \tab automatic \cr
#'   }
#' }
#'
#' `params` can only contain updates to any parameters that are defined in
#' the metadata of modules. Take the example of a module named, `Fire`, which
#' has a parameter named `.plotInitialTime` (see [dotParameters]). Here we can override that default with:
#' `list(Fire=list(.plotInitialTime=NA))`, effectively turning off plotting.
#' Since this is a list of lists, one can override the module defaults for multiple
#' parameters from multiple modules all at once, with say:
#' `list(Fire = list(.plotInitialTime = NA, .plotInterval = 2),
#'            caribouModule = list(N = 1000))`.
#'
#' The `params` list can contain a list (named `.globals`) of named objects
#' e.g., `.globals = list(climateURL = "https:\\something.com")` entry. Any and every
#' module that has a parameter with that name (in this case `climateURL`) will be
#' overridden with this value as passed. The universal dot parameters (`.plots`, `.seed`,
#' `.showSimilar`, `.useCache`, `.useCacheArgs`) are set in every module, even one that does
#' not declare them; see [dotParameters].
#'
#' `params` can set the seed for a specific event in a module, e.g.,
#' `params = list(moduleName = list(.seed = list(init = 123)))`; see [dotParameters].
#'
#' We implement a discrete event simulation in a more modular fashion so it is
#' easier to add modules to the simulation. We use S4 classes and methods,
#' and fast lists to manage the event queue.
#'
#' `paths` specifies the location of the module source files,
#' the data input files, and the saving output files. If no paths are specified
#' the defaults are as follows:
#'
#' \itemize{
#'   \item `cachePath`: `getOption("reproducible.cachePath")`;
#'
#'   \item `inputPath`: `getOption("spades.inputPath")`;
#'
#'   \item `modulePath`: `getOption("spades.modulePath")`;
#'
#'   \item `outputPath`: `getOption("spades.outputPath")`.
#' }
#'
#' @section Parsing and Checking Code:
#'
#' The `simInit` function will attempt to find usage of `sim$xxx` or `sim[['xxx']]`
#'  on either side of the assignment (`<-`) operator.
#' It will compare these to the module metadata, specifically `inputObjects` for cases where
#' objects or "gotten" from the `simList` and `outputObjects` for cases where objects are
#' assigned to the `simList.`
#'
#' It will also attempt to find potential, common function name conflicts with things like
#' `scale` and `stack` (both in \pkg{base} and \pkg{raster}), and
#' `Plot` (in \pkg{quickPlot} and some modules).
#'
#' *This code checking is young and may get false positives and false negatives,
#' i.e., miss things*.
#' It also takes computational time, which may be undesirable in operational code.
#' To turn off checking (i.e., if there are too many false positives and negatives), set
#' `options(spades.moduleCodeChecks = FALSE)`.
#'
#' @section Caching:
#'
#' Using caching with `SpaDES` is vital when building re-usable and reproducible content.
#' Please see the vignette dedicated to this topic.
#'
#' @note
#' Since the objects in the `simList` are passed-by-reference, it is useful
#' to create a copy of the initialized `simList` object prior to running
#' the simulation (e.g., `mySimOut <- spades(Copy(mySim))`).
#' This ensures you retain access to the original objects, which would otherwise
#' be overwritten/modified during the simulation.
#'
#' @note
#' The user can opt to run a simpler `simInit` call without inputs, outputs, and times.
#' These can be added later with the accessor methods (See example).
#' These are not required for initializing the simulation via `simInit`.
#' All of `modules`, `paths`, `params`, and `objects` are needed
#' for successful initialization.
#'
#' @param times A named list of numeric simulation start and end times
#'        (e.g., `times = list(start = 0.0, end = 10.0, timeunit = "year")`),
#'        with the final optional element, `timeunit`, overriding the default
#'        time unit used in the simulation which is the "smallest time unit" across all
#'        modules. See examples.
#'
#' @param params A list of lists of the form `list(moduleName=list(param1=value, param2=value))`.
#' See details.
#'
#' @param modules A named list of character strings specifying the names of modules to be loaded
#' for the simulation.
#' Note: the module name should correspond to the R source file from which the module is loaded.
#' Example: a module named "caribou" will be sourced form the file \file{caribou.R},
#' located at the specified `modulePath(simList)` (see below).
#'
#' @param objects (optional) A vector of object names (naming objects
#'                that are in the calling environment of
#'                the `simInit`, which is often the
#'                `.GlobalEnv` unless used programmatically.
#'                NOTE: this mechanism will
#'                fail if object name is in a package dependency), or
#'                a named list of data objects to be
#'                passed into the `simList` (more reliable).
#'                These objects will be accessible
#'                from the `simList` as a normal list, e.g,. `mySim$obj`.
#'                An element made with [sourceURL()], e.g.
#'                `ecoregionLayer = sourceURL("https://...")`, is not an object: it replaces
#'                the `sourceURL` in the `expectsInput()` of every module that expects
#'                `ecoregionLayer`, and the module gets the object itself as usual.
#'
#' @param paths  An optional named list of paths, e.g., `modulePath`, `inputPath`,
#' `outputPath`, `cachePath`, `projectPath`, or any other named path (see [setPaths()]).
#' See details. NOTE: Experimental feature now allows for multiple `modulePath`s
#' to be specified in a character vector. The modules will be searched for sequentially
#' in the first `modulePath`, then if it doesn't find it, in the second etc.
#'
#' @param inputs A `data.frame`. Can specify from 1 to 6
#' columns with following column names: `objectName` (character, required),
#' `file` (character), `fun` (character), `package` (character),
#' `interval` (numeric), `loadTime` (numeric).
#' See [inputs()] and vignette("ii-modules") section about inputs.
#'
#' @param outputs A `data.frame`. Can specify from 1 to 7
#' columns with following column names: `objectName` (character, required),
#' `file` (character), `fun` (character), `package` (character),
#' `saveTime` (numeric), `arguments` (list) and `eventPriority` (numeric). If
#' `eventPriority` is not set, it defaults to `.last()`. If `eventPriority`
#' is set to a low value, e.g., 0, 1, 2 and `saveTime` is `start(sim)`,
#' it should give "initial conditions".
#'
#' See [outputs()] and
#' `vignette("ii-modules")` section about outputs.
#'
#' @param loadOrder  An optional character vector of module names specifying the order in
#'                   which to load the modules. If not specified, the module
#'                   load order will be determined automatically.
#'
#' @param notOlderThan A time, as in from `Sys.time()`. This is passed into
#'                     the `Cache` function that wraps `.inputObjects`.
#'                     If the module's `.useCache` parameter (see [dotParameters]) is
#'                     `TRUE` or includes `".inputObjects"`,
#'                     then the `.inputObjects` will be cached, unless the module
#'                     lists `".inputObjects"` in its `.neverCache` parameter.
#'                     Setting `notOlderThan = Sys.time()` will cause the
#'                     cached versions of `.inputObjects` to be refreshed,
#'                     i.e., rerun.
#' @param ... An alternative way to pass `objects`, i.e., they can just be named
#'   arguments rather than in a `objects = list(...)`. It can also be any
#'   `options` that begins with `spades`, `reproducible` or `Require`, i.e.,
#'   those identified in `spadesOptions()`,
#'   `reproducibleOptions()` or `RequireOptions()`.
#'   These will be assigned to the equivalent option *during* the `simInit` and `spades`
#'   calls only, i.e., they will revert after the `simInit` or `spades` calls
#'   are complete. NOTE: these are not passed to the `simList` per se, i.e., they are
#'   not be available in the `simList` during either
#'   the `simInit` or `spades` calls via `sim$xxx`, though they will be returned to the `simList`
#'   at the end of each of these calls (so that the next call to e.g., `spades` can
#'   see them). For convenience, these can be supplied without their package prefix,
#'   e.g., `lowMemory` can be specified instead of `spades.lowMemory`. In cases that
#'   share option name (`reproducible.verbose` and `Require.verbose` both exist),
#'   passing `verbose = FALSE` will set both. Obviously this may cause unexpected
#'   problems if a module is also expecting a value.
#'   `cache` is an argument too: `TRUE` (same as `"local"`) or `"portable"` caches the
#'   whole `simInit()` call; see the `cache` argument of [spades()]. `.useCache` is
#'   the same argument under another name.
#'   One name is an argument instead: `alreadyRun`, a run already done whose saved outputs
#'   this simulation replays (default `NULL`, none). It is a list with `sim`, the run's saved
#'   `simList` (only its `depends()`, `outputs()` and time unit are used; it can be a shell
#'   whose objects are not loaded), and optionally `fetch`, a function that, given files of
#'   `outputs(sim)`, makes them local and returns their paths (e.g. from a remote archive).
#'   Each object that a module of this simulation expects (`expectsInput`), that a module of
#'   the run created (`createsOutput`) and that the user did not supply is loaded from the
#'   run's saved outputs as `inputs`: the latest save at or before `start` at `start`, then
#'   each later save up to `end` at its `saveTime`. Only those files are fetched. An object
#'   without such a save is taken from the run's `simList`, with its value at the end of
#'   that run; one in neither is an error. The run's modules are not in `modules`, so their code is not read and their
#'   events do not run. `sim$._alreadyRun` keeps the other elements of `alreadyRun`, the run's
#'   `modules` and the replayed `inputs`.
#'   `alreadyRun` can also be several runs, a list of such runs (named by run; unnamed, they are
#'   `"1"`, `"2"`, ...), for modules that summarise replicates (e.g. `mode = "multi"`). Then
#'   nothing is replayed. `outputsDF` is the saved rows of every run's `outputs()`, bound, with a
#'   column `run` (each run with `fetch` is fetched first), unless the user supplies it. An object
#'   that a module expects and the user did not supply is taken from the runs' `simList`s
#'   (end-of-run values, whichever module or user made it there) only if every run has it, not
#'   `NULL`, with the same value (by `reproducible::.robustDigest()`); a message names the
#'   others. `sim$._alreadyRun`
#'   is then `list(runs = <each run as above>, objects = <names taken>, outputsDF = <logical>)`.
#'
#' @return A `simList` simulation object, pre-initialized from values
#' specified in the arguments supplied. `sim$._modulesGiven` records the modules as
#' given: `list(modules = <the modules argument, with its names, e.g. "account/repo@ref">,
#' parents = <a list naming the children of each parent module>)`. A saved `simList` keeps
#' it, so it says which parent modules a run used, although only their children are in
#' `modules(sim)`.
#'
#' @seealso [objectProvenance] for where the value of each object comes from.
#' @seealso [spades()], [defineModule()] to get help on metadata elements,
#' [times()], [params()], [objs()], [paths()],
#' [modules()], [inputs()], [outputs()]
#'
#' @author Alex Chubaty and Eliot McIntire
#' @export
#' @include environment.R
#' @include module-dependencies-class.R
#' @include simList-class.R
#' @include simulation-parseModule.R
#' @include priority.R
#' @importFrom cli ansi_strip start_app
#' @importFrom data.table setDTthreads
#' @importFrom reproducible basename2
#' @importFrom Require Require trimVersionNumber modifyList2
#' @importFrom utils compareVersion sessionInfo
#' @rdname simInit
#'
#' @references Matloff, N. (2011). The Art of R Programming (ch. 7.8.3).
#'             San Francisco, CA: No Starch Press, Inc. ISBN 978-1-59327-384-2.
#'
#' @examples
#' \donttest{ # Tests take several seconds
#' if (requireNamespace("SpaDES.tools", quietly = TRUE) &&
#'       packageVersion("SpaDES.tools") > "3.0.0") {
#' opts <- options("spades.moduleCodeChecks" = FALSE, "spades.useRequire" = FALSE)
#' if (!interactive()) opts <- append(opts, options("spades.plots" = NA,
#'                                                  "spades.debug" = FALSE))
#'
#' mySim <- simInit(
#'  times = list(start = 0.0, end = 2.0, timeunit = "year"),
#'  params = list(
#'    .globals = list(stackName = "landscape", burnStats = "nPixelsBurned")
#'  ),
#'  modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'  paths = list(modulePath = getSampleModules(tempdir()))
#' )
#' spades(mySim) # shows plotting
#'
#' # Change more parameters, removing plotting
#' mySim <- simInit(
#'  times = list(start = 0.0, end = 2.0, timeunit = "year"),
#'  params = list(
#'    .globals = list(stackName = "landscape", burnStats = "nPixelsBurned"),
#'    fireSpread = list(.plotInitialTime = NA)
#'  ),
#'  modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'  paths = list(modulePath = getSampleModules(tempdir()))
#' )
#' outSim <- spades(mySim)
#'
#' # A little more complicated with inputs and outputs
#' mapPath <- getMapPath(tempdir())
#' mySim <- simInit(
#'   times = list(start = 0.0, end = 2.0, timeunit = "year"),
#'   params = list(
#'     .globals = list(stackName = "landscape", burnStats = "nPixelsBurned")
#'   ),
#'   modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'   paths = list(modulePath = getSampleModules(tempdir()),
#'                outputPath = tempdir()),
#'   inputs = data.frame(
#'     files = dir(file.path(mapPath), full.names = TRUE, pattern = "tif")[1:2],
#'     functions = "rast",
#'     package = "terra",
#'     loadTime = 1,
#'     stringsAsFactors = FALSE),
#'   outputs = data.frame(
#'     expand.grid(objectName = c("caribou","landscape"),
#'     saveTime = 1:2,
#'     stringsAsFactors = FALSE)))
#'
#'  # Use accessors for inputs, outputs
#'  mySim2 <- simInit(
#'    times = list(start = 0.0, end = 2.0, timeunit = "year"),
#'    modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'    params = list(
#'      .globals = list(stackName = "landscape", burnStats = "nPixelsBurned"),
#'      randomLandscapes = list(nx = 10, ny = 10)
#'      ),
#'    paths = list(
#'      modulePath = getSampleModules(tempdir()),
#'      outputPath = tempdir()
#'    )
#'  )
#'
#'  # add by accessor is equivalent
#'  inputs(mySim2) <- data.frame(
#'      files = dir(file.path(mapPath), full.names = TRUE, pattern = "tif")[1:2],
#'      functions = "rast",
#'      package = "terra",
#'      loadTime = 1,
#'      stringsAsFactors = FALSE)
#'  outputs(mySim2) <- data.frame(
#'      expand.grid(objectName = c("caribou", "landscape"),
#'      saveTime = 1:2,
#'      stringsAsFactors = FALSE))
#'  all.equal(mySim, mySim2) # TRUE
#'
#'  # Use accessors for times -- does not work as desired because times are
#'  #   adjusted to the input timeunit during simInit
#'  mySim2 <- simInit(
#'    params = list(
#'      .globals = list(stackName = "landscape", burnStats = "nPixelsBurned")
#'    ),
#'    modules = list("randomLandscapes", "fireSpread", "caribouMovement"),
#'    paths = list(modulePath = getSampleModules(tempdir()),
#'                 outputPath = tempdir()),
#'    inputs = data.frame(
#'      files = dir(file.path(mapPath), full.names = TRUE, pattern = "tif")[1:2],
#'      functions = "rast",
#'      package = "terra",
#'      loadTime = 1,
#'      stringsAsFactors = FALSE),
#'    outputs = data.frame(
#'      expand.grid(objectName = c("caribou","landscape"),
#'      saveTime = 1:2,
#'      eventPriority = c(0,10), # eventPriority 0 may give "initial" conditions
#'      stringsAsFactors = FALSE))
#'  )
#'
#'  # add times by accessor fails all.equal test because "year" was not
#'  #   declared during module loading, so month became the default
#'  times(mySim2) <- list(current = 0, start = 0.0, end = 2.0, timeunit = "year")
#'  all.equal(mySim, mySim2) # fails because time units are all different, so
#'                           # several parameters that have time units in
#'                           # "months" because they were loaded that way
#'  params(mySim)$fireSpread$.plotInitialTime
#'  params(mySim2)$fireSpread$.plotInitialTime
#'  events(mySim) # load event is at time 1 year
#'  events(mySim2) # load event is at time 1 month, reported in years because of
#'                 #   update to times above
#' options(opts)
#'
#' }
#' }
#'
setGeneric(
  "simInit",
  function(times, params, modules, objects, paths, inputs, outputs, loadOrder,
           notOlderThan = NULL, ...) {
    standardGeneric("simInit")
})

#' @rdname simInit
setMethod(
  "simInit",
  signature(
    times = "list",
    params = "list",
    modules = "list",
    objects = "list",
    paths = "list",
    inputs = "data.frame",
    outputs = "data.frame",
    loadOrder = "character"
  ),
  definition = function(times,
                        params,
                        modules,
                        objects,
                        paths,
                        inputs,
                        outputs,
                        loadOrder,
                        notOlderThan, ...) {

    dots <- list(...)
    if (is.null(dots[[._txtStartClockTime]]))
      assign(._txtStartClockTime, Sys.time())
      # ._startClockTime <- Sys.time()
    else
      assign(._txtStartClockTime, dots[[._txtStartClockTime]])
      # ._startClockTime <- dots[[._txtStartClockTime]]
    dots[[._txtStartClockTime]] <- NULL
    alreadyRun <- dots[["alreadyRun"]] # an argument (see `...`), not an object
    dots[["alreadyRun"]] <- NULL
    ## `cache` and `.useCache` are arguments (see `...`), not objects: cache the whole simInit()
    cacheMode <- .wholeRunCacheMode(dots[["cache"]], dots[[".useCache"]])
    dots[c("cache", ".useCache")] <- NULL
    if (!isFALSE(cacheMode)) {
      untracked <- list(notOlderThan = if (!missing(notOlderThan)) notOlderThan,
                        debug = dots[["debug"]], alreadyRun = alreadyRun)
      dots[["debug"]] <- NULL
      args <- c(list(times = times, params = params, modules = modules, objects = objects,
                     paths = paths, inputs = inputs, outputs = outputs, loadOrder = loadOrder), dots)
      return(.cacheWholeRun("simInit", args, cacheMode, untracked = Filter(Negate(is.null), untracked)))
    }
    dotNames <- setdiff(...names(), c(._txtStartClockTime, "alreadyRun", "cache", ".useCache"))


    # loggingMessage helpers
    ._simNestingLocal <- simNestingSetup(...) # checks in call stack for "sim"
    assign(._txtSimNesting, ._simNestingLocal)

    # create  <- List object for the simulation
    sim <- new("simList")
    sim@.xData[[._txtStartClockTime]] <- get(._txtStartClockTime, inherits = FALSE)
    sim$._simInitElapsedTime <- 0

    # loggingMessage helpers
    sim[[._txtSimNesting]] <- ._simNestingLocal

    # URL access log: route prepInputs/preProcess calls during simInit into
    # envir(sim)$._urlLog. See R/urlLog.R.
    .urlLogToken <- .installUrlLog(sim)
    on.exit(.restoreUrlLog(.urlLogToken), add = TRUE)

    opt <- options("encoding" = "UTF-8")

    ## options(spades.useCache = "eventsOnly" / "off"): Cache() calls inside module code take
    ## reproducible.useCache, so set it for the run; the .inputObjects call passes useCache explicitly
    .pkgEnv$neverCacheMsgd <- NULL ## one `.neverCache` message per module and event, per call
    innerUseCache <- .spadesUseCache()$inner
    if (!is.null(innerUseCache)) {
      optInner <- options(reproducible.useCache = innerUseCache)
      on.exit(options(optInner), add = TRUE)
    }

    # rcae <- get(reproducible.CacheAddressEnv)
    # optRcae <- do.call(options, list(envir(sim)) |> setNames(rcae))
    # on.exit(rm(rcae))
    debug <- list(...)$debug # it is not an arg for `simInit`--> it is only in `spades`; but if `simInitAndSpades`
    #  and really, it should be in `simInit`
    if (is.null(debug))
      debug <- getOption("spades.debug")
      # rm(debug, inherits = FALSE)

    if (!identical(debug, getOption("spades.debug"))) {
      opts <- options("spades.debug" = debug)
      on.exit(options(opts), add = TRUE)
    }

    debug <- getDebug(debug = debug) # from options first, then override if in a simInitAndSpades
    if  (is.call(debug))
      debug <- eval(debug)
    verbose <- debugToVerbose(debug)

    on.exit({
      options(opt)
      sim <- elapsedTimeInSimInit(get(._txtStartClockTime, inherits = FALSE), sim)
      ._startClockTimeLocal <- Sys.time()
      sim@.xData[[._txtStartClockTime]] <- NULL
      dt <- difftime(._startClockTimeLocal, ._startClockTimeLocal - sim$._simInitElapsedTime)
      message("Elapsed time for simInit: ", format(dt, format = "auto"))
    }, add = TRUE)

    ## create the folders of the built-in paths (and of unnamed ones, which fill them); not of
    ## packagePath or of other named paths, which SpaDES.core does not use
    toCreate <- if (is.null(names(paths))) rep(TRUE, length(paths)) else
      !nzchar(names(paths)) | !is.na(pmatch(names(paths), c(spPaths, "projectPath"), duplicates.ok = TRUE))
    paths[toCreate] <- lapply(paths[toCreate], function(p) {
      checkPath(p, create = TRUE)
    })

    if (length(dotNames)) {
      objects <- append(objects, dots)

      # set the options; then set them back on exit
      optsFromDots <- dealWithOptions(objects = objects, sim = sim, dotNames = dotNames)
      if (!is.null(optsFromDots$optsPrev)) {
        # remove from `objects` as these should not be there
        objects <- objects[optsFromDots$keepObjNames]
        on.exit({
          # reset options in session
          options(optsFromDots$optsPrev)
          # put them back in simList for reassessment during spades
          if (exists("sim", inherits = FALSE))
            list2env(optsFromDots$optionsAsProvided, envir = envir(sim))
        }, add = TRUE)
      }
    }

    ## objects = list(<objectName> = sourceURL(<url>)): a new sourceURL for the modules'
    ## expectsInput() metadata, not an object (#239); applied once the modules are parsed
    userSourceURLs <- .userSourceURLs(objects)
    if (!is.null(userSourceURLs)) objects[names(userSourceURLs)] <- NULL

    objNames <- names(objects)
    if (length(objNames) != length(objects)) {
      stop(
        "Please pass a named list or character vector of object names whose values",
        "can be found in the parent frame of the simInit() call"
      )
    }

    if (length(objects)) {
      ## a partially named list reaches list2env() with an empty name and fails
      ## there with "attempt to use zero-length variable name", far from the cause
      unnamed <- which(!nzchar(objNames))
      if (length(unnamed)) {
        stop("`objects` element", if (length(unnamed) > 1) "s" else "", " ",
             paste(unnamed, collapse = ", "), " ", if (length(unnamed) > 1) "have" else "has",
             " no name. Every object must be named, e.g. `objects = list(myObj = myObj)`.",
             call. = FALSE)
      }
      ## a duplicated name is silently last-one-wins, so the earlier object
      ## vanishes with no message at all
      dups <- unique(objNames[duplicated(objNames)])
      if (length(dups)) {
        stop("`objects` has more than one element named ",
             paste0("`", dups, "`", collapse = ", "),
             ". Supply each object once; otherwise only the last value would be used.",
             call. = FALSE)
      }
    }

    # user modules
    modulesLoaded <- list()

    # If this is being run inside a module, then it needs to know
    sc <- sys.calls()
    simPrev <- .grepSysCalls(sc, ".runEvent")

    # if (length(simPrev) > 0) {
    #   sim[["._simPrevs"]] <- append(sys.frames()[tail(simPrev, 1)], sim[["._simPrevs"]])
    # } else {
    #   sim[["._simPrevs"]] <- list()
    # }

    # add project/session info -- use list to allow subsequent addition (e.g., git, spatial libs)
    if (getOption("spades.sessionInfo", TRUE))
      sim@.xData[["._sessionInfo"]] <- list(
        sessionInfo = utils::sessionInfo(),
        timestamp = Sys.time()
      )

    # Make a temporary place to store parsed module files
    sim@.xData[[".parsedFiles"]] <- new.env(parent = emptyenv())
    on.exit(rm(".parsedFiles", envir = sim@.xData), add = TRUE)

    # paths
    oldGetPaths <- .paths()[spPaths]
    oldPathsOpts <- .pathsOptsExtra()

    do.call(setPaths, modifyList(paths, list(silent = verbose <= 0)))
    on.exit({
      do.call(setPaths, append(list(silent = TRUE), oldGetPaths))
      options(oldPathsOpts)
    }, add = TRUE)
    paths(sim) <- paths #paths accessor does important stuff

    # Let reproducible store/restore file-backed objects (e.g. SpatRaster) relative
    #   to these project anchors, so they remain portable across machines/users
    #   (e.g. a shared cloud cache). `.inputObjects` runs Cache() during simInit, so
    #   the anchors must be in place here too. Skips if the user already set them.
    if (isTRUE(.useFileBackedAnchors(paths(sim))))
      on.exit(options(reproducible.fileBackedAnchors = NULL), add = TRUE)

    modulesGiven <- unlist(modules) # as the user gave them, e.g. named by "account/repo@ref"
    names(modules) <- unlist(modules)

    # Check that modules exist in paths$modulePath
    modulePaths <- .checkModuleDirsAndFiles(modules = modules, modulePath = sim@paths$modulePath)

    # identify childModules, recursively
    childModules <- .identifyChildModules(sim = sim, modules = modulePaths, verbose = verbose)
    modules <- as.list(unique(unlist(childModules))) # flat list of all modules
    names(modules) <- unlist(modules)
    modules <- lapply(modules, basename2)
    adjustModuleNameSpacing(modules) # all modules, children included; changes options("spades.messagingNumCharsModule")

    moduleNames <- names(modules)
    names(moduleNames) <- moduleNames

    # Test that all child module files and dirs exist
    childModDirsExist <- lapply(moduleNames, dir.exists)
    childModMainFiles <- file.path(moduleNames, paste0(basename2(moduleNames), ".R"))
    names(childModMainFiles) <- basename2(moduleNames)
    childModFilesExist <- file.exists(childModMainFiles)
    if (any(!childModFilesExist)) {
      stop(childModMainFiles[!childModFilesExist],
           " does not exist; please create one or diagnose. ",
           "  Some possible causes:\n  ",
           "- git submodule not initiated?\n  ",
           "- the module was not created using 'newModule(...)' so is missing key files.")
    }

    modules <- modules[!sapply(modules, is.null)] |>
      lapply(`attributes<-`, list(parsed = FALSE))

    # parameters for core modules
    dotParamsReal <- list(".saveInterval",
                          ".saveInitialTime",
                          ".plotInterval",
                          ".plotInitialTime")
    dotParamsChar <- list(".savePath", ".saveObjects", ".seed")
    dotParams <- append(dotParamsChar, dotParamsReal)

    sim@modules <- modules  ## will be updated below

    mBase <- basename2(unlist(modules))

    # Load packages
    if (getOption("spades.loadReqdPkgs", TRUE)) {
      reqdPkgs <- packages(modules = sim@modules,
                           filenames = file.path(names(sim@modules), paste0(mBase, ".R")),
                           paths = paths(sim)$modulePath,
                           envir = sim@.xData[[".parsedFiles"]])
      loadPkgs(reqdPkgs) # does unlist internally
    }

    # From here, capture messaging and prepend it
    withCallingHandlers({
      cli::start_app(output = "message", .auto_close = TRUE, .envir = environment())
      .pkgEnv$.inProgressBar <- FALSE
      .pkgEnv$.progressInPlace <- FALSE
      .pkgEnv$.progressLastShown <- NULL
      simDTthreads <- getOption("spades.DTthreads", 1L)
      messageVerbose("Using setDTthreads(", simDTthreads, "). To change: 'options(spades.DTthreads = X)'.", verbose = verbose)
      origDTthreads <- setDTthreads(simDTthreads)
      on.exit(setDTthreads(origDTthreads), add = TRUE)

      allTimeUnits <- FALSE

      ## run this only once, at the highest level of the hierarchy, so before the parse tree happens
      parentChildGraph <- as.data.frame(buildParentChildGraph(sim, modules(sim), childModules = childModules))
      sim@.xData[["._modulesGiven"]] <- list(
        modules = modulesGiven,
        parents = split(basename2(parentChildGraph$to), basename2(parentChildGraph$from)))

      timeunits <- findSmallestTU(sim, modulePaths, childModules)

      if (!is.null(times$unit)) {
        message(
          paste0(
            "times contains \'unit\', rather than \'timeunit\'. ",
            "Using \"", times$unit, "\" as timeunit"
          )
        )
        times$timeunit <- times$unit
        times$unit <- NULL
      }

      ## Get correct time unit now that modules are loaded
      timeunit(sim) <- if (!is.null(times$timeunit)) {
        #sim@simtimes[["timeunit"]] <- if (!is.null(times$timeunit)) {
        times$timeunit
      } else {
        minTimeunit(timeunits)
      }

      timestep <- inSeconds(sim@simtimes[["timeunit"]], sim@.xData)
      times(sim) <- list(
        current = times$start * timestep,
        start = times$start * timestep,
        end = times$end * timestep,
        timeunit = sim@simtimes[["timeunit"]]
      )

      ## START OF simInit overrides for inputs, then objects
      if (NROW(inputs)) {
        inputs <- .fillInputRows(inputs, startTime = start(sim))
      }

      ## used to prevent .inputObjects from loading if object is passed in by user.
      sim$.userSuppliedObjNames <- c(objNames, inputs$objectName)

      ## for now, assign only some core & global params
      sim@params$.globals <- params$.globals

      # core modules
      core <- .pkgEnv$.coreModules
      # remove the restartR module if it is not used. This is easier than adding it because
      #   the simInit is not run again during restarts, so it won't hit this again. That
      #   is problematic for restartR situation, but not for "normal" situation.
      if (is.null(params$.restartR$.restartRInterval) &&
          getOption("spades.restartRInterval", 0) == 0) {
        core <- setdiff(core, "restartR")
        # .pkgEnv$.coreModules <- core
      } else {
        restartDir <- checkAndSetRestartDir(sim = sim)
      }

      ## add core module name to the loaded list (loaded with the package)
      modulesLoaded <- append(modulesLoaded, core)

      # ## source module metadata and code files
      # lapply(names(modules(sim)), function(m) moduleVersion(m, sim = sim,
      #                                                envir = sim@.xData[[".parsedFiles"]]))

      ## do multi-pass if there are parent modules; first for parents, then for children
      all_parsed <- FALSE
      while (!all_parsed) {
        sim <- .parseModule(sim,
                            as.list(sim@modules),
                            userSuppliedObjNames = sim$.userSuppliedObjNames,
                            envir = sim@.xData[[".parsedFiles"]],
                            notOlderThan = notOlderThan, params = params,
                            objects = objects, paths = paths)
        if (length(.unparsed(sim@modules)) == 0) {
          all_parsed <- TRUE
        }
      }

      # push globals onto parameters within each module
      if (length(sim@params$.globals)) {
        sim <- updateParamsFromGlobals(sim, dontUseGlobals = params, verbose = verbose)
      }

      ## add name to depends
      if (!is.null(names(sim@depends@dependencies))) {
        names(sim@depends@dependencies) <- sim@depends@dependencies |>
          lapply(function(x) x@name) |>
          unlist()
      }

      ## replay a run already done: what the modules expect from it is loaded from its saved outputs
      ## several runs: nothing is replayed; their outputs and the objects equal in all of them
      if (!is.null(alreadyRun) && .alreadyRunIsMulti(alreadyRun)) {
        multi <- .alreadyRunMulti(sim, alreadyRun)
        list2env(multi$objects, envir = envir(sim))
        if (!is.null(multi$outputsDF))
          sim$outputsDF <- multi$outputsDF
        taken <- c(names(multi$objects), if (!is.null(multi$outputsDF)) "outputsDF")
        sim$.userSuppliedObjNames <- c(sim$.userSuppliedObjNames, taken)
        messageVerbose("From the ", length(alreadyRun), " runs of `alreadyRun`: ",
                       paste(taken, collapse = ", "),
                       if (length(multi$differ))
                         paste0("; not taken (they differ between runs or are not in each run's ",
                                "simList): ", paste(multi$differ, collapse = ", ")),
                       verbose = verbose)
        sim@.xData[["._alreadyRun"]] <- list(runs = multi$runs, objects = names(multi$objects),
                                             outputsDF = !is.null(multi$outputsDF))
      } else if (!is.null(alreadyRun)) {
        replay <- .alreadyRunInputs(sim, alreadyRun)
        fromSim <- attr(replay, "objects")
        attr(replay, "objects") <- NULL
        for (obj in fromSim)
          assign(obj, get(obj, envir = envir(alreadyRun$sim)), envir = envir(sim))
        if (length(fromSim))
          messageVerbose("From `alreadyRun`'s simList, at the end of that run (it saved no ",
                         "file of them): ", paste(fromSim, collapse = ", "), verbose = verbose)
        inputs <- rbind(inputs, replay)
        sim$.userSuppliedObjNames <- c(sim$.userSuppliedObjNames, replay$objectName, fromSim)
        sim@.xData[["._alreadyRun"]] <- .alreadyRunProvenance(alreadyRun, replay, fromSim)
      }

      ## load core modules
      for (c in core) {
        # schedule each module's init event:
        #.refreshEventQueues()
        sim <- scheduleEvent(sim, start(sim, unit = sim@simtimes[["timeunit"]]),
                             c, "init", .first() - 1)
      }

      ## assign user-specified non-global params, while
      ## keeping defaults for params not specified by user
      omit <- c(which(core == "load"), which(core == "save"))
      pnames <- unique(c(paste0(".", core[-omit]), names(sim@params)))

      if (is.null(params$.progress) || any(is.na(params$.progress))) {
        params$.progress <- .pkgEnv$.progressEmpty
      }

      tmp <- list()
      lapply(pnames, function(x) {
        tmp[[x]] <<- suppressWarnings(modifyList2(sim@params[[x]], params[[x]]))
      })
      sim@params <- tmp

      ## studyArea from studyAreaReporting (?studyAreaFromReporting): parameters are merged here, and
      ## no .inputObjects or early init has run yet, so every module sees the same studyArea
      objects <- .studyAreaInSimInit(sim, objects)
      sim@.xData[["._studyAreaMessage"]] <- attr(objects, "studyAreaMessage")
      attr(objects, "studyAreaMessage") <- NULL
      if (!"studyArea" %in% objNames && !is.null(objects[["studyArea"]])) {
        objNames <- names(objects)
        sim$.userSuppliedObjNames <- unique(c(sim$.userSuppliedObjNames, "studyArea"))
      }

      ## the user's sourceURLs replace the modules' own, before any .inputObjects runs
      sim <- .applyUserSourceURLs(sim, userSourceURLs)

      ## check user-supplied load order & init dependencies
      sim@.xData$._ranInitDuringSimInit <- character()
      missingInLoadOrder <- setdiff(sim@modules, loadOrder)

      if (!all(length(loadOrder),
               all(sim@modules %in% loadOrder),
               all(loadOrder %in% sim@modules))) {
        # This is the call to Init with allowInitDuringSimInit
        sim <- resolveDepsRunInitIfPoss(sim, modules, paths, params, objects, inputs, outputs, verbose = verbose)
        if (length(sim@completed))
          sim@.xData$._ranInitDuringSimInit <- setdiff(completed(sim)$moduleName, .coreModules())
        loadOrderPoss <- unlist(unname(sim@modules))
        if (length(missingInLoadOrder)) {
          if (any(match(loadOrder, loadOrderPoss) != seq_along(loadOrder))) {
            warning("loadOrder argument is used, but does not have all the modules in it; ",
                    "setting modules in loadOrder first, with remaining modules place after... ",
                    "this may be incorrect behaviour and should likely be changed")
            modsAfter <- setdiff(loadOrderPoss, loadOrder)
            loadOrderPoss <- c(loadOrder, modsAfter)
          }
        }
        loadOrder <- loadOrderPoss
      }

      mBase <- basename2(unlist(sim@modules))
      loadOrderBase <- basename2(loadOrder)
      names(loadOrder) <- names(unlist(sim@modules))[na.omit(match(mBase, loadOrderBase))]
      loadOrder[] <- loadOrderBase
      loadOrderNames <- names(loadOrder)

      ## This is a quick override so that .runInputObjects has access to these synonynms
      if (!is.null(objects$objectSynonyms)) {
        sim[[objSynName]] <- objects$objectSynonyms
        sim <- .checkObjectSynonyms(sim)
      }

      # Make local activeBindings to mod
      makeSimListActiveBindings(sim)
      # lapply(as.character(sim@modules), function(mod) {
      #   makeModActiveBinding(sim = sim, mod = mod)
      # })
      #
      # lapply(sim@modules, function(mod) {
      #   makeParActiveBinding(sim = sim, mod = mod)
      # })

      ## load user-defined modules
      # browser(expr = exists("._simInit_4"))
      if (!(all(unlist(lapply(debug, identical, FALSE))))) {
        # .pkgEnv[[".spadesDebugFirst"]] <- TRUE
        sim[["._spadesDebugWidth"]] <- spadesDebugWidthDefault
      }

      ## RecoverMode for .inputObjects -- mirror of the spades event recovery (see
      ##   simulation-spades.R). When options('spades.recoveryMode') > 0, the state of
      ##   each module's input objects is captured just before its .inputObjects runs,
      ##   so that an interrupted .inputObjects can be rewound by restartSimInit().
      recoverModeTypo()
      recoverMode <- getOption("spades.recoveryMode", FALSE)
      ## clear any stale file-backed recovery objects left in the saved sim, then set
      ##   up the pointer so an interrupted simInit is recoverable from savedSimEnv()$.sim
      clearFileBackedObjs(savedSimEnv()$.sim$.recoverableObjs, recoverMode)
      svdSimEnv <- savedSimEnv() # can't assign to a function
      svdSimEnv$.sim <- NULL
      svdSimEnv$.sim <- sim
      .pkgEnv$.cleanEndSimInit <- NULL

      ## recovery accumulator lives on sim@.xData (see .stepEvent) so a snapshot taken
      ##   just before an erroring .inputObjects survives the error
      sim@.xData[["._rmo"]] <- NULL
      thisSimInitCallRandomStr <- basename(tempfile(pattern = "rmo"))
      allInputObjNames <- NULL
      if (recoverMode > 0) {
        on.exit({
          toDel <- dir(dotRMOFilepath(thisSimInitCallRandomStr), full.names = TRUE)
          if (length(toDel) > 0)
            unlink(toDel)
        }, add = TRUE) # remove file-backed recovery files
        allInputObjNames <- inputObjectNames(sim)
        if (is.null(allInputObjNames)) recoverMode <- 0
      }

      ## store the context needed to resume an interrupted simInit via restartSimInit().
      ##   Removed below on a clean exit so it does not bloat the returned simList.
      sim@.xData[["._simInitContext"]] <- list(
        loadOrder = loadOrder, loadOrderNames = loadOrderNames,
        loadOrderBase = loadOrderBase, core = core,
        objects = objects, objNames = objNames,
        inputs = inputs, outputs = outputs,
        notOlderThan = notOlderThan, debug = debug,
        dotParams = dotParams, dotParamsReal = dotParamsReal,
        parentChildGraph = parentChildGraph, verbose = verbose
      )

      ## RecoverMode on.exit lives inside .runInputObjectsPhase() (beside the drain loop,
      ##   mirroring spades' inline loop) so it reads the *live* sim: a cached .inputObjects
      ##   returns a sim with a fresh @.xData (Copy in .prepareOutput), so this frame's `sim`
      ##   (and its ._rmo accumulator) would go stale -- causing the recorded "interrupted"
      ##   module to be the one before the failure. See .runInputObjectsPhase().

      ## Run the `.inputObjects` phase: schedule each module's `.inputObjects` as a real
      ##   event, drain it through the same single-event step as the spades loop
      ##   (.stepEvent), then schedule init events, fill dot-params, and finish. This is
      ##   the shared continuation that restartSimInit() also re-enters after rewinding,
      ##   so the normal and resumed paths cannot drift. (modulesLoaded already has the
      ##   core modules appended; the phase appends the user modules.)
      sim <- .runInputObjectsPhase(sim, recoverMode, allInputObjNames,
                                   thisSimInitCallRandomStr, modulesLoaded)
      #sim <- elapsedTimeInSimInit(._startClockTime, sim)
      #._startClockTime <- Sys.time()
    },
    message = .simInitMessageHandler,
    warning = .simInitWarningHandler
    )

    return(invisible(sim))
})

#' Calling handlers that prefix `simInit`-phase messages/warnings
#'
#' Extracted from `simInit()`'s `withCallingHandlers()` so the same prefixing
#' (`loggingMessage(..., prefix = prefixSimInit)`, plus cli-progress-tick
#' throttling) can be reused by [restartSimInit()] when it resumes the
#' `.inputObjects` phase outside the original `simInit()` call.
#' @param m,w A condition (message / warning).
#' @keywords internal
#' @rdname simInitConditionHandlers
.simInitMessageHandler <- function(m) {
  msg <- m$message
  # cli progress ticks (e.g. archive extraction) routed through message() by
  # start_app(output = "message"): dynamic TTY -> single in-place line; otherwise
  # throttle. See .handleProgressTick().
  if (.handleProgressTick(m, msg, prefix = prefixSimInit)) return()
  .endProgressTick()
  message(loggingMessage(msg, prefix = prefixSimInit))
  # This will "muffle" the original message
  tryCatch(invokeRestart("muffleMessage"), error = function(e) NULL)
}

#' @keywords internal
#' @rdname simInitConditionHandlers
.simInitWarningHandler <- function(w) {
  if (grepl("In .+:", w$message)) {
    warningSplitOnColon(w)
    invokeRestart("muffleWarning")
  }
}

## Only deal with objects as character
#' @rdname simInit
setMethod(
  "simInit",
  signature(
    times = "ANY",
    params = "ANY",
    modules = "ANY",
    objects = "character",
    paths = "ANY",
    inputs = "ANY",
    outputs = "ANY",
    loadOrder = "ANY"
  ),
  definition = function(times,
                        params,
                        modules,
                        objects,
                        paths,
                        inputs,
                        outputs,
                        loadOrder,
                        notOlderThan, ...) {
    namesMatchCall <- names(match.call())
    namesMatchCall <- setdiff(namesMatchCall, ...names())
    li <- Map(x = namesMatchCall[-1], function(x) eval(parse(text = x)))
    # li <- lapply(namesMatchCall[-1], function(x) eval(parse(text = x)))
    # names(li) <- namesMatchCall[-1]
    # find the simInit call that was responsible for this, get the objects
    #   in the environment of the parents of that call, and pass them to new
    #   environment.
    li$objects <- .findObjects(objects)
    names(li$objects) <- objects

    li <- .fillInSimInit(li, namesMatchCall)

    sim <- simInit(times = li$times, params = li$params,
                   modules = li$modules, objects = li$objects,
                   paths = li$paths, inputs = li$inputs,
                   outputs = li$outputs, loadOrder = li$loadOrder,
                   notOlderThan = li$notOlderThan, ...)

    # sim <- do.call("simInit", args = li, quote = TRUE)

    return(invisible(sim))
})

## Only deal with modules as character vector
#' @rdname simInit
setMethod(
  "simInit",
  signature(
    times = "ANY",
    params = "ANY",
    modules = "character",
    objects = "ANY",
    paths = "ANY",
    inputs = "ANY",
    outputs = "ANY",
    loadOrder = "ANY"
  ),
  definition = function(times,
                        params,
                        modules,
                        objects,
                        paths,
                        inputs,
                        outputs,
                        loadOrder,
                        notOlderThan, ...) {
    namesMatchCall <- names(match.call())
    namesMatchCall <- setdiff(namesMatchCall, ...names())
    li <- Map(x = namesMatchCall[-1], function(x) eval(parse(text = x)))
    # names(li) <- namesMatchCall[-1]
    li$modules <- as.list(modules)

    li <- .fillInSimInit(li, namesMatchCall)

    sim <- simInit(times = li$times, params = li$params,
                   modules = li$modules, objects = li$objects,
                   paths = li$paths, inputs = li$inputs,
                   outputs = li$outputs, loadOrder = li$loadOrder,
                   notOlderThan = li$notOlderThan, ...)

    return(invisible(sim))
  }
)

###### individual missing elements
#' @rdname simInit
setMethod(
  "simInit",
  signature(
    times = "ANY",
    params = "ANY",
    modules = "ANY",
    objects = "ANY",
    paths = "ANY",
    inputs = "ANY",
    outputs = "ANY",
    loadOrder = "ANY"
  ),
  definition = function(times,
                        params,
                        modules,
                        objects,
                        paths,
                        inputs,
                        outputs,
                        loadOrder,
                        notOlderThan, ...) {
    # browser(expr = exists("._simInit_1"))
    namesMatchCall <- names(match.call())
    namesMatchCall <- setdiff(namesMatchCall, ...names())

    li <- Map(x = namesMatchCall[-1], function(x) eval(parse(text = x)))
    li <- .fillInSimInit(li, namesMatchCall)

    expectedClasses <- c("list",
                         "list",
                         "list",
                         "list",
                         "list",
                         "data.frame",
                         "data.frame",
                         "character")
    listNames <- names(li)
    expectedOrder <- c("times",
                       "params",
                       "modules",
                       "objects",
                       "paths",
                       "inputs",
                       "outputs",
                       "loadOrder")
    ma <- match(expectedOrder, listNames)
    li <- li[ma]

    correctArgs <- (sapply(seq_along(li), function(x) {
      is(li[[x]], expectedClasses[x])
    }))
    if (!all(correctArgs)) {
      plural <- (sum(!correctArgs) > 1) + 1
      expectedDF <- apply(data.frame(arg = names(li), expectedClasses), 1, paste, collapse = " = ")
      stop("simInit is incorrectly specified. ", " The ", paste(names(li)[!correctArgs], collapse = ", "), " argument",
           c("", "s")[plural], " ", c("is", "are")[plural], " specified incorrectly.",
           c(" It is", " They are")[plural], " expected to be ",
           paste(expectedDF[!correctArgs], collapse = ", "))
    }

    expectedInnerClasses <- list(times = list(start = "numeric",
                                              end = "numeric",
                                              timeunit = "character"),
                         params = "list",
                         modules = "character",
                         objects = "ANY",
                         paths = "character",
                         inputs = "ANY",
                         outputs = "ANY",
                         loadOrder = "ANY")
    neic <- names(expectedInnerClasses)
    names(neic) <- neic
    namesInner <- lapply(neic, function(x) NULL)
    # browser(expr = exists("._simInit_2"))
    correctArgsInner <- unlist(lapply(seq_along(li), function(x) {
      # browser(expr = exists("._simInit_3"))
      if (isTRUE(is(li[[x]], "list")) &&
          isTRUE(all(expectedInnerClasses[[x]] != "ANY"))) {
        if (is(expectedInnerClasses[[x]], "list")) {
          items <- if (length(names(li[[x]])) > 0) {
            names(expectedInnerClasses[[x]])[match(names(li[[x]]),
                                        names(expectedInnerClasses[[x]]))]
          } else {
            seq_along(li[[x]])
          }
          NAItems <- is.na(items)
          if (any(NAItems)) { # delete unnamed list elements; they must be named
            if (length(li[[x]]) > length(names(expectedInnerClasses[[x]]))) {
              # too many items; this is an error
              items <- names(li[[x]])
            } else {
              # browser(expr = exists("innerClasses"))
              items[NAItems] <- names(expectedInnerClasses[[x]][NAItems])[
                !names(expectedInnerClasses[[x]])[NAItems] %in% na.omit(items)]
              names(li[[x]])[NAItems] <- items[NAItems]
            }

          }
          namesInner[[x]] <<- items

          all(sapply(items, function(y) {
            if (is.null(expectedInnerClasses[[x]][[y]])) {
              FALSE
            } else {
              is(li[[x]][[y]], expectedInnerClasses[[x]][[y]])
            }
          }))
        } else {
          if (length(li[[x]]) > 0)
            all(sapply(seq_along(li[[x]]), function(y) {
              is(li[[x]][[y]], expectedInnerClasses[[x]])
            }))
        }
      } else {
        TRUE
      }
    }))
    # browser(expr = exists("innerClasses"))
    # give names to inner elements if they were only done by order
    nulls <- sapply(namesInner, is.null)
    eic <- expectedInnerClasses[!nulls]
    namesInner <- namesInner[!nulls]
    if (length(namesInner) > 0) {
      li[names(namesInner)] <- Map(lis = li[names(namesInner)],
                                   nam = namesInner,
                                   expected = expectedInnerClasses[names(namesInner)],
                                   function(lis, nam, expected) {
                                     out <- setNames(lis, nam)
                                     out[names(expected)]
                                     })
    }

    if (!all(correctArgsInner)) {
      plural <- (sum(!correctArgsInner) > 1) + 1
      expectedList <- append(list(arg = names(li)), list(expectedInnerClasses))
      stop("simInit is incorrectly specified. ", " The ", paste(names(li)[!correctArgsInner], collapse = ", "), " argument",
           c("", "s")[plural], " ", c("is", "are")[plural], " specified incorrectly.",
           c(" It is", " They are")[plural], " expected to be a list of ",
           paste(expectedList[[2]][!correctArgsInner], collapse = ", "), " objects")
    }

    sim <- simInit(times = li$times, params = li$params,
                   modules = li$modules, objects = li$objects,
                   paths = li$paths, inputs = li$inputs,
                   outputs = li$outputs, loadOrder = li$loadOrder,
                   notOlderThan = li$notOlderThan, ...)

    # sim2 <- do.call("simInit", args = li, quote = TRUE)

    return(invisible(sim))
})


#' `simInit2` is a convenience wrapper for `do.call(simInit, listOfArgs)`,
#' i.e., a user can pass a list of all the arguments.
#'
#' @export
#' @rdname simInit
#' @param l A list of arguments to passed to `simInit`.
simInit2 <- function(l) {
  do.call(simInit, l)
}

#' `spades2` is a convenience wrapper for `do.call(spades, listOfArgs)`,
#' i.e., a user can pass a list of all the arguments.
#'
#' @export
#' @rdname spades
#' @param l A list of arguments to passed to `spades`.
spades2 <- function(l) {
  do.call(spades, l)
}

#' `simInitAndSpades2` is a convenience wrapper for `do.call(simInitAndSpades, listOfArgs)`,
#' i.e., a user can pass a list of all the arguments.
#'
#' @export
#' @rdname simInitAndSpades
#' @param l A list of arguments to passed to `simInitAndSpades`.
simInitAndSpades2 <- function(l) {
  doCallSafe(simInitAndSpades, l)
}



#' Memory safe alternative to `do.call`
#'
#' `doCallSafe` is an alternative implementation for `do.call` that does not
#' evaluate the `args` prior to running. This means that R does not become unresponsive
#' when there are large objects in the `args`. This should be used *always* instead
#' of `do.call`, whenever there are possibly large objects within the `args`. This is
#' a verbatim copy from package `Gmisc` at
#' \url{https://search.r-project.org/CRAN/refmans/Gmisc/html/fastDoCall.html}
#'
#' @returns Same as `do.call`, but without the memory inefficiency.
#'
#' @export
#' @rdname do.call
#' @inheritParams base::do.call
doCallSafe <- function (what, args, quote = FALSE, envir = parent.frame()) {
  # Copied directly from: https://search.r-project.org/CRAN/refmans/Gmisc/html/fastDoCall.html
  if (quote) {
    args <- lapply(args, enquote)
  }
  if (is.null(names(args)) || is.data.frame(args)) {
    argn <- args
    args <- list()
  }
  else {
    argn <- lapply(names(args)[names(args) != ""], as.name)
    names(argn) <- names(args)[names(args) != ""]
    argn <- c(argn, args[names(args) == ""])
    args <- args[names(args) != ""]
  }
  if ("character" %in% class(what)) {
    if (is.character(what)) {
      fn <- strsplit(what, "[:]{2,3}")[[1]]
      what <- if (length(fn) == 1) {
        get(fn[[1]], envir = envir, mode = "function")
      }
      else {
        get(fn[[2]], envir = asNamespace(fn[[1]]), mode = "function")
      }
    }
    call <- as.call(c(list(what), argn))
  }
  else if ("function" %in% class(what)) {
    f_name <- deparse(substitute(what))
    call <- as.call(c(list(as.name(f_name)), argn))
    args[[f_name]] <- what
  }
  else if ("name" %in% class(what)) {
    call <- as.call(c(list(what, argn)))
  }
  eval(call, envir = args, enclos = envir)
}
#' Call `simInit` and `spades` together
#'
#' These functions are convenience wrappers that may allow for more efficient caching.
#' Passes all arguments to `simInit()`, then passes the created `simList` to `spades()`.
#'
#' @param ... Arguments passed to `simInit()` and `spades()`
#'
#' @return Same as [spades()] (a `simList`) or
#'
#'
#' @seealso [simInit()], [spades()]
#'
#' @export
#' @inheritParams simInit
#' @inheritParams spades
#'
#' @rdname simInitAndSpades
simInitAndSpades <- function(times, params, modules, objects, paths, inputs, outputs, loadOrder,
                             notOlderThan, debug = getOption("spades.debug"), progress, cache, .plots,
                             .saveInitialTime, events, ...) {
  ## spades() no longer takes .plotInitialTime, and this function forwards to it
  ## by matching spades()'s formals, so catch it here rather than dropping it
  .warnPlotInitialTimeArg(...names())

  ## `cache` (or `.useCache` in `...`) caches the whole call, simInit() included
  cacheMode <- .wholeRunCacheMode(if (!missing(cache)) cache,
                                  if (".useCache" %in% ...names()) ...elt(match(".useCache", ...names())))
  if (!isFALSE(cacheMode)) {
    args <- as.list(match.call())[-1]
    args[c("cache", ".useCache")] <- NULL
    args <- lapply(args, eval, envir = parent.frame())
    untrackedNames <- intersect(names(args), c("debug", "progress", "notOlderThan"))
    return(.cacheWholeRun("simInitAndSpades", args[setdiff(names(args), untrackedNames)],
                          cacheMode, untracked = args[untrackedNames]))
  }

  # because Cache (and possibly others, we have to strip any other call wrapping simInitAndSpades)
  lsAllNames <- ls(all.names = TRUE)
  # lsAllNames <- lsAllNames[lsAllNames != "..."]
  formsSimInit <- setdiff(formalArgs(simInit), "...")
  formsSpades <- setdiff(formalArgs(spades), "...")
  formsOnlySpades <- setdiff(formsSpades, formsSimInit)

  # lsAllNames <- ls()
  passedArgs <- as.list(match.call(simInit))[-1]
  passedArgsNames <- setdiff(names(passedArgs), formsOnlySpades)
  namesMatchCall <- names(match.call())
  defaultArgs <- .fillInSimInit(list(), namesMatchCall)

  if (!identical(debug, getOption("spades.debug"))) {
    opts <- options("spades.debug" = debug)
    on.exit(options(opts), add = TRUE)
  }

  simInitCall <- as.call(x = append(list(simInit), append(passedArgs[passedArgsNames], defaultArgs)))
  sim <- eval(simInitCall, envir = parent.frame())

  # objsAll <- mget(lsAllNames, envir = environment())
  # objsSimInit <- objsAll[formalArgs(simInit)]

  # objsSimInit <- .fillInSimInit(objsSimInit, namesMatchCall)

  # namesMatchCall <- names(match.call())

  # sim <- simInit(times = objsSimInit$times, params = objsSimInit$params,
  #                modules = objsSimInit$modules, objects = objsSimInit$objects,
  #                paths = objsSimInit$paths, inputs = objsSimInit$inputs,
  #                outputs = objsSimInit$outputs, loadOrder = objsSimInit$loadOrder,
  #                notOlderThan = objsSimInit$notOlderThan, ...)
  ## simInit() has just loaded the packages: spades() need not load them again. A mark on this simList,
  ## not options(spades.loadReqdPkgs = FALSE), which stayed set while the events ran, so a simInit()
  ## inside an event (a nested simulation) did not load its own modules' packages.
  attr(sim, ".reqdPkgsLoaded") <- TRUE
  #sim <- do.call(simInit, objsSimInit) # serializes the objects

  passedArgsToSpades <- as.list(match.call(spades))[-1]
  spadesFormals <- formalArgs(spades)[formalArgs(spades) %in% names(passedArgsToSpades)]
  ## quote is so that entire simList is not serialized in do.call
  objsSpades <- append(alist(sim = sim), passedArgs[spadesFormals])
  sim <- do.call(spades, objsSpades)
}

#' Identify child modules from a recursive list
#'
#' There can be parents, grandparents, etc
#'
#' @param sim a `simList` object
#'
#' @param modules List of module names
#'
#' @return list of `modules` will flat named list of all module names (children, parents etc.) and
#'         `childModules` a non-flat named list of only the `childModule` names.
#'
#' @importFrom reproducible basename2
#' @keywords internal
#' @rdname identifyChildModules
.identifyChildModules <- function(sim, modules, verbose = getOption("reproducible.verbose")) {
  modulesToSearch <- modules
  if (verbose > 0)
    if (any(duplicated(modules))) {
      message("Duplicate module, ", modules[duplicated(modules)], ", specified. Skipping loading it twice.")
    }
  if (length(modules) > 0) {
    modulesToSearch3 <- lapply(.parseModulePartial(sim, modulesToSearch,
                                                   defineModuleElement = "childModules",
                                                   envir = sim@.xData[[".parsedFiles"]]),
                               as.list)
    if (length(modulesToSearch3) > 0) {
      isParent <- unlist(lapply(modulesToSearch3, function(x) length(x) > 0))

      modulesToSearch3[isParent] <- Map(
        x = modulesToSearch3[isParent],
        nam = dirname(names(modulesToSearch3[isParent])),
        function(x, nam) {
          mods <- lapply(x, function(y) file.path(nam, .childModuleName(y)))
          names(mods) <- unlist(lapply(mods, basename2))
          .identifyChildModules(sim = sim, modules = mods, verbose = verbose)
        }
      )
      modulesToSearch2 <- as.list(names(modulesToSearch3[!isParent]))
      names(modulesToSearch2) <- names(modulesToSearch3[!isParent])
      modulesToSearch3[!isParent] <- modulesToSearch2
      modulesToSearch <- modulesToSearch3
    }
  }
  return(modulesToSearch)
}

#' Identify module names up to a given recursive level
#'
#' With children, parents, grandparents, etc.; there can be several "layers" of recursion.
#' Some functions need to evaluate the outer level for a value, if found, they don't need
#' to proceed further. If not found, increment one more level of recursion, etc.
#'
#' @param recursive Numeric. The depth of recursion, where 0 is only top level, 1 is 1 level in etc.
#' @param modList (Nested) Named list of module names
#' @return Character vector of modules names
#'
#' @keywords internal
#' @rdname findModuleName
.findModuleName <- function(modList, recursive = 0) {
  isParent <- unlist(lapply(modList, function(x) length(x) > 1))
  parentNames <- lapply(modList, function(x) x)
  parentNames <- if (any(unlist(isParent))) {
    if (recursive) {
      parentNamesInside <- lapply(modList[isParent], .findModuleName, recursive = recursive - 1)
      c(names(isParent[isParent]), unlist(parentNamesInside))
    } else {
      names(isParent)
    }
  } else {
    names(isParent)
  }

  return(parentNames)
}

#' Fill in unspecified `dotParams` for a module
#'
#' Ensures the per-module parameter sublist exists and that the numeric "dot" parameters
#' (e.g., `.saveInterval`) default to `NA_real_` when unset. Shared by `simInit()`'s
#' module loop and [restartSimInit()]'s resume loop.
#'
#' @param sim A `simList`.
#' @param m Character. The (base) module name.
#' @param dotParamsReal A list of the numeric dot-parameter names to fill.
#' @return The updated `simList`.
#' @keywords internal
.fillDotParams <- function(sim, m, dotParamsReal) {
  # ensure the module sublist exists by creating a tmp value in it
  if (is.null(sim@params[[m]])) {
    sim@params[[m]] <- list(.tmp = NA_real_)
  }
  ## add the necessary values to the sublist
  for (x in dotParamsReal) {
    if (is.null(sim@params[[m]][[x]])) {
      sim@params[[m]][[x]] <- NA_real_
    } else if (isTRUE(all(is.na(sim@params[[m]][[x]])))) {
      if (length(sim@params[[m]][[x]]) > 1)
        sim@params[[m]][[x]] <- NA_real_
    }
  }
  ## remove the tmp value from the module sublist
  sim@params[[m]]$.tmp <- NULL
  sim
}

#' Run (or resume) a `simList`'s `.inputObjects` phase
#'
#' The continuation shared by [simInit()] and [restartSimInit()]: schedule each module's
#' `.inputObjects` as a real event, drain that phase through the same single-event step as
#' the `spades` loop ([.stepEvent()]), then schedule init events, fill dot-params, and
#' finish initialization ([.finishSimInit()]). Having one implementation means the normal
#' and resumed paths cannot drift.
#'
#' It is re-entrant: modules whose `.inputObjects` already completed (recorded in
#' `completed(sim)`) are not re-scheduled, and init events that already exist are not
#' duplicated. So `restartSimInit()` simply rewinds, removes the completed-marker of the
#' module(s) to re-run, and calls this -- mirroring how `restartSpades()` hands back to
#' `spades()`.
#'
#' The drain loop is kept inline here (rather than in a further nested helper) so that the
#' queue updates from each processed event are retained in this frame. On an error mid-
#' drain, recovery state lives in shared environments -- the objects and
#' `sim@.xData[["._rmo"]]` in `sim@.xData`, and `sim@completed` -- so it is preserved for
#' [restartSimInit()] even though this function's local `sim` is discarded.
#'
#' @param sim A `simList` whose `sim@.xData[["._simInitContext"]]` has been populated.
#' @param recoverMode,allInputObjNames,thisSpadesCallRandomStr Recovery parameters passed
#'   through to [.stepEvent()]. `simInit` passes its values; `restartSimInit` passes
#'   `recoverMode = 0` (a resume does not re-arm recovery).
#' @param modulesLoaded The loaded-modules list with the core modules already appended;
#'   the user modules are appended here.
#' @return A finished `simList`.
#' @keywords internal
.runInputObjectsPhase <- function(sim, recoverMode, allInputObjNames,
                                  thisSpadesCallRandomStr, modulesLoaded) {
  ## RecoverMode on.exit -- registered here (beside the drain loop) rather than in simInit()
  ##   so it reads this frame's *live* `sim`. A cached `.inputObjects` returns a sim with a
  ##   fresh @.xData (Copy in .prepareOutput), so the drain advances onto a new environment;
  ##   simInit()'s own frame `sim` (and its ._rmo accumulator) would be stale, making the
  ##   recorded "interrupted" module the one *before* the failure. spades() does not hit this
  ##   because its event loop is inline in its own frame. Gated to recoverMode > 0 (the
  ##   simInit context); on the restartSimInit resume path recoverMode == 0, so a resume
  ##   never re-saves and clobbers the stashed recovery context.
  if (recoverMode > 0 && isTRUE(getOption("spades.saveSimOnExit", FALSE))) {
    on.exit(sim <- saveSimOnExitSimInit(recoverMode, sim, sim@.xData[["._rmo"]]), add = TRUE)
  }

  ctx <- sim@.xData[["._simInitContext"]]
  loadOrder <- ctx$loadOrder
  ## modules whose init did not already run during simInit (via allowInitDuringSimInit)
  needIO <- !(loadOrder %in% sim@.xData$._ranInitDuringSimInit)
  cc <- completed(sim)
  completedIO <- if (NROW(cc))
    cc[cc[["eventType"]] == ".inputObjects", ][["moduleName"]] else character()

  ## Pass A -- schedule each module's `.inputObjects` as a real event (or, for coverage
  ##   measurement, run it inline) for modules that need one and have not already completed
  ##   it. Priorities are below the core init events (.first() - 1) and ordered by
  ##   loadOrder, so the whole `.inputObjects` phase drains before any init. Caching of
  ##   `.inputObjects` is unaffected: doEvent dispatches `.inputObjects` to
  ##   .runModuleInputObjects (which digests the input-relevant objects), not the generic
  ##   event cache.
  ## a resumed simList (restartSimInit) may carry a not-yet-popped `.inputObjects` event for
  ##   the module that was interrupted; don't schedule a second one (mirrors Pass B's
  ##   `alreadyScheduledInit` guard). Harmless on the normal path, where the queue is empty.
  alreadyScheduledIO <- vapply(sim@events, function(e)
    if (identical(e[["eventType"]], ".inputObjects")) e[["moduleName"]] else NA_character_,
    character(1))
  if (isTRUE(getOption("spades.dotInputObjects", TRUE))) {
    for (idx in seq_along(loadOrder)) {
      m <- loadOrder[idx]
      if (!needIO[idx] || m %in% completedIO || m %in% alreadyScheduledIO) next
      if (is.character(getOption("spades.covr", FALSE))) {
        mod <- getOption("spades.covr")
        tf <- tempfile()
        ntot <- if (is.null(ctx$notOlderThan)) "NULL" else ctx$notOlderThan
        cat(file = tf, paste0("simOut <- .runModuleInputObjects(sim, '", m,
                              "', notOlderThan = ", ntot, ")"))
        if (length(ctx$objects))
          list2env(ctx$objects, envir(sim))
        sim[[dotMods]][[mod]]$sim <- sim
        aa <- covr::environment_coverage(sim[[dotMods]][[mod]], test_files = tf)
        sim <- sim[[dotMods]][[mod]]$sim
        rm(list = "sim", envir = sim[[dotMods]][[mod]])
        if (is.null(.pkgEnv$._covr)) .pkgEnv$._covr <- list()
        .pkgEnv$._covr <- append(.pkgEnv$._covr, list(aa))
      } else {
        sim <- scheduleEvent(sim, sim@simtimes[["start"]], m, ".inputObjects",
                             .first() - 1 - (length(loadOrder) - idx + 1))
      }
    }
  }

  ## Drain the `.inputObjects` phase with the same single-event step as the spades loop.
  ##   doEvent()'s completed-event bookkeeping is gated by this .pkgEnv flag (normally set
  ##   by spades()); force it on so `.inputObjects` are recorded in completed()
  ##   (restartSimInit() relies on this), then restore it.
  oldKeepCompleted <- .pkgEnv[["spades.keepCompleted"]]
  .pkgEnv[["spades.keepCompleted"]] <- TRUE
  while (length(sim@events) && identical(sim@events[[1]][["eventType"]], ".inputObjects")) {
    sim <- .stepEvent(sim, recoverMode, allInputObjNames,
                      thisSpadesCallRandomStr = thisSpadesCallRandomStr,
                      debug = ctx$debug, notOlderThan = ctx$notOlderThan)
  }
  .pkgEnv[["spades.keepCompleted"]] <- oldKeepCompleted

  ## the `.inputObjects` phase completed without interruption (so the simInit on.exit
  ##   does not treat a later, unrelated error as a recoverable `.inputObjects` interrupt)
  .pkgEnv$.cleanEndSimInit <- TRUE

  ## Pass B -- schedule each module's init event + per-module bookkeeping. simInit
  ##   schedules init only after the whole phase, so on a resume there are no user init
  ##   events yet; (re)schedule for every module that needs one, skipping any already queued.
  alreadyScheduledInit <- vapply(sim@events, function(e)
    if (identical(e[["eventType"]], "init")) e[["moduleName"]] else NA_character_, character(1))
  for (idx in seq_along(loadOrder)) {
    m <- loadOrder[idx]
    if (needIO[idx] && !(m %in% alreadyScheduledInit))
      sim <- scheduleEvent(sim, sim@simtimes[["start"]], m, "init", .first())
    mNamed <- m
    names(mNamed) <- ctx$loadOrderNames[idx]
    modulesLoaded <- append(modulesLoaded, mNamed)
    sim <- .fillDotParams(sim, m, ctx$dotParamsReal)
  }

  ## Finish initialization (store loaded modules, apply user objects/inputs/outputs,
  ##   check params), then drop the resume context + recovery accumulator.
  sim <- .finishSimInit(sim, ctx, modulesLoaded)
  sim@.xData[["._simInitContext"]] <- NULL
  sim@.xData[["._rmo"]] <- NULL
  sim
}

#' Finish initialization of a `simList` after the `.inputObjects` phase
#'
#' The final part of [.runInputObjectsPhase()]: store the loaded modules, apply the
#' user-supplied `objects`, `inputs`, and `outputs`, and check parameters. Split out for
#' readability; it is reached on both the normal (`simInit`) and resumed
#' (`restartSimInit`) paths, since both go through [.runInputObjectsPhase()].
#'
#' @param sim A `simList`.
#' @param ctx The context list stored at `sim@.xData[["._simInitContext"]]` during
#'   `simInit` (supplies `core`, `loadOrderBase`, `objects`, `objNames`, `inputs`,
#'   `outputs`, `verbose`, `dotParams`, and `parentChildGraph`).
#' @param modulesLoaded The named list of loaded modules (core + user), as assembled by
#'   [.runInputObjectsPhase()].
#' @return A finished `simList`.
#' @keywords internal
.finishSimInit <- function(sim, ctx, modulesLoaded) {
  ## check that modules all loaded correctly and store result
  if (all(append(ctx$core, ctx$loadOrderBase) %in% basename2(unlist(modulesLoaded)))) {
    modules(sim) <- modulesLoaded
  } else {
    stop("There was a problem loading some modules.")
  }
  attr(sim@modules, "modulesGraph") <- ctx$parentChildGraph

  objects <- ctx$objects
  objNames <- ctx$objNames
  inputs <- ctx$inputs
  outputs <- ctx$outputs
  verbose <- ctx$verbose

  ## END OF MODULE PARSING AND LOADING
  if (length(objects)) {
    if (is.list(objects)) {
      if (length(objNames) == length(objects)) {
        if (isTRUE(getOption("spades.allowInitDuringSimInit") &&
                   getOption("spades.dotInputObjects", TRUE))) {
          # Load *all* user-supplied objects, dropping only those an init that ran
          # during simInit has already produced (so user inputs don't clobber init
          # outputs -- handled by objectsToUseUpdatesFromPrevInits). Previously this
          # also restricted to objects declared as a module `inputObject`, silently
          # dropping arbitrary objects passed via `simInit(objects = ...)` (and all
          # objects when no module declares them, e.g. no modules at all).
          objectsToUse <- objectsToUseUpdatesFromPrevInits(sim, objects)
        } else {
          objectsToUse <- objects
        }
        if (length(objectsToUse) && verbose) {
          messageNewObjects(
            objectsToUse[order(names(objectsToUse))], verbose = verbose,
            prefix = "User-supplied objects passed into sim for spades call:")
        }
        if (NROW(objectsToUse))
          objs(sim) <- objectsToUse
      } else {
        stop(
          paste(
            "objects must be a character vector of object names",
            "to retrieve from the .GlobalEnv, or a named list of",
            "objects"
          )
        )
      }
    } else {
      newInputs <- data.frame(
        objectName = objNames,
        loadTime = as.numeric(time(sim)), # the simulation's unit, as inputs(sim) gives the other rows
        stringsAsFactors = FALSE
      ) |>
        .fillInputRows(startTime = start(sim))
      inputs(sim) <- newInputs
    }
  }

  ## load files in the filelist
  if (NROW(inputs) | NROW(inputs(sim))) {
    inputs(sim) <- rbind(inputs(sim), inputs)
    if (NROW(events(sim)[moduleName == "load" &
                         eventType == "inputs" &
                         eventTime == start(sim)]) > 0) {
      sim <- doEvent.load(sim, sim@simtimes[["current"]], "inputs")
      events(sim) <- events(sim)[!(eventTime == time(sim) &
                                     moduleName == "load" &
                                     eventType == "inputs"), ]
    }
    if (any(events(sim)[["eventTime"]] < start(sim))) {
      warning(
        paste0(
          "One or more objects in the inputs filelist was ",
          "scheduled to load before start(sim). ",
          "It is being be removed and not loaded. To ensure loading, loadTime ",
          "must be start(sim) or later. See examples using ",
          "loadTime in ?simInit"
        )
      )
      events(sim) <- events(sim)[eventTime >= start(sim)]
    }
  }

  if (length(outputs)) {
    outputs(sim) <- outputs
  }

  ## check the parameters supplied by the user
  checkParams(sim, ctx$dotParams, unlist(sim@paths[["modulePath"]]))

  ## the user supplied studyArea only: say what buffer the modules need it to have (.studyAreaInSimInit())
  if (!is.null(sim@.xData[["._studyAreaMessage"]])) {
    message(sim@.xData[["._studyAreaMessage"]])
    rm("._studyAreaMessage", envir = sim@.xData)
  }
  return(sim)
}

## Guard against a module event (or its cached return) replacing `sim` with a
## non-`simList`. The most common offender is an event/.inputObjects that returns
## NULL (forgot `return(sim)` / `invisible(sim)`): once that NULL is cached by
## reproducible::Cache(), a subsequent cache hit returns the literal character
## string `"NULL"`, which then propagates as `sim`. Without this guard, the
## failure surfaces as an opaque secondary error in the function's on.exit
## (e.g. "more elements supplied than there are to replace") that masks the real
## culprit module.
.checkEventReturn <- function(sim, moduleName, eventType, fromCache) {
  if (inherits(sim, "simList")) return(invisible())
  what <- paste0("`", eventType, "` for module `", moduleName, "`")
  hint <- if (isTRUE(fromCache)) {
    paste0("This typically means a previous run of ", what,
           " returned NULL (e.g. missing `return(sim)`), which ",
           "reproducible::Cache() stores and replays as the string \"NULL\". ",
           "Fix ", what, " to return `sim`, then clear the cached entry.")
  } else {
    paste0("Fix ", what, " to return `sim` ",
           "(e.g. add `return(sim)` or `invisible(sim)` at the end).")
  }
  stop(what, " did not return a simList (got an object of class \"",
       paste(class(sim), collapse = "/"), "\"). ", hint, call. = FALSE)
}

#' Run module's `.inputObjects`
#'
#' Run `.inputObjects()` from each module file from each module, one at a time,
#' and remove it from the `simList` so next module won't rerun it.
#'
#' @keywords internal
#' @importFrom cli col_green
#' @importFrom reproducible basename2
#' @rdname runModuleInputsObjects
.runModuleInputObjects <- function(sim, m, objects, notOlderThan, debug = getOption("spades.debug")) {
  # If user supplies the needed objects, then test whether all are supplied.
  # If they are all supplied, then skip the .inputObjects code
  cacheIt <- FALSE

  set_console_width(update = TRUE) # sets options(width = XXX) to correct width

  mnames <- vapply(seq_along(sim@depends@dependencies), function(k) {
    sim@depends@dependencies[[k]]@name
  }, character(1))
  mBase <- basename2(m)
  i <- which(mnames == mBase)

  ## temporarily assign current module
  sim@current <- newEventList <- list(
    eventTime = start(sim),
    moduleName = mBase,
    eventType = ".inputObjects",
    eventPriority = .normal()
  )
  .updateUrlLogExtra(sim)

  # loggingMessage helpers
  simNestingRevert <- sim[[._txtSimNesting]]
  on.exit(sim[[._txtSimNesting]] <- simNestingRevert, add = TRUE)
  sim[[._txtSimNesting]] <- simNestingOverride(sim, sim@current$moduleName)
  assign(._txtSimNesting, sim[[._txtSimNesting]])
  # ._simNesting <- sim[[._txtSimNesting]]

  debug <- getDebug() # from options first, then override if in a simInitAndSpades
  if  (is.call(debug))
    debug <- eval(debug)
  verbose = debugToVerbose(debug)

  inputObjectsThisModule <- sim@depends@dependencies[[i]]@inputObjects[["objectName"]]
  allObjsProvided <- inputObjectsThisModule %in% sim$.userSuppliedObjNames
  ## `all(logical(0))` is TRUE, so a module declaring no `expectsInput` used to
  ##   land in the "user supplied everything needed" skip vacuously and its
  ##   `.inputObjects` was never called at all. Declaring nothing is not the same
  ##   as having everything supplied. A module with no `.inputObjects` to run
  ##   pays only the `.getModuleInputObjects()` lookup just below.
  if (!length(inputObjectsThisModule) || !all(allObjsProvided)) {
    if (!is.null(.getModuleInputObjects(sim, m))) {
      if (!missing(objects)) {

        # If the init events have gone already, then the "objects" shouldn't override
        #   the outputs of those modules
        ## only those in `objects`: a supplied name may have come through `inputs` instead
        objectsToUse <- objects[intersect(inputObjectsThisModule[allObjsProvided], names(objects))]
        if (isTRUE(getOption("spades.allowInitDuringSimInit") &&
                   getOption("spades.dotInputObjects", TRUE))) {
          objectsToUse <- objectsToUseUpdatesFromPrevInits(sim, objectsToUse)
        }
        if (length(objectsToUse) && verbose) {
          messageNewObjects(
            objectsToUse[order(names(objectsToUse))], verbose = verbose,
            prefix = "User-supplied objects passed into sim for .inputObjects:")
        }
        list2env(objectsToUse, envir = sim@.xData)
      }
      cacheIt <- .eventIsCached(sim@params[[mBase]], ".inputObjects", mBase,
                                verbose = debugToVerbose(debug))$cache
      if (!.spadesUseCache()$events) cacheIt <- FALSE # options(spades.useCache = "off")

      cur <- sim@current
      curModNam <- cur$moduleName
      if (!(all(unlist(lapply(debug, identical, FALSE))))) {
        .pkgEnv[[".spadesDebugFirst"]] <- TRUE
        # sim[["._spadesDebugWidth"]] <- c(9, 10, 9, 13)
      }
      ## #322: a list/character `debug` (e.g. a file/console logging spec) must NOT reach
      ## `ifelse(debug < 1, debug + 1, debug)` -- `debug < 1` errors "'list' object cannot be
      ## coerced to type 'double'" for a list, and `ifelse` eagerly evaluates `debug + 1` (a
      ## non-numeric-operator error) for character. But a *logical* `debug` MUST keep the historical
      ## numeric bump `FALSE -> 1` (via `ifelse`), which is what enables the `.inputObjects` /
      ## module-code-check messages this runner emits at the default `debug = FALSE` -- dropping it
      ## (as a bare `!is.numeric` guard would) silently suppresses them. So bump numeric AND logical,
      ## pass everything else through. (Regression-tested: test-timeunits.R, test-userSuppliedObjs.R.)
      debugMessage(
        if (is.numeric(debug) || is.logical(debug)) ifelse(debug < 1, debug + 1, debug) else debug,
        sim, cur, sim@.xData[[dotMods]][[curModNam]], curModNam
      )

      if (verbose) {
        objsIsNullBefore <- objsAreNull(sim)
      }

      if (isTRUE(cacheIt)) {
        moduleSpecificInputObjects <- sim@depends@dependencies[[i]]@inputObjects[["objectName"]]
        moduleSpecificInputObjects <- na.omit(moduleSpecificInputObjects)
        moduleSpecificInputObjects <- c(moduleSpecificInputObjects, m)
        moduleSpecificInputObjects <- c(moduleSpecificInputObjects, paste0(dotMods, "$", m), paste0(dotObjs, "$", m))
        ## `.inputObjects` may set an object it declares only via `createsOutput`, not
        ##   `expectsInput` (e.g. a value no other module needs as an input). A cache HIT must
        ##   restore that object too, or it silently vanishes from the simList on reload -- a
        ##   cache MISS never showed this, since that returns the live, freshly computed sim
        ##   rather than round-tripping through `.wrap()`/`.unwrap()`. Kept separate from
        ##   `moduleSpecificInputObjects`, which also drives the cache KEY below
        ##   (`objectsToEvaluateForCaching`): an object that does not exist yet before
        ##   `.inputObjects` runs must never be digested into that key.
        ##   Of the `createsOutput`s, only those `.inputObjects` may write (createsOutput(events = )).
        moduleSpecificOutputObjects <- union(
          moduleSpecificInputObjects,
          na.omit(.outputsOfEvent(sim@depends@dependencies[[i]], ".inputObjects")))

        # ensure backwards compatibility with non-namespaced modules
        if (.isNamespaced(sim, mBase)) {
          ## Digest not just `.inputObjects` but the transitive closure of
          ##   module-local functions it calls (helpers in the main file or in R/
          ##   sub-files). Digesting `.inputObjects` alone leaves the cacheId blind
          ##   to helper edits, so a (correct) fix is masked by a stale cache entry
          ##   -- most visibly on restartSimInit(), whose rewind recreates the exact
          ##   state the stale entry was keyed under. See `.fnsReachableFrom()`.
          reachable <- .fnsReachableFrom(".inputObjects", sim@.xData[[dotMods]][[mBase]])
          objectsToEvaluateForCaching <- paste(mBase, reachable, sep = ":")
        } else {
          objectsToEvaluateForCaching <- c(grep(ls(sim@.xData, all.names = TRUE),
                                                pattern = mBase, value = TRUE),
                                           na.omit(moduleSpecificInputObjects))
        }

        .inputObjects <- .getModuleInputObjects(sim, mBase)
        if (!is.null(.inputObjects)) {
          args <- as.list(formals(.inputObjects))
          env <- environment()
          if (!isTRUE(names(args) %in% "sim"))
            stop("The .inputObjects can only have a single argument, specifically 'sim'. ",
                 "Currently, ", mBase, " has others")
          args <- lapply(args[unlist(lapply(args, function(x) all(nzchar(x))))], eval, envir = env)
          args[["sim"]] <- sim

          ## This next line will make the Caching sensitive to userSuppliedObjs
          ##  (which are already in the simList) or objects supplied by another module
          inSimList <- suppliedElsewhere(moduleSpecificInputObjects, sim, where = c("sim", "i", "c"))
          if (any(inSimList)) {
            objectsToEvaluateForCaching <- c(objectsToEvaluateForCaching,
                                             # objSynName,
                                             moduleSpecificInputObjects[inSimList])
          }
          moduleSpecificInputObjects <- c(moduleSpecificInputObjects, objSynName)


          showSimilar <- if (is.null(sim@params[[mBase]][[".showSimilar"]]) ||
                             isTRUE(is.na(sim@params[[mBase]][[".showSimilar"]]))) {
            isTRUE(getOption("reproducible.showSimilar", FALSE))
          } else {
            isTRUE(sim@params[[mBase]][[".showSimilar"]])
          }

          if (any(".inputObjects" %in% debug))
            debugonce(.inputObjects)

          modParams <- sim@params[[mBase]]
          paramsDontCacheOnActual <- names(sim@params[[mBase]]) %in%
            .paramsNotCachedOn(sim, mBase, ".inputObjects")
          paramsWoKnowns <- modParams[!paramsDontCacheOnActual]

          runFnCallAsExpr <- TRUE
          if (runFnCallAsExpr) {
            if (any(mBase %in% getOption("spades.debugModule"))) {
              browser()
            }

            # Remove outputObjects from @depends, as it should not affect the .inputObjects
            # dependsSlots <- metadataToDigest
            dependsSlots <- outputsRmDontNeedForCache(metadataToDigest, "outputObjects")
            # dependsSlots <- setdiff(dependsSlots, "outputObjects")

            ## options(spades.cacheKeyReachable = TRUE): only what `.inputObjects` reaches
            if (.isNamespaced(sim, mBase)) {
              keyParts <- .narrowKeyParts(sim, sim@.xData[[dotMods]][[mBase]], mBase, ".inputObjects",
                                          fns = reachable, modParamsFull = modParams,
                                          dependsSlots = dependsSlots,
                                          verbose = isTRUE(showSimilar) || .verboseKeyScope())
              if (!identical(keyParts$fns, reachable))
                objectsToEvaluateForCaching <- c(paste(mBase, keyParts$fns, sep = ":"),
                                                 setdiff(objectsToEvaluateForCaching,
                                                         paste(mBase, reachable, sep = ":")))
              paramsDontCacheOnActual <- !keyParts$paramsInKey
              paramsWoKnowns <- modParams[!paramsDontCacheOnActual]
              dependsSlots <- keyParts$dependsSlots
            }

            classOptions <- classOptionsForCache(events = FALSE, paramsWoKnowns, dependsSlots, mBase)
            # classOptions <- list(events = FALSE,
            #                      current = FALSE,
            #                      completed = FALSE,
            #                      simtimes = FALSE,
            #                      params = paramsWoKnowns,
            #                      depends = dependsSlots,
            #                      # .globals = globsWoKnowns,
            #                     modules = mBase)
            extraCacheArgs <- .extraCacheArgsFor(sim@params[[mBase]], ".inputObjects")
            # Evaluate any quoted entries (e.g. `quote(P(sim)$.useCloud)`) here, while
            # `sim@current$moduleName` is `mBase` (set above), so module-context accessors
            # like P(sim) resolve to this module. Otherwise they would reach Cache() as
            # unevaluated language objects and be forced later in the wrong context. This
            # mirrors the event path in `.runEvent()` (see simulation-spades.R).
            isCalls <- sapply(extraCacheArgs, function(x) is.call(x))
            if (isTRUE(any(isCalls)))
              extraCacheArgs[isCalls] <- lapply(extraCacheArgs[isCalls], eval, envir = environment())

            defaultCacheArgs <- list(
              FUN = quote(.inputObjects(sim)),
              .objects = quote(objectsToEvaluateForCaching),
              notOlderThan = quote(notOlderThan),
              outputObjects = quote(moduleSpecificOutputObjects),
              quick = quote(getOption("reproducible.quick", FALSE)),
              cachePath = quote(sim@paths$cachePath),
              classOptions = quote(classOptions),
              showSimilar = quote(showSimilar),
              .functionName = quote(paste0(".inputObjects_", mBase)),
              userTags = quote(c(paste0("module:", mBase),
                                 "eventType:.inputObjects")),
              verbose = quote(verbose)
            )
            ## "eventsOnly"/"off"/numeric pass useCache explicitly; "all" leaves it to reproducible.useCache
            useCacheSpades <- .spadesUseCache()$useCache
            if (!is.null(useCacheSpades)) defaultCacheArgs$useCache <- useCacheSpades
            fnCallAsExpr <- as.expression(as.call(c(list(quote(Cache)),
                                                    modifyList(defaultCacheArgs, extraCacheArgs))))

            cacheChaining <- getOption("spades.cacheChaining", FALSE)
            ## Recording is unconditional -- see cacheChainingSetup()'s `use` argument.
            {
              fnEnv <- sim@.xData[[dotMods]][[mBase]]
              prevCache <- attr(sim, "tags")
              # # take only functions; no objects; select because the functions have ":"
              nonObjects <- nonObjectsForCacheChaining(objectsToEvaluateForCaching, fnEnv, classOptions,
                                                       sim@depends@dependencies[[mBase]],
                                                       extraCacheArgs = extraCacheArgs)

              # fns2 <- extractFns(objectsToEvaluateForCaching)
              # nonObjects <- append(classOptions,
              #                      as.list(fnEnv, all.names = TRUE)[fns2]) #  the .inputObjects function
              chaining <- cacheChainingSetup(cacheIt = cacheIt,
                                             prevCache = prevCache,
                                             nonObjects = nonObjects,
                                             fnCallAsExpr = fnCallAsExpr,
                                             module = mBase,
                                             event = ".inputObjects",
                                             led = attr(sim, lastEventDetails),
                                             use = cacheChaining,
                                             verbose = verbose,
                                             sim = sim,
                                             userObjects = if (!missing(objects)) objects,
                                             jumpControls = list())
              fnCallAsExpr <- chaining$fnCallAsExpr
              if (!is.null(chaining$jump))
                sim <- .chainJumpPrepare(sim, chaining$jump, verbose = verbose)
            }

            eventsPreCall <- sim@events
            outputsPreCall <- sim@outputs
            sim <- eval(fnCallAsExpr)
            .checkEventReturn(sim, mBase, ".inputObjects", fromCache = TRUE)

            if (!is.null(chaining$jump))
              sim <- .chainJumpFinish(sim, chaining$jump, cachePath = sim@paths$cachePath,
                                      userObjects = if (!missing(objects)) objects,
                                      verbose = verbose)
            chainLast <- .chainLast(chaining$jump, mBase, ".inputObjects")
            sim <- cacheChainingPost(sim, cacheIt, prevCache,
                                     cacheIdOfSkip = chaining$cacheIdOfSkip,
                                     df = chaining$df,
                                     moduleName = chainLast$module,
                                     eventType = chainLast$event,
                                     queueDelta = .chainDeltaIfRan(sim, cacheIt, chaining, eventsPreCall,
                                                           sim@simtimes[["start"]]),
                                     outputsText = .chainOutTextIfRan(sim, cacheIt, chaining, outputsPreCall),
                                     paramsText = .chainParamsTextIfRan(sim, cacheIt, chaining, mBase,
                                                                        pre = modParams))

          }
        }
      } else {
        # .modifySearchPath(pkgs = sim@depends@dependencies[[i]]@reqdPkgs)
        .inputObjects <- .getModuleInputObjects(sim, mBase)
        if (!is.null(.inputObjects)) {
          sim <- .inputObjects(sim)
          .checkEventReturn(sim, mBase, ".inputObjects", fromCache = FALSE)
          ## cacheChaining: this ran outside Cache, so it mutated `sim` off the
          ##   chain. Drop the previous module's cacheId, or the next module would
          ##   chain off a state that no longer describes `sim`. `.runEvent()`
          ##   enforces the same invariant via `cacheChainingPost()`.
          if (isTRUE(getOption("spades.cacheChaining", FALSE)))
            attr(sim, "tags") <- NULL
        }
      }

      if (verbose) {
        sim <- objectsCreatedPost(sim, objsIsNullBefore, verbose = verbose)
      }
      evalPostEvent() # this is getOption("spades.debugPrint")
    }
  } else {
    if (verbose > -1)
      message(
        cli::col_green("All required inputObjects for ", mBase, " provided; skipping .inputObjects")
      )
  }

  sim@current <- list()
  return(sim)
}

.timeunitDefault <- function() "year"
.timesDefault <- function() list(start = 0, end = 10)
.paramsDefault <- function() list()
.modulesDefault <- function() list()
.objectsDefault <- function() list()
.pathsDefault <- function() suppressMessages(.paths())
.inputsDefault <- function() as.data.frame(NULL)
.outputsDefault <- function() as.data.frame(NULL)
.loadOrderDefault <- function() character(0)
.notOlderThanDefault <- function() NULL

#' `simInit` default values
#' @export
#' @rdname simInit
simInitDefaults <- function() {
  times <- append(.timesDefault(), list(timeunit = .timeunitDefault()))
  simInitCall <- call("simInit", times = times)

  .fillInSimInit(list(times = times), namesMatchCall = names(simInitCall))
}

.fillInSimInit <- function(li, namesMatchCall) {
  fa <- formalArgs(simInit)
  fa <- fa[!fa %in% "..."]
  isMissing <- !fa %in% namesMatchCall[-1]
  formalsTF <- fa

  names(isMissing) <- formalsTF

  if (any(isMissing))
    li[names(isMissing)[isMissing]] <- Map(x = isMissing[isMissing], nam = names(isMissing)[isMissing],
                         function(x, nam) {
                           get(paste0(".", nam, "Default"))()}
    )
  # if (isTRUE(isMissing["times"])) li$times <- .timesDefault
  # if (isTRUE(isMissing["params"])) li$params <- .paramsDefault
  # if (isTRUE(isMissing["modules"])) li$modules <- .modulesDefault
  # if (isTRUE(isMissing["objects"])) li$objects <- .objectsDefault
  # if (isTRUE(isMissing["paths"])) li$paths <- suppressMessages(.paths())
  # if (isTRUE(isMissing["inputs"])) li$inputs <- .inputsDefault
  # if (isTRUE(isMissing["outputs"])) li$outputs <- .outputsDefault
  # if (isTRUE(isMissing["loadOrder"])) li$loadOrder <- .loadOrderDefault

  return(li)
}

.checkModuleDirsAndFiles <- function(modules, modulePath) {
  moduleDirsPoss <- lapply(modules, function(m) file.path(modulePath, m))
  moduleDirsExist <- lapply(moduleDirsPoss, function(poss) dir.exists(poss))
  moduleFilesPoss <- lapply(moduleDirsPoss, function(poss) {
    file.path(file.path(poss, paste0(basename(poss), ".R")))
  })
  moduleFilesExist <- lapply(moduleFilesPoss, function(poss) file.exists(poss))
  # dir.exists(file.path(paths$modulePath, unlist(modules)))
  if (!isTRUE(all(unlist(lapply(moduleDirsExist, any))))) {
    if (sum(!unlist(moduleDirsExist)) > 1) {
      moduleTxt1 <- "These modules"
      moduleTxt2 <- "don't"
    } else {
      moduleTxt1 <- "This module"
      moduleTxt2 <- "doesn't"
    }
    stop(moduleTxt1, ":\n    ", paste(unlist(modules)[!unlist(moduleDirsExist)], collapse = ", "), ",\n  ",
         moduleTxt2," exist in:\n    ", modulePath)
  }
  if (!isTRUE(all(unlist(lapply(moduleFilesExist, any))))) {
    notExist <- !unlist(lapply(moduleFilesExist, any))
    notExist <- Map(poss = moduleDirsPoss[notExist], exist = moduleFilesExist[notExist],
                    f = function(poss, exist) poss[!exist])
    stop(paste0(names(notExist), " doesn't exist in modulePath(sim): (",
                lapply(notExist, paste, collapse = ", "), ")", collapse = "\n"))
  }
  modulePaths <- Map(poss = moduleDirsPoss, exist = moduleDirsExist,
                     f = function(poss, exist) poss[exist][1])
}

#' @importFrom Require extractVersionNumber
#' @importFrom utils packageVersion
checkSpaDES.coreMinVersion <- function(allPkgs) {
  whSC <- grepl("\\<SpaDES.core\\>", allPkgs)
  if (any(whSC)) {
    scPackageFullnames <- allPkgs[whSC]
    sc <- extractVersionNumber(scPackageFullnames)
    # versionSpecs <- Require::getPkgVersions(scPackageFullnames)
    scWONA <- na.omit(sc)# [Package == "SpaDES.core" & hasVersionSpec == TRUE]
    if (NROW(scWONA)) {
      scCurVersion <- packageVersion("SpaDES.core")
      ineq <- extractInequality(scPackageFullnames)
      ok <- compareVersion2(scCurVersion, sc, ineq)

      if (any(ok %in% FALSE))
        stop("One of the modules needs a newer version of SpaDES.core. Please ",
             "restart R and install with: \n",
             "Require::Install(c('",
             paste(scPackageFullnames[ok %in% FALSE], collapse = ", "), "'))")
    }
  }
}

findSmallestTU <- function(sim, mods, childModules) { # recursive function
  out <- mods

  modsForTU <- names(childModules)
  stillFinding <- TRUE
  recurseLevel <- 1
  ## Time unit could be NA, in which case, it should find the smallest one that is inside a parent...
  ## if none there, then inside grandparent etc.
  while (stillFinding && length(modsForTU)) {
    tu <- .parseModulePartial(sim, as.list(modsForTU), defineModuleElement = "timeunit",
                              envir = sim@.xData[[".parsedFiles"]])
    hasTU <- !is.na(tu)
    innerNames <- .findModuleName(childModules, recursive = recurseLevel)
    modsForTU <- innerNames[nzchar(names(innerNames))]
    stillFinding <- all(!hasTU)
    recurseLevel <- recurseLevel + 1 # if there were no time units at the first level of module, go into next level
  }
  if (!exists("tu", inherits = FALSE)) {
    return(list(.timeunitDefault())) # default
  }
  minTU <- minTimeunit(as.list(unlist(tu)))
  if (isTRUE(is.na(minTU[[1]]))) {
    minTU[[1]] <- .timeunitDefault()
  }

  # no timeunits or no modules at all
  if (length(minTU) == 0) minTU <- list(moduleDefaults$timeunit)

  return(minTU)
}

# recursive function to extract parent and child structures
buildParentChildGraph <- function(sim, mods, childModules) {
  out <- childModules

  # A child module will be a list inside a list of parent modules
  isParent <- sapply(out, function(x) is.list(x))
  if (length(isParent)) {
    from <- rep(names(out)[isParent], unlist(lapply(out[isParent], length)))
    to <- unlist(lapply(out, function(x) names(x)))
    if (is.null(to)) to <- character(0)
    outDF <- data.frame(from = from, to = to, stringsAsFactors = FALSE)
    aa <- lapply(childModules[isParent], function(x) buildParentChildGraph(sim, mods, x))
    aa <- rbindlist(aa)
    outDF <- rbind(outDF, aa)
  } else {
    outDF <- data.frame(from = character(0), to = character(0), stringsAsFactors = FALSE)
  }
  outDF
}

#' @importFrom Require getCRANrepos
loadPkgs <- function(reqdPkgs) {
  uniqueReqdPkgs <- unlist(reqdPkgs)
  uniqueReqdPkgs <- uniqueReqdPkgs[!duplicated(uniqueReqdPkgs)]

  if (length(uniqueReqdPkgs)) {
    allPkgs <- uniqueReqdPkgs
    if (!any(grepl("SpaDES.core", uniqueReqdPkgs))) {# append SpaDES.core if it isn't already there
      allPkgs <- c(uniqueReqdPkgs, "SpaDES.core")
    }

    # Check for SpaDES.core minimum version
    checkSpaDES.coreMinVersion(allPkgs)
    allPkgs <- grep("^SpaDES.core\\>", allPkgs, value = TRUE, invert = TRUE)

    pkgsDontLoad <- getOption("spades.reqdPkgsDontLoad", NULL)
    allPkgs <- reqdPkgsDontLoad(allPkgs, pkgsDontLoad)

    attach <- getOption("spades.reqdPkgsAttach", TRUE)
    attachMsgs <- character()
    if (getOption("spades.useRequire")) {
      getCRANrepos(ind = 1) # running this first is neutral if it is set
      Require(allPkgs, require = attach, standAlone = FALSE, upgrade = FALSE)
      if (!is.null(pkgsDontLoad)) {
        verbose <- getOption("reproducible.verbose")
        Require::Require(pkgsDontLoad, require = FALSE, standAlone = FALSE,
                         upgrade = FALSE, verbose = verbose - 1)
      }
      # RequireWithHandling(allPkgs, standAlone = FALSE, upgrade = FALSE)
    } else {
      allPkgs <- unique(Require::extractPkgName(allPkgs))
      loadedPkgs <- if (attach) {
        lapply(allPkgs, function(p)
          withCallingHandlers(base::require(p, character.only = TRUE),
                              warning = function(w) attachMsgs[p] <<- conditionMessage(w)))
      } else {
        lapply(allPkgs, requireNamespace, quietly = TRUE)
      }
    }
    if (attach) stopIfNotAttached(allPkgs, attachMsgs)
  }
}

# A reqdPkg that is installed but did not attach (e.g., its namespace is already loaded from another
# library, at another version, and cannot be unloaded) must stop simInit here, not fail later with
# "could not find function". One that is not installed keeps require()'s warning, as before: a simList
# can be built, inspected or loaded without every module package.
stopIfNotAttached <- function(pkgs, attachMsgs = character()) {
  pkgs <- unique(Require::extractPkgName(pkgs))
  pkgs <- pkgs[!is.na(pkgs) & nzchar(pkgs)]
  notAttached <- pkgs[!pkgs %in% sub("^package:", "", search())]
  installed <- vapply(notAttached, function(p) nzchar(system.file(package = p)), logical(1))
  notAttached <- notAttached[notAttached %in% loadedNamespaces() | installed]
  if (length(notAttached)) {
    details <- vapply(notAttached, function(p) {
      loadedVer <- if (p %in% loadedNamespaces()) as.character(utils::packageVersion(p)) else NA_character_
      libVer <- tryCatch(as.character(utils::packageVersion(p, lib.loc = .libPaths())),
                         error = function(e) NA_character_)
      paste0(p,
             if (!is.na(attachMsgs[p])) paste0(": ", attachMsgs[p]),
             if (!is.na(loadedVer) && !is.na(libVer) && loadedVer != libVer)
               paste0(" (loaded version ", loadedVer, " differs from ", libVer, " in .libPaths(); ",
                      "restart R with the intended library first in .libPaths())"))
    }, character(1))
    stop("These reqdPkgs could not be attached: ", paste(details, collapse = "; "), call. = FALSE)
  }
  invisible(NULL)
}

#' @importFrom Require messageVerbose
resolveDepsRunInitIfPoss <- function(sim, modules, paths, params, objects, inputs, outputs, verbose = getOption("reproducible.verbose")) {
  # THIS FUNCTION PASSES THINGS TO THE OUTER sim OBJECT as side effects. CAREFUL
  depsGr <- depsGraph(sim, plot = FALSE)
  depsGrDF <- (depsEdgeList(sim, FALSE) |> .depsPruneEdges())
  #depsGrDF1 <- depsEdgeList(sim, FALSE)
  #depsGrDF <- depsGrDF1[from != to]
  if (getOption("spades.allowInitDuringSimInit", TRUE) &&
      getOption("spades.dotInputObjects", TRUE)) {
    cannotSafelyRunInit <- unique(depsGrDF[from != "_INPUT_"]$to)
    hasUnresolvedInputs <- unique(depsGrDF[from == "_INPUT_"]$to)
    canSafelyRunInit <- setdiff(hasUnresolvedInputs, cannotSafelyRunInit)
    shouldRunAltSimInit <- !all(sim@modules %in% canSafelyRunInit)
  }

  loadOrder <- .depsLoadOrder(sim, depsGr) # brings up the loadOrder metadata -- so can add modules that aren't being used
  sim@modules <- sim@modules[na.omit(match(loadOrder, sim@modules))] # na.omit is for loadOrder metadata ones

  if (getOption("spades.allowInitDuringSimInit", TRUE) &&
      getOption("spades.dotInputObjects", TRUE)) {
    if (length(canSafelyRunInit) && isTRUE(shouldRunAltSimInit)) {
      # verbose <- getOption("reproducible.verbose")
      messageVerbose(cli::col_yellow("These modules will be run prior to all other modules' .inputObjects"), verbose = verbose)
      messageVerbose(cli::col_yellow("as their outputs are needed by the other modules and ",
                                    "can be safely run"), verbose = verbose)
      safeToRunModules <- paste(canSafelyRunInit, collapse = ", ")
      messageVerbose(cli::col_yellow(safeToRunModules), verbose = verbose)
      stripNchars <- getOption("spades.messagingNumCharsModule") - 5
      stripNcharsSpades <- 2 #stripNchars + 2
      stripNcharsSimInit <- stripNchars + 5
      debug <- getDebug() # from options first, then override if in a simInitAndSpades
      if  (is.call(debug))
        debug <- eval(debug)

      len <- length(sim[[._txtSimNesting]])
      ._simNestingLocal <- sim[[._txtSimNesting]]
      val <- "intsDrngSmInt"
      ._simNestingLocal[len] <- val

      squash <- withCallingHandlers({
        simAlt <- simInit(modules = canSafelyRunInit, paths = paths, params = params,
                          objects = objects, inputs = inputs, outputs = outputs,
                          times = list(start = as.numeric(start(sim)),
                                       end = as.numeric(end(sim)), timeunit = timeunit(sim)),
                          ._startClockTime = sim[[._txtStartClockTime]])
        simAlt@.xData$._ranInitDuringSimInit <- completed(simAlt)$moduleName
        messageVerbose(
          cli::col_yellow("**** Running init events (spades(events = 'init')) call for:",
                          safeToRunModules, "****"), verbose = verbose)
        simAltOut <- spades(simAlt, events = "init", debug = debug)
      })

      Map(mod = canSafelyRunInit, function(mod) {
        objEnv <- simAltOut[[dotObjs]][[mod]] # $.objects
        objsNames <- ls(objEnv, all.names = TRUE)
        objs <- mget(objsNames, objEnv)
        list2env(objs, sim[[dotObjs]][[mod]]) # $.objects)
      })
      # update parameters -- from simAltOut; then from user passed params
      # Don't use `globals(sim)<-` because it updates the parameters, which we don't want here
      sim@params$.globals <- modifyList2(globals(sim), globals(simAltOut))
      sim <- updateParamsFromGlobals(sim, dontUseGlobals = params, verbose = verbose)
      # This keeps the user passed params
      sim@params <- modifyList2(sim@params, params)

      # keep the cache information for cacheChaining
      attr(sim, "tags") <- attr(simAltOut, "tags")
      attr(sim, lastEventDetails) <- attr(simAltOut, lastEventDetails)

      list2env(objs(simAltOut), envir(sim))
      ## objs() leaves out names starting with ".", so an object a module declares with one (e.g.,
      ## fireSense's `.ELFind`) and sets in these inits did not reach `sim`. The "._" internals follow.
      declared <- unlist(lapply(depends(simAltOut)@dependencies, function(d)
        c(d@inputObjects$objectName, d@outputObjects$objectName)), use.names = FALSE)
      dotDeclared <- intersect(grep("^\\.[^_]", unique(declared), value = TRUE),
                               ls(envir(simAltOut), all.names = TRUE))
      list2env(mget(dotDeclared, envir = envir(simAltOut)), envir(sim))

      dotUnderscoreObjs <- ls(pattern = "^._", envir(simAltOut), all.names = TRUE)
      ## the ledger is merged, not replaced: `sim` keeps the environment reproducible.urlLog
      ## points at, and the records it already holds
      dotUnderscoreObjs <- setdiff(dotUnderscoreObjs, "._urlLog")
      .mergeUrlLog(envir(sim)$._urlLog, envir(simAltOut)$._urlLog)
      list2env(mget(dotUnderscoreObjs, envir = envir(simAltOut)), envir(sim))

      loadOrder <- loadOrder[!loadOrder %in% canSafelyRunInit]
      list2env(as.list(simAltOut@completed), sim@completed)

      ## 2024-05-14: scheduled saves, via outputs, modules, etc. need to be kept in the queue
      ## don't remove them, as the save init event was already run and won't be run again.

      if (length(simAltOut@events)) {
        # have to remove the .coreModules if they have already run
        modulesRun <- vapply(sim@events, function(x) x$moduleName, FUN.VALUE = character(1))
        coreModules <- modulesRun %in% .coreModules()
        if (any(coreModules))
          sim@events <- sim@events[-which(coreModules)]
        sim@events <- append(sim@events, simAltOut@events)
      }
    }
  }
  # sim@modules <- sim@modules[match(loadOrder, sim@modules)]
  sim
}

updateParamsFromGlobals <- function(sim, dontUseGlobals = list(), verbose = getOption("reproducible.verbose")) {
  deps <- .moduleDepsList(sim)
  if (!length(deps)) return(sim)
  modDefaultParams <- Map(mod = deps, function(mod) mod@parameters$paramName)
  sim@params <- updateParamsSlotFromGlobals(sim@params, dontUseGlobals = dontUseGlobals,
                                            modDefaultParams = modDefaultParams, verbose = verbose)
  sim
}

updateParamsSlotFromGlobals <- function(paramsOrig, paramsWithUpdates,
                                        dontUseGlobals = list(),
                                        modDefaultParams, verbose = getOption("reproducible.verbose")) {
  if (missing(paramsWithUpdates)) {
    paramsWithUpdates <- paramsOrig
  }
  globalsUsed <- globalsUsedInModules <- NULL
  globalsDF <- list()
  for (mod in setdiff(ls(paramsWithUpdates), unlist(.coreModules()))) { # don't include the dot paramsWithUpdates; just non hidden modules
    modParams <- modDefaultParams[[mod]]
    modParams <- union(modParams, .knownDotParams)
    userOverrides <- if (is.null(dontUseGlobals[[mod]])) NULL else dontUseGlobals[[mod]]
    common <- intersect(modParams, names(paramsWithUpdates$.globals))
    common <- setdiff(common, names(userOverrides))
    if (length(common)) {
      globalsUsed <- paste(common, sep = ", ")
      globalsUsedInModules <- rep(mod, length(common))
      globalsDF[[mod]] <- list(module = globalsUsedInModules, global = globalsUsed)
      paramsOrig[[mod]][common] <- paramsWithUpdates$.globals[common]
    }
  }
  if (!is.null(globalsUsed)) {
    globalsDF <- rbindlist(globalsDF)
    setkeyv(globalsDF, c("global", "module"))
    if (verbose > 0) {
      message("The following .globals were used:")
      reproducible::messageDF(globalsDF, verbose = verbose)
    }
  }
  paramsOrig
}


#' @keywords internal
#' @importFrom reproducible messageColoured
objectsCreatedPost <- function(sim, objsIsNullBefore, verbose = getOption("reproducible.verbose")) {
  objsIsNullAfter <- objsAreNull(sim)
  newObjs <- setdiffNamed(objsIsNullAfter, objsIsNullBefore)
  if (length(newObjs[!unname(newObjs)])) {
    df <- messageNewObjects(newObjs, verbose = verbose)
    # df <- data.frame(newObjects = names(newObjs))
    # messageColoured("New objects created:", colour = "yellow", verbose = verbose)
    # messageDF(df, colour = "yellow", colnames = FALSE, verbose = verbose)
    sim@current$eventTime <- convertTimeunit(sim@current$eventTime, unit = sim@simtimes$timeunit, sim@.xData)
    set(df, NULL, names(sim@current), sim@current)
    if (is.null(sim$._objectsCreated))
      sim$._objectsCreated <- list()
    sim$._objectsCreated <- append(sim$._objectsCreated, list(df))
  }
  sim
}


messageNewObjects <- function(newObjs, prefix = "New objects created:", verbose = getOption("reproducible.verbose")) {
  df <- data.frame(newObjects = names(newObjs))
  messageColoured(prefix, colour = "yellow", verbose = verbose)
  ## data.table repeats the column header at the foot of a table longer than 20 rows, and prints a
  ##   type row (`<char>`); messageDF() strips only the first line, so format the rows here
  if (isTRUE(1 <= verbose)) {
    rows <- capture.output(print(as.data.table(df), col.names = "none", class = FALSE))
    messageColoured(paste(rows, collapse = "\n"), colour = "yellow", verbose = verbose)
  }
  setDT(df)
}

objsAreNull <- function(sim) {
  areNULL <- mapply(obj = mget(grep("^\\._|^\\.mods|^\\.parsedFiles|^\\.userSuppliedObjNames",
                         ls(sim, all.names = TRUE), invert = TRUE, value = TRUE),
                    envir = envir(sim)), function(obj) is.null(obj))
  areNULL
}

adjustModuleNameSpacing <- function(modNames) {
  nchar <- getOption("spades.messagingNumCharsModule") - loggingMessagePrefixLength
  if (length(modNames)) {
    for (i in seq(nchar, max(nchar(modNames)))) {
      modName8Chars <- mapply(
        modName = unname(modNames),
        MoreArgs = list(ncm = i),
        FUN = function(modName, ncm) moduleNameStripped(modName, numCharsMax = ncm)
      )
      if (all(!duplicated(modName8Chars))) {
        options("spades.messagingNumCharsModule" = i + loggingMessagePrefixLength)
        break
      }
    }
  }
}

RequireWithHandling <- function(allPkgs, standAlone = FALSE, upgrade = FALSE) {
  # alreadyLoadedMess <- c()
  withCallingHandlers(
    Require(allPkgs, standAlone = standAlone, upgrade = upgrade) # basically don't change anything
    , message = function(m) {
      if (any(grepl("Error: package or namespace", m$message))) {
        pkg <- gsub("^.+namespace \u2018(.+)\u2019 .+ is already loaded.+$", "\\1", m$message)
        message(m)
        stop(stopMessForRequireFail(pkg))
      }
    }
    , warning = function(w) {
      warnMess <- "^.+ersion .+ of \u2018(.+)\u2019 masked by .+$"
      if (any(grepl(warnMess, w$message))) {
        pkg <- gsub(warnMess, "\\1", w$message)
        warning(w)
        stop(stopMessForRequireFail(pkg))
      }
    }
  )
}

#' @importFrom cli cli cli_code col_blue col_yellow cli_text
stopMessForRequireFail <- function(pkg) {
  cli::cli({
    cli::cli_text("The above error(s) likely mean(s) you must restart R and run again.")
    cli::cli_text(
      "If this/these occur(s) again, your session likely pre-loads old packages",
      "from e.g., your personal library."
    )
    cli::cli_text(
      cli::col_yellow("The best thing to do is try to restart R without loading any packages.")
    )

    cli::cli_text("\nIf that is not easy to do, try to update e.g., a CRAN package, with:")
    cli::cli_text(cli::col_yellow("Restart your R session"))
    cli::col_blue(cli::cli_code(paste0("\ninstall.packages(c('", pkg, "'))")))
    cli::cli_text(cli::col_yellow("Restart your R session"))

    cli::cli_text("\nIf that fails (including non-CRAN packages), try removing the old one:")
    cli::cli_text(cli::col_yellow("Restart your R session"))
    cli::col_blue(cli::cli_code(paste0("\nremove.packages(c('", pkg, "'))")))
    cli::cli_text(cli::col_yellow("Restart your R session"))

    cli::cli_text("\nThis should trigger a re-installation, or allow for a manual install.")
  })
}

getDebug <- function(debug = NULL, envir = parent.frame()) {
  if (is.function(debug))
    debug <- NULL
  if (is.null(debug))
    # hasDebug <- tryCatch(.whereInStack("debug"), silent = TRUE, error = function(e) FALSE)
    debug <- getOption("spades.debug")
  # if (!is.null(hasDebug)) {
  #   hasDebug <- .whereInStack("debug", startingEnv = envir)
  #   # if (!isFALSE(hasDebug)) {
  #   newDebug <- get0("debug", hasDebug, inherits = FALSE)#, silent = TRUE)
  #   # newDebug <- try(get("debug", hasDebug), silent = TRUE)
  #   if (!is.null(newDebug))
  #     # if (!is(newDebug, "try-error"))
  #     debug <- newDebug
  # }
  debug
}

#' @keywords internal
#' @importFrom Require messageVerbose
dealWithOptions <- function(objects, dotNames, sim,
                            thePkgs = c("SpaDES.core", "reproducible", "Require")) {
  finished <- FALSE

  thePkgsAsOptions <- gsub("SpaDES.core", "spades", thePkgs)
  thePkgsGrep <- paste0(paste(thePkgsAsOptions, collapse = "\\.|"), "\\.")
  fns <- paste0(thePkgsAsOptions, "Options")
  allOptions <- Map(pkg = thePkgs, fn = fns, function(pkg, fn)
    getFromNamespace(fn, ns = pkg)())

  currOptionsLong <- names(unlist(unname(allOptions), recursive = FALSE))

  currOptionsShort <- gsub(thePkgsGrep, "", currOptionsLong)
  namesPoss <- if (is.null(dotNames) && !missing(sim)) {
    names(sim)
  } else {
    dotNames
  }

  optionsDotsShort <- currOptionsShort %in% namesPoss
  optionsDotsLong <- currOptionsLong %in% namesPoss
  optionsDots <- optionsDotsShort | optionsDotsLong

  either <- optionsDotsShort | optionsDotsLong
  optionsNamesShort <- currOptionsShort[either]
  # theOrd2 <- match(so$short, optionsNamesShort)
  optionsNamesShort <- optionsNamesShort
  optionsNamesLong <- currOptionsLong[either]
  optionsNamesLong <- optionsNamesLong
  df <- data.frame(long = optionsNamesLong, short = optionsNamesShort)

  suppliedOrder <- data.frame(namesPoss = namesPoss, order = seq(namesPoss),
                              short = gsub(thePkgsGrep, "", namesPoss))
  suppliedOrder <- merge(df, suppliedOrder)
  theOrd <- order(suppliedOrder$order)
  suppliedOrder <- suppliedOrder[theOrd, ]
  nonOptionsDots <- setdiff(namesPoss, suppliedOrder$namesPoss)

  optsPrev <-  NULL
  optionsValsLong <- optionsVals <- list()
  keepObjNames <- character()
  if (any(optionsDots)) {
    # optionsNamesLong <- paste0("spades.", optionsNamesShort)
    optionsVals <- if (missing(objects)) {
      mget(suppliedOrder$namesPoss, envir = envir(sim))
    } else {
      objects[suppliedOrder$namesPoss]
    }
    optionsValsLong <- optionsVals
    names(optionsValsLong) <- suppliedOrder$long# optionsNamesLong
    # clean up objects -- so no options are in the sim during
    # simInit call
    optsPrev <- options(optionsValsLong)
    on.exit(if (isFALSE(finished)) {
      options(optsPrev)
    })

    # deal with verbose
    verboses <- grepl("\\.verbose", names(optionsValsLong))
    verbose <- if (any(verboses)) {
      tail(optionsVals[verboses], 1)[[1]]
    } else {
      getOption("reproducible.verbose")
    }
    newValue <- as.character(unname(unlist(optionsValsLong)))
    oldValue <- as.character(unname(unlist(optsPrev)))
    changed <- newValue != oldValue
    if (any(changed )) {
      messageVerbose("The following options have been changed temporarily (during this call)",
                     verbose = verbose)
      updates <- try(silent = TRUE,
                     data.table::data.table(optionName = suppliedOrder$long[changed],
                                            newValue = newValue[changed], oldValue = oldValue[changed]))
      if (!is(updates, "try-error"))
        messageDF(updates, verbose = verbose)
    }

    keepObjNames <- setdiff(namesPoss, names(optionsVals))
  }

  finished <- TRUE
  return(list(options = optionsValsLong, # optionsShort = optionsVals,
              optionsAsProvided = optionsVals,
              optsPrev = optsPrev, keepObjNames = keepObjNames))
}

elapsedTimeInSimInit <- function(._startClockTime, sim) {
  elapsed <- difftime(Sys.time(), ._startClockTime, units = "sec")
  #if (is.null(sim@.xData[["._simInitElapsedTime"]])) {
    sim@.xData[["._simInitElapsedTime"]] <- elapsed
  #} else {
  #  sim@.xData[["._simInitElapsedTime"]] <- sim@.xData[["._simInitElapsedTime"]] + elapsed
  #}
  sim
}

warningSplitOnColon <- function(w) {
  mess <- strsplit(w$message, "\\): ")[[1]]
  len <- length(mess)
  mess[-len] <- paste0(mess[-len], "):")
  mess <- Map(mes = mess, vec = rep("  ", length(mess)), tim = seq_along(mess) - 1,
              function(mes, vec, tim) paste(paste(rep(vec, tim), collapse = ""), mes))
  lapply(mess, warning, call. = FALSE)
}

prefixSimInit <- " simInit:"

spaceDashDashSpace <- " -- "

simNestingSetup <- function(...) {
  prevSimEnv <- tryCatch(.whereInStack(._txtSimNesting), error = function(x) character())
  if (is.environment(prevSimEnv)) {
    prevSimEnv <- get0(._txtSimNesting, envir = prevSimEnv, inherits = FALSE)
  }
  simNestingArg <- list(...)[[._txtSimNesting]]
  messageTxt <- if (is.null(simNestingArg)) "simInit" else simNestingArg
  c(prevSimEnv, messageTxt)
}

#' @importFrom cli col_green
simNestingOverride <- function(sim, mBase) {
  len <- length(sim[[._txtSimNesting]])
  ._simNestingTail <- sim[[._txtSimNesting]][len]
  numCharsMax <- max(0, getOption("spades.messagingNumCharsModule", 21) - loggingMessagePrefixLength)
  modName8Chars <- moduleNameStripped(mBase, numCharsMax)
  sim[[._txtSimNesting]][len] <- paste0(modName8Chars, ":", cli::col_green(sim@current$eventType))
  sim[[._txtSimNesting]]
}

isMacOSX <- function()
  isMac <- tolower(Sys.info()["sysname"]) == "darwin"



debugToVerbose <- function(debug) {
  debugOut <- sapply(debug, function(de)
    if (is.numeric(de) || is.logical(de)) de else !is.null(de)
  )
  debugOut[is.na(debugOut)] <- FALSE
  ## #322: `verbose` is consumed downstream as a SCALAR (e.g. `setPaths(silent = verbose <= 0)`,
  ## `messageVerbose(verbose = verbose)`, `.identifyChildModules(verbose = )`), so a multi-element
  ## `debug` list MUST reduce to one value here -- returning the per-element vector makes
  ## `if (!silent)` (and similar) error "the condition has length > 1". Keep the highest requested
  ## level; 0 (silent) when nothing is set. Regression-tested in test-simulation.R (do not revert
  ## to the bare `debugOut` vector without a scalar reduction).
  if (length(debugOut) == 0L) 0 else max(as.numeric(debugOut))
}


## The `depends` slots a cache key digests besides the object tables. `version` is deliberately
## absent: a code change is already in the key through the module's function bodies, so the version
## only turned a bump with no code change into a miss. `@depends` keeps the version; it is just not
## digested. Used for `.inputObjects`, events and cacheChaining (via `metadataToDigest`) and for the
## whole-simList key (`.robustDigest,simList`).
otherDependsToDig <- c("childModules", "loadOrder", "reqdPkgs", "spatialExtent", "timeframe", "timeunit")
metadataToDigest <- c("inputObjects", "outputObjects", "parameters", otherDependsToDig)

objectsToUseUpdatesFromPrevInits <- function(sim, objectsToUse) {
  comps <- rbindlist(as.list(sim@completed)) # completed(sim)
  anyInits <- comps[["eventType"]] == "init"
  if (sum(anyInits)) {
    inits <- comps[anyInits]
    coreMods <- unlist(.pkgEnv$.coreModules)
    inits <- inits[!moduleName %in% coreMods]

    outputsFromOtherInits <- Map(mod = sim@depends@dependencies[inits[["moduleName"]]], function(mod)
      mod@outputObjects[["objectName"]]
    ) |> unlist() |> unique()
    objectsToUse <- objectsToUse[setdiff(names(objectsToUse), outputsFromOtherInits)]
  }
  objectsToUse
}

spadesDebugWidthDefault <- c(9, 10, 9, 13)

## `classOptions$depends` names the metadata slots the ordinary event key digests, but a chain
## key built from the names alone never changes when a slot's VALUE does (a raised `reqdPkgs`
## floor). Give the chain the values of those slots. They are the ones the
## ordinary key digests (.robustDigest,simList): "parameters" is not (its resolved values are
## `classOptions$params`) and the `desc` columns of the object tables are not.
.chainDependsValues <- function(dep, dependsSlots) {
  slots <- setdiff(dependsSlots, "parameters")
  vals <- lapply(slots, function(x) {
    v <- slot(dep, x)
    if (is.data.frame(v)) v[, grep("desc$", colnames(v), value = TRUE, invert = TRUE), drop = FALSE] else v
  })
  setNames(vals, slots)
}

nonObjectsForCacheChaining <- function(objectsToEvaluateForCaching, fnEnv, classOptions,
                                       dep, extraCacheArgs = NULL) {
  fns2 <- extractFns(objectsToEvaluateForCaching)
  ## Only names bound in the module's function environment: `objectsToEvaluateForCaching` also
  ## lists the module's `mod` objects (for Cache()'s own digest), which live in `.modObjs`, not
  ## here. Indexing `as.list(fnEnv)` by those names gave an NA-named NULL per `mod` object, so
  ## the chain digest changed with the SET of `mod` objects present when it was computed. A jump
  ## rebuilds the digest before the skipped events are restored (.chainNonObjects()), so a
  ## skipped event that created a `mod` object broke the walk at every later event of its module.
  fns2 <- fns2[fns2 %in% ls(fnEnv, all.names = TRUE)]
  nonObjects <- append(classOptions,
                       as.list(fnEnv, all.names = TRUE)[fns2]) #  the .inputObjects function
  nonObjects <- append(nonObjects,
                       list(.dependsValues = .chainDependsValues(dep, classOptions$depends)))
  ## A chained cacheId makes Cache() skip its digest, so the `.useCacheArgs` that change what
  ## Cache() keys on (`.cacheExtra`, `omitArgs`, ...) must be part of what the chain matches
  ## on; otherwise changing them can never break the chain, and the event keeps returning the
  ## entry recorded before the change. Arguments that do not affect the result are left out,
  ## so they do not break chains for nothing.
  keyArgs <- extraCacheArgs[setdiff(names(extraCacheArgs), .cacheArgsNotAffectingKey)]
  if (length(keyArgs))
    nonObjects <- append(nonObjects, list(.useCacheArgs = keyArgs))
  nonObjects
}

.cacheArgsNotAffectingKey <- c("useCloud", "cloudFolderID", "userTags", "verbose", "showSimilar")

classOptionsForCache <- function(events = FALSE, paramsWoKnowns, dependsSlots, mBase,
                                 eventCode = NULL) {
  out <- list(events = events,
       current = FALSE,
       completed = FALSE,
       simtimes = FALSE,
       params = paramsWoKnowns,
       depends = dependsSlots,
       # .globals = globsWoKnowns,
       modules = mBase)
  ## the event's branch of doEvent.<module>, when the key is narrowed (see .cacheKeyScope())
  if (!is.null(eventCode)) out$eventCode <- eventCode
  out
}


## The elements of `objects` made with sourceURL(): new sourceURLs, named by objectName (#239)
.userSourceURLs <- function(objects) {
  if (!is.list(objects)) return(NULL)
  isURL <- vapply(objects, inherits, logical(1), what = "spadesSourceURL")
  if (!any(isURL)) return(NULL)
  vapply(objects[isURL], function(u) as.character(unclass(u)), character(1))
}

## Write the user's sourceURLs into the expectsInput() metadata of every module that expects
## each object, so extractURL(), moduleInputs() and the cache keys all see them
.applyUserSourceURLs <- function(sim, urls) {
  if (is.null(urls)) return(sim)
  used <- character()
  for (m in names(sim@depends@dependencies)) {
    io <- sim@depends@dependencies[[m]]@inputObjects
    wh <- match(io[["objectName"]], names(urls), nomatch = 0)
    if (any(wh > 0)) {
      io[["sourceURL"]][wh > 0] <- unname(urls[wh])
      sim@depends@dependencies[[m]]@inputObjects <- io
      used <- c(used, names(urls)[wh])
    }
  }
  unused <- setdiff(names(urls), used)
  if (length(unused))
    warning("sourceURL given for ", paste(unused, collapse = ", "),
            ", which no module expects (expectsInput()); ignored.", call. = FALSE)
  sim
}
