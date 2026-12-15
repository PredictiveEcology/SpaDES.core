#' Build `studyArea` from the area a user wants results for
#'
#' A module that spreads something across the landscape (fire, seeds, animals) needs the
#' area it simulates to reach past the area the user wants results for, or it gets edge
#' effects. Each module says how far with its `.studyAreaExpectsBuffer` parameter (metres;
#' `0`: no buffer needed). A module that does not declare the parameter, or gives a value that
#' is not one number `>= 0` (e.g. `NA`), needs an unknown buffer, not none. A module whose code or science is valid only in some region says
#' so with its `spatialExtent` metadata (a country code such as `"CAN"`, or a `SpatExtent` in
#' longitude and latitude). That is a hard limit, not where the module's default data come
#' from.
#'
#' The module sets `.studyAreaExpectsBuffer`; a user may change it like any parameter, e.g.
#' for a species table with longer seed dispersal. Its default may be
#' a constant or a call that needs no data (e.g. `sqrt(5e5 * 1e4)`, the side of a 500,000 ha
#' fire in metres); it is evaluated when the module file is read, before any
#' `.inputObjects`, so it cannot use objects a module prepares there.
#'
#' `studyAreaFromReporting()` buffers `studyAreaReporting` by the largest
#' `.studyAreaExpectsBuffer` of `modules`, then clips the result to the area where every
#' module's `spatialExtent` holds. The result is always one dissolved feature, without
#' `studyAreaReporting`'s columns, whatever the buffer. A warning says if part of `studyAreaReporting` itself is
#' outside that area; a message gives the share of the buffer that clipping removed, and
#' names the modules whose buffer is unknown. Country outlines come from
#' `geodata::world()` at its coarsest resolution: one small download, kept in
#' `destinationPath` (one folder per user by default), after which the clip takes well under a
#' second. If it cannot be had (offline and never downloaded, or no `geodata`), building
#' `studyArea` is an error; the coverage check below instead uses the unclipped buffer, with a message.
#'
#' [simInit()] does this itself when `objects` has `studyAreaReporting` and nothing supplies
#' `studyArea`: not `objects`, `inputs`, `alreadyRun`, nor any module (one that lists
#' `studyArea` in `createsOutput()`, e.g. `fireSense_ELFs`; a message says so). It does
#' nothing when no module declares `.studyAreaExpectsBuffer`. With both in `objects`, `studyArea` is used as supplied, and a warning says if it does not
#' cover `studyAreaReporting` plus the buffer. With `studyArea` only, it cannot tell whether
#' `studyArea` is already buffered, so it ends with a message saying what buffer the modules
#' need.
#'
#' @param studyAreaReporting A `SpatVector` or `sf` polygon: the area the user wants
#'   results for.
#' @param modules Character. Module names. A parent module brings in its children.
#' @param path The module path(s); each module is looked for in each.
#' @param destinationPath Folder that country outlines (`geodata::world()`) are downloaded to.
#'   Defaults to one folder per user, so they are downloaded once, not once per project.
#' @param params Optional. Parameters as for [simInit()]: a `.studyAreaExpectsBuffer` in a
#'   module's element replaces that module's default; one in `.globals` replaces it for every
#'   module that declares the parameter (a module's own element wins), as in [simInit()].
#'
#' @return `studyArea`, of the same class as `studyAreaReporting`, with attributes
#'   `buffer` (metres) and `bufferFrom` (the module that needs it, or `NULL`).
#'
#' @export
#' @seealso [dotParameters], [defineModule()]
#' @examples
#' ## two modules in a temporary folder, each saying how far its processes reach (metres)
#' modPath <- file.path(tempdir(), "studyAreaModules")
#' for (m in c("fireMod", "vegMod")) {
#'   newModule(m, modPath, open = FALSE)
#'   f <- file.path(modPath, m, paste0(m, ".R"))
#'   buffer <- if (m == "fireMod") 20000 else 5000
#'   ## the new module's template declares the parameter with an unknown (NA) buffer
#'   x <- sub("(\\.studyAreaExpectsBuffer\", \"numeric\", )NA", paste0("\\1", buffer), readLines(f))
#'   writeLines(x, f)
#' }
#' sar <- terra::vect("POLYGON ((-1500000 7500000, -1450000 7500000, -1450000 7550000,
#'                     -1500000 7550000, -1500000 7500000))", crs = "ESRI:102001")
#' sa <- studyAreaFromReporting(sar, modules = c("fireMod", "vegMod"), path = modPath)
#' attr(sa, "buffer") # 20000, the largest
#' attr(sa, "bufferFrom") # "fireMod"
#' unlink(modPath, recursive = TRUE)
studyAreaFromReporting <- function(studyAreaReporting, modules,
                                   path = getOption("spades.modulePath"),
                                   destinationPath = .studyAreaOutlinePath(),
                                   params = list()) {
  needs <- .studyAreaNeedsFromFiles(modules, path, params)
  .studyAreaQuietly(.studyAreaBuild(studyAreaReporting, needs, destinationPath))
}

## options(spades.verboseStudyArea = ), independent of reproducible.verbose: <= 0 is no study-area
## messages or warnings
.studyAreaVerbose <- function()
  getOption("spades.verboseStudyArea", 1)

.studyAreaQuietly <- function(expr) {
  if (.studyAreaVerbose() > 0) return(expr)
  suppressWarnings(suppressMessages(expr))
}

#' @describeIn studyAreaFromReporting The largest `.studyAreaExpectsBuffer` of `modules`
#'   (metres; `0` if none), with attributes `bufferFrom`, the module it comes from, and
#'   `unknown`, the modules that do not declare a valid one.
#' @export
studyAreaBuffer <- function(modules, path = getOption("spades.modulePath"), params = list()) {
  w <- .studyAreaWidth(.studyAreaNeedsFromFiles(modules, path, params))
  structure(w$width, bufferFrom = w$from, unknown = w$unknown)
}

## A declared buffer: one non-negative number, else NA (unknown); a warning unless it is NA, or
## NULL (not declared). An empty value warns like -Inf: both are usually a data-driven default
## that computed nothing.
.studyAreaBufferValue <- function(b, module) {
  if (is.null(b) || (length(b) == 1 && is.na(b))) return(NA_real_)
  if (!is.numeric(b) || length(b) != 1 || b < 0) {
    warning("Module ", module, ": `.studyAreaExpectsBuffer` must be one number of metres >= 0; its buffer is unknown",
            call. = FALSE)
    return(NA_real_)
  }
  as.numeric(b)
}

## One row per module: whether it declares `.studyAreaExpectsBuffer`, its buffer (metres; `NA` when
## undeclared or not a valid number: unknown, not 0), and its `spatialExtent` (list column)
.studyAreaNeedsTable <- function(module, declared, buffer, spatialExtent) {
  buffer <- as.numeric(buffer)
  buffer[!declared] <- NA_real_
  data.frame(module = module, declared = declared, buffer = buffer,
             spatialExtent = I(spatialExtent), stringsAsFactors = FALSE)
}

.studyAreaNeedsFromFiles <- function(modules, path, params = list()) {
  nm <- ".studyAreaExpectsBuffer"
  rows <- list()
  todo <- unlist(modules)
  while (length(todo)) {
    m <- todo[1]; todo <- todo[-1]
    p <- Find(function(pp) file.exists(file.path(pp, m, paste0(m, ".R"))), path)
    if (is.null(p)) stop("Module ", m, " is not in ", paste(path, collapse = ", "), call. = FALSE)
    md <- moduleMetadata(module = m, path = p)
    pars <- md[["parameters"]]
    decl <- nm %in% pars[["paramName"]]
    buf <- if (decl) pars[["default"]][[match(nm, pars[["paramName"]])]]
    ## a user's value, as simInit() merges it: the module's own element, else `.globals`
    ## (which reaches only modules that declare the parameter)
    if (nm %in% names(params[[m]])) {
      decl <- TRUE
      buf <- params[[m]][[nm]]
    } else if (decl && nm %in% names(params[[".globals"]])) {
      buf <- params[[".globals"]][[nm]]
    }
    ## a parent module runs nothing itself: only its children count
    if (!length(unlist(md[["childModules"]])))
      rows[[m]] <- .studyAreaNeedsTable(m, decl, .studyAreaBufferValue(buf, m), list(md[["spatialExtent"]]))
    todo <- c(todo, setdiff(unlist(md[["childModules"]]), names(rows)))
  }
  do.call(rbind, unname(rows))
}

.studyAreaNeedsFromSim <- function(sim) {
  deps <- sim@depends@dependencies
  mods <- vapply(deps, function(d) d@name, character(1))
  decl <- vapply(mods, function(m) ".studyAreaExpectsBuffer" %in% names(sim@params[[m]]), logical(1))
  bufs <- vapply(mods, function(m) .studyAreaBufferValue(sim@params[[m]][[".studyAreaExpectsBuffer"]], m),
                 numeric(1))
  .studyAreaNeedsTable(mods, decl, bufs, lapply(deps, function(d) d@spatialExtent))
}

## The largest known buffer, the module it comes from, and the modules whose buffer is unknown
## (undeclared, or not a valid number), so the true width may be larger
.studyAreaWidth <- function(needs) {
  known <- !is.na(needs[["buffer"]])
  unknown <- needs[["module"]][!known]
  buf <- needs[["buffer"]][known]
  if (!length(buf) || max(buf) <= 0) return(list(width = 0, from = NULL, unknown = unknown))
  list(width = max(buf), from = needs[["module"]][known][which.max(buf)], unknown = unknown)
}

.studyAreaUnknownText <- function(unknown)
  paste0("the buffer needed by module(s) ", paste(unknown, collapse = ", "), " is unknown ",
         "(.studyAreaExpectsBuffer is NA, not declared, or not one number >= 0)")

## An unset `spatialExtent`: the default `terra::ext(rep(0, 4))`, NULL, NA, or an empty list
## (what moduleMetadata() gives for a module that leaves `spatialExtent` out)
.spatialExtentIsUnset <- function(e) {
  if (!length(e) || (is.atomic(e) && all(is.na(e)))) return(TRUE)
  if (isExtents(e)) return(all(as.vector(terra::ext(as.vector(e))) == 0))
  FALSE
}

## The area where every module is valid (its spatialExtent), as one SpatVector in `crs`; NULL if no module says
## `within`: a SpatVector (in `crs`) of the area that matters; a country outline is cropped to its
## extent first, so only that piece is projected and dissolved
.studyAreaValidArea <- function(spatialExtents, crs, destinationPath, within = NULL) {
  set <- Filter(Negate(.spatialExtentIsUnset), spatialExtents)
  if (!length(set)) return(NULL)
  polys <- lapply(set, function(e) {
    v <- if (is.character(e)) {
      vs <- lapply(e, function(cc) {
        g <- .countryOutline(cc, destinationPath)
        if (!is.null(within)) {
          box <- terra::as.polygons(terra::ext(terra::project(within, terra::crs(g))) + 1, crs = terra::crs(g))
          g <- terra::crop(g, box)
        }
        g
      })
      vs <- Filter(length, vs)
      if (!length(vs)) return(terra::vect(terra::ext(0, 1, 0, 1), crs = crs)[0])   # empty: the country is not near
      terra::aggregate(do.call(rbind, vs))
    } else {
      terra::vect(terra::ext(as.vector(e)), crs = "EPSG:4326")
    }
    terra::project(v, crs)
  })
  ## empty when no area near `within` is valid for every module; not by area: terra gives 0 for a
  ## polygon spanning all 360 degrees of longitude
  Reduce(function(a, b) {
    if (!length(a) || !length(b)) return(a[0])
    ab <- suppressWarnings(terra::intersect(a, b)) ## "no intersection": empty
    if (length(ab)) terra::aggregate(ab) else ab
  }, polys)
}

## A country's outline: GADM level 0 at geodata::world()'s coarsest resolution (one 0.7 MB file
## for every country, read in well under a second; borders within about 100 m of GADM's at its
## vertices). Downloaded once to `destinationPath` (default: per user), and kept in memory for the session. An error
## when it cannot be had (offline and not on disk, or no geodata): spatialExtent is a hard limit.
.countryOutline <- function(cc, destinationPath) {
  if (is.null(.pkgEnv$.worldOutlines)) .pkgEnv$.worldOutlines <- list()
  w <- .pkgEnv$.worldOutlines[[destinationPath]]
  if (is.null(w)) {
    hasGeodata <- requireNamespace("geodata", quietly = TRUE)
    w <- if (hasGeodata)
      tryCatch(geodata::world(resolution = 5, level = 0, path = destinationPath), error = function(e) NULL)
    if (is.null(w))
      stop("Could not get the outline of country '", cc, "' (",
           if (hasGeodata) "geodata::world() failed; offline?" else "the geodata package is not installed",
           "), which a module's spatialExtent needs to clip studyArea. It is a 0.7 MB download, ",
           "kept for later sessions after the first time; or supply studyArea yourself.", call. = FALSE)
    w <- terra::wrap(if (inherits(w, "PackedSpatVector")) terra::unwrap(w) else w)
    .pkgEnv$.worldOutlines[[destinationPath]] <- w
  }
  w <- terra::unwrap(w)
  w[w$GID_0 == cc]
}

## The per-user folder for country outlines: one download, not one per project
.studyAreaOutlinePath <- function() tools::R_user_dir("SpaDES.core", "cache")

## `clip = FALSE`: no clipping to the modules' spatialExtent
.studyAreaBuild <- function(studyAreaReporting, needs, destinationPath, clip = TRUE) {
  sar <- if (inherits(studyAreaReporting, "SpatVector")) studyAreaReporting else terra::vect(studyAreaReporting)
  w <- .studyAreaWidth(needs)
  ## always one dissolved feature, whatever the buffer
  sa <- terra::aggregate(if (w$width > 0) terra::buffer(sar, w$width) else sar)
  message("studyArea: studyAreaReporting plus a ", format(w$width, big.mark = ",", scientific = FALSE),
          " m buffer (",
          if (w$width > 0) paste0("largest .studyAreaExpectsBuffer, from ", w$from)
          else "no module declares a buffer above 0", ")",
          if (length(w$unknown)) paste0("; ", .studyAreaUnknownText(w$unknown)))
  valid <- if (clip) .studyAreaValidArea(needs[["spatialExtent"]], terra::crs(sar), destinationPath, within = sa)
  if (!is.null(valid) && !length(valid)) {
    warning("No part of studyAreaReporting or its buffer is where every module is valid ",
            "(their spatialExtent); studyArea is not clipped to it", call. = FALSE)
  } else if (!is.null(valid)) {
    areaSAR <- sum(terra::expanse(sar))
    outsideSAR <- terra::erase(terra::aggregate(sar), valid)
    lostSAR <- if (length(outsideSAR)) sum(terra::expanse(outsideSAR)) / areaSAR else 0
    if (lostSAR > 1e-3)
      warning(sprintf("%.1f%% of studyAreaReporting is outside the area where the modules are valid ",
                      100 * lostSAR), "(their spatialExtent); that part is not in studyArea", call. = FALSE)
    before <- sum(terra::expanse(sa))
    sa <- terra::crop(sa, valid)
    if (w$width > 0) {
      lost <- (before - sum(terra::expanse(sa))) / (before - areaSAR)
      if (lost > 1e-3)
        message(sprintf("studyArea: clipping to the modules' spatialExtent removed %.1f%% of the buffer",
                        100 * min(lost, 1)))
    }
  }

  if (inherits(studyAreaReporting, "sf")) sa <- sf::st_as_sf(sa)
  attr(sa, "buffer") <- w$width
  attr(sa, "bufferFrom") <- w$from
  sa
}

## simInit(): build or check `studyArea` from `studyAreaReporting`. Returns `objects`, with
## `studyArea` added when it was built, and an attribute "studyAreaMessage" to show at the end.
.studyAreaInSimInit <- function(sim, objects) {
  ## supplied by any route: `objects`, `inputs`, or `alreadyRun` (simInit() lists them all here)
  supplied <- sim$.userSuppliedObjNames
  hasSA <- "studyArea" %in% supplied
  hasSAR <- "studyAreaReporting" %in% supplied
  if (!hasSAR && !hasSA) return(objects)
  quiet <- .studyAreaVerbose() <= 0

  needs <- .studyAreaNeedsFromSim(sim)
  w <- .studyAreaWidth(needs)
  dPath <- .studyAreaOutlinePath()
  sar <- objects[["studyAreaReporting"]]
  if (hasSAR && !hasSA) {
    ## the user turned automatic creation off: studyArea is left to them or the modules
    if (!isTRUE(getOption("spades.studyAreaFromReporting", TRUE))) return(objects)
    makers <- Filter(function(d) "studyArea" %in% d@outputObjects[["objectName"]], sim@depends@dependencies)
    makers <- vapply(makers, function(d) d@name, character(1))
    ## no module declares a buffer: an existing project, which this leaves as it was, silently
    if (!length(makers) && !any(needs[["declared"]])) return(objects)
    why <- if (length(makers))
      paste0("module(s) ", paste(makers, collapse = ", "), " create studyArea")
    else if (is.null(sar))
      "studyAreaReporting is not loaded until after .inputObjects (it comes through `inputs` or `alreadyRun`)"
    if (!is.null(why)) {
      if (!quiet) attr(objects, "studyAreaMessage") <- paste0("studyArea is not built from studyAreaReporting: ", why, ".")
      return(objects)
    }
    objects[["studyArea"]] <- .studyAreaQuietly(.studyAreaBuild(sar, needs, dPath))
  } else if (hasSAR && hasSA) {
    ## a check only (skipped when quiet), and only when both are here; studyArea is used as supplied
    if (quiet || is.null(sar) || is.null(objects[["studyArea"]]) || w$width <= 0) return(objects)
    asVect <- function(x) if (inherits(x, "SpatVector")) x else terra::vect(x)
    ## studyArea is supplied, so nothing is built: without a country outline, check against the
    ## unclipped buffer rather than stop
    needed <- tryCatch(suppressMessages(suppressWarnings(.studyAreaBuild(sar, needs, dPath))),
                       error = function(e) {
                         message("studyArea: ", conditionMessage(e), " Coverage is checked without clipping to it.")
                         suppressMessages(suppressWarnings(.studyAreaBuild(sar, needs, dPath, clip = FALSE)))
                       })
    needed <- asVect(needed)
    sa <- asVect(objects[["studyArea"]])
    needed <- terra::project(needed, terra::crs(sa))
    outside <- terra::erase(needed, terra::aggregate(sa))
    share <- if (length(outside)) sum(terra::expanse(outside)) / sum(terra::expanse(needed)) else 0
    if (share > 1e-3)
      warning(sprintf("studyArea does not cover %.1f%% of studyAreaReporting plus the %s m buffer the modules need%s",
                      100 * share, format(w$width, big.mark = ",", scientific = FALSE),
                      if (is.null(w$from)) "" else paste0(" (from ", w$from, ")")), call. = FALSE)
  } else {
    if (w$width > 0 && !quiet)
      attr(objects, "studyAreaMessage") <- paste0(
        "You supplied studyArea. The modules in this simulation need it to include a buffer of ",
        if (length(w$unknown)) "at least " else "",
        format(w$width, big.mark = ",", scientific = FALSE), " m beyond the area you want results for ",
        "(largest .studyAreaExpectsBuffer: ", w$from, ")",
        if (length(w$unknown)) paste0("; ", .studyAreaUnknownText(w$unknown)), ". ",
        "If it does not, supply studyAreaReporting instead, or add the buffer to studyArea yourself.")
  }
  objects
}
