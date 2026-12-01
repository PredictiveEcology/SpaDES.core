#' Build `studyArea` from the area a user wants results for
#'
#' A module that spreads something across the landscape (fire, seeds, animals) needs the
#' area it simulates to reach past the area the user wants results for, or it gets edge
#' effects. Each module says how far with its `.studyAreaExpectsBuffer` parameter (metres;
#' `0` or `NA`: no buffer needed), and where its data are valid with its `spatialExtent`
#' metadata (a country code such as `"CAN"`, or a `SpatExtent` in longitude and latitude).
#'
#' `.studyAreaExpectsBuffer` is the module's to declare, not the user's: a value in
#' `params$.globals` or in a module's `params` is dropped with a warning. Its default may be
#' a constant or a call that needs no data (e.g. `sqrt(5e5 * 1e4)`, the side of a 500,000 ha
#' fire in metres); it is evaluated when the module file is read, before any
#' `.inputObjects`, so it cannot use objects a module prepares there.
#'
#' `studyAreaFromReporting()` buffers `studyAreaReporting` by the largest
#' `.studyAreaExpectsBuffer` of `modules`, then clips the result to the area where every
#' module's `spatialExtent` holds. A warning says if part of `studyAreaReporting` itself is
#' outside that area; a message gives the share of the buffer that clipping removed.
#'
#' [simInit()] does this itself when `objects` has `studyAreaReporting` and no `studyArea`.
#' With both, it checks that `studyArea` covers `studyAreaReporting` plus the buffer. With
#' `studyArea` only, it cannot tell whether `studyArea` is already buffered, so it ends with
#' a message saying what buffer the modules need.
#'
#' @param studyAreaReporting A `SpatVector` or `sf` polygon: the area the user wants
#'   results for.
#' @param modules Character. Module names. A parent module brings in its children.
#' @param path The module path(s); each module is looked for in each.
#' @param destinationPath Folder that country polygons (`geodata::gadm()`) are downloaded to.
#'
#' @return `studyArea`, of the same class as `studyAreaReporting`, with attributes
#'   `buffer` (metres) and `bufferFrom` (the module that needs it, or `NULL`).
#'
#' @export
#' @seealso [dotParameters], [defineModule()]
#' @examples
#' \dontrun{
#'   sar <- terra::vect("POLYGON ((-1500000 7500000, -1450000 7500000, -1450000 7550000,
#'                       -1500000 7550000, -1500000 7500000))", crs = "ESRI:102001")
#'   sa <- studyAreaFromReporting(sar, modules = c("scfm", "Biomass_core"), path = "modules")
#'   attr(sa, "buffer")
#' }
studyAreaFromReporting <- function(studyAreaReporting, modules,
                                   path = getOption("spades.modulePath"),
                                   destinationPath = getOption("reproducible.destinationPath", tempdir())) {
  needs <- .studyAreaNeedsFromFiles(modules, path)
  .studyAreaBuild(studyAreaReporting, needs, destinationPath)
}

#' @describeIn studyAreaFromReporting The largest `.studyAreaExpectsBuffer` of `modules`
#'   (metres; `0` if none), with attribute `bufferFrom`, the module it comes from.
#' @export
studyAreaBuffer <- function(modules, path = getOption("spades.modulePath")) {
  w <- .studyAreaWidth(.studyAreaNeedsFromFiles(modules, path))
  structure(w$width, bufferFrom = w$from)
}

## `.studyAreaExpectsBuffer` is read-only for users: drop it from `.globals` and from every
## module's params, with a warning, so the module's own value is used
.studyAreaBufferReadOnly <- function(params) {
  if (!is.list(params) || !length(params)) return(params)
  where <- character()
  for (nm in names(params)) {
    if (is.list(params[[nm]]) && ".studyAreaExpectsBuffer" %in% names(params[[nm]])) {
      params[[nm]][[".studyAreaExpectsBuffer"]] <- NULL
      where <- c(where, nm)
    }
  }
  if (length(where))
    warning("`.studyAreaExpectsBuffer` is set by each module, not by the user; ignoring it in params$",
            paste(where, collapse = ", params$"), call. = FALSE)
  params
}

## A declared buffer: one non-negative number, else NA with a warning
.studyAreaBufferValue <- function(b, module) {
  if (!length(b) || (length(b) == 1 && is.na(b))) return(NA_real_)
  if (!is.numeric(b) || length(b) != 1 || b < 0) {
    warning("Module ", module, ": `.studyAreaExpectsBuffer` must be one number of metres >= 0; ignoring it",
            call. = FALSE)
    return(NA_real_)
  }
  as.numeric(b)
}

## One row per module: its buffer (metres, NA if not declared) and its `spatialExtent` (list column)
.studyAreaNeedsTable <- function(module, buffer, spatialExtent) {
  data.frame(module = module, buffer = as.numeric(buffer),
             spatialExtent = I(spatialExtent), stringsAsFactors = FALSE)
}

.studyAreaNeedsFromFiles <- function(modules, path) {
  rows <- list()
  todo <- unlist(modules)
  while (length(todo)) {
    m <- todo[1]; todo <- todo[-1]
    p <- Find(function(pp) file.exists(file.path(pp, m, paste0(m, ".R"))), path)
    if (is.null(p)) stop("Module ", m, " is not in ", paste(path, collapse = ", "), call. = FALSE)
    md <- moduleMetadata(module = m, path = p)
    pars <- md[["parameters"]]
    buf <- if (".studyAreaExpectsBuffer" %in% pars[["paramName"]])
      pars[["default"]][[match(".studyAreaExpectsBuffer", pars[["paramName"]])]]
    rows[[m]] <- .studyAreaNeedsTable(m, .studyAreaBufferValue(buf, m), list(md[["spatialExtent"]]))
    todo <- c(todo, setdiff(unlist(md[["childModules"]]), names(rows)))
  }
  do.call(rbind, unname(rows))
}

.studyAreaNeedsFromSim <- function(sim) {
  deps <- sim@depends@dependencies
  mods <- vapply(deps, function(d) d@name, character(1))
  bufs <- vapply(mods, function(m) .studyAreaBufferValue(sim@params[[m]][[".studyAreaExpectsBuffer"]], m),
                 numeric(1))
  .studyAreaNeedsTable(mods, bufs, lapply(deps, function(d) d@spatialExtent))
}

## The largest buffer and the module it comes from
.studyAreaWidth <- function(needs) {
  buf <- needs[["buffer"]]
  buf[is.na(buf)] <- 0
  if (!length(buf) || max(buf) <= 0) return(list(width = 0, from = NULL))
  list(width = max(buf), from = needs[["module"]][which.max(buf)])
}

## An unset `spatialExtent`: the default `terra::ext(rep(0, 4))`, NULL, NA, or an empty list
## (what moduleMetadata() gives for a module that leaves `spatialExtent` out)
.spatialExtentIsUnset <- function(e) {
  if (!length(e) || (is.atomic(e) && all(is.na(e)))) return(TRUE)
  if (isExtents(e)) return(all(as.vector(terra::ext(as.vector(e))) == 0))
  FALSE
}

## The area where every module's data are valid, as one SpatVector in `crs`; NULL if no module says
.studyAreaValidArea <- function(spatialExtents, crs, destinationPath) {
  set <- Filter(Negate(.spatialExtentIsUnset), spatialExtents)
  if (!length(set)) return(NULL)
  polys <- lapply(set, function(e) {
    v <- if (is.character(e)) {
      if (!requireNamespace("geodata", quietly = TRUE))
        stop("A module's `spatialExtent` is a country code (", paste(e, collapse = ", "),
             "); install the geodata package to use it", call. = FALSE)
      vs <- lapply(e, function(cc) {
        g <- geodata::gadm(cc, level = 0, path = destinationPath)
        if (is.null(g)) stop("Could not download the outline of country '", cc, "' (geodata::gadm())",
                             call. = FALSE)
        if (inherits(g, "PackedSpatVector")) terra::unwrap(g) else g
      })
      terra::aggregate(do.call(rbind, vs))
    } else {
      terra::vect(terra::ext(as.vector(e)), crs = "EPSG:4326")
    }
    terra::project(v, crs)
  })
  ## not by area: terra gives 0 for a polygon spanning all 360 degrees of longitude
  Reduce(function(a, b) {
    ab <- suppressWarnings(terra::intersect(a, b)) ## "no intersection" is the error below
    if (!length(ab))
      stop("The modules' `spatialExtent`s do not overlap: no area is valid for all of them", call. = FALSE)
    terra::aggregate(ab)
  }, polys)
}

.studyAreaBuild <- function(studyAreaReporting, needs, destinationPath) {
  sar <- if (inherits(studyAreaReporting, "SpatVector")) studyAreaReporting else terra::vect(studyAreaReporting)
  w <- .studyAreaWidth(needs)
  sa <- if (w$width > 0) terra::aggregate(terra::buffer(sar, w$width)) else sar
  if (w$width > 0)
    message("studyArea: studyAreaReporting plus a ", format(w$width, big.mark = ",", scientific = FALSE),
            " m buffer (largest .studyAreaExpectsBuffer, from ", w$from, ")")

  valid <- .studyAreaValidArea(needs[["spatialExtent"]], terra::crs(sar), destinationPath)
  if (!is.null(valid)) {
    areaSAR <- sum(terra::expanse(sar))
    outsideSAR <- terra::erase(terra::aggregate(sar), valid)
    lostSAR <- if (length(outsideSAR)) sum(terra::expanse(outsideSAR)) / areaSAR else 0
    if (lostSAR > 1e-3)
      warning(sprintf("%.1f%% of studyAreaReporting is outside the area where the modules' data are valid ",
                      100 * lostSAR), "(their spatialExtent); that part is not in studyArea", call. = FALSE)
    before <- sum(terra::expanse(sa))
    sa <- terra::crop(sa, valid)
    if (w$width > 0) {
      lost <- (before - sum(terra::expanse(sa))) / (before - areaSAR)
      if (lost > 1e-3)
        message(sprintf("studyArea: clipping to the modules' spatialExtent removed %.0f%% of the buffer",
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
  hasSAR <- !is.null(objects[["studyAreaReporting"]])
  hasSA <- !is.null(objects[["studyArea"]])
  if (!hasSAR && !hasSA) return(objects)

  needs <- .studyAreaNeedsFromSim(sim)
  dPath <- getOption("reproducible.destinationPath", inputPath(sim))
  if (hasSAR && !hasSA) {
    makers <- Filter(function(d) "studyArea" %in% d@outputObjects[["objectName"]], sim@depends@dependencies)
    if (length(makers))
      warning("studyArea is built from studyAreaReporting, but module(s) ",
              paste(vapply(makers, function(d) d@name, character(1)), collapse = ", "),
              " also create studyArea and may replace it", call. = FALSE)
    objects[["studyArea"]] <- .studyAreaBuild(objects[["studyAreaReporting"]], needs, dPath)
  } else if (hasSAR && hasSA) {
    asVect <- function(x) if (inherits(x, "SpatVector")) x else terra::vect(x)
    needed <- asVect(suppressMessages(suppressWarnings(
      .studyAreaBuild(objects[["studyAreaReporting"]], needs, dPath))))
    sa <- asVect(objects[["studyArea"]])
    needed <- terra::project(needed, terra::crs(sa))
    outside <- terra::erase(needed, terra::aggregate(sa))
    share <- if (length(outside)) sum(terra::expanse(outside)) / sum(terra::expanse(needed)) else 0
    if (share > 1e-3) {
      w <- .studyAreaWidth(needs)
      warning(sprintf("studyArea does not cover %.1f%% of studyAreaReporting plus the %s m buffer the modules need%s",
                      100 * share, format(w$width, big.mark = ",", scientific = FALSE),
                      if (is.null(w$from)) "" else paste0(" (from ", w$from, ")")), call. = FALSE)
    }
  } else {
    w <- .studyAreaWidth(needs)
    if (w$width > 0)
      attr(objects, "studyAreaMessage") <- paste0(
        "You supplied studyArea. The modules in this simulation need it to include a buffer of ",
        format(w$width, big.mark = ",", scientific = FALSE), " m beyond the area you want results for ",
        "(largest .studyAreaExpectsBuffer: ", w$from, "). If it does not, supply studyAreaReporting ",
        "instead, and simInit() adds the buffer, or add the buffer to studyArea yourself.")
  }
  objects
}
