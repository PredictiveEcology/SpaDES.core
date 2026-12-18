corePaths <- c("modulePath", "cachePath", "inputPath", "outputPath")
tmpPaths <- c("rasterPath", "scratchPath", "terraPath")
spPaths <- c(corePaths, tmpPaths)
## named paths that SpaDES.core keeps but does not use itself (e.g., set by SpaDES.project)
projPaths <- c("projectPath", "packagePath")
knownPaths <- c(spPaths, projPaths)

#' Get and set default working directories
#'
#' Wrapper functions to access the packages options for default working directories.
#' Note: there is an active binding made to `Paths`, so a user can use
#' `Paths$cachePath` for example instead of `getPaths()$cachePath`
#'
#' @param cachePath   The default local directory in which to cache simulation outputs.
#'                    If not specified, defaults to `getOption("reproducible.cachePath")`.
#'
#' @param inputPath   The default local directory in which to look for simulation inputs
#'                    If not specified, defaults to `getOption("spades.inputPath")`.
#'
#' @param modulePath  The default local directory where modules and data will be
#'                    downloaded and stored.
#'                    If not specified, defaults to `getOption("spades.modulePath")`.
#'
#' @param outputPath  The default local directory in which to save simulation outputs.
#'                    If not specified, defaults to `getOption("spades.outputPath")`.
#'
#' @param rasterPath  The default local directory in which to save transient raster files.
#'                    If not specified, defaults to
#'                    `file.path(scratchPath, "raster")`, i.e., under the `scratchPath`
#'                    given in the same call, else `getOption("spades.scratchPath")`.
#'                    *Important note:* this location may not be cleaned up automatically,
#'                    so be sure to monitor this directory and remove unnecessary temp files
#'                    that may contribute to excessive disk usage.
#'                     *This option will be deprecated in a future release.*
#'
#' @param scratchPath The default local directory in which to save transient files.
#'                    If not specified, defaults to `getOption("spades.scratchPath")`.
#'                    *Important note:* this location may not be cleaned up automatically,
#'                    so be sure to monitor this directory and remove unnecessary temp files
#'                    that may contribute to excessive disk usage.
#'
#' @param terraPath  The default local directory in which to save transient `terra` files.
#'                   If not specified, defaults to
#'                   `file.path(scratchPath, "terra")`, i.e., under the `scratchPath`
#'                   given in the same call, else `getOption("spades.scratchPath")`.
#'                   *Important note:* this location may not be cleaned up automatically,
#'                   so be sure to monitor this directory and remove unnecessary temp files
#'                   that may contribute to excessive disk usage.
#'
#' @param projectPath The project's top folder, e.g., as set by `SpaDES.project::setupProject()`.
#'                    If not specified, defaults to `getOption("spades.projectPath")`;
#'                    if that is `NULL`, it is left out.
#'
#' @param packagePath The R package library (or libraries) of the project, e.g., as set by
#'                    `SpaDES.project::setupProject()`. If not specified, defaults to
#'                    `getOption("spades.packagePath")`; if that is `NULL`, it is left out.
#'                    `setPaths()` neither creates it nor changes [.libPaths()].
#'
#' @param ... Other named paths, e.g., `figurePath = "figures"`. Any name is allowed, except
#'            one within 2 letters of a path name above (e.g., `innputPath`), which is an error.
#'            They are kept in `getOption("spades.otherPaths")` and returned by
#'            `getPaths()` and [paths()]; SpaDES.core does not create or use them.
#'
#' @return `getPaths` returns a named list of the user's default working directories.
#' `setPaths` is invoked for the side effect of setting these directories.
#'
#' @author Alex Chubaty
#' @keywords internal
#' @name setPaths
#' @rdname setPaths
#' @export
#'
#' @examples
#' \donttest{
#' getPaths() ## returns the current default working paths
#'
#' ## set individual custom paths
#' setPaths(cachePath = file.path(tempdir(), "cache"))
#' setPaths(inputPath = file.path(tempdir(), "inputs"))
#' setPaths(modulePath = file.path(tempdir(), "modules"))
#' setPaths(outputPath = file.path(tempdir(), "outputs"))
#' setPaths(scratchPath = file.path(tempdir(), "scratch"))
#'
#' ## a project's top folder, and any other named path
#' setPaths(projectPath = file.path(tempdir(), "myProject"),
#'          figurePath = file.path(tempdir(), "myProject", "figures"))
#'
#' # NOTE: on loading and attaching SpaDES.core,
#' # an active binding is made to "Paths"
#'
#' getPaths()
#' Paths ## same as getPaths() above
#' setPaths(outputPath = tempdir())
#' Paths # shows change
#' }
#'
.paths <- function() {
  if (!is.null(.getOption("spades.cachePath"))) {
    message(
      "option('spades.cachePath') is being deprecated. Please use ",
      "option('reproducible.cachePath').\n",
      "Setting option('reproducible.cachePath' = getOption('spades.cachePath'))"
    )
  }

  list(
    cachePath = .cachePathDefault(), # nolint
    inputPath = getOption("spades.inputPath"), # nolint
    modulePath = getOption("spades.modulePath"), # nolint
    outputPath = getOption("spades.outputPath"), # nolint
    rasterPath = file.path(getOption("spades.scratchPath"), "raster"), # nolint
    scratchPath = getOption("spades.scratchPath"), # nolint
    terraPath = file.path(getOption("spades.scratchPath"), "terra") # nolint
  ) |> append(.pathsOptsExtra()[c("spades.projectPath", "spades.packagePath")] |>
                setNames(projPaths) |> Filter(f = Negate(is.null))) |>
    append(getOption("spades.otherPaths"))
}

## The options that hold the paths beyond the 7 built-in ones, so a caller can restore them
.pathsOptsExtra <- function() {
  nms <- c("spades.projectPath", "spades.packagePath", "spades.otherPaths")
  lapply(setNames(nm = nms), getOption)
}

## Path names as given (exact or a unique abbreviation of a known path name) -> full names.
## A name that is not a known path but is within 2 letters of one is an error (a typo).
.resolvePathNames <- function(nms) {
  pm <- pmatch(nms, knownPaths, duplicates.ok = TRUE)
  nms[!is.na(pm)] <- knownPaths[pm[!is.na(pm)]]
  .stopIfPathTypo(nms[is.na(pm)])
  nms
}

.stopIfPathTypo <- function(nms) {
  if (!length(nms)) return(invisible())
  d <- adist(nms, knownPaths, ignore.case = TRUE)
  near <- apply(d <= 2, 1, any)
  if (any(near)) {
    closest <- knownPaths[apply(d[near, , drop = FALSE], 1, which.min)]
    stop(paste0("`", nms[near], "` is not a path name; did you mean `", closest, "`?",
                collapse = "\n"),
         "\nOther path names are allowed, but not within 2 letters of ",
         "one of: ", paste(knownPaths, collapse = ", "), call. = FALSE)
  }
  invisible()
}

# Resolve the cache path, falling back to a session-temp default.
# As of reproducible >= 3.1.1.9xxx (development), `reproducible.cachePath`
# defaults to NULL at load time and is resolved lazily by
# reproducible:::.checkCacheRepo() on first use. SpaDES.core reads the option
# directly (in setPaths() and .paths()) and passes it to checkPath(), which
# errors on NULL. This mirrors reproducible's lazy fallback so a NULL option
# still yields a usable path.
.cachePathDefault <- function() {
  cp <- .getOption("reproducible.cachePath") # nolint
  if (is.null(cp) || !nzchar(cp[1])) {
    tempPath <- getOption("reproducible.tempPath", file.path(tempdir(), "reproducible"))
    cp <- file.path(tempPath, "cache")
  }
  cp
}

#' @export
#' @rdname setPaths
getPaths <- function() {
  return(.paths())
}

#' @export
#' @rdname setPaths
Paths <- .paths()

#' @param silent Logical. Should the messaging occur.
#'
#' @export
#' @importFrom reproducible checkPath
#' @importFrom utils adist
#' @rdname setPaths
setPaths <- function(cachePath, inputPath, modulePath, outputPath, rasterPath, scratchPath,
                     terraPath, projectPath, packagePath, ..., silent = FALSE) {
  otherPaths <- list(...)
  if (length(otherPaths)) {
    if (is.null(names(otherPaths)) || !all(nzchar(names(otherPaths))))
      stop("every path passed to setPaths() must be named", call. = FALSE)
    .stopIfPathTypo(names(otherPaths))
    otherPaths <- lapply(otherPaths, normPath)
  }
  if (!missing(projectPath) && !is.null(projectPath))
    projectPath <- normPath(checkPath(projectPath, create = TRUE))
  if (!missing(packagePath) && !is.null(packagePath))
    packagePath <- normPath(packagePath)
  defaults <- list(
    CP = FALSE,
    IP = FALSE,
    MP = FALSE,
    OP = FALSE,
    RP = FALSE,
    SP = FALSE,
    TP = FALSE
  )
  if (missing(cachePath)) {
    cachePath <- .cachePathDefault() # nolint
    defaults$CP <- TRUE
  }
  if (missing(inputPath)) {
    inputPath <- getOption("spades.inputPath") # nolint
    defaults$IP <- TRUE
  }
  if (missing(modulePath)) {
    modulePath <- getOption("spades.modulePath") # nolint
    defaults$MP <- TRUE
  }
  if (missing(outputPath)) {
    outputPath <- getOption("spades.outputPath") # nolint
    defaults$OP <- TRUE
  }
  ## scratchPath first: the rasterPath and terraPath defaults live under the NEW scratchPath,
  ## not the one currently in the option
  if (missing(scratchPath)) {
    scratchPath <- getOption("spades.scratchPath") # nolint
    defaults$SP <- TRUE
  }
  if (missing(rasterPath)) {
    ## TODO: deprecate
    rasterPath <- file.path(scratchPath, "raster") # nolint
    defaults$RP <- TRUE
  }
  if (missing(terraPath)) {
    terraPath <- file.path(scratchPath, "terra") # nolint
    defaults$TP <- TRUE
  }

  allDefault <- all(unlist(defaults)) && missing(projectPath) && missing(packagePath) &&
    !length(otherPaths)

  originalPaths <- .paths()
  newPaths <- lapply(
    list(
      cachePath = cachePath,
      inputPath = inputPath,
      modulePath = modulePath,
      outputPath = outputPath,
      rasterPath = rasterPath,
      scratchPath = scratchPath,
      terraPath = terraPath
    ),
    checkPath,
    create = TRUE
  )
  newPaths <- as.list(normPath(newPaths))

  ## set the new paths via options
  options(
    rasterTmpDir = newPaths$rasterPath,
    reproducible.cachePath = cachePath,
    reproducible.inputPath = inputPath,
    spades.inputPath = inputPath,
    spades.modulePath = unlist(modulePath),
    spades.outputPath = outputPath,
    spades.scratchPath = scratchPath
  )
  if (!missing(projectPath)) options(spades.projectPath = projectPath)
  if (!missing(packagePath)) options(spades.packagePath = packagePath)
  if (length(otherPaths))
    options(spades.otherPaths = modifyList(as.list(getOption("spades.otherPaths")), otherPaths))

  if (requireNamespace("terra", quietly = TRUE)) {
    terra::terraOptions(tempdir = terraPath)
  }

  ## message the user
  modPaths <- if (length(modulePath) > 1) {
    paste0("c('", paste(normPath(modulePath), collapse = "', '"), "')")
  } else {
    normPath(modulePath)
  }

  if (!silent) {
    if (!allDefault) {
      message(
        "Setting:\n",
        "  options(\n",
        if (!defaults$CP) paste0("    reproducible.cachePath = '", normPath(cachePath), "'\n"),
        if (!defaults$IP) paste0("    spades.inputPath = '", normPath(inputPath), "'\n"),
        if (!defaults$OP) paste0("    spades.outputPath = '", normPath(outputPath), "'\n"),
        if (!defaults$MP) paste0("    spades.modulePath = '", modPaths, "'\n"),
        if (!defaults$SP) paste0("    spades.scratchPath = '", normPath(scratchPath), "'\n"),
        if (!missing(projectPath) && !is.null(projectPath))
          paste0("    spades.projectPath = '", projectPath, "'\n"),
        if (!missing(packagePath) && !is.null(packagePath))
          paste0("    spades.packagePath = c('", paste(packagePath, collapse = "', '"), "')\n"),
        if (length(otherPaths))
          paste0("    spades.otherPaths: ", paste(names(otherPaths), collapse = ", "), "\n"),
        "  )"
      )
    }

    if (any(unlist(defaults))) {
      message(
        "Paths set to:\n",
        "  options(\n",
        "    rasterTmpDir = '", normPath(rasterPath), "'\n",
        "    reproducible.cachePath = '", normPath(cachePath), "'\n",
        "    spades.inputPath = '", normPath(inputPath), "'\n",
        "    spades.outputPath = '", normPath(outputPath), "'\n",
        "    spades.modulePath = '", modPaths, "'\n", # normPath'ed above
        "    spades.scratchPath = '", normPath(scratchPath), "'\n",
        "  )\n",
        "  terra::terraOptions(tempdir = '", normPath(terraPath), "')"
      )
    }
  }

  return(invisible(originalPaths))
}

#' Make file-backed objects portable across machines/users
#'
#' Sets `options(reproducible.fileBackedAnchors = paths)` so that file-backed
#' objects (e.g. a \pkg{terra} `SpatRaster`) cached during a `simInit()` /
#' `spades()` run are stored *relative* to a named, machine-independent project
#' anchor (`cachePath`, `inputPath`, `outputPath`, `modulePath`, ...) and can
#' therefore be restored under the equivalent anchor on another machine or user
#' account — for example when retrieved from a shared cloud cache. See the
#' `reproducible.fileBackedAnchors` entry in `reproducible::reproducibleOptions()`.
#'
#' It is deliberately a no-op when the option is already set (by the user, or by
#' an outer/enclosing run), so an explicit setting always wins. When it does set
#' the option it returns `TRUE` invisibly; the caller is then responsible for
#' restoring the previous (`NULL`) value, typically via `on.exit()`.
#'
#' @param paths A named list of project paths, e.g. `paths(sim)` / `getPaths()`.
#' @return Invisibly, `TRUE` if this call set the option, otherwise `FALSE`.
#' @keywords internal
#' @noRd
.useFileBackedAnchors <- function(paths) {
  if (is.null(getOption("reproducible.fileBackedAnchors")) &&
      length(paths) && !is.null(names(paths))) {
    options(reproducible.fileBackedAnchors = paths)
    return(invisible(TRUE))
  }
  invisible(FALSE)
}

#' Find the project root directory
#'
#' Searches upward from `path` for an RStudio project file (a `.Rproj` whose
#' first line is `Version: `) or a git repository (a `.git` directory, or a
#' `.git` file pointing elsewhere, as used by worktrees and submodules),
#' falling back on `path` itself when neither is found.
#'
#' @details
#' This uses \pkg{rprojroot} when it is available. \pkg{rprojroot} is in
#' `Suggests`, so when it is not installed this simply returns `path`, which is
#' the same answer the fallback gives.
#'
#' @param path The directory to search upward from. Defaults to [getwd()].
#'
#' @return An absolute path to the project root, or `path` if no project marker
#'   is found above it.
#'
#' @export
#' @rdname findProjectPath
#'
#' @examples
#' findProjectPath()                 # the project the session is working in
#' findProjectPath(tempdir())        # no markers above tempdir(); returns it
findProjectPath <- function(path = getwd()) {
  ## NOTE: deliberately NOT using rprojroot::from_wd as one of the OR'd
  ## criteria. Its test function is `function(path) TRUE`, so it matches the
  ## starting directory immediately and short-circuits the search, making this
  ## return `path` unconditionally. The starting directory is the *fallback*,
  ## which the tryCatch below provides.
  if (!.hasRprojroot())
    return(path)

  tryCatch(
    rprojroot::find_root(rprojroot::is_rstudio_project | rprojroot::is_git_root,
                         path = path),
    error = function(e) path
  )
}

## Whether rprojroot is available. A seam so the Suggests-absent path can be
## tested without mocking base::requireNamespace(), which would replace it
## process-wide for the duration of the block.
.hasRprojroot <- function() requireNamespace("rprojroot", quietly = TRUE)
