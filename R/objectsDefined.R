#' Report how each module declares and defaults its study areas or template rasters
#'
#' Modules name and build their spatial templates in different ways (`studyArea`,
#' `studyAreaLarge`, `studyArea_biomassParam`, `studyAreaCalibration`, `rasterToMatch`,
#' `rasterToMatch_biomassParam`, ...). These functions list, for every module of a
#' simulation, each such object the module declares in its metadata (`expectsInput()`,
#' `createsOutput()`), and every assignment to it in the module's `.inputObjects`, with the
#' conditions under which it runs. Most are the default the module makes when no one else
#' supplies the object (`if (!suppliedElsewhere(...))`); some change a supplied one, e.g.
#' reproject it.
#'
#' `objectsDefined()` does the same for any object name pattern.
#'
#' @param x A `simList`, or a list with elements `modules` and `paths` (as returned by
#'   `SpaDES.project::setupProject()`).
#' @param pattern A regular expression matched against object names.
#' @param file Optional. A `.md` file to write the report to, one table per module.
#'
#' @return A `data.table` with one row per object and assignment (an object assigned twice
#'   has two rows; one never assigned has one row with `NA` code): `module`, `objectName`,
#'   `declared` (`"expectsInput"`, `"createsOutput"`, both, or `"not declared"` for an object
#'   only assigned in `.inputObjects`), `objectClass`, `desc`, `assignedIf` (the `if`
#'   conditions around the assignment), `assignedCode` (its right-hand side), and `where`
#'   (file and line). Returned invisibly when `file` is given.
#'
#' @export
#' @rdname objectsDefined
#' @examples
#' # the sample modules that come with SpaDES.core
#' x <- list(modules = "SpaDES_sampleModules",
#'           paths = list(modulePath = system.file("sampleModules", package = "SpaDES.core")))
#' objectsDefined(x, "^landscape$")
#' studyAreasDefined(x) # none of them uses a study area
#' f <- tempfile(fileext = ".md")
#' objectsDefined(x, "^caribou$", file = f)
#' cat(readLines(f), sep = "\n")
studyAreasDefined <- function(x, file = NULL) objectsDefined(x, "^studyArea", file)

#' @export
#' @rdname objectsDefined
rasterToMatchDefined <- function(x, file = NULL) objectsDefined(x, "^rasterToMatch", file)

#' @export
#' @rdname objectsDefined
objectsDefined <- function(x, pattern, file = NULL) {
  if (is(x, "simList")) {
    modules <- unlist(unname(modules(x)))
    path <- modulePath(x)
  } else if (is.list(x) && !is.null(x[["modules"]]) && !is.null(x[["paths"]][["modulePath"]])) {
    modules <- unname(unlist(x[["modules"]]))
    path <- x[["paths"]][["modulePath"]]
  } else {
    stop("`x` must be a simList or a list with `modules` and `paths$modulePath` (e.g. from setupProject())",
         call. = FALSE)
  }
  pathOf <- function(mod) {
    has <- file.exists(file.path(path, mod, paste0(mod, ".R")))
    if (!any(has)) stop("Module ", mod, " is not in ", paste(path, collapse = ", "), call. = FALSE)
    path[which(has)[1]]
  }
  leaves <- unique(unlist(lapply(modules, function(m) .leafModules(m, pathOf(m)))))

  rows <- lapply(leaves, function(m) {
    p <- pathOf(m)
    md <- moduleMetadata(module = m, path = p, defineModuleListItems = c("inputObjects", "outputObjects"))
    ## not `declared`: inside data.table's `[` that name is the column
    decl <- .objectsDeclared(md, pattern)
    defs <- .inputObjectsDefaults(file.path(p, m), m, pattern)
    objs <- unique(c(decl$objectName, defs$objectName))
    if (!length(objs)) return(NULL)
    rbindlist(lapply(objs, function(o) {
      d <- decl[decl$objectName == o]
      f <- defs[defs$objectName == o]
      if (!nrow(f)) f <- data.table(objectName = o, assignedIf = NA_character_,
                                    assignedCode = NA_character_, where = NA_character_)
      data.table(module = m, objectName = o,
                 declared = if (nrow(d)) paste(d$declared, collapse = ", ") else "not declared",
                 objectClass = if (nrow(d)) d$objectClass[1] else NA_character_,
                 desc = if (nrow(d)) d$desc[1] else NA_character_,
                 assignedIf = f$assignedIf, assignedCode = f$assignedCode, where = f$where)
    }))
  })
  out <- rbindlist(c(list(.objectsDefinedEmpty()), rows), use.names = TRUE)
  if (!is.null(file)) {
    writeLines(.objectsDefinedMd(out, pattern), file)
    return(invisible(out))
  }
  out
}

.objectsDefinedEmpty <- function()
  data.table(module = character(), objectName = character(), declared = character(),
             objectClass = character(), desc = character(), assignedIf = character(),
             assignedCode = character(), where = character())

## Rows of a module's metadata whose objectName matches `pattern`
.objectsDeclared <- function(md, pattern) {
  one <- function(df, what) {
    df <- as.data.frame(df)
    if (!NROW(df) || is.null(df$objectName)) return(NULL)
    df <- df[grepl(pattern, df$objectName), , drop = FALSE]
    if (!nrow(df)) return(NULL)
    data.table(objectName = df$objectName, declared = what,
               objectClass = vapply(df$objectClass, paste, character(1), collapse = ", "),
               desc = vapply(df$desc, paste, character(1), collapse = " "))
  }
  rbindlist(list(data.table(objectName = character(), declared = character(),
                            objectClass = character(), desc = character()),
                 one(md$inputObjects, "expectsInput"), one(md$outputObjects, "createsOutput")))
}

## Each assignment `sim$<obj> <-` / `sim[["<obj>"]] <-` inside the module's `.inputObjects`, with
## the `if` conditions around it
.inputObjectsDefaults <- function(modDir, module, pattern) {
  files <- c(file.path(modDir, paste0(module, ".R")), dir(file.path(modDir, "R"), pattern = "\\.[Rr]$",
                                                          full.names = TRUE))
  found <- list()
  for (fl in files[file.exists(files)]) {
    exprs <- tryCatch(parse(fl, keep.source = TRUE), error = function(e) NULL)
    if (is.null(exprs)) next
    refs <- attr(exprs, "srcref")
    for (i in seq_along(exprs)) {
      e <- exprs[[i]]
      if (is.call(e) && (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
          identical(e[[2]], as.name(".inputObjects")) && !is.null(fn <- .firstFunction(e[[3]]))) {
        body <- fn[[3]]
        line0 <- if (!is.null(refs)) refs[[i]][1] else NA_integer_
        found <- c(found, .walkAssignments(body, pattern, character(), basename(fl), line0))
      }
    }
  }
  if (!length(found))
    return(data.table(objectName = character(), assignedIf = character(),
                      assignedCode = character(), where = character()))
  rbindlist(found)
}

.walkAssignments <- function(e, pattern, conds, fileName, line) {
  if (!is.call(e)) return(list())
  head <- e[[1]]
  if (identical(head, as.name("{"))) {
    refs <- attr(e, "srcref")
    out <- list()
    for (i in seq_along(e)[-1]) {
      ln <- if (!is.null(refs) && length(refs) >= i) refs[[i]][1] else line
      out <- c(out, .walkAssignments(e[[i]], pattern, conds, fileName, ln))
    }
    return(out)
  }
  if (identical(head, as.name("if"))) {
    cond <- paste(deparse(e[[2]], width.cutoff = 500L), collapse = " ")
    out <- .walkAssignments(e[[3]], pattern, c(conds, cond), fileName, line)
    if (length(e) == 4)
      out <- c(out, .walkAssignments(e[[4]], pattern, c(conds, paste0("!(", cond, ")")), fileName, line))
    return(out)
  }
  if (identical(head, as.name("<-")) || identical(head, as.name("="))) {
    nm <- .simTarget(e[[2]])
    out <- if (!is.null(nm) && grepl(pattern, nm))
      list(data.table(objectName = nm,
                      assignedIf = if (length(conds)) paste(conds, collapse = " & ") else NA_character_,
                      assignedCode = paste(deparse(e[[3]], width.cutoff = 500L), collapse = " "),
                      where = paste0(fileName, ":", line)))
    else list()
    return(c(out, .walkAssignments(e[[3]], pattern, conds, fileName, line)))
  }
  if (identical(head, as.name("function"))) return(list()) # a nested function is not .inputObjects' own code
  unlist(lapply(as.list(e)[-1], function(a) .walkAssignments(a, pattern, conds, fileName, line)),
         recursive = FALSE)
}

## `function(sim) ...`, also when wrapped, e.g. `compiler::cmpfun(function(sim) ...)` (Biomass_core)
.firstFunction <- function(e) {
  if (!is.call(e)) return(NULL)
  if (identical(e[[1]], as.name("function"))) return(e)
  for (a in as.list(e)[-1]) if (!is.null(f <- .firstFunction(a))) return(f)
  NULL
}

## The object name in `sim$name` or `sim[["name"]]`, else NULL
.simTarget <- function(lhs) {
  if (!is.call(lhs) || !identical(lhs[[2]], as.name("sim"))) return(NULL)
  if (identical(lhs[[1]], as.name("$"))) return(as.character(lhs[[3]]))
  if (identical(lhs[[1]], as.name("[[")) && is.character(lhs[[3]])) return(lhs[[3]])
  NULL
}

.objectsDefinedMd <- function(out, pattern) {
  cell <- function(x, n = 300L) {
    x <- ifelse(is.na(x), "", x)
    x <- ifelse(nchar(x) > n, paste0(substr(x, 1, n), " ..."), x)
    gsub("|", "\\|", gsub("\n", " ", x), fixed = TRUE)
  }
  code <- function(x) ifelse(nzchar(x), paste0("`", x, "`"), "")
  md <- c(paste0("# Objects matching `", pattern, "`"), "",
          paste0("One table per module: how it declares each object, and each assignment to it in ",
                 "`.inputObjects` (usually the default made when no one else supplies it)."), "")
  for (m in unique(out$module)) {
    d <- out[out$module == m]
    md <- c(md, paste0("## ", m), "",
            "| Object | Declared | Class | Description | Assigned if | Assigned code | Where |",
            "|---|---|---|---|---|---|---|",
            paste0("| `", d$objectName, "` | ", d$declared, " | ", cell(d$objectClass), " | ", cell(d$desc),
                   " | ", code(cell(d$assignedIf)), " | ", code(cell(d$assignedCode)), " | ", cell(d$where), " |"),
            "")
  }
  md
}
