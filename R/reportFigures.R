#' Arrange the figures saved during a simulation into report pages
#'
#' Every figure that [Plots()] saves is recorded in `outputs(sim)`, with the
#' simulation time it was saved at. `reportFigures()` reads that record and
#' arranges the `.png` files on a few pages, so the figures from a whole run can
#' be looked at together:
#'
#' * A figure saved at more than one time (e.g., a map every 10 years) is a time
#'   series. Each time series gets a row, with one column per save time. Rows go
#'   on as many pages as needed, `nrow` per page.
#' * A figure saved once goes on pages of `nrow` by `ncol` panels.
#'
#' Figures are grouped by their object name in `outputs(sim)`, with the save time
#' removed from its end (e.g., `vegAttr_Biomass_year_2030` and
#' `vegAttr_Biomass_year_2040` are both `vegAttr_Biomass`).
#'
#' Each time-series row is labelled on its left with its figure name; see
#' `rowLabels` to rename them or leave them out.
#'
#' The pages are saved as `.png` files and added to `outputs(sim)`. Pages from an
#' earlier call are not included in a later one. With `overwrite = TRUE`, pages
#' from an earlier call in the same folder are removed first, so no page is left
#' over from a run that had more pages.
#'
#' @param sim A `simList`, usually at the end of [spades()].
#' @param figures Optional character vector of regular expressions. Only figures
#'   whose names match one of them are included, in the order of the patterns.
#'   `NULL` (the default) includes every figure, in the order they were saved.
#' @param rowLabels Labels for the time-series rows. `TRUE` (the default) labels
#'   each row with its figure name, without the prefix all rows share (e.g.
#'   `vegAttr_`); `FALSE` leaves them out. A named character
#'   vector renames rows: `c(Biomass = "Aboveground biomass")`. Each name is
#'   matched to the figure names exactly or, if none matches exactly, as a
#'   regular expression; rows not matched keep their figure name
#'   (without the shared prefix).
#' @param path The folder for the pages. Defaults to [figurePath()].
#' @param ncol Number of columns on pages of figures saved once.
#' @param nrow Number of rows per page.
#' @param panelSize Width and height of each panel, in inches.
#' @param res Resolution of the pages, in pixels per inch.
#' @param prefix Start of the page file names.
#' @param overwrite Logical. If `TRUE` (the default), remove the pages already in
#'   `path` (files named `<prefix>_<n>.png` and `<prefix>_timeSeries_<n>.png`)
#'   before writing new ones. If `FALSE`, stop if any of them exists.
#'
#' @return The `simList`, with the pages added to `outputs(sim)`. The page files
#'   are also in the attribute `"files"`.
#'
#' @export
#' @seealso [Plots()], [outputs()], [figurePath()]
#' @examples
#' \donttest{
#' if (requireNamespace("png", quietly = TRUE)) {
#'   tmp <- tempfile()
#'   sim <- simInit(times = list(start = 1, end = 2), paths = list(outputPath = tmp))
#'   # what Plots() does for each figure it saves: write it, and record it
#'   for (t in 1:2) {
#'     time(sim) <- t
#'     f <- file.path(tmp, paste0("map_year_", t, ".png"))
#'     png(f); image(matrix(runif(100) * t, 10)); dev.off()
#'     sim <- registerOutputs(filename = f, sim = sim, objectName = paste0("map_year_", t))
#'   }
#'   sim <- reportFigures(sim)
#'   attr(sim, "files")
#'   unlink(tmp, recursive = TRUE)
#' }
#' }
reportFigures <- function(sim, figures = NULL, rowLabels = TRUE, path = figurePath(sim),
                          ncol = 3, nrow = 4, panelSize = 4, res = 150,
                          prefix = "reportFigures", overwrite = TRUE) {
  if (!requireNamespace("png", quietly = TRUE))
    stop("reportFigures() needs the png package: install.packages('png')")

  figs <- as.data.frame(outputs(sim))
  figs <- figs[grepl("\\.png$", figs$file, ignore.case = TRUE) & file.exists(figs$file) &
                 !startsWith(basename(figs$file), prefix), ]
  figs$saveTime <- as.numeric(figs$saveTime)
  noName <- is.na(figs$objectName)
  figs$objectName[noName] <- tools::file_path_sans_ext(basename(figs$file[noName]))
  figs$figure <- .figureName(figs$objectName, figs$saveTime)

  themes <- unique(figs$figure)
  if (!is.null(figures)) {
    themes <- unique(unlist(lapply(figures, grep, x = themes, value = TRUE)))
  }

  files <- character(0)
  if (length(themes)) {
    nTimes <- vapply(themes, function(x) length(unique(figs$saveTime[figs$figure == x])), 1L)
    series <- themes[nTimes > 1]
    once <- themes[nTimes == 1]
    checkPath(path, create = TRUE)
    oldPages <- list.files(path, full.names = TRUE,
                           pattern = paste0("^", prefix, "_(timeSeries_)?[0-9]+\\.png$"))
    if (length(oldPages)) {
      if (!isTRUE(overwrite))
        stop("reportFigures: pages already exist in ", path, " (", basename(oldPages[1]),
             ", ...); use overwrite = TRUE or another prefix")
      unlink(oldPages)
    }

    if (length(series)) {
      times <- sort(unique(figs$saveTime[figs$figure %in% series]))
      panels <- t(vapply(series, function(x) {       # one row per time series
        vapply(times, function(tm) {
          f <- figs$file[figs$figure == x & figs$saveTime == tm]
          if (length(f)) f[length(f)] else NA_character_
        }, "")
      }, character(length(times))))
      labels <- .rowLabels(series, rowLabels)
      pages <- split(seq_along(series), ceiling(seq_along(series) / nrow))
      for (p in seq_along(pages)) {
        f <- file.path(path, paste0(prefix, "_timeSeries_", p, ".png"))
        .reportPage(as.vector(t(panels[pages[[p]], , drop = FALSE])), length(pages[[p]]),
                    length(times), f, panelSize, res, labels = labels[pages[[p]]])
        files <- c(files, f)
      }
    }

    if (length(once)) {
      onceFiles <- vapply(once, function(x) {
        f <- figs$file[figs$figure == x]
        f[length(f)]
      }, "")
      pages <- split(seq_along(onceFiles), ceiling(seq_along(onceFiles) / (nrow * ncol)))
      for (p in seq_along(pages)) {
        f <- file.path(path, paste0(prefix, "_", p, ".png"))
        n <- length(pages[[p]])
        .reportPage(onceFiles[pages[[p]]], ceiling(n / ncol), min(n, ncol), f, panelSize, res)
        files <- c(files, f)
      }
    }
  }

  if (length(files)) {
    sim@outputs <- outputsAppend(sim@outputs, saveTime = time(sim),
                                  objectName = tools::file_path_sans_ext(basename(files)),
                                  file = files, fun = "grDevices::png")
    message("Saved report page", if (length(files) > 1) "s", ":\n  ",
            paste(files, collapse = "\n  "))
  } else {
    message("reportFigures: no saved .png figures to arrange")
  }
  attr(sim, "files") <- files
  invisible(sim)
}

## Name of a figure without its save time at the end, e.g. "map_year_2030" -> "map"
.figureName <- function(objectName, saveTime) {
  vapply(seq_along(objectName), function(i) {
    sub(paste0("([_. -]*(year|time))?[_. -]*(?<![0-9])0*",
               format(saveTime[i], scientific = FALSE), "$"),
        "", objectName[i], perl = TRUE)
  }, "")
}

## Row labels: figure names without the prefix they all share (up to its last
## separator), renamed by a named vector (exact names first, then patterns) matched
## against the original names
.rowLabels <- function(series, rowLabels) {
  if (isFALSE(rowLabels)) return(NULL)
  labels <- series
  if (length(series) > 1) {
    chars <- strsplit(series, "")
    n <- min(lengths(chars))
    same <- vapply(seq_len(n), function(i) length(unique(vapply(chars, `[`, "", i))) == 1L, logical(1))
    common <- chars[[1]][seq_len(if (all(same)) n else which(!same)[1] - 1L)]
    sep <- which(common %in% c("_", ".", "-", " "))
    if (length(sep) && all(nchar(series) > max(sep)))
      labels <- substring(series, max(sep) + 1L)
  }
  if (is.character(rowLabels) && length(rowLabels)) {
    if (is.null(names(rowLabels)) || any(!nzchar(names(rowLabels))))
      stop("rowLabels must be TRUE, FALSE, or a named character vector, ",
           "e.g. c(Biomass = \"Aboveground biomass\")")
    for (nm in names(rowLabels)) {
      hit <- if (nm %in% series) series == nm else grepl(nm, series)
      labels[hit] <- rowLabels[[nm]]
    }
  }
  labels
}

## Draw png files on one page, row by row; NA leaves a panel empty.
## With labels, a narrow column on the left holds one label per row.
.reportPage <- function(files, nrow, ncol, file, panelSize, res, labels = NULL) {
  labelWidth <- if (length(labels)) 0.5 else 0
  grDevices::png(file, width = panelSize * ncol + labelWidth, height = panelSize * nrow,
                 units = "in", res = res)
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  widths <- grid::unit(c(if (labelWidth) labelWidth, rep(panelSize, ncol)), "in")
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(nrow, length(widths),
                                                               widths = widths)))
  offset <- if (labelWidth) 1 else 0
  for (r in seq_along(labels)) {
    grid::grid.text(labels[r], rot = 90, gp = grid::gpar(fontsize = 14, fontface = "bold"),
                    vp = grid::viewport(layout.pos.row = r, layout.pos.col = 1))
  }
  for (i in seq_along(files)) {
    if (is.na(files[i])) next
    grid::grid.raster(png::readPNG(files[i]),
                      vp = grid::viewport(layout.pos.row = (i - 1) %/% ncol + 1,
                                          layout.pos.col = (i - 1) %% ncol + 1 + offset))
  }
  invisible(file)
}
