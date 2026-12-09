utils::globalVariables(c(
  ".", "keepBasedOnRedundantInequalities", "inequality", "verbose", "inequality",
  ## data.table columns inside Require's getVersionOnRepos(), copied into this namespace below
  "..apCachedCols", ".N", "N", "VersionOK", "i.VersionOnRepos", "repoLocation", "versionSpec"
))

## non-exported imports from other packages -------------------------------------

.message <- getFromNamespace(".message", "reproducible") ## envir for messages + message-funs
.message$futureMessage <- paste0(
  "To use 'spades.memoryUseInterval', packages 'future' and 'future.callr' must be installed:\n",
  "  install.packages(c('future', 'future.callr'))"
)
.message$quickPlotNotDeclared <- function(module, fns, filename) {
  paste0("Module '", module, "' uses ", paste(fns, collapse = ", "),
         " from quickPlot, but does not list \"quickPlot\" in its reqdPkgs. SpaDES.core no ",
         "longer attaches quickPlot, so it is loaded for this module for now; add \"quickPlot\" ",
         "to reqdPkgs in ", filename, ". This will stop working in a future version of SpaDES.core.")
}

## TODO: why aren't these properly exported if intended for use?
## see <https://github.com/PredictiveEcology/Require/issues/105>
## and <https://github.com/PredictiveEcology/reproducible/issues/389>
on.exit2 <- getFromNamespace("on.exit2", "reproducible")
compareVersion2 <- getFromNamespace("compareVersion2", "Require")
extractInequality <- getFromNamespace("extractInequality", "Require")
GETWauthThenNonAuth <- getFromNamespace("GETWauthThenNonAuth", "Require")
getGitCredsToken <- getFromNamespace("getGitCredsToken", "Require")
trimRedundancies <- getFromNamespace("trimRedundancies", "Require")
toPkgDTFull <- getFromNamespace("toPkgDTFull", "Require")
getVersionOnRepos <- getFromNamespace("getVersionOnRepos", "Require")
## isAre() and singularPlural() are vendored into R/helpers.R instead

getDrv <- getFromNamespace("getDrv", "reproducible")
isWindows <- getFromNamespace("isWindows", "reproducible")
isAbsolutePath <- getFromNamespace("isAbsolutePath", "reproducible")
isRaster <- getFromNamespace("isRaster", "reproducible")
.isSpat <- getFromNamespace(".isSpat", "reproducible")
layerNamesDelimiter <- getFromNamespace("layerNamesDelimiter", "reproducible")
.addTagsRepo <- getFromNamespace(".addTagsRepo", "reproducible")
._prepInputsMetadata <- getFromNamespace("._prepInputsMetadata", "reproducible")
# .txtNoPrefix <- getFromNamespace(".txtNoPrefix", "reproducible")
cacheId <- getFromNamespace("cacheId", "reproducible")
showCacheFast <- getFromNamespace("showCacheFast", "reproducible")
makeAbsolute <- getFromNamespace("makeAbsolute", "reproducible")
useDBI <- getFromNamespace("useDBI", "reproducible")
withLockFile <- getFromNamespace("withLockFile", "reproducible")
CacheTagLockFile <- getFromNamespace("CacheTagLockFile", "reproducible")

## re-exported functions --------------------------------------------------------

#' @importFrom reproducible paddedFloatToChar
#' @export
reproducible::paddedFloatToChar

#' @importFrom reproducible padYears
#' @export
reproducible::padYears
