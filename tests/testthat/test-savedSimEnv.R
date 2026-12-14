test_that("the saved simList is not kept in an environment of the lazy-load database", {
  ## Serializing a source reference of the package's code reaches the environments built into its
  ## lazy-load database, and future (1.82.0) sends sys.calls() with every future. With the package
  ## installed with source references, a simList kept in one of those environments went to the
  ## worker with every future started inside an event, once per SpaDES.core frame on the stack.
  rdb <- system.file("R", "SpaDES.core.rdb", package = "SpaDES.core")
  skip_if_not(nzchar(rdb), "no lazy-load database (package not installed, e.g. load_all())")
  map <- readRDS(sub("[.]rdb$", ".rdx", rdb))
  key <- map$variables[[".savedSimEnv"]]
  expect_false(is.null(key))
  stored <- base::lazyLoadDBfetch(key, rdb, map$compressed, function(n) new.env())
  expect_false(is.environment(stored))

  ## made when the package is loaded instead
  expect_true(is.environment(savedSimEnv()))
})
