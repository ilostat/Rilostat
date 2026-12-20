test_that("native dataset versions reuse one file and preserve failed updates", {
  withr::local_envvar(ILOSTAT_BACKEND = "remote")
  root <- tempfile(); dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  calls <- 0L
  download <- function(url, path, quiet) {
    calls <<- calls + 1L
    x <- data.frame(time = "2024", obs_value = calls, best_source = c(0, 1))
    saveRDS(x, path); x
  }
  fetch <- function(version, ...) ilostat_native_dataset(root, "indicator", "TEST_A", version, download = download, ...)
  x <- fetch("20261219T0824")
  expect_equal(fetch("20261219T0824"), x)
  expect_equal(calls, 1L)
  y <- fetch("20261220T0824")
  expect_equal(calls, 2L)
  expect_equal(fetch("20261220T0824"), y)
  expect_equal(fetch("20261221T0824", cache_update = FALSE), y)
  expect_error(ilostat_native_dataset(root, "indicator", "TEST_A", "new", download = function(...) stop("failed")), "failed")
  expect_equal(fetch("20261220T0824"), y)
  expect_equal(list.files(file.path(root, "indicator"), pattern = "\\.rds$"), "TEST_A.rds")
  fetch("new", cache = FALSE)
  expect_equal(readRDS(file.path(root, "indicator", "TEST_A.rds")), y)
})

test_that("publication cycle follows Geneva midnight", {
  expect_equal(ilostat_cache_cycle(as.POSIXct("2026-12-19 23:59:59", tz = "Europe/Zurich")), "2026-12-19")
  expect_equal(ilostat_cache_cycle(as.POSIXct("2026-12-20 00:00:00", tz = "Europe/Zurich")), "2026-12-20")
})

test_that("remote variants share a single native dataset", {
  skip_on_cran()
  withr::local_envvar(ILOSTAT_BACKEND = "remote")
  root <- tempfile(); on.exit(unlink(root, recursive = TRUE), add = TRUE)
  id <- "UNE_TUNE_SEX_AGE_NB_A"
  x <- get_ilostat(id, cache_dir = root, best_source = "yes")
  path <- file.path(root, "native-v1", "indicator", paste0(id, ".rds"))
  stamp <- file.info(path)$mtime
  for (source in c("no", "all", "yes")) get_ilostat(id, cache_dir = root, best_source = source)
  expect_equal(file.info(path)$mtime, stamp)
  expect_equal(get_ilostat(id, cache_dir = root), x)
  expect_null(get_ilostat(id, cache_dir = root, back = FALSE))
  expect_true(file.exists(path))
  clean_ilostat_cache(root, cache_update = FALSE)
  expect_false(file.exists(path))
})
