test_that("write_pipeline_table() writes exactly one file in the requested format", {
  skip_if_not_installed("arrow")
  d <- withr::local_tempdir()
  x <- data.frame(id = 1:3, zip = c("02134", "53545", "10001"), v = c(1.5, NA, 3))

  for (fmt in c("parquet", "csv", "rds")) {
    path <- write_pipeline_table(x, file.path(d, paste0("t_", fmt)), fmt)
    expect_equal(basename(path), paste0("t_", fmt, ".", fmt))
    expect_true(file.exists(path))
  }
  expect_equal(length(list.files(d, pattern = "^t_parquet")), 1L)
  expect_error(write_pipeline_table(x, file.path(d, "bad"), "xlsx"))
})

test_that("Parquet round trip keeps column types, including text ZIP codes", {
  skip_if_not_installed("arrow")
  d <- withr::local_tempdir()
  x <- data.frame(id = 1:3, zip = c("02134", "53545", "10001"), v = c(1.5, NA, 3),
                  stringsAsFactors = FALSE)
  write_pipeline_table(x, file.path(d, "t"))
  back <- read_pipeline_table(file.path(d, "t"))
  expect_identical(back$id, x$id)
  expect_identical(back$zip, x$zip)
  expect_equal(back$v, x$v)
})

test_that("read_pipeline_table() prefers Parquet, falls back to RDS, and ignores CSV by default", {
  skip_if_not_installed("arrow")
  d <- withr::local_tempdir()
  stem <- file.path(d, "t")
  expect_error(read_pipeline_table(stem), "No .parquet or .rds")

  readr::write_csv(data.frame(a = 1), paste0(stem, ".csv"))
  expect_error(read_pipeline_table(stem), "No .parquet or .rds")
  expect_equal(nrow(read_pipeline_table(stem, allow_csv = TRUE)), 1L)

  saveRDS(data.frame(a = 1:2), paste0(stem, ".rds"))
  expect_equal(nrow(read_pipeline_table(stem)), 2L)

  write_pipeline_table(data.frame(a = 1:3), stem, "parquet")
  expect_equal(nrow(read_pipeline_table(stem)), 3L)
})

test_that("read_cleaned_data() keeps ZIP codes as text and counts as integers", {
  d <- withr::local_tempdir()
  x <- data.frame(school_id = 1:2, year = 2024L, enrollment = c(50L, 60L),
                  current = c(45L, 55L), med_exempt = c(1L, NA), rel_exempt = c(2L, 3L),
                  zip = c("53545", "54301"), lat = c(42.1, 43.2), lon = c(-71.1, -89.0),
                  excluded_note = NA_character_)
  readr::write_csv(x, file.path(d, "cleaned_data.csv"))

  plain <- readr::read_csv(file.path(d, "cleaned_data.csv"), show_col_types = FALSE)
  expect_true(is.numeric(plain$zip))                       # guessed as a number

  typed <- read_cleaned_data(file.path(d, "cleaned_data.csv"))
  expect_identical(typed$zip, c("53545", "54301"))
  expect_true(is.integer(typed$school_id))
  expect_true(is.integer(typed$enrollment))
  expect_type(typed$excluded_note, "character")
})

test_that("read_cleaned_data() keeps leading zeros in ZIP codes", {
  d <- withr::local_tempdir()
  x <- data.frame(school_id = 1L, year = 2024L, zip = "02134")
  readr::write_csv(x, file.path(d, "cleaned_data.csv"))
  expect_identical(read_cleaned_data(file.path(d, "cleaned_data.csv"))$zip, "02134")
})

test_that("read_cleaned_data() reads tables that lack some of the known columns without warning", {
  d <- withr::local_tempdir()
  readr::write_csv(data.frame(school_id = 1L, exclusion_reason = "zero_enrollment"),
                   file.path(d, "excluded.csv"))
  expect_no_warning(x <- read_cleaned_data(file.path(d, "excluded.csv")))
  expect_identical(x$exclusion_reason, "zero_enrollment")
})


# ---- caches that cost API requests to rebuild --------------------------------------

test_that("cache tables round-trip as Parquet, nested Google columns included", {
  skip_if_not_installed("arrow")
  path <- file.path(tempfile("cache_"), "geocoded_cache.parquet")
  x <- tibble::tibble(
    school_name = c("A", "B"), place_id = c("p1", NA), lat = c(40.1, NA),
    types = list(c("school", "point_of_interest"), NULL),
    address_components = list(
      tibble::tibble(long_name = "1 Main", short_name = "1 Main", types = list("street_number")),
      NULL)
  )
  .write_cache_table(x, path)
  expect_true(file.exists(path))
  expect_false(file.exists(paste0(path, ".tmp")))
  y <- .read_cache_table(path)
  expect_s3_class(y, "tbl_df")
  expect_equal(y$place_id, x$place_id)
  expect_equal(y$lat, x$lat)
  expect_equal(y$types[[1]], x$types[[1]])
  expect_false(inherits(y$types, "arrow_list"))
  expect_equal(y$address_components[[1]]$long_name, "1 Main")
  # a fresh API result (plain lists) binds onto a cache read back from disk
  expect_equal(nrow(dplyr::bind_rows(x, y)), 4L)
})

test_that("a legacy .rds cache is read, and replaced by Parquet on the next write", {
  skip_if_not_installed("arrow")
  dir <- tempfile("cache_"); dir.create(dir)
  path <- file.path(dir, "status_cache.parquet")
  saveRDS(data.frame(place_id = "p1", business_status = "OPERATIONAL"),
          file.path(dir, "status_cache.rds"))
  expect_true(.cache_exists(path))
  expect_equal(.read_cache_table(path)$place_id, "p1")

  .write_cache_table(data.frame(place_id = c("p1", "p2")), path)
  expect_true(file.exists(path))
  expect_false(file.exists(file.path(dir, "status_cache.rds")))   # one file per table
  expect_equal(.read_cache_table(path)$place_id, c("p1", "p2"))
})

test_that("a missing cache reads as NULL", {
  path <- file.path(tempfile("cache_"), "none.parquet")
  expect_false(.cache_exists(path))
  expect_null(.read_cache_table(path))
  expect_null(.read_progress(path))
})

test_that("geocoding progress round-trips by chunk, and a legacy RDS is still read", {
  skip_if_not_installed("arrow")
  dir <- tempfile("cache_"); dir.create(dir)
  path <- file.path(dir, "geocoding_progress.parquet")
  res <- list("2" = tibble::tibble(school_name = c("C", "D"), lat = c(1, 2)),
              "5" = tibble::tibble(school_name = "E", lat = 3))
  .write_progress(res, path)
  back <- .read_progress(path)
  expect_equal(back$processed_chunks, c(2L, 5L))
  expect_equal(names(back$results_list), c("2", "5"))
  expect_equal(back$results_list[["2"]]$school_name, c("C", "D"))
  expect_false(".chunk" %in% names(back$results_list[["5"]]))

  legacy <- file.path(dir, "old", "geocoding_progress.parquet"); dir.create(dirname(legacy))
  saveRDS(list(processed_chunks = 1:2, results_list = list(a = 1)),
          file.path(dirname(legacy), "geocoding_progress.rds"))
  expect_equal(.read_progress(legacy)$processed_chunks, 1:2)
})
