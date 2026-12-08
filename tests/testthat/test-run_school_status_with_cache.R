# Tests for run_school_status_with_cache() (R/googleapi_utils.R). No live
# Google API calls — get_place_details() is mocked and every call recorded.

# Mock get_place_details(): `responses` maps place_id -> list of fields;
# anything not listed comes back as a transient error.
mock_place_details <- function(responses = list()) {
  calls <- character()
  fn <- function(place_id, google_api_key) {
    calls <<- c(calls, place_id)
    if (place_id %in% names(responses)) {
      utils::modifyList(
        list(business_status = NA_character_, google_place_name = NA_character_,
             status_reason = "success"),
        responses[[place_id]]
      )
    } else {
      list(business_status = NA_character_, google_place_name = NA_character_,
           status_reason = "transient_error")
    }
  }
  list(fn = fn, calls = function() calls)
}

local_status_env <- function(env = parent.frame()) {
  dir <- tempfile("status_cache_")
  dir.create(dir)
  withr::defer(unlink(dir, recursive = TRUE), envir = env)
  old_plan <- future::plan(future::sequential)
  withr::defer(future::plan(old_plan), envir = env)
  dir
}

run_status <- function(df, dir) {
  suppressMessages(run_school_status_with_cache(df, geo_dir = dir, google_api_key = "test"))
}

test_that("each unique place_id is looked up once, and not again on the next run", {
  dir  <- local_status_env()
  mock <- mock_place_details(list(
    A = list(business_status = "OPERATIONAL", google_place_name = "School A"),
    B = list(google_place_name = "123 Main St")  # success, but not a business
  ))
  local_mocked_bindings(get_place_details = mock$fn)

  df  <- data.frame(school_id = 1:4, place_id = c("A", "A", "B", NA))
  out <- run_status(df, dir)

  expect_equal(sort(mock$calls()), c("A", "B"))
  expect_equal(out$school_id, 1:4)
  expect_equal(out$business_status, c("OPERATIONAL", "OPERATIONAL", NA, NA))
  expect_equal(out$google_place_name, c("School A", "School A", "123 Main St", NA))
  expect_equal(out$status_reason, c("success", "success", "success", "missing_place_id"))

  run_status(df, dir)
  expect_equal(sort(mock$calls()), c("A", "B"))  # no new calls
})

test_that("callers with different place_id sets don't evict each other's cache", {
  dir  <- local_status_env()
  mock <- mock_place_details(list(
    A = list(business_status = "OPERATIONAL", google_place_name = "A"),
    B = list(business_status = "OPERATIONAL", google_place_name = "B"),
    C = list(business_status = "CLOSED_PERMANENTLY", google_place_name = "C")
  ))
  local_mocked_bindings(get_place_details = mock$fn)

  run_status(data.frame(place_id = c("A", "B")), dir)
  run_status(data.frame(place_id = c("B", "C")), dir)
  run_status(data.frame(place_id = c("A", "B")), dir)
  run_status(data.frame(place_id = c("B", "C")), dir)

  expect_equal(sort(mock$calls()), c("A", "B", "C"))
})

test_that("transient errors are retried and keep previously known values", {
  dir <- local_status_env()
  saveRDS(
    data.frame(place_id = c("A", "B"),
               business_status = c("OPERATIONAL", NA),
               google_place_name = c("Old A", NA),
               status_reason = c("transient_error", "not_available"),
               business_source = c("google", NA)),
    file.path(dir, "status_cache.rds")
  )
  mock <- mock_place_details()  # every call fails
  local_mocked_bindings(get_place_details = mock$fn)

  out <- run_status(data.frame(place_id = c("A", "B")), dir)

  expect_equal(mock$calls(), "A")  # "not_available" is final, not retried
  expect_equal(out$business_status, c("OPERATIONAL", NA))
  expect_equal(out$google_place_name, c("Old A", NA))
  expect_equal(out$status_reason, c("transient_error", "not_available"))
})

test_that("failed lookups preserve enriched input for duplicate place_ids without a cache", {
  dir <- local_status_env()
  mock <- mock_place_details()
  local_mocked_bindings(get_place_details = mock$fn)

  df <- data.frame(
    school_id = 1:2,
    place_id = c("A", "A"),
    business_status = c("OPERATIONAL", "OPERATIONAL"),
    google_place_name = c("Known School", "Known School"),
    status_reason = c("transient_error", "transient_error"),
    business_source = c("google", "google")
  )

  out <- run_status(df, dir)

  expect_equal(mock$calls(), "A")
  expect_equal(nrow(out), 2)
  expect_equal(out$school_id, 1:2)
  expect_equal(out$business_status, df$business_status)
  expect_equal(out$google_place_name, df$google_place_name)
  expect_equal(out$status_reason, df$status_reason)
  expect_equal(out$business_source, df$business_source)
  cache <- readRDS(file.path(dir, "status_cache.rds"))
  expect_equal(cache$business_status, "OPERATIONAL")
  expect_equal(cache$google_place_name, "Known School")
})

test_that("an old per-school cache is read, and pre-name caches are refreshed once", {
  dir <- local_status_env()
  # Old format: one row per school, repeated place_ids, no google_place_name.
  saveRDS(
    data.frame(school_id = 1:3, place_id = c("A", "A", "B"),
               business_status = c("OPERATIONAL", "OPERATIONAL", "OPERATIONAL")),
    file.path(dir, "status_cache.rds")
  )
  mock <- mock_place_details(list(
    A = list(business_status = "OPERATIONAL", google_place_name = "A"),
    B = list(business_status = "CLOSED_PERMANENTLY", google_place_name = "B")
  ))
  local_mocked_bindings(get_place_details = mock$fn)

  out <- run_status(data.frame(place_id = c("A", "B")), dir)
  expect_equal(sort(mock$calls()), c("A", "B"))
  expect_equal(out$google_place_name, c("A", "B"))

  cache <- readRDS(file.path(dir, "status_cache.rds"))
  expect_equal(sort(cache$place_id), c("A", "B"))

  run_status(data.frame(place_id = c("A", "B")), dir)
  expect_equal(sort(mock$calls()), c("A", "B"))
})

test_that("each place's location is saved in the cache, not added to the result (#71)", {
  dir  <- local_status_env()
  mock <- mock_place_details(list(
    A = list(business_status = "OPERATIONAL", place_lat = 42.1, place_lon = -71.2)))
  local_mocked_bindings(get_place_details = mock$fn)
  out <- run_status(tibble::tibble(school_id = 1:2, place_id = c("A", "A"),
                                   lat = c(42.1, 41.0), lon = c(-71.2, -70.0)), dir)
  expect_equal(out$business_status, c("OPERATIONAL", "OPERATIONAL"))   # nothing is judged
  expect_false(any(c("place_lat", "place_lon") %in% names(out)))
  cached <- readRDS(file.path(dir, "status_cache.rds"))
  expect_equal(c(cached$place_lat, cached$place_lon), c(42.1, -71.2))
})

test_that("an older cache without locations is read and not re-queried", {
  dir <- local_status_env()
  saveRDS(tibble::tibble(place_id = "A", business_status = "OPERATIONAL",
                         google_place_name = "A", status_reason = "success",
                         business_source = "google"),
          file.path(dir, "status_cache.rds"))
  mock <- mock_place_details()
  local_mocked_bindings(get_place_details = mock$fn)
  out <- run_status(tibble::tibble(school_id = 1L, place_id = "A"), dir)
  expect_equal(out$business_status, "OPERATIONAL")
  expect_length(mock$calls(), 0)
})
