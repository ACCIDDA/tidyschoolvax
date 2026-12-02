# Tests for the guards against a school receiving another school's place_id
# (and with it that school's NCES link and status). Modelled on MA: the
# geocoding cache held Belchertown's Cold Spring School place_id ("pB") both
# at Belchertown and, copied by name + county, at Plymouth's Cold Spring
# (#59, #61). No network calls.

plymouth   <- c(lat = 41.95, lon = -70.67)
belchertown <- c(lat = 42.28, lon = -72.40)

cold_spring_cache <- function() {
  tibble::tibble(
    school_name = c("cold spring school", "Cold Spring School", "Cold Spring Elementary School",
                    "oak school"),
    county_std  = c("plymouth", "hampshire", "plymouth", "plymouth"),
    place_id    = c("pB", "pB", "pP", "pO"),
    lat         = c(plymouth[["lat"]], belchertown[["lat"]], plymouth[["lat"]], 41.90),
    lon         = c(plymouth[["lon"]], belchertown[["lon"]], plymouth[["lon"]], -70.60)
  )
}

test_that("place_ids recorded far apart are ambiguous", {
  x <- cold_spring_cache()
  expect_equal(.ambiguous_place_ids(x$place_id, x$lat, x$lon), "pB")
  # A few hundred metres apart (address point vs. building) is fine.
  expect_length(.ambiguous_place_ids(c("p", "p"), c(41.9, 41.902), c(-70.6, -70.6)), 0)
  expect_length(.ambiguous_place_ids(c("p", NA), c(41.9, 45), c(-70.6, -70)), 0)
})

test_that("a cached place_id isn't copied onto a school somewhere else", {
  path <- file.path(withr::local_tempdir(), "geocoded_cache.rds")
  saveRDS(cold_spring_cache(), path)

  schools <- tibble::tibble(
    school_name = c("cold spring school", "oak school", "Cold Spring Elementary School"),
    county_std  = "plymouth",
    lat = c(plymouth[["lat"]], 41.9001, NA),
    lon = c(plymouth[["lon"]], -70.6001, NA)
  )

  out <- load_and_merge_cache(schools, path)
  # pB is ambiguous: not copied even though this row's own cache entry is nearby.
  expect_true(is.na(out$place_id[1]))
  # A consistent place next to the school is copied, as before.
  expect_equal(out$place_id[2], "pO")
  # A school with no coordinates of its own still takes a consistent cached place.
  expect_equal(out$place_id[3], "pP")
  expect_equal(out$lat[3], plymouth[["lat"]])
})

test_that("a consistent cached place far from the school's own coordinates isn't copied", {
  path <- file.path(withr::local_tempdir(), "geocoded_cache.rds")
  saveRDS(cold_spring_cache(), path)
  far <- tibble::tibble(school_name = "oak school", county_std = "plymouth",
                        lat = 42.50, lon = -71.50)
  out <- load_and_merge_cache(far, path)
  expect_true(is.na(out$place_id))
  expect_true(is.na(out$geo_source))
  # ...and the school keeps its own coordinates.
  expect_equal(c(out$lat, out$lon), c(42.50, -71.50))
  # Unless the threshold allows it.
  expect_equal(load_and_merge_cache(far, path, max_dist_m = 2e5)$place_id, "pO")
})

test_that("an ambiguous place_id isn't linked to an NCES school", {
  geo_dir <- withr::local_tempdir()
  saveRDS(cold_spring_cache(), file.path(geo_dir, "geocoded_cache.rds"))
  nces_ref <- tibble::tibble(
    nces_id = c("BEL", "PLY"), nces_source = "nces_ccd",
    nces_name = c("Cold Spring School", "Cold Spring Elementary School"),
    nces_names = c("Cold Spring School", "Cold Spring Elementary School"),
    lat = c(belchertown[["lat"]], plymouth[["lat"]]),
    lon = c(belchertown[["lon"]], plymouth[["lon"]]),
    last_seen = 2024L, business_status = "OPERATIONAL"
  )
  # Plymouth's school carrying Belchertown's place_id, and one with its own.
  df <- tibble::tibble(place_id = c("pB", "pP"),
                       lat = plymouth[["lat"]], lon = plymouth[["lon"]],
                       school_name = c("Cold Spring Elementary School", "Cold Spring Elementary School"))

  expect_message(out <- .nces_status_for_place_ids(c("pB", "pP"), df, geo_dir, nces_ref),
                 "1 place_id\\(s\\) skipped")
  expect_equal(out$place_id, "pP")
  expect_equal(out$nces_id, "PLY")
})
