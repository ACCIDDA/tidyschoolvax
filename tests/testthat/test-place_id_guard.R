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

test_that("ambiguity is the largest distance between recorded points, not a bounding box", {
  # Equilateral triangle with ~800 m sides: every pair is within 1 km, but the
  # bounding box's diagonal is ~1.06 km.
  lat0 <- 42; dlat <- 800 / 111195; dlon <- 800 / (111195 * cos(lat0 * pi / 180))
  lat <- c(lat0, lat0, lat0 + dlat * sqrt(3) / 2)
  lon <- c(-71, -71 + dlon, -71 + dlon / 2)
  expect_length(.ambiguous_place_ids(rep("p", 3), lat, lon), 0)
  # Add a fourth point 2 km away and it is ambiguous.
  expect_equal(.ambiguous_place_ids(rep("p", 4), c(lat, lat0 + 2 * 2000 / 111195),
                                    c(lon, -71)), "p")
})

test_that("a cached place_id isn't copied onto a school somewhere else", {
  path <- file.path(withr::local_tempdir(), "geocoded_cache.parquet")
  .write_cache_table(cold_spring_cache(), path)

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

test_that("a school without coordinates keeps the cached location but not an ambiguous place_id", {
  path <- file.path(withr::local_tempdir(), "geocoded_cache.parquet")
  .write_cache_table(cold_spring_cache(), path)
  # Plymouth's own cache row: right coordinates, Belchertown's place_id (pB).
  no_coords <- tibble::tibble(school_name = "cold spring school", county_std = "plymouth")
  out <- load_and_merge_cache(no_coords, path)
  expect_true(is.na(out$place_id))
  expect_equal(c(out$lat, out$lon), unname(plymouth))
})

test_that("a consistent cached place far from the school's own coordinates isn't copied", {
  path <- file.path(withr::local_tempdir(), "geocoded_cache.parquet")
  .write_cache_table(cold_spring_cache(), path)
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

test_that("a far cached row's address isn't copied either, but a school without coordinates gets it", {
  cache <- cold_spring_cache()
  cache$formatted_address <- c("1 Plymouth Rd", "1 Belchertown Rd", "2 Plymouth Rd", "3 Oak St")
  path <- file.path(withr::local_tempdir(), "geocoded_cache.parquet")
  .write_cache_table(cache, path)

  far <- tibble::tibble(school_name = "oak school", county_std = "plymouth",
                        lat = 42.50, lon = -71.50)
  out <- load_and_merge_cache(far, path)
  expect_true(is.na(out$formatted_address))
  expect_equal(c(out$lat, out$lon), c(42.50, -71.50))

  near <- tibble::tibble(school_name = "oak school", county_std = "plymouth",
                         lat = 41.9001, lon = -70.6001)
  expect_equal(load_and_merge_cache(near, path)$formatted_address, "3 Oak St")

  no_coords <- tibble::tibble(school_name = "oak school", county_std = "plymouth")
  expect_equal(load_and_merge_cache(no_coords, path)$formatted_address, "3 Oak St")
})

test_that("NCES links follow each school's own location, not every cached one", {
  geo_dir <- withr::local_tempdir()
  .write_cache_table(cold_spring_cache(), file.path(geo_dir, "geocoded_cache.parquet"))
  nces_ref <- tibble::tibble(
    nces_id = c("BEL", "PLY"), nces_source = "nces_ccd",
    nces_name = c("Cold Spring School", "Cold Spring Elementary School"),
    nces_names = c("Cold Spring School", "Cold Spring Elementary School"),
    lat = c(belchertown[["lat"]], plymouth[["lat"]]),
    lon = c(belchertown[["lon"]], plymouth[["lon"]]),
    last_seen = 2024L, business_status = "OPERATIONAL"
  )
  link <- function(df) suppressMessages(.nces_status_for_place_ids(unique(df$place_id), df, geo_dir, nces_ref))

  # Belchertown's school keeps its link even though the cache also has pB at Plymouth.
  bel <- tibble::tibble(place_id = "pB", lat = belchertown[["lat"]], lon = belchertown[["lon"]],
                        school_name = "Cold Spring School")
  expect_equal(link(bel)$nces_id, "BEL")

  # A Plymouth school still carrying pB links by its own location: Plymouth's school.
  ply <- tibble::tibble(place_id = "pB", lat = plymouth[["lat"]], lon = plymouth[["lon"]],
                        school_name = "Cold Spring Elementary School")
  expect_equal(link(ply)$nces_id, "PLY")

  # Both in one run, sharing pB at two places: neither is linked.
  both <- dplyr::bind_rows(bel, ply)
  expect_message(out <- .nces_status_for_place_ids("pB", both, geo_dir, nces_ref),
                 "1 place_id\\(s\\) skipped")
  expect_equal(nrow(out), 0)

  # A place_id the caller has no coordinates for still uses the cache (pP: Plymouth).
  only_id <- tibble::tibble(place_id = "pP", school_name = "Cold Spring Elementary School")
  expect_equal(link(only_id)$nces_id, "PLY")
})

test_that("a school's anchor location is its first row that has coordinates", {
  geo_dir <- withr::local_tempdir()
  .write_cache_table(cold_spring_cache(), file.path(geo_dir, "geocoded_cache.parquet"))
  nces_ref <- tibble::tibble(
    nces_id = c("BEL", "PLY"), nces_source = "nces_ccd",
    nces_name = c("Cold Spring School", "Cold Spring Elementary School"),
    nces_names = c("Cold Spring School", "Cold Spring Elementary School"),
    lat = c(belchertown[["lat"]], plymouth[["lat"]]),
    lon = c(belchertown[["lon"]], plymouth[["lon"]]),
    last_seen = 2024L, business_status = "OPERATIONAL"
  )
  # The first row for pB has no location, the second does (Belchertown): the
  # cached pB at Plymouth is still recognised as far away and dropped.
  rows <- tibble::tibble(place_id = "pB", lat = c(NA, belchertown[["lat"]]),
                         lon = c(NA, belchertown[["lon"]]), school_name = "Cold Spring School")
  out <- suppressMessages(.nces_status_for_place_ids("pB", rows, geo_dir, nces_ref))
  expect_equal(out$nces_id, "BEL")
})

test_that("cached names for a school's own place still count toward its NCES link", {
  geo_dir <- withr::local_tempdir()
  # Two sources name the place the way NCES does; the vaccination record doesn't.
  .write_cache_table(tibble::tibble(
    school_name = c("Cold Spring Elementary School", "Cold Spring Elementary School Plymouth"),
    county_std = "plymouth", place_id = "pQ",
    lat = plymouth[["lat"]] + c(0, 0.0005), lon = plymouth[["lon"]]
  ), file.path(geo_dir, "geocoded_cache.parquet"))
  nces_ref <- tibble::tibble(
    nces_id = "PLY", nces_source = "nces_ccd",
    nces_name = "Cold Spring Elementary School", nces_names = "Cold Spring Elementary School",
    lat = plymouth[["lat"]], lon = plymouth[["lon"]],
    last_seen = 2024L, business_status = "OPERATIONAL"
  )
  df <- tibble::tibble(place_id = "pQ", lat = plymouth[["lat"]], lon = plymouth[["lon"]],
                       school_name = "Plymouth Annex")
  link <- function(d) suppressMessages(.nces_status_for_place_ids(unique(d$place_id), d, geo_dir, nces_ref))
  expect_equal(link(df)$nces_id, "PLY")
  # Without the cached names the record's own name doesn't match.
  expect_equal(nrow(link(dplyr::mutate(df, place_id = "pNew"))), 0)
})
