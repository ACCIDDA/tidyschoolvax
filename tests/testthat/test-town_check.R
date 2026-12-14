# Tests for step 2's town check (#59, #61 item 6b). Town boundaries are small
# squares around real MA town centres, so no Census downloads.

toy_towns <- function() {
  sq <- function(lat, lon, h = 0.02) {
    sf::st_polygon(list(rbind(c(lon - h, lat - h), c(lon + h, lat - h), c(lon + h, lat + h),
                              c(lon - h, lat + h), c(lon - h, lat - h))))
  }
  x <- sf::st_sf(
    town = c("abington", "mattapoisett", "hanover", "plymouth"),
    geometry = sf::st_sfc(sq(42.10, -70.94), sq(41.66, -70.81), sq(42.11, -70.81),
                          sq(41.95, -70.67), crs = 4326)
  )
  sf::st_transform(x, 5070)
}

test_that("town names normalize to one form", {
  expect_equal(.normalize_town(c("Plymouth", "PLYMOUTH town", "Town of Plymouth",
                                 "Barnstable Town", "Hyannis CDP", " ", NA)),
               c("plymouth", "plymouth", "plymouth", "barnstable", "hyannis", NA, NA))
})

test_that("a school agrees with a town it's in or near, and not with one far away", {
  towns <- toy_towns()
  agree <- .town_agrees(
    record_town = c("Abington", "Abington", "Abington", "Dorchester", "Abington", NA),
    lat = c(42.10, 42.13, 41.66, 42.10, NA, 42.10),
    lon = c(-70.94, -70.94, -70.81, -70.94, NA, -70.94),
    ref_town = c(NA, NA, NA, NA, "Mattapoisett", NA),
    towns = towns
  )
  expect_equal(agree, c(TRUE,   # inside
                        TRUE,   # just outside, within 2 km
                        FALSE,  # Mattapoisett's school for an Abington record
                        NA,     # not a Census town: no evidence
                        FALSE,  # no coordinates: compare the school's own town
                        NA))    # no record town
  expect_true(all(is.na(.town_agrees("Abington", 42.1, -70.94, NA, towns = NULL))))
  # Same town name on both sides wins over coordinates placed elsewhere.
  expect_true(.town_agrees("Plymouth", 41.66, -70.81, "PLYMOUTH", towns))
})

test_that("matches outside the record's town are rejected and reported", {
  records <- tibble::tibble(orig_id = c("1", "2"), school_name_std = "center elementary",
                            town_vacc = c("abington", "hanover"))
  master <- tibble::tibble(school_id = 10L, school_name = "Center Elementary",
                           city = "Abington", lat = 42.10, lon = -70.94)
  matches <- tibble::tibble(orig_id_1 = c("1", "2"), orig_id_2 = c("10", "10"),
                            match_cols = "x")
  out <- .filter_matches_by_town(matches, records, master, toy_towns(), "fuzzy")
  expect_equal(out$kept$orig_id_1, "1")
  expect_equal(out$rejected$record_town, "hanover")
  expect_equal(out$rejected$matched_town, "Abington")
  expect_equal(out$rejected$stage, "fuzzy")

  # No town on the records, or no boundaries: nothing is rejected.
  expect_equal(nrow(.filter_matches_by_town(matches, records[-3], master, NULL, "fuzzy")$kept), 2)
  expect_equal(nrow(.filter_matches_by_town(matches, records["orig_id"], master,
                                            toy_towns(), "fuzzy")$kept), 2)
})

test_that("records in different towns with the same name stay separate schools", {
  kinder <- tibble::tibble(
    vacc_data_id = 1:3, school_name_std = "center elementary", county_std = "plymouth",
    school_type = "public", school_level = "elementary", level_code = "e",
    school_name = "Center Elementary", year_source = "2020-2021",
    town_vacc = c("abington", "hanover", "mattapoisett")
  )
  suppressMessages(utils::capture.output(with_town <- build_kinder_unique_schools(kinder, n_years_data = 1)))
  suppressMessages(utils::capture.output(without <- build_kinder_unique_schools(kinder[, names(kinder) != "town_vacc"], 1)))
  expect_equal(nrow(with_town), 3)
  expect_equal(nrow(without), 1)
})

test_that("step 2 matches same-named schools to the record's own town", {
  tmp <- withr::local_tempdir()
  dirs <- file.path(tmp, c("geo", "review", "temp"))
  for (d in dirs) dir.create(d)
  real_cascade <- run_matching_cascade
  captured_passes <- NULL
  local_mocked_bindings(
    run_matching_cascade = function(...) {
      captured_passes <<- list(...)$passes
      real_cascade(...)
    },
    geocode_original_then_std = function(df, ...) {
      df$place_id <- rep(NA_character_, nrow(df)); df$geocode_name_used <- rep("original", nrow(df)); df
    },
    add_google_name_variants = function(df, ...) df,
    run_full_geocoding = function(unique_schools, ...) {
      u <- unique_schools
      for (col in c("place_id", "formatted_address")) if (!col %in% names(u)) u[[col]] <- NA_character_
      u$geo_source <- "test"
      u
    },
    run_school_status_with_cache = function(df, ...) {
      df$business_status <- "OPERATIONAL"; df$google_place_name <- NA_character_
      df$status_reason <- "test"; df$business_source <- NA_character_; df$nces_id <- NA_character_
      df
    },
    .load_town_boundaries = function(...) toy_towns()
  )
  gs <- tibble::tibble(
    data1_id = 1:2, school_name = "Center Elementary", school_name_std = "center elementary",
    county_std = "plymouth", county = "Plymouth", city = c("Abington", "Mattapoisett"),
    state = "ma", zip = c("02351", "02739"), addr_clean = c("65 thaxter ave", "17 barstow st"),
    school_type = "public", school_level = "elementary", level_code = "e",
    district_std = NA_character_, lat = c(42.10, 41.66), lon = c(-70.94, -70.81)
  )
  doe <- tibble::tibble(
    data2_id = 1:2, school_name = "Center Elementary", school_name_std = "center elementary",
    county_std = "plymouth", county = "Plymouth", city = c("Abington", "Mattapoisett"),
    addr_clean = c("65 thaxter ave", "17 barstow st"), school_type = "public",
    school_level = "elementary", level_code = "e", district_std = NA_character_
  )
  kinder <- tibble::tibble(
    year_source = "2020-2021", school_name = "center elementary school",
    school_name_std = "center elementary", county = "plymouth", county_std = "plymouth",
    school_type = "public", school_level = "elementary", level_code = "e",
    district_std = NA_character_, city = c("Abington", "Mattapoisett", "Hanover"),
    total_k_students = c(60, 40, 50), count_vacc = c(55, 38, 45)
  )
  run <- function(town_check) {
    suppressWarnings(suppressMessages(utils::capture.output(
      .run_school_matching_pipeline(
        greatschools_dat = gs, doe_dat = doe, kinder_dat = kinder, kinder_has_addr = FALSE,
        other_dat = NULL, state_id = "ma", state_geo_dir = dirs[1], temp_data_dir = dirs[3],
        state_dir = tmp, review_dir = dirs[2], google_api_key = "unused",
        addr_source_pref = "greatschools", town_check = town_check
      )
    )))
    invisible(NULL)
  }
  run(TRUE)
  out <- read_pipeline_table(file.path(dirs[3], "kinder_vaccination_clean_02"))
  got <- setNames(out$city, out$city_vacc)
  expect_equal(unname(got[c("Abington", "Mattapoisett")]), c("Abington", "Mattapoisett"))
  # Hanover has no Center Elementary: it stays unmatched rather than borrowing one.
  expect_true(!"Hanover" %in% out$city_vacc || all(is.na(out$school_id[out$city_vacc %in% "Hanover"])))
  rejected <- utils::read.csv(file.path(dirs[2], "town_check_rejected.csv"))
  expect_true(all(rejected$record_town == "hanover"))

  # The town fuzzy pass only sees records and schools that have a town.
  town_pass <- Filter(function(p) identical(p$label, "town"), captured_passes)[[1]]
  d1 <- data.frame(town_vacc = c("abington", NA, ""))
  d2 <- data.frame(town_ref = c(NA, "plymouth"))
  expect_equal(town_pass$row_filter1(d1)$town_vacc, "abington")
  expect_equal(town_pass$row_filter2(d2)$town_ref, "plymouth")

  # Without the town check, all three records collapse onto one school.
  run(FALSE)
  off <- read_pipeline_table(file.path(dirs[3], "kinder_vaccination_clean_02"))
  expect_equal(dplyr::n_distinct(off$school_id[!is.na(off$school_id)]), 1)
  # ...and the previous run's rejection report is gone, not left as if current.
  expect_false(file.exists(file.path(dirs[2], "town_check_rejected.csv")))
})

test_that("a village name covers the town it lies in", {
  sq <- function(lat, lon, h) sf::st_polygon(list(rbind(c(lon - h, lat - h), c(lon + h, lat - h),
                                                         c(lon + h, lat + h), c(lon - h, lat + h),
                                                         c(lon - h, lat - h))))
  mcd <- sf::st_transform(sf::st_sf(town = c("falmouth", "mashpee"), county = "barnstable",
    geometry = sf::st_sfc(sq(41.58, -70.58, 0.06), sq(41.62, -70.45, 0.04), crs = 4326)), 5070)
  village <- sf::st_transform(sf::st_sf(town = "east falmouth",
    geometry = sf::st_sfc(sq(41.57, -70.55, 0.01), crs = 4326)), 5070)
  towns <- .union_by_town(rbind(mcd, .places_with_parent_town(village, mcd)))
  # A school in Falmouth village, ~6 km from East Falmouth itself.
  expect_true(.town_agrees("East Falmouth", 41.55, -70.62, NA, towns))
  # But not one in Mashpee.
  expect_false(.town_agrees("East Falmouth", 41.64, -70.44, NA, towns))
  # The village takes its town's county.
  expect_equal(towns$county[towns$town == "east falmouth"], "barnstable")
})

test_that("same-named towns in different counties stay separate", {
  sq <- function(lat, lon, h = 0.02) sf::st_polygon(list(rbind(c(lon - h, lat - h), c(lon + h, lat - h),
                                                         c(lon + h, lat + h), c(lon - h, lat + h),
                                                         c(lon - h, lat - h))))
  # Two Washington Townships ~100 km apart, as in Pennsylvania.
  raw <- sf::st_transform(sf::st_sf(
    town = c("washington", "washington", "elk"), county = c("berks", "erie", "erie"),
    geometry = sf::st_sfc(sq(40.40, -75.70), sq(41.90, -79.90), sq(41.90, -79.86), crs = 4326)),
    5070)
  towns <- .union_by_town(raw)
  expect_equal(nrow(towns), 3L)
  expect_setequal(towns$county[towns$town == "washington"], c("berks", "erie"))

  # A Berks County record isn't satisfied by a school in Erie County's Washington...
  expect_false(.town_agrees("Washington", 41.90, -79.90, NA, towns, record_county = "Berks"))
  # ...but is by one in its own.
  expect_true(.town_agrees("Washington", 40.40, -75.70, NA, towns, record_county = "Berks County"))
  # Without a county, any same-named town counts (the previous behaviour).
  expect_true(.town_agrees("Washington", 41.90, -79.90, NA, towns))
  # A county with no town of that name falls back to every same-named town.
  expect_true(.town_agrees("Washington", 41.90, -79.90, NA, towns, record_county = "Lancaster"))
  # Town-to-town (school without coordinates) uses each side's own county.
  expect_false(.town_agrees("Washington", NA, NA, "Elk", towns,
                            record_county = "berks", ref_county = "erie"))
  expect_true(.town_agrees("Washington", NA, NA, "Elk", towns,
                           record_county = "erie", ref_county = "erie"))

  # The same name on both sides doesn't override the counties: a Berks
  # record isn't satisfied by an Erie school listed in "Washington" either.
  expect_false(.town_agrees("Washington", 41.90, -79.90, "Washington", towns,
                            record_county = "berks", ref_county = "erie"))
  expect_false(.town_agrees("Washington", NA, NA, "Washington", towns,
                            record_county = "berks", ref_county = "erie"))
  # In the same county, or with a county missing, the name still wins.
  expect_true(.town_agrees("Washington", 41.90, -79.90, "Washington", towns,
                           record_county = "erie", ref_county = "erie"))
  expect_true(.town_agrees("Washington", 41.90, -79.90, "Washington", towns,
                           record_county = "berks"))
})

test_that("boundaries get their county from the Census county code", {
  expect_equal(.county_from_fips(c("25", "24"), c("023", "033")),
               c("plymouth", "prince georges"))
})
