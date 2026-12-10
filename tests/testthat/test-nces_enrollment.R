# Tests for NCES kindergarten enrollment (R/nces_enrollment.R). No network calls.

# Enrollment table in the shape .download_ccd_k_enrollment() returns.
k_enroll_fixture <- function() {
  tibble::tibble(
    year         = c(2015L, 2016L, 2016L, 2017L),
    ncessch      = c("A1", "A1", "B2", "B2"),
    k_enrollment = c(50L, 55L, 20L, NA)
  )
}
save_k_enroll <- function(x, dir, first_year = 2000, age_days = 0) {
  attr(x, "downloaded_at") <- Sys.time() - age_days * 86400
  attr(x, "first_year") <- first_year
  saveRDS(x, .nces_k_enrollment_path(dir, "md"))
}
step2_fixture <- function() {
  tibble::tibble(
    school_id        = 1:7,
    year_source      = c("md_15_16", "md_16_17", "2016-2017", "md_17_18",
                         "md_16_17", "md_16_17", "md_19_20"),
    total_k_students = c(48L, 60L, 21L, 19L, 30L, 12L, 52L),
    nces_id          = c("A1", "A1", "B2", "B2", "P1", NA, "A1"),
    nces_source      = c("nces_ccd", "nces_ccd", "nces_ccd", "nces_ccd", "nces_pss", NA,
                         "nces_ccd"),
    county           = "alpha"
  )
}

test_that("school years in every year_source format map to their fall year", {
  expect_equal(.school_year_start(c("md_15_16", "2015-2016", "ca_2015-2016", "bad", NA)),
               c(2015L, 2015L, 2015L, NA, NA))
})

test_that("API rows reduce to school totals, with NCES missing codes as NA", {
  raw <- data.frame(
    year = 2022, ncessch = c("1", "2", "3", "4", "4"),
    grade = 0, race = c(99, 99, 99, 99, 1), sex = 99,
    enrollment = c(22, -1, -3, 40, 10)
  )
  out <- .parse_ccd_k_enrollment(raw)
  expect_equal(out$ncessch, c("1", "2", "3", "4"))
  expect_equal(out$k_enrollment, c(22L, NA, NA, 40L))
  expect_type(out$year, "integer")
  expect_equal(nrow(.parse_ccd_k_enrollment(data.frame())), 0)
})

test_that("attach_enrollment adds NCES counts by school and year, replacing nothing", {
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  local_mocked_bindings(.download_ccd_k_enrollment = function(...) stop("should not download"))

  df <- step2_fixture()
  out <- suppressMessages(attach_enrollment(df, "md", dir))

  expect_equal(out$nces_k_enrollment,
               c(50L,  # A1 2015-16
                 55L,  # A1 2016-17
                 20L,  # B2, year written "2016-2017"
                 NA,   # B2 2017-18: NCES reports it missing
                 NA,   # private school: no CCD count
                 NA,   # no NCES link
                 NA))  # A1 2019-20: after the latest CCD year, not carried forward
  expect_type(out$nces_k_enrollment, "integer")
  # The state's own counts and row order are untouched; the column sits next to them.
  expect_equal(out[names(df)], df)
  expect_equal(which(names(out) == "nces_k_enrollment"),
               which(names(out) == "total_k_students") + 1)
})

test_that("attach_enrollment can run again without duplicating the column", {
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  once  <- suppressMessages(attach_enrollment(step2_fixture(), "md", dir))
  twice <- suppressMessages(attach_enrollment(once, "md", dir))
  expect_equal(twice, once)
})

test_that("attach_enrollment works without a state enrollment column", {
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  df <- step2_fixture()
  df$total_k_students <- NULL
  out <- suppressMessages(attach_enrollment(df, "md", dir))
  expect_equal(out$nces_k_enrollment[1:3], c(50L, 55L, 20L))
  expect_equal(names(out), c(names(df), "nces_k_enrollment"))
})

test_that("attach_enrollment needs the step 2 NCES columns", {
  df <- step2_fixture()
  df$nces_id <- NULL
  expect_error(attach_enrollment(df, "md", withr::local_tempdir()), "nces_id")
})

test_that("a failed download falls back to the saved copy, else an NA column", {
  dir <- withr::local_tempdir()
  local_mocked_bindings(.download_ccd_k_enrollment = function(...) stop("offline"))

  expect_warning(out <- suppressMessages(attach_enrollment(step2_fixture(), "md", dir)),
                 "will be NA")
  expect_true(all(is.na(out$nces_k_enrollment)))
  expect_type(out$nces_k_enrollment, "integer")

  save_k_enroll(k_enroll_fixture(), dir, age_days = 365)
  expect_warning(out <- suppressMessages(attach_enrollment(step2_fixture(), "md", dir)),
                 "using cached copy")
  expect_equal(out$nces_k_enrollment[1], 50L)
})

test_that("the saved file is reused while fresh and covering, else downloaded again", {
  dir <- withr::local_tempdir()
  requested <- NULL
  local_mocked_bindings(.download_ccd_k_enrollment = function(state_abbr, first_year) {
    requested <<- c(requested, first_year)
    k_enroll_fixture()
  })
  suppressMessages(download_nces_k_enrollment("md", dir))
  expect_equal(requested, 2000)
  expect_equal(attr(readRDS(.nces_k_enrollment_path(dir, "md")), "first_year"), 2000)

  # attach_enrollment asks for the year before the first vaccination year; covered.
  suppressMessages(attach_enrollment(step2_fixture(), "md", dir))
  expect_equal(requested, 2000)

  suppressMessages(download_nces_k_enrollment("md", dir, refresh = TRUE))
  expect_equal(requested, c(2000, 2000))

  save_k_enroll(k_enroll_fixture(), dir, age_days = 365)
  suppressMessages(download_nces_k_enrollment("md", dir))
  expect_equal(requested, c(2000, 2000, 2000))
})

test_that("the download skips unreleased years, then stops at the first gap", {
  fetched <- integer()
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  local_mocked_bindings(.fetch_ccd_k_enrollment_year = function(year, fips) {
    fetched <<- c(fetched, year)
    if (year > 2022) stop("HTTP error 500")          # not released yet
    if (year < 2019) return(.parse_ccd_k_enrollment(data.frame()))  # no older data
    tibble::tibble(year = as.integer(year), ncessch = "1", k_enrollment = 10L)
  })
  out <- .download_ccd_k_enrollment("MD", first_year = 2010)
  expect_equal(sort(unique(out$year)), 2019:2022)
  expect_equal(min(fetched), 2018)
  expect_equal(max(fetched), this_year)
})

test_that("a failure after the newest released year is an error, not a silent gap", {
  local_mocked_bindings(.fetch_ccd_k_enrollment_year = function(year, fips) {
    if (year > 2022) stop("HTTP error 500")
    if (year == 2020) stop("timeout")
    tibble::tibble(year = as.integer(year), ncessch = "1", k_enrollment = 10L)
  })
  expect_error(.download_ccd_k_enrollment("MD", first_year = 2015), "year 2020: timeout")
})

test_that("download_agnostic_data's NCES step also saves kindergarten enrollment", {
  tmp <- withr::local_tempdir()
  nces_dir <- file.path(tmp, "nces")
  local_mocked_bindings(
    scrape_greatschools_schools = function(...) data.frame(schoolType = "public"),
    clean_school_types          = function(df, ...) df,
    setup_vaxview_data          = function(...) data.frame(),
    download_nces_directories   = function(...) list(ccd = data.frame(), pss = NULL),
    .download_ccd_k_enrollment  = function(...) k_enroll_fixture()
  )
  out <- suppressMessages(utils::capture.output(
    res <- download_agnostic_data("md", "Maryland", tmp, tmp, nces_dir = nces_dir)))
  expect_equal(res$nces_dat$k_enrollment$k_enrollment, k_enroll_fixture()$k_enrollment)
  expect_true(file.exists(.nces_k_enrollment_path(nces_dir, "md")))
})

test_that("an unreadable or wrong-shaped saved file is downloaded again, not an error", {
  dir <- withr::local_tempdir()
  path <- .nces_k_enrollment_path(dir, "md")

  writeLines("not an rds file", path)
  local_mocked_bindings(.download_ccd_k_enrollment = function(...) k_enroll_fixture())
  expect_warning(out <- suppressMessages(attach_enrollment(step2_fixture(), "md", dir)),
                 "Ignoring unreadable")
  expect_equal(out$nces_k_enrollment[1], 50L)
  expect_s3_class(readRDS(path), "data.frame")   # replaced by the fresh download

  saveRDS(list(a = 1), path)
  expect_warning(suppressMessages(attach_enrollment(step2_fixture(), "md", dir)),
                 "Ignoring unreadable")
})

test_that("a damaged saved file and a failed download give an NA column", {
  dir <- withr::local_tempdir()
  writeLines("not an rds file", .nces_k_enrollment_path(dir, "md"))
  local_mocked_bindings(.download_ccd_k_enrollment = function(...) stop("offline"))
  out <- suppressWarnings(suppressMessages(attach_enrollment(step2_fixture(), "md", dir)))
  expect_type(out$nces_k_enrollment, "integer")
  expect_true(all(is.na(out$nces_k_enrollment)))
})

test_that("download_agnostic_data keeps k_enrollment in nces_dat when that download fails", {
  tmp <- withr::local_tempdir()
  local_mocked_bindings(
    scrape_greatschools_schools = function(...) data.frame(schoolType = "public"),
    clean_school_types          = function(df, ...) df,
    setup_vaxview_data          = function(...) data.frame(),
    download_nces_directories   = function(...) list(ccd = data.frame(), pss = NULL),
    .download_ccd_k_enrollment  = function(...) stop("offline")
  )
  out <- suppressWarnings(suppressMessages(utils::capture.output(
    res <- download_agnostic_data("md", "Maryland", tmp, tmp,
                                  nces_dir = file.path(tmp, "nces")))))
  expect_named(res$nces_dat, c("ccd", "pss", "k_enrollment"))
  expect_null(res$nces_dat$k_enrollment)
})

test_that("the kindergarten URL uses the API's grade-k path", {
  expect_match(sprintf(.ccd_kenroll_url, 2020L, 24L), "/enrollment/2020/grade-k/\\?fips=24$")
})
