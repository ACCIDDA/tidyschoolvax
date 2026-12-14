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
# attach_enrollment() also reads the PSS directory; tests that aren't about
# private schools mock it away so nothing is downloaded.
no_pss <- function(env = parent.frame()) {
  local_mocked_bindings(.pss_k_enrollment = function(...) NULL, .env = env)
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
  no_pss()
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
  no_pss()
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  once  <- suppressMessages(attach_enrollment(step2_fixture(), "md", dir))
  twice <- suppressMessages(attach_enrollment(once, "md", dir))
  expect_equal(twice, once)
})

test_that("attach_enrollment works without a state enrollment column", {
  no_pss()
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  df <- step2_fixture()
  df$total_k_students <- NULL
  out <- suppressMessages(attach_enrollment(df, "md", dir))
  expect_equal(out$nces_k_enrollment[1:3], c(50L, 55L, 20L))
  expect_equal(names(out), c(names(df), "nces_k_enrollment", "nces_k_imputed"))
})

test_that("attach_enrollment needs the step 2 NCES columns", {
  no_pss()
  df <- step2_fixture()
  df$nces_id <- NULL
  expect_error(attach_enrollment(df, "md", withr::local_tempdir()), "nces_id")
})

test_that("a failed download falls back to the saved copy, else an NA column", {
  no_pss()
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
  no_pss()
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
  no_pss()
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
  no_pss()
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

# ---- Private schools (PSS) ------------------------------------------------------

pss_k_fixture <- function() {
  # Directory rows as step 1 saves them: year is the edition's spring year.
  x <- tibble::tibble(ppin = c("P1", "P1", "P2"), school_name = "P", year = c(2016L, 2018L, 2016L),
                      latitude = 39, longitude = -76, k_enrollment = c(18L, 22L, NA))
  x
}

test_that("private schools get PSS counts for edition years and NA in off-years", {
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  local_mocked_bindings(.download_nces_directories = function(...) list(ccd = NULL, pss = pss_k_fixture()))
  df <- tibble::tibble(
    year_source      = c("2015-2016", "2016-2017", "2017-2018", "2015-2016", "2015-2016"),
    total_k_students = c(20L, 21L, 23L, 9L, 48L),
    nces_id          = c("P1", "P1", "P1", "P2", "A1"),
    nces_source      = c("nces_pss", "nces_pss", "nces_pss", "nces_pss", "nces_ccd")
  )
  out <- suppressMessages(attach_enrollment(df, "md", dir))
  # 2015-16 edition (file year 2016) -> 2015-16; 2016-17 is an off-year,
  # filled with the average of 18 and 22; P2 offers no kindergarten; the
  # public school still gets its CCD count.
  expect_equal(out$nces_k_enrollment, c(18L, 20L, 22L, NA, 50L))
  expect_equal(out$nces_k_imputed, c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(match("nces_k_imputed", names(out)), match("nces_k_enrollment", names(out)) + 1L)
})

test_that("PSS off-years are filled from the editions on either side", {
  x <- tibble::tibble(
    ppin = rep(c("avg", "half", "zero_after", "none_after", "both_zero", "gone"), each = 2),
    year = rep(c(2021L, 2023L), 6),
    k_enrollment = c(20L, 25L,   21L, 22L,   30L, 0L,   18L, NA,   0L, 0L,   40L, 41L))
  x <- x[!(x$ppin == "gone" & x$year == 2023L), ]            # not in the later edition
  out <- .impute_pss_off_years(x)
  got <- function(id, y) out$k_enrollment[out$ppin == id & out$year == y]
  expect_equal(got("avg", 2022L), 23L)          # (20 + 25) / 2 = 22.5 -> 23 (halves up)
  expect_equal(got("half", 2022L), 22L)         # 21.5 -> 22
  expect_equal(got("zero_after", 2022L), 30L)   # one side 0: the other
  expect_equal(got("none_after", 2022L), 18L)   # one side no kindergarten: the other
  expect_length(got("both_zero", 2022L), 0)     # neither: no row (NA)
  expect_equal(got("gone", 2022L), 40L)         # not listed after: the edition before
  # Newest off-year (no edition after yet): the edition before.
  expect_equal(got("avg", 2024L), 25L)
  expect_length(got("zero_after", 2024L), 0)
  # Reported rows are unchanged and marked; nothing past one year after the last edition.
  expect_equal(out$imputed[out$year %in% c(2021L, 2023L)], rep(FALSE, sum(out$year %in% c(2021L, 2023L))))
  expect_true(all(out$imputed[out$year %in% c(2022L, 2024L)]))
  expect_false(any(out$year > 2024L))
})

test_that("a PSS id isn't matched against CCD counts, or the reverse", {
  dir <- withr::local_tempdir()
  ccd <- k_enroll_fixture(); ccd$ncessch[1] <- "P1"          # same id string in CCD
  save_k_enroll(ccd, dir)
  local_mocked_bindings(.download_nces_directories = function(...) list(ccd = NULL, pss = pss_k_fixture()))
  df <- tibble::tibble(year_source = "2015-2016", nces_id = "P1",
                       nces_source = c("nces_pss", "nces_ccd"))
  out <- suppressMessages(attach_enrollment(df, "md", dir))
  expect_equal(out$nces_k_enrollment, c(18L, 50L))
})

test_that("if the PSS directory can't be loaded, public counts are still attached", {
  dir <- withr::local_tempdir()
  save_k_enroll(k_enroll_fixture(), dir)
  local_mocked_bindings(.download_nces_directories = function(...) stop("offline"))
  df <- tibble::tibble(year_source = "2015-2016", nces_id = c("P1", "A1"),
                       nces_source = c("nces_pss", "nces_ccd"))
  expect_warning(out <- suppressMessages(attach_enrollment(df, "md", dir)),
                 "private schools get no NCES count")
  expect_equal(out$nces_k_enrollment, c(NA, 50L))
})

test_that("filled-in PSS counts are labelled nces_pss_imputed in step 3", {
  df <- data.frame(sid = 1:3, yr = "2024-2025", nces_k_enrollment = c(25L, 30L, 40L),
                   nces_k_imputed = c(TRUE, FALSE, FALSE),
                   nces_source = c("nces_pss", "nces_pss", "nces_ccd"),
                   cur = 20L, med = NA_integer_, rel = NA_integer_)
  out <- standardize_kinder_format(df, school_id_col = "sid", year_col = "yr", current_col = "cur",
                                   med_exempt_col = "med", rel_exempt_col = "rel",
                                   denominator = "nces")
  expect_equal(out$enrollment_source, c("nces_pss_imputed", "nces_pss", "nces_ccd"))
  expect_equal(out$enrollment, c(25L, 30L, 40L))
  # ...and get no ratio in step 4, like other NCES-sourced rows.
  r <- .add_nces_comparison(data.frame(enrollment = 25, enrollment_source = "nces_pss_imputed",
                                       nces_k_enrollment = 25))
  expect_true(is.na(r$enrollment_to_nces))
})

test_that("NCES counts for private schools are labelled nces_pss in step 3", {
  df <- data.frame(sid = 1:4, yr = "2020-2021", enr = c(NA, NA, 30L, NA),
                   nces_k_enrollment = c(40L, 25L, 31L, NA),
                   nces_source = c("nces_ccd", "nces_pss", "nces_pss", "nces_pss"),
                   cur = 20L, med = NA_integer_, rel = NA_integer_)
  args <- list(df, school_id_col = "sid", year_col = "yr", current_col = "cur",
               med_exempt_col = "med", rel_exempt_col = "rel")
  out <- do.call(standardize_kinder_format, c(args, denominator = "nces"))
  expect_equal(out$enrollment_source, c("nces_ccd", "nces_pss", "nces_pss", NA))
  out <- do.call(standardize_kinder_format,
                 c(args, enrollment_col = "enr", denominator = "state_then_nces"))
  expect_equal(out$enrollment_source, c("nces_ccd", "nces_pss", "state", NA))
  # Without nces_source, NCES counts are labelled CCD, as before.
  df$nces_source <- NULL
  out <- do.call(standardize_kinder_format, c(list(df), args[-1], denominator = "nces"))
  expect_equal(out$enrollment_source, c("nces_ccd", "nces_ccd", "nces_ccd", NA))
})

test_that("rows whose enrollment is a PSS count get no NCES ratio in step 4", {
  d <- data.frame(school_id = 1:2, year = 2020, enrollment = c(31, 30),
                  enrollment_source = c("nces_pss", "state"), nces_k_enrollment = c(31, 31))
  out <- .add_nces_comparison(d)
  expect_equal(out$enrollment_to_nces, c(NA, round(30 / 31, 2)))
})

test_that("a manual override equal to its own NCES count is the only one dropped", {
  # Row 1's manual 40 equals row 1's NCES count (40): no ratio. Row 2's manual
  # 40 differs from its NCES count (20), though another row's NCES count is 40.
  d <- data.frame(school_id = 1:2, year = 2020, enrollment = c(40, 40),
                  enrollment_source = "manual", nces_k_enrollment = c(40, 20))
  expect_equal(.add_nces_comparison(d)$enrollment_to_nces, c(NA, 2))
})
