# Tests for item 7 of #61: enrollment overrides in step 3, and step 4 keeping
# and reporting enrollment_source / nces_k_enrollment.

# ---- standardize_kinder_format(enrollment_overrides) ----------------------------

override_fixture <- function() {
  data.frame(
    sid  = c(1, 1, 2, 2, 3),
    yr   = c("2017-2018", "2018-2019", "2017-2018", "2017-2018", "2017-2018"),
    vt   = c("mmr", "mmr", "mmr", "dtap", "mmr"),
    enr  = c(400L, 40L, 50L, 50L, NA),
    nces_k_enrollment = c(42L, 41L, 52L, 52L, NA),
    rate = c(0.9, 0.9, 0.8, 0.7, 0.5),
    med = NA_integer_, rel = NA_integer_
  )
}
sk_override <- function(overrides, ...) {
  standardize_kinder_format(
    override_fixture(), school_id_col = "sid", year_col = "yr", vaccine_type_col = "vt",
    enrollment_col = "enr", rate_col = "rate", med_exempt_col = "med",
    rel_exempt_col = "rel", enrollment_overrides = overrides, ...
  )
}

test_that("an override sets enrollment, rescales rate-based counts, and is recorded as manual", {
  out <- suppressMessages(sk_override(data.frame(school_id = 1, year = 2017, enrollment = 45)))
  expect_equal(out$enrollment, c(45L, 40L, 50L, 50L, NA))
  # current comes from the corrected denominator, not the bad one
  expect_equal(out$current, c(round(45 * 0.9), 36L, 40L, 35L, NA))
  expect_equal(out$enrollment_source, c("manual", "state", "state", "state", NA))
})

test_that("\"nces\" uses that row's NCES count, and applies to every vaccine type", {
  ov <- data.frame(school_id = c(1, 2), year = c("2017-2018", "2017-2018"),
                   enrollment = c("nces", "nces"))
  out <- suppressMessages(sk_override(ov))
  expect_equal(out$enrollment, c(42L, 40L, 52L, 52L, NA))
  expect_equal(out$enrollment_source, c("manual", "state", "manual", "manual", NA))
  expect_equal(out$nces_k_enrollment, c(42L, 41L, 52L, 52L, NA))   # untouched
})

test_that("override years can mix plain years and school years", {
  ov <- data.frame(school_id = c(1, 2), year = c(2017, "2017-2018"), enrollment = c(45, 60))
  out <- suppressMessages(sk_override(ov))
  expect_equal(out$enrollment, c(45L, 40L, 60L, 60L, NA))
})

test_that("a count can fill a row the state left blank", {
  out <- suppressMessages(sk_override(data.frame(school_id = 3, year = 2017, enrollment = 20)))
  expect_equal(out$enrollment[5], 20L)
  expect_equal(out$current[5], 10L)
  expect_equal(out$enrollment_source[5], "manual")
})

test_that("bad overrides are caught", {
  expect_error(sk_override(data.frame(school_id = 1, year = 2017)), "data frame with columns")
  expect_error(sk_override(data.frame(school_id = 1, year = 2017, enrollment = "lots")),
               "count or \"nces\"")
  expect_error(sk_override(data.frame(school_id = 1, year = 2017, enrollment = -3)),
               "count or \"nces\"")
  expect_error(sk_override(data.frame(school_id = c(1, 1), year = c(2017, 2017),
                                      enrollment = c(1, 2))), "more than one row")
  # NCES asked for where there is none
  expect_error(sk_override(data.frame(school_id = 3, year = 2017, enrollment = "nces")),
               "no NCES count for: 3 2017")
  # NCES asked for with no NCES column at all
  df <- override_fixture(); df$nces_k_enrollment <- NULL
  expect_error(
    standardize_kinder_format(df, school_id_col = "sid", year_col = "yr",
                              enrollment_col = "enr", rate_col = "rate",
                              med_exempt_col = "med", rel_exempt_col = "rel",
                              enrollment_overrides = data.frame(school_id = 1, year = 2017,
                                                                enrollment = "nces")),
    "no NCES column")
})

test_that("an override that matches nothing warns and changes nothing", {
  expect_warning(
    out <- suppressMessages(sk_override(data.frame(school_id = 9, year = 2017, enrollment = 5))),
    "matched no rows for: 9 2017")
  expect_equal(out$enrollment, c(400L, 40L, 50L, 50L, NA))
  expect_false("manual" %in% out$enrollment_source)
})

test_that("no overrides leaves the output exactly as before", {
  args <- list(override_fixture(), school_id_col = "sid", year_col = "yr",
               vaccine_type_col = "vt", enrollment_col = "enr", rate_col = "rate",
               med_exempt_col = "med", rel_exempt_col = "rel")
  expect_identical(do.call(standardize_kinder_format, args),
                   do.call(standardize_kinder_format, c(args, enrollment_overrides = list(NULL))))
})

test_that("new arguments are added after the existing ones", {
  sk_args <- names(formals(standardize_kinder_format))
  expect_equal(tail(sk_args, 1), "enrollment_overrides")
})

# ---- step 4 checks: NCES beside flagged rows -----------------------------------

flag_fixture <- function() {
  # School 1: a state typo in 2019 (NCES disagrees). School 2: a real jump
  # (NCES agrees). School 3: its 2019 count is NCES's own.
  data.frame(
    school_id = rep(1:3, each = 4), year = rep(2016:2019, 3),
    enrollment = c(40, 41, 39, 500,  20, 21, 19, 250,  30, 31, 29, 400),
    enrollment_source = c(rep("state", 11), "nces_ccd"),
    nces_k_enrollment = c(40, 41, 39, 42,  20, 21, 19, 248,  30, 31, 29, 400)
  )
}

test_that("flagged enrollment rows show the NCES count and the ratio to it", {
  tmp <- tempfile(); dir.create(tmp)
  res <- suppressWarnings(suppressMessages(
    dqa_check_extreme_outliers(flag_fixture(), temp_data_dir = tmp, state = "xx")))
  f <- res$flagged
  expect_equal(res$n_flagged, 3L)
  expect_true(all(c("nces_k_enrollment", "enrollment_to_nces") %in% names(f)))
  expect_equal(f$enrollment_to_nces[f$school_id == 1], round(500 / 42, 2))   # typo
  expect_equal(f$enrollment_to_nces[f$school_id == 2], round(250 / 248, 2))  # real
  expect_true(is.na(f$enrollment_to_nces[f$school_id == 3]))                 # NCES vs itself
  csv <- utils::read.csv(file.path(tmp, "xx_extreme_enrollment_outliers.csv"))
  expect_true("enrollment_to_nces" %in% names(csv))

  res2 <- suppressWarnings(suppressMessages(
    dqa_check_enrollment_deviation(flag_fixture(), state_dir = tmp, threshold = 1)))
  expect_true("enrollment_to_nces" %in% names(res2$flagged))
})

test_that("a manual override set to the NCES count gets no ratio; a state count equal to it does", {
  d <- flag_fixture()
  d$enrollment_source[d$school_id == 2 & d$year == 2019] <- "manual"
  d$enrollment[d$school_id == 2 & d$year == 2019] <- 248     # = NCES, via "nces"
  d$nces_k_enrollment[d$school_id == 1 & d$year == 2019] <- 500  # state agrees with NCES
  out <- .add_nces_comparison(d)
  expect_true(is.na(out$enrollment_to_nces[out$school_id == 2 & out$year == 2019]))
  expect_equal(out$enrollment_to_nces[out$school_id == 1 & out$year == 2019], 1)
})

test_that("the flag warning counts rows by enrollment source", {
  tmp <- tempfile(); dir.create(tmp)
  expect_warning(
    suppressMessages(dqa_check_extreme_outliers(flag_fixture(), temp_data_dir = tmp)),
    "by enrollment source: nces_ccd 1, state 2")
})

test_that("the checks work as before on data without NCES columns", {
  tmp <- tempfile(); dir.create(tmp)
  d <- flag_fixture()[, c("school_id", "year", "enrollment")]
  res <- suppressWarnings(suppressMessages(
    dqa_check_extreme_outliers(d, temp_data_dir = tmp)))
  expect_equal(res$n_flagged, 3L)
  expect_false("enrollment_to_nces" %in% names(res$flagged))
})

# ---- summarise_enrollment_sources() ----------------------------------------------

test_that("summarise_enrollment_sources() tabulates enrollment by year and source", {
  s <- summarise_enrollment_sources(flag_fixture())
  y19 <- s[s$year == 2019, ]
  expect_equal(y19$enrollment_source, c("nces_ccd", "state"))
  expect_equal(y19$enrollment_total, c(400, 750))
  expect_equal(y19$pct_enrollment, c(34.8, 65.2))
  expect_equal(sum(s$n_rows), 12L)
  expect_null(summarise_enrollment_sources(data.frame(school_id = 1, year = 1, enrollment = 1)))
})

test_that("missing sources are counted as \"none\"", {
  d <- flag_fixture(); d$enrollment_source[1] <- NA
  s <- summarise_enrollment_sources(d)
  expect_true("none" %in% s$enrollment_source)
})
