# Tests for the denominator and rate options of standardize_kinder_format()
# (item 4 of #61).

denom_fixture <- function() {
  data.frame(
    sid  = 1:4, yr = "2020-2021",
    enr  = c(100L, NA, 50L, NA),          # state counts; 2 and 4 suppressed
    nces = c(104L, 80L, NA, NA),          # NCES counts; 3 and 4 missing
    cur  = c(90L, NA, 45L, NA),
    rate = c(0.9, 0.95, 0.5, 0.8),
    erate = c(0.02, 0.05, 0.1, NA),
    med = NA_integer_, rel = NA_integer_
  )
}
base_args <- function(...) {
  c(list(denom_fixture(), school_id_col = "sid", year_col = "yr",
         med_exempt_col = "med", rel_exempt_col = "rel"), list(...))
}

test_that("the default keeps the state's counts, as before", {
  out <- do.call(standardize_kinder_format,
                 base_args(enrollment_col = "enr", current_col = "cur",
                           nces_enrollment_col = NULL))
  expect_equal(out$enrollment, c(100L, NA, 50L, NA))
  expect_equal(out$current, c(90L, NA, 45L, NA))
  expect_equal(out$enrollment_source, c("state", NA, "state", NA))
  expect_false("nces_k_enrollment" %in% names(out))
})

test_that("NCES counts are carried through whenever the column is there", {
  df <- denom_fixture()
  names(df)[names(df) == "nces"] <- "nces_k_enrollment"
  out <- standardize_kinder_format(df, school_id_col = "sid", year_col = "yr",
                                   enrollment_col = "enr", current_col = "cur",
                                   med_exempt_col = "med", rel_exempt_col = "rel")
  # State counts are still the denominator; NCES sits beside them.
  expect_equal(out$enrollment, c(100L, NA, 50L, NA))
  expect_equal(out$nces_k_enrollment, c(104L, 80L, NA, NA))
  expect_equal(names(out)[1:5],
               c("school_id", "year", "enrollment", "enrollment_source", "nces_k_enrollment"))
})

test_that("denominator = 'nces' uses NCES counts and needs no state column", {
  out <- do.call(standardize_kinder_format,
                 base_args(denominator = "nces", nces_enrollment_col = "nces",
                           rate_col = "rate"))
  expect_equal(out$enrollment, c(104L, 80L, NA, NA))
  expect_equal(out$enrollment_source, c("nces_ccd", "nces_ccd", NA, NA))
  expect_equal(out$current, c(94L, 76L, NA, NA))   # round(104 * 0.9), round(80 * 0.95)
})

test_that("denominator = 'state_then_nces' fills only the state's gaps", {
  out <- do.call(standardize_kinder_format,
                 base_args(enrollment_col = "enr", denominator = "state_then_nces",
                           nces_enrollment_col = "nces", rate_col = "rate"))
  expect_equal(out$enrollment, c(100L, 80L, 50L, NA))
  expect_equal(out$enrollment_source, c("state", "nces_ccd", "state", NA))
  expect_equal(out$current, c(90L, 76L, 25L, NA))
})

test_that("rates give the same counts as computing them by hand (as MA's step 3 did)", {
  df <- denom_fixture()
  by_hand <- transform(df, cur = round(enr * rate), tot = round(enr * erate))
  old <- standardize_kinder_format(by_hand, school_id_col = "sid", year_col = "yr",
                                   enrollment_col = "enr", current_col = "cur",
                                   med_exempt_col = "med", rel_exempt_col = "rel",
                                   total_exempt_col = "tot", nces_enrollment_col = NULL)
  new <- do.call(standardize_kinder_format,
                 base_args(enrollment_col = "enr", rate_col = "rate",
                           exempt_rate_col = "erate", nces_enrollment_col = NULL))
  expect_equal(new, old)
})

test_that("rates above 1 are an error, not a guess", {
  df <- denom_fixture()
  df$rate[2] <- 95
  expect_error(
    standardize_kinder_format(df, school_id_col = "sid", year_col = "yr",
                              enrollment_col = "enr", rate_col = "rate",
                              med_exempt_col = "med", rel_exempt_col = "rel"),
    "above 1"
  )
})

test_that("conflicting or missing arguments are caught", {
  expect_error(do.call(standardize_kinder_format,
                       base_args(enrollment_col = "enr", current_col = "cur", rate_col = "rate")),
               "exactly one of current_col")
  expect_error(do.call(standardize_kinder_format, base_args(enrollment_col = "enr")),
               "exactly one of current_col")
  expect_error(do.call(standardize_kinder_format,
                       base_args(enrollment_col = "enr", rate_col = "rate",
                                 total_exempt_col = "enr", exempt_rate_col = "erate")),
               "either total_exempt_col")
  expect_error(do.call(standardize_kinder_format,
                       base_args(denominator = "state", rate_col = "rate")),
               "enrollment_col is needed")
  expect_error(do.call(standardize_kinder_format,
                       base_args(denominator = "nces", rate_col = "rate")),
               "attach_enrollment")
  # An explicit NULL NCES column is an error, not a silently all-NA denominator.
  for (d in c("nces", "state_then_nces")) {
    expect_error(do.call(standardize_kinder_format,
                         base_args(denominator = d, enrollment_col = "enr", rate_col = "rate",
                                   nces_enrollment_col = NULL)),
                 "nces_enrollment_col is needed")
  }
})

test_that("negative rates are an error too", {
  df <- denom_fixture()
  df$erate[1] <- -0.02
  expect_error(
    standardize_kinder_format(df, school_id_col = "sid", year_col = "yr",
                              enrollment_col = "enr", rate_col = "rate",
                              exempt_rate_col = "erate",
                              med_exempt_col = "med", rel_exempt_col = "rel"),
    "`erate` has values below 0")
  df <- denom_fixture()
  df$rate[3] <- -0.5
  expect_error(
    standardize_kinder_format(df, school_id_col = "sid", year_col = "yr",
                              enrollment_col = "enr", rate_col = "rate",
                              med_exempt_col = "med", rel_exempt_col = "rel"),
    "below 0")
})
