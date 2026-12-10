
# ==============================================================================
# nces_enrollment.R
# Purpose: Kindergarten enrollment counts from the NCES Common Core of Data
#   (CCD), attached to the vaccination records by NCES school ID and school
#   year, so states that don't report enrollment (or report only rates) have a
#   denominator to fall back on, and states that do can have their counts
#   checked against an independent source.
#
#   - download_nces_k_enrollment(): one file per state with every school-year
#     of CCD kindergarten membership (step 1, next to the NCES directories).
#   - attach_enrollment(): adds `nces_k_enrollment` to the step 2 output.
#     Nothing is replaced; later steps decide whether to use it.
#
#   Private schools come from the Private School Survey (PSS), which is
#   biennial: its off-years are NA.
# ==============================================================================


# Urban Institute Education Data API, CCD membership by grade. grade-k is
# kindergarten (the path Urban's own educationdata package builds; rows carry
# grade = 0); with no race/sex in the URL the rows are school totals
# (race = 99, sex = 99).
.ccd_kenroll_url <- "https://educationdata.urban.org/api/v1/schools/ccd/enrollment/%d/grade-k/?fips=%s"


#' Download NCES kindergarten enrollment for a state
#'
#' Downloads (or reads from cache) kindergarten membership for every public
#' school in the state from the NCES Common Core of Data, for every school
#' year from 2000-01 to the latest one released, through the Urban Institute
#' Education Data API (no key needed).  It is saved in \code{nces_dir} as
#' \code{nces_ccd_k_enrollment_<state>.rds}, one row per school per year:
#' \code{year} (the fall year: 2015 is the 2015-16 school year),
#' \code{ncessch}, and \code{k_enrollment}.  NCES codes for missing,
#' not-applicable and suppressed counts are stored as \code{NA}.
#'
#' \code{\link{download_agnostic_data}} calls this in step 1, and
#' \code{\link{attach_enrollment}} reads the same file.
#'
#' The file is re-downloaded once it is older than \code{max_age_days} (new
#' CCD years are released annually).  If the download fails, a stale copy is
#' used when there is one.  CCD is released one to two years after the
#' school year, so the newest years of vaccination data usually have no NCES
#' count yet.
#'
#' Private schools are not included: the Private School Survey is a separate
#' source.
#'
#' @param state_abbr Two-letter state abbreviation (e.g. \code{"md"}).
#' @param nces_dir Directory for the saved file (\code{setup_paths()$nces_dir}).
#' @param max_age_days Re-download when the saved file is older than this.
#' @param refresh Logical; force a re-download.
#'
#' @return Invisibly, the enrollment table, or \code{NULL} (with a warning)
#'   if it could not be downloaded and there is no saved copy.
#' @export
download_nces_k_enrollment <- function(state_abbr, nces_dir, max_age_days = 180,
                                       refresh = FALSE) {
  .download_nces_k_enrollment(state_abbr, nces_dir, first_year = .nces_first_coord_year,
                              max_age_days = max_age_days, refresh = refresh)
}

# Internal: download_nces_k_enrollment() for an explicit first year, the same
# way .download_nces_directories() handles states whose data starts before 2001.
.download_nces_k_enrollment <- function(state_abbr, nces_dir, first_year,
                                        max_age_days = 180, refresh = FALSE) {
  state_abbr <- toupper(state_abbr)
  first_year <- min(first_year, .nces_first_coord_year)
  path <- .nces_k_enrollment_path(nces_dir, state_abbr)

  cached <- .read_k_enrollment_cache(path)
  usable <- !is.null(cached) && !refresh && {
    age <- as.numeric(difftime(Sys.time(), attr(cached, "downloaded_at"), units = "days"))
    covers <- !is.null(attr(cached, "first_year")) && attr(cached, "first_year") <= first_year
    length(age) == 1 && age <= max_age_days && covers
  }
  if (usable) return(invisible(cached))

  fresh <- tryCatch(.download_ccd_k_enrollment(state_abbr, first_year = first_year),
                    error = function(e) {
    warning("NCES kindergarten enrollment download failed (", conditionMessage(e), ")",
            if (!is.null(cached)) "; using cached copy." else
              "; nces_k_enrollment will be NA.", call. = FALSE)
    NULL
  })
  if (is.null(fresh)) return(invisible(cached))

  attr(fresh, "downloaded_at") <- Sys.time()
  attr(fresh, "first_year") <- first_year
  if (!dir.exists(nces_dir)) dir.create(nces_dir, recursive = TRUE)
  saveRDS(fresh, path)
  message(sprintf("NCES kindergarten enrollment for %s: %d school-years, %d-%d (in %s).",
                  state_abbr, nrow(fresh), min(fresh$year), max(fresh$year), nces_dir))
  invisible(fresh)
}

# Internal: the saved enrollment file, or NULL (with a warning) when it can't
# be read or isn't an enrollment table, so a damaged file is downloaded again
# instead of failing step 2.
.read_k_enrollment_cache <- function(path) {
  if (!file.exists(path)) return(NULL)
  x <- tryCatch(readRDS(path), error = function(e) e)
  ok <- is.data.frame(x) && all(c("year", "ncessch", "k_enrollment") %in% names(x))
  if (!ok) {
    warning("Ignoring unreadable NCES kindergarten enrollment file ", path,
            if (inherits(x, "error")) paste0(" (", conditionMessage(x), ")"),
            "; downloading again.", call. = FALSE)
    return(NULL)
  }
  x
}

.nces_k_enrollment_path <- function(nces_dir, state_abbr) {
  file.path(nces_dir, sprintf("nces_ccd_k_enrollment_%s.rds", tolower(state_abbr)))
}

# Internal: every year from first_year to the latest one the API has. A year
# that isn't released yet fails (the enrollment endpoint answers with a server
# error rather than an empty result), so failures and empty years are skipped
# until the first year with data. After that, an empty year ends the download
# (no earlier data), and a failure is an error: a missing year in the middle
# would leave those school-years without counts and nothing to say why.
.download_ccd_k_enrollment <- function(state_abbr, first_year) {
  fips <- tigris::fips_codes$state_code[match(state_abbr, tigris::fips_codes$state)]
  if (is.na(fips)) stop("unknown state: ", state_abbr)

  this_year <- as.integer(format(Sys.Date(), "%Y"))
  years <- list()
  for (y in this_year:first_year) {
    # Unreleased years are expected to fail; their connection warnings are noise.
    d <- tryCatch(suppressWarnings(.fetch_ccd_k_enrollment_year(y, fips)), error = function(e) {
      if (length(years) == 0) NULL else stop("year ", y, ": ", conditionMessage(e), call. = FALSE)
    })
    if (is.null(d) || nrow(d) == 0) {
      if (length(years) == 0) next else break
    }
    years[[as.character(y)]] <- d
  }
  if (length(years) == 0) stop("no CCD kindergarten enrollment returned")
  dplyr::bind_rows(years)
}

.fetch_ccd_k_enrollment_year <- function(year, fips) {
  url <- sprintf(.ccd_kenroll_url, year, as.integer(fips))
  pages <- list()
  while (!is.null(url)) {
    j <- jsonlite::fromJSON(url)
    if (length(j$results) > 0) pages[[length(pages) + 1]] <- j$results
    url <- j[["next"]]
  }
  .parse_ccd_k_enrollment(dplyr::bind_rows(pages))
}

# Internal: API rows -> one row per school-year. Only school totals are kept
# (race and sex 99), and negative NCES codes (-1 missing, -2 not applicable,
# -3 suppressed) become NA.
.parse_ccd_k_enrollment <- function(x) {
  empty <- tibble::tibble(year = integer(), ncessch = character(), k_enrollment = integer())
  if (nrow(x) == 0) return(empty)
  if ("race" %in% names(x)) x <- x[x$race %in% 99, , drop = FALSE]
  if ("sex" %in% names(x))  x <- x[x$sex %in% 99, , drop = FALSE]
  k <- suppressWarnings(as.integer(x$enrollment))
  tibble::tibble(
    year         = as.integer(x$year),
    ncessch      = as.character(x$ncessch),
    k_enrollment = dplyr::if_else(k < 0L, NA_integer_, k)
  ) %>%
    dplyr::distinct(year, ncessch, .keep_all = TRUE)
}


#' Attach NCES kindergarten enrollment to vaccination records
#'
#' Adds \code{nces_k_enrollment}: the NCES kindergarten count for the record's
#' school and school year, from the Common Core of Data (CCD) for public
#' schools and the Private School Survey (PSS) for private ones.  It is its own column and
#' is added even when the state reports its own counts; nothing else changes.
#' Later steps can use it as a denominator for states without counts, or to
#' check state counts that look wrong.
#'
#' A record gets a count when step 2 linked its school to an NCES school
#' (\code{nces_source} \code{"nces_ccd"} or \code{"nces_pss"}) and NCES has
#' a count for that school and year.  Public-school counts are CCD
#' kindergarten membership (\code{\link{download_nces_k_enrollment}});
#' private-school counts are PSS item P160, kindergarten enrollment (not
#' transitional kindergarten or transitional first grade), from the PSS
#' directory step 1 saves (\code{\link{download_nces_directories}}).
#'
#' PSS is biennial (2013-14, 2015-16, ...), so for the years between
#' editions a private school's count is filled in from the editions on either
#' side: their average (rounded to the nearest whole number) when both report
#' kindergarteners, the one that does when the other reports none or doesn't
#' list the school, and the edition before for the newest off-year, until the
#' next edition is out.  Filled-in rows are marked \code{nces_k_imputed =
#' TRUE} (and become \code{enrollment_source = "nces_pss_imputed"} in step
#' 3).  Public-school (CCD) years are never filled.
#'
#' It is \code{NA} for schools without an NCES link, CCD years NCES hasn't
#' released yet, counts CCD reports as missing or suppressed, and private
#' schools reporting no kindergarteners in the editions around the year.
#'
#' \code{\link{standardize_schools}} runs this at the end of step 2, so
#' \code{kinder_vaccination_clean_02} already has the column.  Running it on
#' its own adds the column to an existing step 2 file without re-running step
#' 2; running it again replaces the column.
#'
#' @param df Step 2 output (\code{kinder_vaccination_clean_02}), with
#'   \code{nces_id}, \code{nces_source} and \code{year_source}.
#' @param state_abbr Two-letter state abbreviation (e.g. \code{"md"}).
#' @param nces_dir Directory holding the NCES files
#'   (\code{setup_paths()$nces_dir}); the enrollment is downloaded here if it
#'   is missing or stale (see \code{\link{download_nces_k_enrollment}}).
#' @param max_age_days,refresh Passed to
#'   \code{\link{download_nces_k_enrollment}} and, for the private-school
#'   counts, to the NCES directory download.
#'
#' @return \code{df} with an integer \code{nces_k_enrollment} column and a
#'   logical \code{nces_k_imputed} (TRUE for private-school counts filled in
#'   for a PSS off-year), placed after \code{total_k_students} when that
#'   column exists.  If the enrollment can't be loaded, the count is all
#'   \code{NA}, with a warning.
#'
#' @examples
#' \dontrun{
#' paths <- setup_paths(state = "ma")
#' df <- readRDS(file.path(paths$temp_data_dir, "kinder_vaccination_clean_02.rds"))
#' df <- attach_enrollment(df, "ma", paths$nces_dir)
#' }
#' @export
attach_enrollment <- function(df, state_abbr, nces_dir, max_age_days = 180,
                              refresh = FALSE) {
  needed <- c("nces_id", "nces_source", "year_source")
  missing <- setdiff(needed, names(df))
  if (length(missing) > 0) {
    stop("attach_enrollment() needs step 2 output with ", paste(missing, collapse = ", "),
         " (re-run standardize_schools() with this package version).", call. = FALSE)
  }
  df$nces_k_enrollment <- NULL
  df$nces_k_imputed <- NULL

  enr <- .download_nces_k_enrollment(state_abbr, nces_dir,
                                     first_year = .nces_first_year(df$year_source),
                                     max_age_days = max_age_days, refresh = refresh)

  pss <- .pss_k_enrollment(state_abbr, nces_dir,
                           first_year = .nces_first_year(df$year_source),
                           max_age_days = max_age_days, refresh = refresh)

  year <- .school_year_start(df$year_source)
  key <- paste(df$nces_id, year)
  is_ccd <- df$nces_source %in% "nces_ccd" & !is.na(df$nces_id)
  is_pss <- df$nces_source %in% "nces_pss" & !is.na(df$nces_id)
  counts <- rep(NA_integer_, nrow(df))
  imputed <- rep(FALSE, nrow(df))
  if (!is.null(enr) && nrow(enr) > 0) {
    hit <- match(key, paste(enr$ncessch, enr$year))
    counts[is_ccd] <- enr$k_enrollment[hit[is_ccd]]
  }
  if (!is.null(pss) && nrow(pss) > 0) {
    hit <- match(key, paste(pss$ppin, pss$year))
    counts[is_pss]  <- pss$k_enrollment[hit[is_pss]]
    imputed[is_pss] <- pss$imputed[hit[is_pss]] %in% TRUE
  }
  df$nces_k_enrollment <- counts
  # TRUE where a private school's count was filled in for a PSS off-year.
  df$nces_k_imputed <- imputed & !is.na(counts)
  if ("total_k_students" %in% names(df)) {
    df <- dplyr::relocate(df, "nces_k_enrollment", "nces_k_imputed", .after = "total_k_students")
  } else {
    df <- dplyr::relocate(df, "nces_k_imputed", .after = "nces_k_enrollment")
  }

  latest <- if (is.null(enr) || nrow(enr) == 0) NA_integer_ else max(enr$year)
  pss_years <- if (is.null(pss) || nrow(pss) == 0) integer(0) else sort(unique(pss$year[!pss$imputed]))
  message(sprintf(paste0("NCES kindergarten enrollment: %d of %d rows have a count. ",
                         "Public (CCD): %d rows linked, %d with a count; %d are after the ",
                         "latest CCD year, %s. Private (PSS): %d rows linked, %d with a count ",
                         "(%d filled in for off-years); PSS editions: %s."),
                  sum(!is.na(counts)), nrow(df),
                  sum(is_ccd), sum(!is.na(counts[is_ccd])),
                  sum(is_ccd & !is.na(year) & !is.na(latest) & year > latest),
                  if (is.na(latest)) "none loaded" else
                    sprintf("%d-%02d", latest, (latest + 1L) %% 100L),
                  sum(is_pss), sum(!is.na(counts[is_pss])), sum(df$nces_k_imputed),
                  if (length(pss_years) == 0) "none loaded" else
                    paste(sprintf("%d-%02d", pss_years, (pss_years + 1L) %% 100L), collapse = ", ")))
  df
}

# Internal: PSS kindergarten enrollment (item P160) by school and fall year,
# from the private-school directory step 1 saves. NULL (with a warning) when
# it can't be loaded, so public-school counts are still attached.
.pss_k_enrollment <- function(state_abbr, nces_dir, first_year, max_age_days = 180,
                              refresh = FALSE) {
  dirs <- tryCatch(
    .download_nces_directories(state_abbr, nces_dir, first_year = first_year,
                               max_age_days = max_age_days, refresh = refresh),
    error = function(e) {
      warning("NCES private-school directory could not be loaded (", conditionMessage(e),
              "); private schools get no NCES count.", call. = FALSE)
      NULL
    })
  pss <- dirs$pss
  if (is.null(pss) || !"k_enrollment" %in% names(pss)) return(NULL)
  # The directory's year is the edition's spring year (2014 = 2013-14);
  # counts are keyed by fall year like CCD's.
  reported <- tibble::tibble(ppin = as.character(pss$ppin), year = as.integer(pss$year) - 1L,
                             k_enrollment = as.integer(pss$k_enrollment)) %>%
    dplyr::distinct(ppin, year, .keep_all = TRUE)
  .impute_pss_off_years(reported)
}

# Internal: fill PSS off-years (PSS is biennial) for each school, from the
# editions on either side, as agreed for #61:
#   - both have kindergarteners: their average, rounded to the nearest whole
#     number (halves up);
#   - one is 0 or missing (no kindergarten, or not in that edition): the
#     other;
#   - the newest off-year (no edition after it yet): the edition before;
#   - neither has kindergarteners: NA (no row).
# Only off-years between the first edition and one year past the last are
# filled. Returns `x` with `imputed` (FALSE for reported counts) and the
# filled rows (TRUE).
.impute_pss_off_years <- function(x) {
  x$imputed <- FALSE
  if (nrow(x) == 0) return(x)
  editions <- sort(unique(x$year))
  off <- setdiff(seq(min(editions), max(editions) + 1L), editions)
  filled <- lapply(off, function(y) {
    before <- x[x$year == y - 1L, c("ppin", "k_enrollment")]
    after  <- x[x$year == y + 1L, c("ppin", "k_enrollment")]
    ids <- union(before$ppin, after$ppin)
    a <- before$k_enrollment[match(ids, before$ppin)]
    b <- after$k_enrollment[match(ids, after$ppin)]
    a_ok <- !is.na(a) & a > 0
    b_ok <- !is.na(b) & b > 0
    val <- dplyr::case_when(
      a_ok & b_ok ~ as.integer(floor((a + b) / 2 + 0.5)),
      a_ok        ~ as.integer(a),
      b_ok        ~ as.integer(b),
      TRUE        ~ NA_integer_
    )
    keep <- !is.na(val)
    tibble::tibble(ppin = ids[keep], year = y, k_enrollment = val[keep], imputed = TRUE)
  })
  dplyr::bind_rows(x, filled)
}
