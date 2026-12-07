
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
#   Private schools (PSS) are not covered yet, so they get NA.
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
#' Adds \code{nces_k_enrollment}: the NCES Common Core of Data kindergarten
#' count for the record's school and school year.  It is its own column and
#' is added even when the state reports its own counts; nothing else changes.
#' Later steps can use it as a denominator for states without counts, or to
#' check state counts that look wrong.
#'
#' A record gets a count when step 2 linked its school to a public school in
#' NCES (\code{nces_source == "nces_ccd"}) and CCD has a count for that school
#' and year.  It is \code{NA} for private schools (not covered yet), schools
#' without an NCES link, years CCD hasn't released yet, and counts NCES
#' reports as missing or suppressed.  Newer years are not filled with an
#' older year's count.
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
#'   \code{\link{download_nces_k_enrollment}}.
#'
#' @return \code{df} with an integer \code{nces_k_enrollment} column, placed
#'   after \code{total_k_students} when that column exists.  If the
#'   enrollment can't be loaded, the column is all \code{NA}, with a warning.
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

  enr <- .download_nces_k_enrollment(state_abbr, nces_dir,
                                     first_year = .nces_first_year(df$year_source),
                                     max_age_days = max_age_days, refresh = refresh)

  year <- .school_year_start(df$year_source)
  is_ccd <- df$nces_source %in% "nces_ccd" & !is.na(df$nces_id)
  counts <- rep(NA_integer_, nrow(df))
  if (!is.null(enr) && nrow(enr) > 0) {
    hit <- match(paste(df$nces_id, year), paste(enr$ncessch, enr$year))
    counts[is_ccd] <- enr$k_enrollment[hit[is_ccd]]
  }
  df$nces_k_enrollment <- counts
  if ("total_k_students" %in% names(df)) {
    df <- dplyr::relocate(df, "nces_k_enrollment", .after = "total_k_students")
  }

  latest <- if (is.null(enr) || nrow(enr) == 0) NA_integer_ else max(enr$year)
  message(sprintf(paste0("NCES kindergarten enrollment: %d of %d rows have a count ",
                         "(%d rows link to an NCES public school; ",
                         "%d of those are after the latest CCD year, %s)."),
                  sum(!is.na(counts)), nrow(df), sum(is_ccd),
                  sum(is_ccd & !is.na(year) & !is.na(latest) & year > latest),
                  if (is.na(latest)) "none loaded" else
                    sprintf("%d-%02d", latest, (latest + 1L) %% 100L)))
  df
}
