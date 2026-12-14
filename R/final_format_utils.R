# ==============================================================================
# FINAL FORMATTING UTILITY FUNCTIONS
# ==============================================================================
# State-agnostic utility functions for final data formatting and DQA checks.
# These functions are applied after state-specific cleaning (step 03) has been
# completed and prepare the data for the modelling pipeline.


# ------------------------------------------------------------------------------
# DATA STANDARDISATION
# ------------------------------------------------------------------------------

#' Standardise Kindergarten Data Format
#'
#' @description
#' Renames and type-coerces columns from a raw state data frame to the
#' canonical column names expected by the rest of the preprocessing pipeline.
#' Required columns are mapped to their canonical names; optional columns are
#' included when present.
#'
#' @param df A data frame of raw kindergarten vaccination data.
#' @param cnty_id_col Column name for county ID (optional).
#' @param school_id_col Column name for school ID (required).
#' @param year_col Column name for year (required).
#' @param enrollment_col Column name for enrollment count (required).
#' @param current_col Column name for current-vaccination count (required).
#' @param med_exempt_col Column name for medical-exemption count (required).
#' @param rel_exempt_col Column name for religious-exemption count (required).
#'   If the state does not report medical and religious exemptions separately,
#'   pass placeholder all-\code{NA} columns here and supply
#'   \code{total_exempt_col} instead.
#' @param delayed_col Column name for delayed-vaccination count (optional).
#' @param school_name_col Column name for school name (optional).
#' @param county_name_col Column name for county name (optional).
#' @param vaccine_type_col Column name for vaccine type (optional).
#' @param school_type_col Column name for school type (optional).
#' @param school_level_col Column name for school level (optional).
#' @param level_code_col Column name for level code (optional).
#' @param excluded_note_col Column name for exclusion notes (optional).
#' @param addr_clean_col Column name for cleaned address (optional).
#' @param city_col Column name for city (optional).
#' @param zip_col Column name for ZIP code (optional).
#' @param state_col Column name for state abbreviation (optional).
#' @param business_status_col Column name for business/operational status (optional).
#' @param lat_col Column name for latitude (optional).
#' @param lon_col Column name for longitude (optional).
#' @param total_exempt_col Column name for combined (total) exemption count
#'   (optional).  Use for states that report only a combined exemption count.
#'   When supplied, the output gains a \code{total_exempt} column, and records
#'   with a non-missing \code{total_exempt} are kept by
#'   \code{\link{run_final_formatting}} even if \code{med_exempt} /
#'   \code{rel_exempt} are \code{NA}.
#' @param denominator Where \code{enrollment} comes from:
#'   \describe{
#'     \item{\code{"state"}}{(default) the state's own count in
#'       \code{enrollment_col}, as before.}
#'     \item{\code{"nces"}}{the NCES kindergarten count in
#'       \code{nces_enrollment_col}, for states that report no counts.
#'       \code{enrollment_col} is not needed.  NCES counts are only as good
#'       as the step 2 link to an NCES school: check that links are right
#'       before relying on this.}
#'     \item{\code{"state_then_nces"}}{the state's count, and the NCES count
#'       where the state's is missing (for example suppressed).}
#'   }
#' @param nces_enrollment_col Column of NCES kindergarten counts, added in
#'   step 2 by \code{\link{attach_enrollment}}.  Needed for
#'   \code{denominator = "nces"} or \code{"state_then_nces"}; whenever the
#'   column is present it is also kept in the output as
#'   \code{nces_k_enrollment}, so later checks can compare it with the state
#'   count.
#' @param rate_col Column of vaccination coverage as a proportion (0-1), for
#'   states that report rates instead of counts.  \code{current} is then
#'   \code{round(enrollment * rate)}, using the enrollment chosen by
#'   \code{denominator}.  Give either \code{current_col} or \code{rate_col},
#'   not both.  Values above 1 are an error: convert percentages first.
#' @param exempt_rate_col Column of the combined exemption rate as a
#'   proportion (0-1); \code{total_exempt} is then
#'   \code{round(enrollment * rate)}.  Give either \code{total_exempt_col} or
#'   \code{exempt_rate_col}, not both.
#' @param enrollment_overrides Optional per-school fixes for enrollment counts,
#'   for example ones flagged by the step 4 enrollment checks.  A data frame
#'   with columns \code{school_id}, \code{year} and \code{enrollment}, keyed
#'   the way step 4 reports them: \code{school_id} as in the output, and
#'   \code{year} as a year or a school year (\code{2017} or
#'   \code{"2017-2018"} both mean 2017-18).  \code{enrollment} is the count to
#'   use, or \code{"nces"} to use that row's NCES count.  An override applies
#'   to every row of that school and year (all vaccine types), is applied
#'   before rates are turned into counts, and sets \code{enrollment_source} to
#'   \code{"manual"}.  Overrides that match no row give a warning.
#'
#' @return A \code{data.table} with canonical column names, plus
#'   \code{enrollment_source}: \code{"state"}, \code{"nces_ccd"} (public
#'   school, NCES CCD), \code{"nces_pss"} (private school, NCES PSS; read from
#'   \code{nces_source} when \code{df} has it), \code{"nces_pss_imputed"}
#'   (a PSS count filled in for an off-year; \code{nces_k_imputed}) or
#'   \code{"manual"} for each
#'   row's \code{enrollment} (\code{NA} where there is none), and \code{nces_k_enrollment} when \code{nces_enrollment_col}
#'   is in \code{df}.
#'
#' @importFrom data.table data.table setcolorder
#' @export
standardize_kinder_format <- function(
    df,
    cnty_id_col      = NULL,
    school_id_col,
    year_col,
    enrollment_col   = NULL,
    current_col      = NULL,
    med_exempt_col,
    rel_exempt_col,
    delayed_col      = NULL,
    school_name_col  = NULL,
    county_name_col  = NULL,
    vaccine_type_col = NULL,
    school_type_col  = NULL,
    school_level_col = NULL,
    level_code_col   = NULL,
    excluded_note_col = NULL,
    addr_clean_col   = NULL,
    city_col         = NULL,
    zip_col          = NULL,
    state_col        = NULL,
    business_status_col = NULL,
    lat_col          = NULL,
    lon_col          = NULL,
    total_exempt_col = NULL,
    denominator      = c("state", "nces", "state_then_nces"),
    nces_enrollment_col = "nces_k_enrollment",
    rate_col         = NULL,
    exempt_rate_col  = NULL,
    enrollment_overrides = NULL
) {
  denominator <- match.arg(denominator)
  use_state <- denominator %in% c("state", "state_then_nces")
  use_nces  <- denominator %in% c("nces", "state_then_nces")

  if (use_state && is.null(enrollment_col)) {
    stop("enrollment_col is needed for denominator = \"", denominator, "\".", call. = FALSE)
  }
  if (use_nces && is.null(nces_enrollment_col)) {
    stop("nces_enrollment_col is needed for denominator = \"", denominator, "\".",
         call. = FALSE)
  }
  if (is.null(current_col) == is.null(rate_col)) {
    stop("Give exactly one of current_col (counts) or rate_col (proportions).", call. = FALSE)
  }
  if (!is.null(total_exempt_col) && !is.null(exempt_rate_col)) {
    stop("Give either total_exempt_col (counts) or exempt_rate_col (proportions), not both.",
         call. = FALSE)
  }

  req <- c(
    school_id_col, year_col, if (use_state) enrollment_col,
    current_col, rate_col, med_exempt_col, rel_exempt_col,
    total_exempt_col, exempt_rate_col, if (use_nces) nces_enrollment_col
  )
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    stop("Missing columns in df: ", paste(missing, collapse = ", "),
         if (use_nces && nces_enrollment_col %in% missing)
           " (NCES counts are added in step 2 by attach_enrollment())",
         call. = FALSE)
  }
  
  to_int <- function(x) {
    x <- as.character(x)
    x <- gsub(",", "", x)
    x <- gsub("%", "", x)
    x <- trimws(x)
    x[x == ""] <- NA_character_
    suppressWarnings(as.integer(as.numeric(x)))
  }
  
  to_year <- function(x) {
    x <- as.character(x)
    y <- suppressWarnings(as.integer(x))
    if (all(is.na(y))) {
      m <- regexpr("\\b(19|20)\\d{2}\\b", x)
      y <- ifelse(m > 0, as.integer(regmatches(x, m)), NA_integer_)
    }
    y
  }
  
  to_id <- function(x) {
    x_chr <- as.character(x)
    numeric_like <- grepl("^\\s*-?\\d+\\s*$", x_chr) & !is.na(x_chr)
    if (all(!numeric_like, na.rm = TRUE)) {
      ux <- sort(unique(x_chr[!is.na(x_chr)]))
      out <- match(x_chr, ux)
      return(as.integer(out))
    } else {
      out <- rep(NA_integer_, length(x_chr))
      out[numeric_like] <- suppressWarnings(as.integer(x_chr[numeric_like]))
      return(out)
    }
  }
  
  # Rates must already be proportions: guessing between percent and
  # proportion is how a whole year's counts end up 100x too big.
  to_rate <- function(col) {
    x <- suppressWarnings(as.numeric(df[[col]]))
    if (any(x > 1, na.rm = TRUE)) {
      stop("`", col, "` has values above 1; rates must be proportions (0-1). ",
           "Convert percentages first.", call. = FALSE)
    }
    if (any(x < 0, na.rm = TRUE)) {
      stop("`", col, "` has values below 0; rates must be proportions (0-1).",
           call. = FALSE)
    }
    x
  }

  # Denominator: the state's count, NCES's, or the state's with NCES filling gaps.
  n_rows     <- nrow(df)
  state_enr  <- if (use_state) to_int(df[[enrollment_col]]) else rep(NA_integer_, n_rows)
  has_nces   <- !is.null(nces_enrollment_col) && nces_enrollment_col %in% names(df)
  nces_enr   <- if (has_nces) to_int(df[[nces_enrollment_col]]) else rep(NA_integer_, n_rows)
  enrollment <- switch(denominator,
    state           = state_enr,
    nces            = nces_enr,
    state_then_nces = dplyr::coalesce(state_enr, nces_enr)
  )
  # Which NCES survey a count came from: PSS for schools step 2 linked to a
  # private school (nces_source), else CCD.
  nces_label <- if ("nces_source" %in% names(df)) {
    ifelse(df$nces_source %in% "nces_pss", "nces_pss", "nces_ccd")
  } else {
    rep("nces_ccd", n_rows)
  }
  # PSS counts filled in for an off-year (attach_enrollment()'s nces_k_imputed)
  if ("nces_k_imputed" %in% names(df)) {
    nces_label[nces_label == "nces_pss" & df$nces_k_imputed %in% TRUE] <- "nces_pss_imputed"
  }
  enrollment_source <- dplyr::case_when(
    is.na(enrollment)                        ~ NA_character_,
    denominator == "nces"                    ~ nces_label,
    !is.na(state_enr)                        ~ "state",
    TRUE                                     ~ nces_label
  )

  school_id <- to_id(df[[school_id_col]])
  year      <- to_year(df[[year_col]])
  if (!is.null(enrollment_overrides)) {
    ov <- .apply_enrollment_overrides(
      enrollment_overrides, school_id, year, enrollment, enrollment_source,
      nces_enr = if (has_nces) nces_enr else NULL, to_int = to_int, to_year = to_year
    )
    enrollment        <- ov$enrollment
    enrollment_source <- ov$enrollment_source
  }

  current <- if (!is.null(rate_col)) {
    as.integer(round(enrollment * to_rate(rate_col)))
  } else {
    to_int(df[[current_col]])
  }

  cleaned_data <- data.table::data.table(
    school_id  = school_id,
    year       = year,
    enrollment = enrollment,
    current    = current,
    med_exempt = to_int(df[[med_exempt_col]]),
    rel_exempt = to_int(df[[rel_exempt_col]])
  )
  
  if (!is.null(total_exempt_col)) {
    cleaned_data[, total_exempt := to_int(df[[total_exempt_col]])]
  } else if (!is.null(exempt_rate_col)) {
    cleaned_data[, total_exempt := as.integer(round(enrollment * to_rate(exempt_rate_col)))]
  }
  cleaned_data[, enrollment_source := enrollment_source]
  if (has_nces) {
    cleaned_data[, nces_k_enrollment := nces_enr]
  }
  
  if (!is.null(cnty_id_col) && cnty_id_col %in% names(df)) {
    cleaned_data[, cnty_id := to_id(df[[cnty_id_col]])]
  }
  
  add_char_col <- function(dt, out_name, col_arg) {
    if (!is.null(col_arg) && col_arg %in% names(df)) {
      dt[, (out_name) := as.character(df[[col_arg]])]
    }
  }
  
  add_char_col(cleaned_data, "school_name",     school_name_col)
  add_char_col(cleaned_data, "county_name",     county_name_col)
  add_char_col(cleaned_data, "vaccine_type",    vaccine_type_col)
  add_char_col(cleaned_data, "school_type",     school_type_col)
  add_char_col(cleaned_data, "school_level",    school_level_col)
  add_char_col(cleaned_data, "level_code",      level_code_col)
  add_char_col(cleaned_data, "excluded_note",   excluded_note_col)
  add_char_col(cleaned_data, "addr_clean",      addr_clean_col)
  add_char_col(cleaned_data, "city",            city_col)
  add_char_col(cleaned_data, "zip",             zip_col)
  add_char_col(cleaned_data, "state",           state_col)
  add_char_col(cleaned_data, "business_status", business_status_col)
  
  if (!is.null(lat_col) && lat_col %in% names(df)) {
    cleaned_data[, lat := suppressWarnings(as.numeric(df[[lat_col]]))]
  }
  if (!is.null(lon_col) && lon_col %in% names(df)) {
    cleaned_data[, lon := suppressWarnings(as.numeric(df[[lon_col]]))]
  }
  
  base_cols  <- intersect(
    c("school_id", "year", "enrollment", "enrollment_source", "nces_k_enrollment",
      "current", "med_exempt", "rel_exempt", "total_exempt"),
    names(cleaned_data)
  )
  extra_cols <- intersect(
    c("school_name", "county_name", "cnty_id",
      "vaccine_type", "school_type", "school_level", "level_code",
      "excluded_note", "addr_clean", "city", "zip", "state",
      "business_status", "lat", "lon"),
    names(cleaned_data)
  )
  data.table::setcolorder(cleaned_data, c(base_cols, extra_cols))
  
  cleaned_data
}



#' Apply per-school enrollment overrides
#'
#' Used by \code{\link{standardize_kinder_format}}; see its
#' \code{enrollment_overrides} argument.
#'
#' @param overrides Data frame with \code{school_id}, \code{year},
#'   \code{enrollment} (a count, or \code{"nces"}).
#' @param school_id,year Output ids and years of every row.
#' @param enrollment,enrollment_source Current values for every row.
#' @param nces_enr NCES counts for every row, or \code{NULL} if none.
#' @param to_int,to_year The converters used for the rest of the data, so
#'   overrides are read the same way.
#' @return A list with the updated \code{enrollment} and
#'   \code{enrollment_source}.
#' @keywords internal
#' @noRd
.apply_enrollment_overrides <- function(overrides, school_id, year, enrollment,
                                        enrollment_source, nces_enr, to_int, to_year) {
  need <- c("school_id", "year", "enrollment")
  if (!is.data.frame(overrides) || !all(need %in% names(overrides))) {
    stop("enrollment_overrides must be a data frame with columns ",
         paste(need, collapse = ", "), ".", call. = FALSE)
  }
  ov_id   <- suppressWarnings(as.integer(as.character(overrides$school_id)))
  # One value at a time: to_year() reads a school year ("2017-2018") only
  # when no value in its input is a plain year, so c(2017, "2018-2019")
  # would lose the second.
  ov_year <- vapply(as.character(overrides$year), function(y) as.integer(to_year(y)),
                    integer(1), USE.NAMES = FALSE)
  ov_val  <- trimws(as.character(overrides$enrollment))
  use_nces <- !is.na(ov_val) & tolower(ov_val) == "nces"
  ov_num   <- to_int(ifelse(use_nces, NA_character_, ov_val))

  bad <- is.na(ov_id) | is.na(ov_year) | (!use_nces & (is.na(ov_num) | ov_num < 0))
  if (any(bad)) {
    stop("enrollment_overrides rows ", paste(which(bad), collapse = ", "),
         " need a school_id, a year, and an enrollment that is a count or \"nces\".",
         call. = FALSE)
  }
  key <- paste(ov_id, ov_year)
  if (anyDuplicated(key)) {
    stop("enrollment_overrides has more than one row for: ",
         paste(unique(key[duplicated(key)]), collapse = "; "), " (school_id year).",
         call. = FALSE)
  }
  if (any(use_nces) && is.null(nces_enr)) {
    stop("enrollment_overrides asks for \"nces\" but there is no NCES column ",
         "(added in step 2 by attach_enrollment()).", call. = FALSE)
  }

  row_key <- paste(school_id, year)
  hit <- match(row_key, key)
  rows <- which(!is.na(hit))
  unused <- setdiff(seq_along(key), hit)
  if (length(unused)) {
    warning("enrollment_overrides matched no rows for: ",
            paste(key[unused], collapse = "; "), " (school_id year).", call. = FALSE)
  }
  if (!length(rows)) {
    return(list(enrollment = enrollment, enrollment_source = enrollment_source))
  }

  new_val <- ov_num[hit[rows]]
  from_nces <- use_nces[hit[rows]]
  new_val[from_nces] <- nces_enr[rows][from_nces]
  no_nces <- from_nces & is.na(new_val)
  if (any(no_nces)) {
    stop("enrollment_overrides asks for \"nces\" but there is no NCES count for: ",
         paste(unique(row_key[rows][no_nces]), collapse = "; "), " (school_id year).",
         call. = FALSE)
  }
  enrollment[rows] <- new_val
  enrollment_source[rows] <- "manual"
  message("Enrollment overrides: ", length(unique(hit[rows])), " school-year(s), ",
          length(rows), " row(s) set; enrollment_source = \"manual\".")
  list(enrollment = enrollment, enrollment_source = enrollment_source)
}

# ------------------------------------------------------------------------------
# DQA: AUTOMATIC CORRECTIONS
# ------------------------------------------------------------------------------

#' Remove Records with Zero or Missing Enrollment
#'
#' @description
#' Identifies and removes rows where enrollment is \code{NA} or \eqn{\le 0},
#' exports the removed rows to a CSV in \code{temp_data_dir}, and returns the
#' cleaned data together with an updated DQA report.
#'
#' @param df A data frame with an \code{enrollment} column.
#' @param dqa_report A list used to accumulate DQA results (optional).
#' @param temp_data_dir Directory path for exporting flagged rows.
#' @param state State abbreviation used in the output file name.
#'
#' @return A list with components \code{data} (cleaned data frame) and
#'   \code{report} (updated DQA report list).
#'
#' @importFrom dplyr filter
#' @importFrom readr write_csv
#' @export
dqa_remove_zero_enrollment <- function(df,
                                       dqa_report = NULL,
                                       temp_data_dir,
                                       state = "state") {
  
  flag <- df %>%
    dplyr::filter(is.na(enrollment) | enrollment <= 0)
  
  if (nrow(flag) > 0) {
    readr::write_csv(
      dplyr::select(flag, -dplyr::any_of(".row_id")),
      file.path(temp_data_dir, paste0(state, "_zero_or_missing_enrollment_removed.csv"))
    )
  }
  
  before_n <- nrow(df)
  df <- df %>%
    dplyr::filter(!is.na(enrollment) & enrollment > 0)
  after_n <- nrow(df)
  
  if (!is.null(dqa_report)) {
    dqa_report$enrollment_zero_or_missing <- list(
      removed = before_n - after_n,
      remaining = after_n,
      description = "Rows with zero or missing enrollment"
    )
  }
  
  message("DQA Check: Removed ", before_n - after_n,
          " rows with zero or missing enrollment.")
  
  list(data = df, report = dqa_report)
}


#' Remove Records with Zero Current Vaccinations
#'
#' @description
#' Removes rows where \code{current} is \code{NA} or zero and returns the
#' cleaned data together with an updated DQA report.
#'
#' @param df A data frame with a \code{current} column.
#' @param dqa_report A list used to accumulate DQA results (optional).
#'
#' @return A list with components \code{data} and \code{report}.
#'
#' @importFrom dplyr filter
#' @export
dqa_remove_zero_current <- function(df, dqa_report = NULL) {
  before_n <- nrow(df)
  df <- df %>%
    dplyr::filter(!is.na(current) & current != 0)
  after_n <- nrow(df)
  removed_n <- before_n - after_n
  
  if (!is.null(dqa_report)) {
    dqa_report$current_vacc_zero <- list(
      removed = removed_n,
      remaining = after_n,
      description = "Rows with zero or NA current vaccinations"
    )
  }
  
  message("DQA Check: Removed ", removed_n,
          " rows with zero current vaccinations. Remaining: ", after_n)
  
  list(data = df, report = dqa_report)
}


#' Fix Invalid Count Values
#'
#' @description
#' Applies automatic corrections for impossible count values:
#' \itemize{
#'   \item \code{current < 0} — set \code{current} to \code{NA}
#'   \item \code{current > enrollment} — set \code{current} to \code{NA}
#'   \item any single exemption count or the sum of exemptions exceeds
#'         \code{enrollment} — set both exemption columns to \code{NA}
#'   \item \code{total_exempt > enrollment} (only when the
#'         \code{total_exempt} column is present) — set \code{total_exempt}
#'         to \code{NA}
#' }
#' Before modifying, affected rows are exported as a CSV to \code{temp_data_dir}
#' for audit purposes.
#'
#' @param df A data frame containing count columns.
#' @param dqa_report A list used to accumulate DQA results (optional).
#' @param enrollment_col Name of the enrollment column (default \code{"enrollment"}).
#' @param current_col Name of the current-vaccination column (default
#'   \code{"current"}).
#' @param med_exempt_col Name of the medical-exemption column (default
#'   \code{"med_exempt"}).
#' @param rel_exempt_col Name of the religious-exemption column (default
#'   \code{"rel_exempt"}).
#' @param delayed_col Name of the delayed-vaccination column (default
#'   \code{"delayed"}).  Used only for NA-count reporting.
#' @param note_col Name of the notes column (created if absent; default
#'   \code{"excluded_note"}).
#' @param temp_data_dir Directory path for exporting changed rows.
#' @param state State abbreviation used in the output file name.
#' @param export_prefix Prefix for the export file name (default
#'   \code{"invalid_values_fixed"}).
#' @param total_exempt_col Name of the optional combined-exemption column
#'   (default \code{"total_exempt"}).  Checked only if present in \code{df}.
#'
#' @return A list with components \code{data} and \code{report}.
#'
#' @importFrom readr write_csv
#' @export
dqa_fix_invalid_values <- function(
    df,
    dqa_report = NULL,
    enrollment_col = "enrollment",
    current_col = "current",
    med_exempt_col = "med_exempt",
    rel_exempt_col = "rel_exempt",
    delayed_col = "delayed",
    note_col = "excluded_note",
    temp_data_dir,
    state = "state",
    export_prefix = "invalid_values_fixed",
    total_exempt_col = "total_exempt"
) {
  req <- c(enrollment_col, current_col, med_exempt_col, rel_exempt_col)
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    stop("Missing required columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (missing(temp_data_dir) || is.null(temp_data_dir) || !nzchar(temp_data_dir)) {
    stop("temp_data_dir must be provided (non-empty) to export changed rows.", call. = FALSE)
  }
  if (!dir.exists(temp_data_dir)) dir.create(temp_data_dir, recursive = TRUE)
  
  if (!note_col %in% names(df)) df[[note_col]] <- NA_character_
  
  has_total <- total_exempt_col %in% names(df)
  
  na_before <- list(
    enrollment = sum(is.na(df[[enrollment_col]])),
    current    = sum(is.na(df[[current_col]])),
    med_exempt = sum(is.na(df[[med_exempt_col]])),
    rel_exempt = sum(is.na(df[[rel_exempt_col]]))
  )
  if (has_total) {
    na_before$total_exempt <- sum(is.na(df[[total_exempt_col]]))
  }
  if (delayed_col %in% names(df)) {
    na_before$delayed <- sum(is.na(df[[delayed_col]]))
  }
  
  enroll <- df[[enrollment_col]]
  curr   <- df[[current_col]]
  med    <- df[[med_exempt_col]]
  rel    <- df[[rel_exempt_col]]
  
  neg_current    <- !is.na(curr) & curr < 0
  current_gt_enr <- !is.na(enroll) & !is.na(curr) & curr > enroll
  
  ex_med_gt_enr  <- !is.na(enroll) & !is.na(med) & med > enroll
  ex_rel_gt_enr  <- !is.na(enroll) & !is.na(rel) & rel > enroll
  ex_sum_gt_enr  <- !is.na(enroll) & !is.na(med) & !is.na(rel) & (med + rel) > enroll
  
  invalid_exemptions <- ex_med_gt_enr | ex_rel_gt_enr | ex_sum_gt_enr
  
  if (has_total) {
    total <- df[[total_exempt_col]]
    invalid_total <- !is.na(enroll) & !is.na(total) & total > enroll
  } else {
    invalid_total <- rep(FALSE, nrow(df))
  }
  
  rows_changed <- neg_current | current_gt_enr | invalid_exemptions | invalid_total
  
  if (any(rows_changed, na.rm = TRUE)) {
    changed_rows <- df[rows_changed, , drop = FALSE]
    
    out_path <- file.path(
      temp_data_dir,
      paste0(state, "_", export_prefix, ".csv")
    )
    
    readr::write_csv(dplyr::select(changed_rows, -dplyr::any_of(".row_id")), out_path)
    message("DQA export: wrote ", sum(rows_changed, na.rm = TRUE),
            " changed rows to ", out_path)
  } else {
    message("DQA export: no invalid-value corrections needed (no rows changed).")
  }
  
  n_neg_current        <- sum(neg_current, na.rm = TRUE)
  n_current_gt_enr     <- sum(current_gt_enr, na.rm = TRUE)
  n_invalid_exemptions <- sum(invalid_exemptions | invalid_total, na.rm = TRUE)
  
  if (!is.null(dqa_report)) {
    dqa_report$negative_current <- list(
      count = n_neg_current,
      description = "Rows with current < 0 (set to NA)"
    )
    dqa_report$current_gt_enrollment <- list(
      count = n_current_gt_enr,
      description = "Rows with current > enrollment (set to NA)"
    )
    dqa_report$invalid_exemptions_counts <- list(
      count = n_invalid_exemptions,
      description = "Rows where exemption counts exceed enrollment (set exemptions to NA)"
    )
  }
  
  append_note <- function(old, add) {
    ifelse(is.na(old) | old == "", add, paste0(old, "; ", add))
  }
  
  df[[note_col]] <- ifelse(neg_current,
                           append_note(df[[note_col]], "current <0"),
                           df[[note_col]])
  df[[note_col]] <- ifelse(current_gt_enr,
                           append_note(df[[note_col]], "current > enrollment"),
                           df[[note_col]])
  df[[note_col]] <- ifelse(invalid_exemptions | invalid_total,
                           append_note(df[[note_col]], "exemptions > enrollment"),
                           df[[note_col]])
  
  df[[current_col]]    <- ifelse(neg_current | current_gt_enr, NA, df[[current_col]])
  df[[med_exempt_col]] <- ifelse(invalid_exemptions, NA, df[[med_exempt_col]])
  df[[rel_exempt_col]] <- ifelse(invalid_exemptions, NA, df[[rel_exempt_col]])
  if (has_total) {
    df[[total_exempt_col]] <- ifelse(invalid_total, NA, df[[total_exempt_col]])
  }
  
  na_after <- list(
    enrollment = sum(is.na(df[[enrollment_col]])),
    current    = sum(is.na(df[[current_col]])),
    med_exempt = sum(is.na(df[[med_exempt_col]])),
    rel_exempt = sum(is.na(df[[rel_exempt_col]]))
  )
  if (has_total) {
    na_after$total_exempt <- sum(is.na(df[[total_exempt_col]]))
  }
  if (delayed_col %in% names(df)) {
    na_after$delayed <- sum(is.na(df[[delayed_col]]))
  }
  
  if (!is.null(dqa_report)) {
    dqa_report$na_counts <- list(
      before = na_before,
      after  = na_after,
      description = "NA counts before and after invalid-value corrections (count columns)"
    )
  }
  
  list(data = df, report = dqa_report)
}


# ------------------------------------------------------------------------------
# DQA: FLAGGING CHECKS (no automatic removals)
# ------------------------------------------------------------------------------

#' Check for Duplicate School-Year Combinations
#'
#' @description
#' Identifies duplicate \code{school_id}-\code{year}-\code{school_name}
#' combinations, distinguishes identical from conflicting duplicates, and
#' optionally exports conflicting cases to a CSV.
#'
#' @param df A data frame with \code{school_id}, \code{year}, and
#'   \code{school_name} columns.
#' @param state_dir State-specific directory (used to determine output location).
#' @param state State abbreviation.
#'
#' @return A list with components \code{data} (unchanged) and \code{n_flagged}.
#'
#' @importFrom dplyr group_by summarise filter n semi_join n_distinct pick all_of across distinct ungroup
#' @importFrom readr write_csv
#' @export
dqa_check_duplicates <- function(df, state_dir = NULL, state = "state") {
  core_cols <- colnames(df)[1:min(10, ncol(df))]
  core_data_cols <- setdiff(core_cols, c("school_id", "year"))
  
  dup_counts <- df %>%
    dplyr::group_by(school_id, year) %>%
    dplyr::summarise(n = dplyr::n(), .groups = "drop") %>%
    dplyr::filter(n > 1)
  
  if (nrow(dup_counts) > 0) {
    message("Found ", nrow(dup_counts), " duplicated school_id-year combinations.")
    
    dupes <- df %>%
      dplyr::semi_join(dup_counts, by = c("school_id", "year")) %>%
      dplyr::group_by(school_id, year) %>%
      dplyr::summarise(
        n_rows = dplyr::n(),
        all_identical = dplyr::n_distinct(dplyr::pick(dplyr::all_of(core_data_cols))) == 1,
        .groups = "drop"
      )
    
    true_dupes <- dupes %>% dplyr::filter(all_identical)
    if (nrow(true_dupes) > 0) {
      message("Merging ", nrow(true_dupes), " identical duplicates.")
      df <- df %>%
        dplyr::group_by(school_id, year) %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(core_cols)), .keep_all = TRUE) %>%
        dplyr::ungroup()
    }
    
    diff_dupes <- dupes %>% dplyr::filter(!all_identical)
    if (nrow(diff_dupes) > 0) {
      message("Found ", nrow(diff_dupes), " duplicates with conflicting core data.")
      conflict_rows <- df %>%
        dplyr::semi_join(diff_dupes, by = c("school_id", "year"))
      print(head(conflict_rows, 10))
      if (!is.null(state_dir)) {
        readr::write_csv(conflict_rows, file.path(state_dir, "duplicate_conflicts.csv"))
      }
    }
  } else {
    message("No duplicate school_id-year combinations found in core columns.")
  }
  
  list(data = df, n_flagged = nrow(dup_counts))
}


#' Check for Negative Values in Key Columns
#'
#' @description
#' Flags rows containing negative values in \code{current}, \code{med_exempt},
#' \code{rel_exempt}, \code{total_exempt} (if present), or \code{enrollment}
#' and optionally exports them to a CSV.
#'
#' @param df A data frame with numeric vaccination count columns.
#' @param state_dir State-specific directory for exporting flagged rows.
#' @param state State abbreviation.
#'
#' @return A list with components \code{data} (unchanged) and \code{n_flagged}.
#'
#' @importFrom dplyr filter
#' @importFrom readr write_csv
#' @export
dqa_check_negatives <- function(df, state_dir = NULL, state = "state") {
  total_neg <- if ("total_exempt" %in% names(df)) df$total_exempt < 0 else FALSE
  
  negatives <- df %>%
    dplyr::filter(current < 0 | med_exempt < 0 | rel_exempt < 0 | enrollment < 0 |
                    .env$total_neg)
  
  if (nrow(negatives) > 0) {
    warning("Found negative values in ", nrow(negatives), " rows.")
    print(head(negatives, 5))
    if (!is.null(state_dir)) {
      readr::write_csv(negatives, file.path(state_dir, "negatives_check.csv"))
    }
  }
  
  list(data = df, n_flagged = nrow(negatives))
}


#' Check for Values Exceeding Enrollment
#'
#' @description
#' Flags rows where \code{current}, \code{med_exempt}, \code{rel_exempt}, or
#' \code{total_exempt} (if present) individually exceed \code{enrollment} and
#' optionally exports them to a CSV.
#'
#' @param df A data frame with numeric vaccination count columns.
#' @param state_dir State-specific directory for exporting flagged rows.
#' @param state State abbreviation.
#'
#' @return A list with components \code{data} (unchanged) and \code{n_flagged}.
#'
#' @importFrom dplyr filter
#' @importFrom readr write_csv
#' @export
dqa_check_too_high <- function(df, state_dir = NULL, state = "state") {
  total_high <- if ("total_exempt" %in% names(df)) df$total_exempt > df$enrollment else FALSE
  
  too_high <- df %>%
    dplyr::filter(current > enrollment | med_exempt > enrollment | rel_exempt > enrollment |
                    .env$total_high)
  
  if (nrow(too_high) > 0) {
    warning("Found higher-than-enrollment values for current/exempt in ", nrow(too_high), " rows.")
    print(head(too_high, 5))
    if (!is.null(state_dir)) {
      readr::write_csv(too_high, file.path(state_dir, "too_high_check.csv"))
    }
  }
  
  list(data = df, n_flagged = nrow(too_high))
}


#' Check for Coverage Outliers
#'
#' @description
#' Adds an \code{mmr_coverage} column (\code{current / enrollment}) and flags
#' rows with unrealistic values (less than 0 or greater than 105%).
#'
#' @param df A data frame with \code{current} and \code{enrollment} columns.
#' @param state_dir State-specific directory for exporting flagged rows.
#' @param state State abbreviation.
#'
#' @return A list with components \code{data} (with \code{mmr_coverage} added)
#'   and \code{n_flagged}.
#'
#' @importFrom dplyr mutate filter
#' @importFrom readr write_csv
#' @export
dqa_check_coverage_outliers <- function(df, state_dir = NULL, state = "state") {
  df <- df %>%
    dplyr::mutate(mmr_coverage = current / enrollment)
  
  coverage_outliers <- df %>%
    dplyr::filter(!is.na(mmr_coverage) & (mmr_coverage < 0 | mmr_coverage > 1.05))
  
  if (nrow(coverage_outliers) > 0) {
    warning("Found ", nrow(coverage_outliers), " rows with unrealistic coverage (<0 or >105%).")
    print(head(coverage_outliers, 5))
    if (!is.null(state_dir)) {
      readr::write_csv(coverage_outliers, file.path(state_dir, "coverage_outliers.csv"))
    }
  }
  
  list(data = df, n_flagged = nrow(coverage_outliers))
}


#' Check for Over-Coverage
#'
#' @description
#' Flags rows where \code{current} plus exemptions exceeds \code{enrollment}.
#' Exemptions are \code{med_exempt + rel_exempt} when both are present;
#' otherwise \code{total_exempt} is used if that column exists.  Rows are
#' flagged only, not modified.
#'
#' @param df A data frame with vaccination count columns.
#' @param state_dir State-specific directory for exporting flagged rows.
#' @param state State abbreviation.
#'
#' @return A list with components \code{data} (unchanged) and \code{n_flagged}.
#'
#' @importFrom dplyr filter
#' @importFrom readr write_csv
#' @export
dqa_check_over_coverage <- function(df, state_dir = NULL, state = "state") {
  exempt_sum <- df$med_exempt + df$rel_exempt
  if ("total_exempt" %in% names(df)) {
    exempt_sum <- dplyr::coalesce(exempt_sum, as.numeric(df$total_exempt))
  }
  
  over_coverage <- df %>%
    dplyr::filter(!is.na(enrollment) & (current + .env$exempt_sum) > enrollment)
  
  if (nrow(over_coverage) > 0) {
    warning("Found ", nrow(over_coverage), " rows where current + exempt exceed enrollment.")
    print(head(over_coverage, 5))
    if (!is.null(state_dir)) {
      readr::write_csv(over_coverage, file.path(state_dir, "over_coverage_check.csv"))
    }
  }
  
  list(data = df, n_flagged = nrow(over_coverage))
}


#' Check for Enrollment Deviations from School Historical Average
#'
#' @description
#' Flags rows where a school's enrollment deviates more than \code{threshold}
#' (as a fraction) from that school's mean enrollment across all years.
#' Flagged rows and the full year-history for flagged schools are exported to
#' \code{temp_data_dir}.
#'
#' @param df A data frame with \code{school_id}, \code{year}, and
#'   \code{enrollment} columns.
#' @param state_dir State-specific directory (currently unused; kept for API
#'   consistency).
#' @param state State abbreviation.
#' @param threshold Fractional deviation threshold (default \code{0.5} = 50\%).
#'
#' @details When the data has \code{nces_k_enrollment} (see
#'   \code{\link{attach_enrollment}}), flagged rows also show it, with
#'   \code{enrollment_to_nces} (enrollment divided by the NCES count, for rows
#'   whose enrollment is not itself the NCES count).  A ratio near 1 suggests
#'   the change across years is real; far from 1, the state's count may be
#'   wrong.  Nothing is changed: fix counts with the
#'   \code{enrollment_overrides} argument of
#'   \code{\link{standardize_kinder_format}}.
#'
#' @return A list with components \code{data} (unchanged), \code{n_flagged}
#'   and \code{flagged} (the flagged rows).
#'
#' @importFrom dplyr group_by mutate if_else ungroup filter arrange desc select all_of any_of left_join distinct
#' @importFrom readr write_csv
#' @export
dqa_check_enrollment_deviation <- function(df,
                                           state_dir = NULL,
                                           state = "state",
                                           threshold = 0.5) {
  
  req <- c("school_id", "year", "enrollment")
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    warning("Skipping enrollment deviation check; missing columns: ",
            paste(missing, collapse = ", "))
    return(list(data = df, n_flagged = NA_integer_))
  }
  
  info_cols <- intersect(c("school_name", "county_name"), names(df))
  
  enrollment_deviation <- df %>%
    dplyr::group_by(school_id) %>%
    dplyr::mutate(
      mean_enrollment = mean(enrollment, na.rm = TRUE),
      pct_diff_from_mean = dplyr::if_else(
        is.na(mean_enrollment) | mean_enrollment == 0,
        NA_real_,
        (enrollment - mean_enrollment) / mean_enrollment
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(pct_diff_from_mean) & abs(pct_diff_from_mean) > threshold) %>%
    .add_nces_comparison()
  
  if (nrow(enrollment_deviation) > 0) {
    warning(
      "Found ", nrow(enrollment_deviation),
      " rows with enrollment differing >", threshold * 100,
      "% from that school's mean across years.",
      .count_by_source(enrollment_deviation)
    )
    
    preview_cols <- c("school_id", "cnty_id", info_cols, "year",
                      "enrollment", "mean_enrollment", "pct_diff_from_mean",
                      .nces_comparison_cols())
    preview_cols <- intersect(preview_cols, names(enrollment_deviation))
    
    print(
      enrollment_deviation %>%
        dplyr::arrange(dplyr::desc(abs(pct_diff_from_mean))) %>%
        dplyr::select(dplyr::all_of(preview_cols)) %>%
        head(5)
    )
    
    if (!is.null(state_dir)) {
      if (!dir.exists(state_dir)) dir.create(state_dir, recursive = TRUE)
      
      readr::write_csv(
        enrollment_deviation,
        file.path(state_dir, "enrollment_deviation_check.csv")
      )
      
      flagged_school_ids <- unique(enrollment_deviation$school_id)
      school_history <- df %>%
        dplyr::filter(school_id %in% flagged_school_ids) %>%
        dplyr::left_join(
          enrollment_deviation %>%
            dplyr::select(school_id, dplyr::any_of("mean_enrollment")) %>%
            dplyr::distinct(),
          by = "school_id"
        )
      readr::write_csv(
        school_history,
        file.path(state_dir, "enrollment_deviation_school_history.csv")
      )
    }
  } else {
    message("No enrollment deviations >", threshold * 100, "% from school mean found.")
  }
  
  list(data = df, n_flagged = nrow(enrollment_deviation), flagged = enrollment_deviation)
}


#' Check for Current Vaccination Deviations from School Historical Average
#'
#' @description
#' Flags rows where a school's current vaccination count deviates more than
#' \code{threshold} from that school's mean across years.  Flagged rows and
#' school histories are exported to \code{temp_data_dir}.
#'
#' @param df A data frame with \code{school_id}, \code{year}, and \code{current}
#'   columns.
#' @param temp_data_dir Directory path for exporting flagged rows.
#' @param state State abbreviation.
#' @param threshold Fractional deviation threshold (default \code{0.5} = 50\%).
#'
#' @return A list with components \code{data} (unchanged) and \code{n_flagged}.
#'
#' @importFrom dplyr group_by mutate if_else ungroup filter arrange desc select all_of any_of left_join distinct
#' @importFrom readr write_csv
#' @export
dqa_check_current_deviation <- function(df,
                                        temp_data_dir,
                                        state = "state",
                                        threshold = 0.5) {
  
  req <- c("school_id", "year", "current")
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    warning("Skipping current deviation check; missing columns: ",
            paste(missing, collapse = ", "))
    return(list(data = df, n_flagged = NA_integer_))
  }
  
  if (missing(temp_data_dir) || is.null(temp_data_dir) || !nzchar(temp_data_dir)) {
    stop("temp_data_dir must be provided (non-empty) to save deviation CSV.", call. = FALSE)
  }
  if (!dir.exists(temp_data_dir)) dir.create(temp_data_dir, recursive = TRUE)
  
  info_cols <- intersect(c("school_name", "county_name"), names(df))
  
  current_deviation <- df %>%
    dplyr::group_by(school_id) %>%
    dplyr::mutate(
      mean_current = mean(current, na.rm = TRUE),
      pct_diff_from_mean = dplyr::if_else(
        is.na(mean_current) | mean_current == 0,
        NA_real_,
        (current - mean_current) / mean_current
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!is.na(pct_diff_from_mean) & abs(pct_diff_from_mean) > threshold)
  
  if (nrow(current_deviation) > 0) {
    warning("Found ", nrow(current_deviation),
            " rows with 'current' differing >", threshold * 100,
            "% from that school's mean across years.")
    
    preview_cols <- c("school_id", "cnty_id", info_cols, "year",
                      "current", "mean_current", "pct_diff_from_mean")
    preview_cols <- intersect(preview_cols, names(current_deviation))
    
    print(
      current_deviation %>%
        dplyr::arrange(dplyr::desc(abs(pct_diff_from_mean))) %>%
        dplyr::select(dplyr::all_of(preview_cols)) %>%
        head(5)
    )
    
    out_path <- file.path(temp_data_dir, paste0(state, "_current_deviation_check.csv"))
    readr::write_csv(current_deviation, out_path)
    message("Saved current deviation check CSV to: ", out_path)
    
    flagged_school_ids <- unique(current_deviation$school_id)
    school_history <- df %>%
      dplyr::filter(school_id %in% flagged_school_ids) %>%
      dplyr::left_join(
        current_deviation %>%
          dplyr::select(school_id, dplyr::any_of("mean_current")) %>%
          dplyr::distinct(),
        by = "school_id"
      )
    history_path <- file.path(temp_data_dir, paste0(state, "_current_deviation_school_history.csv"))
    readr::write_csv(school_history, history_path)
    message("Saved current deviation school history CSV to: ", history_path)
    
  } else {
    message("No current deviations >", threshold * 100, "% from school mean found.")
  }
  
  list(data = df, n_flagged = nrow(current_deviation))
}


#' Check for Extreme Enrollment Outliers
#'
#' @description
#' Flags rows where a school's enrollment in a given year is more than
#' \code{threshold} times, or less than \code{1 / threshold} times, that
#' school's median enrollment across all years.  Flagged rows are exported to
#' \code{temp_data_dir}.
#'
#' @param df A data frame with \code{school_id} and \code{enrollment} columns.
#' @param temp_data_dir Directory path for exporting flagged rows.
#' @param state State abbreviation.
#' @param threshold Multiplier threshold (default \code{10}).
#'
#' @details As in \code{\link{dqa_check_enrollment_deviation}}, flagged rows
#'   show \code{nces_k_enrollment} and \code{enrollment_to_nces} when the data
#'   has NCES counts.
#'
#' @return A list with components \code{data} (unchanged), \code{n_flagged}
#'   and \code{flagged} (the flagged rows).
#'
#' @importFrom dplyr group_by summarise left_join filter mutate case_when arrange desc select all_of ungroup
#' @importFrom stats median
#' @importFrom readr write_csv
#' @export
dqa_check_extreme_outliers <- function(df,
                                       temp_data_dir,
                                       state = "state",
                                       threshold = 10) {
  
  req <- c("school_id", "enrollment")
  missing <- setdiff(req, names(df))
  if (length(missing) > 0) {
    warning("Skipping extreme enrollment outlier check; missing columns: ",
            paste(missing, collapse = ", "))
    return(list(data = df, n_flagged = NA_integer_))
  }
  
  if (missing(temp_data_dir) || is.null(temp_data_dir) || !nzchar(temp_data_dir)) {
    stop("temp_data_dir must be provided (non-empty) to save outlier CSV.", call. = FALSE)
  }
  if (!dir.exists(temp_data_dir)) dir.create(temp_data_dir, recursive = TRUE)
  
  median_enrollment <- df %>%
    dplyr::group_by(school_id) %>%
    dplyr::summarise(
      median_enroll = stats::median(enrollment, na.rm = TRUE),
      .groups = "drop"
    )
  
  outliers <- df %>%
    dplyr::left_join(median_enrollment, by = "school_id") %>%
    dplyr::filter(
      !is.na(median_enroll),
      median_enroll > 0,
      enrollment >= threshold * median_enroll |
        enrollment <= median_enroll / threshold
    ) %>%
    dplyr::mutate(
      ratio_to_median = enrollment / median_enroll,
      outlier_type = dplyr::case_when(
        enrollment >= threshold * median_enroll ~ "high",
        enrollment <= median_enroll / threshold ~ "low"
      )
    ) %>%
    .add_nces_comparison()
  
  if (nrow(outliers) > 0) {
    warning(
      "Found ", nrow(outliers),
      " rows with extreme enrollment values (\u2265",
      threshold, "x or \u22641/", threshold,
      "x that school's median across years).",
      .count_by_source(outliers)
    )
    
    info_cols <- intersect(c("school_name", "county_name"), names(outliers))
    
    preview_cols <- c("school_id", "cnty_id", info_cols, "year",
                      "enrollment", "median_enroll", "ratio_to_median", "outlier_type",
                      .nces_comparison_cols())
    preview_cols <- intersect(preview_cols, names(outliers))
    
    print(
      outliers %>%
        dplyr::mutate(extremeness = pmax(ratio_to_median, 1 / ratio_to_median)) %>%
        dplyr::arrange(dplyr::desc(extremeness)) %>%
        dplyr::select(dplyr::all_of(preview_cols)) %>%
        head(5)
    )
    
    out_path <- file.path(
      temp_data_dir,
      paste0(state, "_extreme_enrollment_outliers.csv")
    )
    readr::write_csv(outliers, out_path)
    message("Saved extreme enrollment outliers CSV to: ", out_path)
    
  } else {
    message(
      "No extreme enrollment outliers found (\u2265",
      threshold, "x or \u22641/", threshold,
      "x median)."
    )
  }
  
  list(data = df, n_flagged = nrow(outliers), flagged = outliers)
}



#' Add the NCES count beside flagged enrollment rows
#'
#' Adds \code{enrollment_to_nces} (enrollment / \code{nces_k_enrollment}) when
#' the data has NCES counts.  Rows whose enrollment is the NCES count
#' (\code{enrollment_source} \code{"nces_ccd"} or \code{"nces_pss"}, or a
#' manual override set to the NCES count) get \code{NA}: comparing a count with itself says nothing.
#' @param df Flagged rows.
#' @return \code{df}, with \code{enrollment_to_nces} when possible.
#' @keywords internal
#' @noRd
.add_nces_comparison <- function(df) {
  if (!"nces_k_enrollment" %in% names(df)) return(df)
  own <- if ("enrollment_source" %in% names(df)) {
    !df$enrollment_source %in% c("nces_ccd", "nces_pss", "nces_pss_imputed")
  } else {
    rep(TRUE, nrow(df))
  }
  nces <- as.numeric(df$nces_k_enrollment)
  # A manual override set to the NCES count is the NCES count too. (A state
  # count that happens to equal NCES keeps its ratio of 1: that agreement is
  # the point of the comparison.)
  if ("enrollment_source" %in% names(df)) {
    own <- own & !(df$enrollment_source %in% "manual" & !is.na(nces) &
                     (df$enrollment == nces) %in% TRUE)
  }
  df$enrollment_to_nces <- ifelse(own & !is.na(nces) & nces > 0,
                                  round(df$enrollment / nces, 2), NA_real_)
  df
}

#' Columns to show beside flagged enrollment rows
#' @keywords internal
#' @noRd
.nces_comparison_cols <- function() {
  c("enrollment_source", "nces_k_enrollment", "enrollment_to_nces")
}

#' " (by enrollment source: state 10, nces_ccd 2)", or "" without the column
#' @keywords internal
#' @noRd
.count_by_source <- function(df) {
  if (!"enrollment_source" %in% names(df) || nrow(df) == 0L) return("")
  src <- ifelse(is.na(df$enrollment_source), "none", df$enrollment_source)
  tab <- table(src)
  paste0(" (by enrollment source: ",
         paste(names(tab), as.integer(tab), collapse = ", "), ")")
}

#' Enrollment by source and year
#'
#' @description
#' Tabulates where each school-year's \code{enrollment} came from (the
#' \code{enrollment_source} column set by
#' \code{\link{standardize_kinder_format}}): rows, schools, total enrollment,
#' and each source's share of the year's enrollment.  Written by
#' \code{\link{run_final_formatting}} as
#' \code{cleaned_data_enrollment_sources}.
#'
#' @param cleaned_data Cleaned data with \code{year}, \code{enrollment} and
#'   \code{enrollment_source} (and \code{vaccine_type}, if present, to keep
#'   series apart).
#' @return A data frame with one row per (vaccine type,) year and source, or
#'   \code{NULL} when there is no \code{enrollment_source} column (data from
#'   before it was added).
#'
#' @importFrom dplyr group_by summarise mutate ungroup arrange n n_distinct any_of across
#' @export
summarise_enrollment_sources <- function(cleaned_data) {
  if (!"enrollment_source" %in% names(cleaned_data)) return(NULL)
  grp <- intersect(c("vaccine_type", "year"), names(cleaned_data))
  cleaned_data %>%
    dplyr::mutate(enrollment_source = ifelse(is.na(enrollment_source), "none",
                                             enrollment_source)) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(grp, "enrollment_source")))) %>%
    dplyr::summarise(
      n_rows           = dplyr::n(),
      n_schools        = dplyr::n_distinct(school_id),
      enrollment_total = sum(enrollment, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp))) %>%
    dplyr::mutate(pct_enrollment = round(100 * enrollment_total / sum(enrollment_total), 1)) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(dplyr::across(dplyr::all_of(c(grp, "enrollment_source"))))
}

# ------------------------------------------------------------------------------
# FINAL FORMATTING HELPERS
# ------------------------------------------------------------------------------

#' Select and Validate Required Columns
#'
#' @description
#' Keeps only the required columns and any optional columns that are present.
#' Issues a warning for any required columns that are missing.
#'
#' @param df A data frame to format.
#' @param required_cols Character vector of required column names.
#' @param optional_cols Character vector of optional column names.
#'
#' @return A data frame containing only the required and present optional columns.
#'
#' @importFrom dplyr select all_of
#' @export
format_select_columns <- function(df,
                                  required_cols = c("year", "school_id", "school_name",
                                                    "cnty_id", "school_county",
                                                    "enrollment", "current", "delayed",
                                                    "med_exempt", "rel_exempt"),
                                  optional_cols = c("school_type")) {
  missing_cols <- setdiff(required_cols, colnames(df))
  if (length(missing_cols) > 0) {
    warning("Missing required columns: ", paste(missing_cols, collapse = ", "))
  } else {
    message("All required columns are present.")
  }
  
  keep_cols <- c(required_cols, intersect(optional_cols, colnames(df)))
  df <- df %>% dplyr::select(dplyr::all_of(keep_cols))
  
  message("Columns in dataset: ", paste(colnames(df), collapse = ", "))
  
  return(df)
}


#' Validate and Fix Column Classes
#'
#' @description
#' Coerces each recognised column in \code{df} to its expected class
#' (\code{integer}, \code{numeric}, or \code{character}).  Warns when a
#' coercion is required or when the result does not match the expected class.
#'
#' @param df A data frame to validate.
#' @param warn_on_change Logical; warn when a column is coerced (default
#'   \code{TRUE}).
#' @param warn_on_missing Logical; warn when an expected column is absent
#'   (default \code{FALSE}).
#'
#' @return A data frame with corrected column classes.
#'
#' @export
format_fix_column_classes <- function(df, warn_on_change = TRUE, warn_on_missing = FALSE) {
  
  expected_classes <- list(
    year             = "integer",
    school_id        = "integer",
    enrollment       = "integer",
    current          = "integer",
    med_exempt       = "integer",
    rel_exempt       = "integer",
    total_exempt     = "integer",
    nces_k_enrollment = "integer",
    enrollment_source = "character",
    school_name      = "character",
    county_name      = "character",
    school_type      = "character",
    school_level     = "character",
    excluded_note    = "character",
    addr_clean       = "character",
    city             = "character",
    zip              = "character",
    state            = "character",
    business_status  = "character",
    lat              = "numeric",
    lon              = "numeric",
    district         = "character",
    district_std     = "character"
  )
  
  cols_present <- intersect(names(expected_classes), names(df))
  
  if (warn_on_missing) {
    cols_missing <- setdiff(names(expected_classes), names(df))
    if (length(cols_missing) > 0) {
      warning("Missing columns (skipped): ", paste(cols_missing, collapse = ", "))
    }
  }
  
  to_int <- function(x) {
    x <- as.character(x)
    x <- gsub(",", "", x)
    x <- gsub("%", "", x)
    x <- trimws(x)
    x[x == ""] <- NA_character_
    suppressWarnings(as.integer(as.numeric(x)))
  }
  
  for (col in cols_present) {
    expected <- expected_classes[[col]]
    before_class <- class(df[[col]])[1]
    
    if (expected == "integer") {
      df[[col]] <- to_int(df[[col]])
    } else if (expected == "numeric") {
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    } else if (expected == "character") {
      df[[col]] <- as.character(df[[col]])
    }
    
    after_class <- class(df[[col]])[1]
    
    if (warn_on_change && before_class != expected) {
      warning("Column '", col, "' coerced from '", before_class, "' to expected '", expected, "'.")
    }
    
    if (after_class != expected) {
      warning("Column '", col, "' is class '", after_class,
              "' after coercion, but expected '", expected, "'.")
    }
  }
  
  return(df)
}


#' Print a DQA Summary Report to the Console
#'
#' @description
#' Prints a human-readable summary of issues found and corrected, drawn from
#' the \code{dqa_report} list populated by the DQA check functions.
#'
#' @param dqa_report A named list of DQA results as returned/updated by the
#'   \code{dqa_*} family of functions.
#'
#' @return \code{NULL}, invisibly.  Called for its side-effect of printing.
#'
#' @export
print_dqa_summary <- function(dqa_report) {
  get_in <- function(x, path, default = NA) {
    cur <- x
    for (p in path) {
      if (is.null(cur) || !is.list(cur) || is.null(cur[[p]])) return(default)
      cur <- cur[[p]]
    }
    cur
  }
  
  fmt <- function(x) {
    if (is.na(x)) "(not recorded)" else as.character(x)
  }
  
  message("\n========================================")
  message("DATA QUALITY ASSESSMENT SUMMARY REPORT")
  message("========================================")
  
  message("Initial records: ", fmt(get_in(dqa_report, c("total_records_start"), NA)))
  message("Final records:   ", fmt(get_in(dqa_report, c("total_records_end"), NA)))
  message("Total removed:   ", fmt(get_in(dqa_report, c("total_records_removed"), NA)))
  
  message("\nISSUES FOUND AND CORRECTED:")
  
  message("  - Zero/missing enrollment: ",
          fmt(get_in(dqa_report, c("enrollment_zero_or_missing", "removed"), NA)), " removed")
  message("  - Zero current vaccinations: ",
          fmt(get_in(dqa_report, c("current_vacc_zero", "removed"), NA)), " removed")
  
  neg_new <- get_in(dqa_report, c("negative_current", "count"), NA)
  ex_new  <- get_in(dqa_report, c("invalid_exemptions_counts", "count"), NA)
  curr_gt <- get_in(dqa_report, c("current_gt_enrollment", "count"), NA)
  
  has_new <- !is.na(neg_new) || !is.na(ex_new) || !is.na(curr_gt)
  
  if (has_new) {
    message("  - Current < 0: ", ifelse(is.na(neg_new), 0, neg_new), " set to NA")
    message("  - Current > enrollment: ", ifelse(is.na(curr_gt), 0, curr_gt), " set to NA")
    message("  - Exemption counts > enrollment: ", ifelse(is.na(ex_new), 0, ex_new), " set to NA")
  } else {
    neg_old <- get_in(dqa_report, c("negative_coverage", "count"), NA)
    ex_old  <- get_in(dqa_report, c("exemptions_over_100", "count"), NA)
    message("  - Negative coverage: ", ifelse(is.na(neg_old), 0, neg_old), " set to NA")
    message("  - Exemptions >100%: ", ifelse(is.na(ex_old), 0, ex_old), " set to NA")
  }
  
  message("\nNA COUNTS AFTER CORRECTIONS:")
  
  na_after_enrollment <- get_in(dqa_report, c("na_counts", "after", "enrollment"), NA)
  na_after_current    <- get_in(dqa_report, c("na_counts", "after", "current"), NA)
  na_after_med_exempt <- get_in(dqa_report, c("na_counts", "after", "med_exempt"), NA)
  na_after_rel_exempt <- get_in(dqa_report, c("na_counts", "after", "rel_exempt"), NA)
  na_after_total_exempt <- get_in(dqa_report, c("na_counts", "after", "total_exempt"), NA)
  
  if (!all(is.na(c(na_after_current, na_after_med_exempt, na_after_rel_exempt, na_after_enrollment)))) {
    message("  - enrollment: ", fmt(na_after_enrollment))
    message("  - current:    ", fmt(na_after_current))
    message("  - med_exempt: ", fmt(na_after_med_exempt))
    message("  - rel_exempt: ", fmt(na_after_rel_exempt))
    if (!is.na(na_after_total_exempt)) {
      message("  - total_exempt: ", fmt(na_after_total_exempt))
    }
  } else {
    message("  - vaccine_coverage: ", fmt(get_in(dqa_report, c("na_counts", "after", "vaccine_coverage"), NA)))
    message("  - percent_medical_exemption: ", fmt(get_in(dqa_report, c("na_counts", "after", "percent_medical_exemption"), NA)))
    message("  - percent_religious_exemption: ", fmt(get_in(dqa_report, c("na_counts", "after", "percent_religious_exemption"), NA)))
  }
  
  message("========================================\n")
}


# ------------------------------------------------------------------------------
# WRAPPER
# ------------------------------------------------------------------------------

#' Run Final Formatting and DQA Checks
#'
#' @description
#' State-agnostic wrapper that, for each vaccine series requested:
#' \enumerate{
#'   \item Loads the state-specific cleaned data from step 03.
#'   \item Filters to that vaccine type.
#'   \item Applies automatic DQA corrections (zero enrollment, invalid counts).
#'   \item Selects and type-coerces columns to the canonical format.
#'   \item Saves \code{cleaned_data} (a CSV by default, see \code{final_format})
#'         to \code{clean_data_dir}, with \code{cleaned_data_excluded_rows}
#'         (every row left out, with the reason) and
#'         \code{cleaned_data_years_by_school} (see
#'         \code{\link{summarise_years_by_school}}).
#'   \item Runs a suite of flagging DQA checks and saves diagnostic CSVs.
#'   \item Builds the \code{obs}, \code{locations}, and \code{obs_populations}
#'         tables for the modelling pipeline, incorporating CDC VaxView data.
#'   \item Saves all model-input tables to \code{outputs_data_dir}.
#' }
#'
#' @details
#' \strong{One series versus several.} The formatting and DQA steps work on a
#' single vaccine series at a time: the duplicate removal keys on school, year
#' and name, and checks such as the deviation of \code{current} from a school's
#' mean compare every row of a school with every other row. Putting two series
#' (e.g. \code{"mmr"} and an all-vaccines rate) through one pass would collapse
#' one into the other and raise false flags. So when several types are
#' requested, each is run through the same single-series pipeline, into its own
#' subfolder, and the cleaned tables are then stacked into one labelled file.
#'
#' With a single type the behaviour and output layout are unchanged. With
#' several types (or \code{NULL}), for every type \code{<t>} the outputs go to
#' \code{<dir>/<t>/} for \code{temp_data_dir}, \code{clean_data_dir},
#' \code{state_dir} and \code{outputs_data_dir}, and
#' \code{cleaned_data_all_types} (all series stacked, with a
#' \code{vaccine_type} column) is written to \code{clean_data_dir}. Folder
#' names are the lower-cased type with non-alphanumeric runs replaced by
#' \code{"_"}.
#'
#' \strong{Excluded rows.} Rows are left out of \code{cleaned_data} for one of
#' five reasons, recorded in \code{exclusion_reason} (with a plain-English
#' \code{exclusion_description}, and the original values):
#' \code{missing_enrollment}, \code{zero_enrollment}, \code{invalid_count}
#' (a vaccinated or exemption count larger than enrollment, blanked then
#' dropped; \code{exclusion_detail} names the columns), \code{missing_count},
#' and \code{zero_vaccinated}. Rows collapsed later when the model inputs are
#' built (duplicate school-years) stay in \code{cleaned_data}; see
#' \code{duplicate_conflicts.csv}. With several types the per-type files are
#' stacked into \code{cleaned_data_excluded_rows_all_types}, and one
#' \code{cleaned_data_years_by_school} covers all types.
#'
#' \strong{Enrollment sources.} When step 3 recorded where each enrollment
#' came from (\code{enrollment_source}; see
#' \code{\link{standardize_kinder_format}}), it is kept in
#' \code{cleaned_data} with \code{nces_k_enrollment}, and
#' \code{cleaned_data_enrollment_sources} gives rows, schools and enrollment
#' by year and source (\code{\link{summarise_enrollment_sources}}). The
#' enrollment deviation and extreme-outlier checks show the NCES count beside
#' each flagged row and count the flags by source. Flags are for review only;
#' fix a count with \code{enrollment_overrides} in step 3.
#'
#' \strong{VaxView.} The CDC VaxView observations appended to \code{obs} are
#' MMR coverage, so by default they are only added to a series whose name
#' contains \code{"mmr"} when several types are requested. A single type keeps
#' the previous behaviour (always added); set \code{include_vaxview} to override
#' either way.
#'
#' @param state Two-letter state abbreviation (e.g., \code{"md"}).
#' @param vaccine_type_to_keep Which vaccine type(s) of the \code{vaccine_type}
#'   column to process (comparison is case-insensitive). One string (e.g.
#'   \code{"mmr"}) processes that series into the given directories. A character
#'   vector of several types, or \code{NULL} for every type present in the data,
#'   processes each into its own subfolder (see Details). With one string and no
#'   \code{vaccine_type} column the filter is skipped, as before.
#' @param temp_data_dir Path to the directory containing
#'   \code{kinder_vaccination_clean_03.parquet} (or \code{.rds} from an earlier
#'   run) and used for intermediate outputs.
#' @param clean_data_dir Path to the directory where the final
#'   \code{cleaned_data}, \code{cleaned_data_excluded_rows} and
#'   \code{cleaned_data_years_by_school} are written.
#' @param vaxview_dir Path to the directory containing
#'   \code{vax_view.parquet}.
#' @param general_data_dir Path to the shared data directory.
#' @param state_dir State-specific root directory, used for DQA diagnostic
#'   output files.
#' @param outputs_data_dir Path to the directory where model-input tables
#'   (\code{obs}, \code{locations}, \code{obs_populations},
#'   \code{linkage_key}) are written.
#' @param include_vaxview \code{NULL} (default), \code{TRUE} or \code{FALSE}:
#'   whether to append the VaxView MMR observations to \code{obs} and
#'   \code{obs_populations}. \code{NULL} means \code{TRUE} for a single type and,
#'   for several types, \code{TRUE} only for series whose name contains
#'   \code{"mmr"}. \code{vax_view.parquet} must exist either way.
#' @param review_dir Optional directory for every data-quality flag file
#'   (\code{duplicate_conflicts}, \code{over_coverage_check},
#'   \code{*_zero_or_missing_enrollment_removed}, and so on). Today these are
#'   split between \code{state_dir} and \code{temp_data_dir}; with
#'   \code{review_dir} they all go to one place (\code{review_dir/<type>/} for
#'   several types). \code{NULL} (default) keeps the old split.
#' @param series_subfolder \code{FALSE} (default) or \code{TRUE}. A single type
#'   normally writes straight into the given directories; with \code{TRUE} it
#'   goes into \code{<dir>/<type>/} exactly as each type does when several are
#'   requested, so every series, one or many, has the same layout. Several types
#'   always get subfolders; in that case the per-series excluded-rows and
#'   years-by-school files are not written (the stacked files in
#'   \code{clean_data_dir} hold them), and \code{cleaned_data_all_types} is only
#'   written for more than one type.
#' @param final_format Format of the final, human-readable tables
#'   (\code{cleaned_data}, \code{cleaned_data_excluded_rows},
#'   \code{cleaned_data_years_by_school} and their stacked versions):
#'   \code{"csv"} (default), \code{"parquet"} or \code{"rds"}. One file is
#'   written, never a pair. Read a CSV back with \code{\link{read_cleaned_data}},
#'   which restores the column types (a plain CSV read turns \code{zip} into a
#'   number).
#' @param model_input_format Format of the model-input tables \code{obs},
#'   \code{locations}, \code{obs_populations} and \code{linkage_key}:
#'   \code{"parquet"} (default, keeps column types), \code{"csv"} or
#'   \code{"rds"}. Read with \code{\link{read_pipeline_table}}.
#'
#' @return For a single type, a named list with components \code{kinder_dat},
#'   \code{obs}, \code{locations}, \code{obs_populations},
#'   \code{excluded_rows}, \code{years_by_school} and
#'   \code{enrollment_sources}, returned invisibly. For
#'   several types (or \code{NULL}), invisibly a list with \code{by_type} (one
#'   such list per type, named by type), \code{cleaned_data_all_types} (the
#'   stacked cleaned tables), \code{excluded_rows_all_types},
#'   \code{years_by_school} and \code{enrollment_sources_all_types}.
#'
#' @importFrom dplyr filter mutate group_by ungroup if_any if_all across everything reframe slice_max arrange select bind_rows row_number case_when
#' @importFrom data.table as.data.table data.table rbindlist setorder
#' @importFrom readr write_csv
#' @importFrom stringr str_to_sentence str_trim str_detect regex
#' @export
run_final_formatting <- function(state,
                                 vaccine_type_to_keep,
                                 temp_data_dir,
                                 clean_data_dir,
                                 vaxview_dir,
                                 general_data_dir,
                                 state_dir,
                                 outputs_data_dir,
                                 include_vaxview = NULL,
                                 final_format = c("csv", "parquet", "rds"),
                                 model_input_format = c("parquet", "csv", "rds"),
                                 review_dir = NULL,
                                 series_subfolder = FALSE) {

  final_format       <- match.arg(final_format)
  model_input_format <- match.arg(model_input_format)

  if (!requireNamespace("arrow", quietly = TRUE)) {
    stop("Package 'arrow' is required for reading Parquet files. ",
         "Install with: install.packages('arrow')")
  }
  if (!is.null(include_vaxview) &&
      !(is.logical(include_vaxview) && length(include_vaxview) == 1L && !is.na(include_vaxview))) {
    stop("include_vaxview must be NULL, TRUE or FALSE.", call. = FALSE)
  }

  # ---- Load inputs ------------------------------------------------------------
  kinder_dat <- read_pipeline_table(file.path(temp_data_dir, "kinder_vaccination_clean_03"))

  # ---- One series: unchanged behaviour and output layout ----------------------
  if (!isTRUE(series_subfolder) &&
      is.character(vaccine_type_to_keep) && length(vaccine_type_to_keep) == 1L &&
      !is.na(vaccine_type_to_keep)) {
    return(invisible(.run_final_formatting_one(
      kinder_dat           = kinder_dat,
      state                = state,
      vaccine_type_to_keep = vaccine_type_to_keep,
      temp_data_dir        = temp_data_dir,
      clean_data_dir       = clean_data_dir,
      vaxview_dir          = vaxview_dir,
      general_data_dir     = general_data_dir,
      state_dir            = state_dir,
      outputs_data_dir     = outputs_data_dir,
      include_vaxview      = if (is.null(include_vaxview)) TRUE else include_vaxview,
      final_format         = final_format,
      model_input_format   = model_input_format,
      review_dir           = review_dir
    )))
  }

  # ---- Several series: one single-series run each, into its own subfolder -----
  if (!"vaccine_type" %in% names(kinder_dat) && is.character(vaccine_type_to_keep) &&
      length(vaccine_type_to_keep) == 1L && !is.na(vaccine_type_to_keep)) {
    # a state with a single series and no vaccine_type column: the type only names the folder
    types <- tolower(trimws(vaccine_type_to_keep))
  } else {
    types <- .resolve_vaccine_types(kinder_dat, vaccine_type_to_keep)
  }
  subdirs <- .vaccine_type_dirnames(types)

  by_type <- list()
  for (i in seq_along(types)) {
    vt <- types[[i]]
    message("\n######## Vaccine type: ", vt, " ########")
    dirs <- lapply(
      # with review_dir, the flag files go there and temp/state folders are not needed
      Filter(Negate(is.null), list(
        temp    = if (is.null(review_dir)) temp_data_dir,
        clean   = clean_data_dir,
        state   = if (is.null(review_dir)) state_dir,
        outputs = outputs_data_dir,
        review  = review_dir
      )),
      function(d) {
        out <- file.path(d, subdirs[[i]])
        dir.create(out, recursive = TRUE, showWarnings = FALSE)
        out
      }
    )
    by_type[[vt]] <- .run_final_formatting_one(
      kinder_dat           = kinder_dat,
      state                = state,
      vaccine_type_to_keep = vt,
      temp_data_dir        = dirs$temp,
      clean_data_dir       = dirs$clean,
      vaxview_dir          = vaxview_dir,
      general_data_dir     = general_data_dir,
      state_dir            = dirs$state,
      outputs_data_dir     = dirs$outputs,
      include_vaxview      = if (is.null(include_vaxview)) {
        grepl("mmr", vt, ignore.case = TRUE)
      } else {
        include_vaxview
      },
      final_format         = final_format,
      model_input_format   = model_input_format,
      review_dir           = dirs$review,
      write_series_extras  = FALSE
    )
  }

  # ---- Stack the cleaned tables into one labelled file ------------------------
  cleaned_all <- dplyr::bind_rows(lapply(seq_along(types), function(i) {
    by_type[[types[[i]]]]$cleaned_data %>%
      dplyr::mutate(vaccine_type = types[[i]], .before = 1)
  }))
  if (length(types) > 1L) {
    cleaned_all_path <- write_pipeline_table(
      cleaned_all, file.path(clean_data_dir, "cleaned_data_all_types"), final_format)
    message("\nStacked cleaned data for ", length(types), " vaccine types (",
            paste(types, collapse = ", "), "): ", nrow(cleaned_all), " rows -> ",
            cleaned_all_path)
  }

  # ---- Stack the excluded rows, and tabulate years across all types -----------
  excluded_all <- dplyr::bind_rows(lapply(seq_along(types), function(i) {
    x <- by_type[[types[[i]]]]$excluded_rows
    if (!"vaccine_type" %in% names(x)) x <- dplyr::mutate(x, vaccine_type = types[[i]], .before = 1)
    x
  }))
  write_pipeline_table(excluded_all,
                       file.path(clean_data_dir, "cleaned_data_excluded_rows_all_types"), final_format)

  years_all <- summarise_years_by_school(cleaned_all)
  write_pipeline_table(years_all,
                       file.path(clean_data_dir, "cleaned_data_years_by_school"), final_format)

  sources_all <- summarise_enrollment_sources(cleaned_all)
  if (!is.null(sources_all)) {
    write_pipeline_table(sources_all,
                         file.path(clean_data_dir, "cleaned_data_enrollment_sources_all_types"),
                         final_format)
  } else {
    unlink(file.path(clean_data_dir,
                     paste0("cleaned_data_enrollment_sources_all_types", c(".csv", ".parquet", ".rds"))))
  }

  invisible(list(by_type = by_type, cleaned_data_all_types = cleaned_all,
                 excluded_rows_all_types = excluded_all, years_by_school = years_all,
                 enrollment_sources_all_types = sources_all))
}


#' Repeat each row \code{n} times, numbered by \code{row_num}
#'
#' \code{group_by(everything()) \%>\% reframe(row_num = seq_len(n))}, which
#' errors on a zero-row input (as when VaxView is switched off); the empty case
#' just gets an empty \code{row_num} column.
#'
#' @param df A data frame.
#' @param n Number of copies of each row.
#' @return \code{df} with a \code{row_num} column.
#' @keywords internal
#' @noRd
.expand_rows <- function(df, n) {
  if (nrow(df) == 0L) {
    return(dplyr::mutate(df, row_num = integer(0)))
  }
  # Spliced in with !! so a column of df called `n` (VaxView has one: the
  # sample size) cannot mask the argument inside reframe().
  copies <- seq_len(n)
  df %>%
    dplyr::group_by(dplyr::across(dplyr::everything())) %>%
    dplyr::reframe(row_num = !!copies)
}


#' Resolve the vaccine types to process
#'
#' @param kinder_dat Step-03 data frame.
#' @param vaccine_type_to_keep \code{NULL} (all types present) or a character
#'   vector of requested types.
#' @return Character vector of lower-cased, unique types present in the data,
#'   in the order requested (or of first appearance for \code{NULL}).
#' @keywords internal
#' @noRd
.resolve_vaccine_types <- function(kinder_dat, vaccine_type_to_keep) {
  if (!"vaccine_type" %in% names(kinder_dat)) {
    stop("Processing several vaccine types (or NULL) needs a 'vaccine_type' ",
         "column in kinder_vaccination_clean_03.rds.", call. = FALSE)
  }
  present <- unique(tolower(trimws(stats::na.omit(as.character(kinder_dat$vaccine_type)))))
  if (is.null(vaccine_type_to_keep)) {
    if (length(present) == 0L) {
      stop("vaccine_type_to_keep = NULL but no vaccine_type values were found.",
           call. = FALSE)
    }
    return(present)
  }
  if (!is.character(vaccine_type_to_keep) || anyNA(vaccine_type_to_keep)) {
    stop("vaccine_type_to_keep must be NULL or a character vector without NA.",
         call. = FALSE)
  }
  wanted  <- unique(tolower(trimws(vaccine_type_to_keep)))
  missing <- setdiff(wanted, present)
  if (length(missing) > 0L) {
    warning("Requested vaccine type(s) not in the data and skipped: ",
            paste(missing, collapse = ", "), call. = FALSE)
  }
  keep <- intersect(wanted, present)
  if (length(keep) == 0L) {
    stop("None of the requested vaccine types are in the data. Present: ",
         paste(present, collapse = ", "), call. = FALSE)
  }
  keep
}


#' Folder names for vaccine types
#'
#' Lower-cases, replaces runs of non-alphanumerics with \code{"_"}, and makes the
#' result unique.
#'
#' @param types Character vector of vaccine types.
#' @return Character vector of folder names, same length as \code{types}.
#' @keywords internal
#' @noRd
.vaccine_type_dirnames <- function(types) {
  d <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(types)))
  d[!nzchar(d)] <- "type"
  make.unique(d, sep = "_")
}


#' Rows removed between two versions of a table, with the reason
#'
#' @param before,after Data frames with a \code{.row_id} column; \code{after} is
#'   \code{before} with some rows removed.
#' @param classify Function of the removed rows returning a list with
#'   \code{exclusion_reason} (one value per row) and optionally
#'   \code{exclusion_detail}.
#' @return A tibble of \code{.row_id}, \code{exclusion_reason},
#'   \code{exclusion_detail}, or \code{NULL} when nothing was removed.
#' @keywords internal
#' @noRd
.removed_rows <- function(before, after, classify) {
  gone <- before[!before$.row_id %in% after$.row_id, , drop = FALSE]
  if (nrow(gone) == 0L) return(NULL)
  info <- classify(gone)
  tibble::tibble(
    .row_id          = gone$.row_id,
    exclusion_reason = info$exclusion_reason,
    exclusion_detail = if (is.null(info$exclusion_detail)) NA_character_ else info$exclusion_detail
  )
}


#' Names of the count columns that dqa_fix_invalid_values() blanked
#'
#' @param rows Rows (after the fix) to inspect.
#' @param before_fix The table as it was before the fix; matched by \code{.row_id}.
#' @return A character vector, one element per row of \code{rows}: the names of
#'   the count columns that were present before the fix and are \code{NA} now,
#'   joined by \code{"; "} (\code{""} if none).
#' @keywords internal
#' @noRd
.blanked_columns <- function(rows, before_fix) {
  prev <- before_fix[match(rows$.row_id, before_fix$.row_id), , drop = FALSE]
  cols <- intersect(c("current", "med_exempt", "rel_exempt", "total_exempt"),
                    intersect(names(rows), names(prev)))
  hit <- vapply(cols, function(cl) is.na(rows[[cl]]) & !is.na(prev[[cl]]), logical(nrow(rows)))
  hit <- matrix(hit, nrow = nrow(rows), dimnames = list(NULL, cols))
  apply(hit, 1, function(r) paste(cols[r], collapse = "; "))
}


#' Descriptions of the reasons a row can be left out of the cleaned data
#' @return A tibble of \code{exclusion_reason} and \code{exclusion_description}.
#' @keywords internal
#' @noRd
.exclusion_reason_labels <- function() {
  tibble::tribble(
    ~exclusion_reason,    ~exclusion_description,
    "missing_enrollment", "Enrollment is missing, so the row cannot be used as a denominator",
    "zero_enrollment",    "Enrollment is zero or negative",
    "invalid_count",      "A vaccinated or exemption count is impossible for the school's enrollment (for example larger than enrollment); it was blanked and the row dropped",
    "missing_count",      "A vaccinated or exemption count is missing",
    "zero_vaccinated",    "The vaccinated count is zero"
  )
}


#' Rows left out of the cleaned data, with the reason for each
#'
#' @param original_rows The table before any removal (with \code{.row_id}).
#' @param removed List of tibbles from \code{.removed_rows()}.
#' @return \code{original_rows} restricted to the removed rows, in original
#'   order, with \code{exclusion_reason}, \code{exclusion_description} and
#'   \code{exclusion_detail} (and \code{vaccine_type}, if present) first and
#'   the helper column dropped.
#' @keywords internal
#' @noRd
.assemble_excluded_rows <- function(original_rows, removed) {
  removed <- dplyr::bind_rows(removed)
  if (nrow(removed) == 0L) {
    removed <- tibble::tibble(.row_id = integer(), exclusion_reason = character(),
                              exclusion_detail = character())
  }
  original_rows %>%
    dplyr::inner_join(removed, by = ".row_id") %>%
    dplyr::arrange(.row_id) %>%
    dplyr::left_join(.exclusion_reason_labels(), by = "exclusion_reason") %>%
    dplyr::select(-.row_id) %>%
    dplyr::relocate(dplyr::any_of("vaccine_type"), exclusion_reason,
                    exclusion_description, exclusion_detail)
}


#' Years of data by school
#'
#' Tabulates, for each school and vaccine type, how many rows of cleaned data it
#' has in each year, and flags schools with duplicate or missing years.
#'
#' @param cleaned_data A data frame with at least \code{school_id} and
#'   \code{year}, such as \code{cleaned_data} from
#'   \code{\link{run_final_formatting}} or the stacked
#'   \code{cleaned_data_all_types}. A \code{vaccine_type} column is used if
#'   present. Descriptive columns \code{school_name}, \code{county_name},
#'   \code{city} and \code{school_type} are carried over from each school's most
#'   recent row when present. Rows with a missing \code{school_id} are left out.
#' @param vaccine_type Label for the \code{vaccine_type} column when
#'   \code{cleaned_data} has none (default \code{NA}).
#'
#' @return A tibble with one row per school and vaccine type: the descriptive
#'   columns, \code{vaccine_type}, one column per year giving the number of
#'   rows that school has in that year (\code{0} = none, \code{2} or more =
#'   duplicate rows), and
#'   \describe{
#'     \item{n_years}{Years with at least one row.}
#'     \item{n_rows}{Total rows.}
#'     \item{has_duplicate_years}{\code{TRUE} if any year has 2+ rows.}
#'     \item{has_missing_years}{\code{TRUE} if the school has no row in some
#'       year that is available for that vaccine type, i.e. present in
#'       \code{cleaned_data} for any school. Late openers and early closers are
#'       flagged too.}
#'     \item{years_missing}{Those years, separated by \code{"; "}; \code{NA} if
#'       none.}
#'   }
#'
#' @examples
#' d <- data.frame(school_id = c(1, 1, 2, 2, 2), year = c(2021, 2022, 2021, 2022, 2022))
#' summarise_years_by_school(d)
#' @export
summarise_years_by_school <- function(cleaned_data, vaccine_type = NULL) {
  missing_cols <- setdiff(c("school_id", "year"), names(cleaned_data))
  if (length(missing_cols) > 0L) {
    stop("cleaned_data is missing column(s): ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }
  df <- as.data.frame(cleaned_data)
  if (!"vaccine_type" %in% names(df)) {
    df$vaccine_type <- if (is.null(vaccine_type)) NA_character_ else as.character(vaccine_type)
  }
  n_no_id <- sum(is.na(df$school_id))
  if (n_no_id > 0L) {
    message("summarise_years_by_school(): leaving out ", n_no_id,
            " row(s) with a missing school_id.")
    df <- df[!is.na(df$school_id), , drop = FALSE]
  }

  descriptors <- df %>%
    dplyr::arrange(dplyr::desc(year)) %>%
    dplyr::distinct(school_id, .keep_all = TRUE) %>%
    dplyr::select(school_id, dplyr::any_of(c("school_name", "county_name", "city", "school_type")))

  year_values <- sort(unique(df$year))
  year_cols   <- as.character(year_values)

  counts <- df %>%
    dplyr::count(vaccine_type, school_id, year) %>%
    tidyr::pivot_wider(names_from = year, values_from = n, values_fill = 0L)
  counts <- counts[c("vaccine_type", "school_id", intersect(year_cols, names(counts)))]
  year_cols <- setdiff(names(counts), c("vaccine_type", "school_id"))

  # Years available for a series x every school of that series, minus those present
  present  <- unique(df[c("vaccine_type", "school_id", "year")])
  expected <- merge(unique(df[c("vaccine_type", "year")]),
                    unique(df[c("vaccine_type", "school_id")]), by = "vaccine_type")
  gaps <- expected[!paste(expected$vaccine_type, expected$school_id, expected$year) %in%
                     paste(present$vaccine_type, present$school_id, present$year), ]
  missing_years <- gaps %>%
    dplyr::arrange(year) %>%
    dplyr::group_by(vaccine_type, school_id) %>%
    dplyr::summarise(years_missing = paste(year, collapse = "; "), .groups = "drop")

  out <- counts %>%
    dplyr::left_join(descriptors, by = "school_id") %>%
    dplyr::left_join(missing_years, by = c("vaccine_type", "school_id"))
  year_mat <- as.matrix(out[year_cols])
  out$n_years             <- rowSums(year_mat > 0)
  out$n_rows              <- rowSums(year_mat)
  out$has_duplicate_years <- out$n_rows > out$n_years
  out$has_missing_years   <- !is.na(out$years_missing)

  desc_cols <- intersect(c("school_id", "school_name", "county_name", "city", "school_type"),
                         names(out))
  out <- out[c(desc_cols, "vaccine_type", year_cols, "n_years", "n_rows",
               "has_duplicate_years", "has_missing_years", "years_missing")]
  sort_cols <- intersect(c("vaccine_type", "county_name", "school_name", "school_id"), names(out))
  tibble::as_tibble(out[do.call(order, unname(as.list(out[sort_cols]))), , drop = FALSE])
}


#' Run final formatting for one vaccine series
#'
#' The single-series pipeline behind \code{\link{run_final_formatting}}: PART 0
#' (filter to one vaccine type) through the model-input tables.
#'
#' @param kinder_dat Step-03 data frame (already read from
#'   \code{kinder_vaccination_clean_03.parquet}).
#' @inheritParams run_final_formatting
#' @param vaccine_type_to_keep A single vaccine type string.
#' @param include_vaxview Logical; append VaxView MMR observations.
#' @return Invisibly, a list with \code{kinder_dat}, \code{obs},
#'   \code{locations} and \code{obs_populations}.
#' @keywords internal
#' @noRd
.run_final_formatting_one <- function(kinder_dat,
                                      state,
                                      vaccine_type_to_keep,
                                      temp_data_dir,
                                      clean_data_dir,
                                      vaxview_dir,
                                      general_data_dir,
                                      state_dir,
                                      outputs_data_dir,
                                      include_vaxview = TRUE,
                                      final_format = "csv",
                                      model_input_format = "parquet",
                                      review_dir = NULL,
                                      write_series_extras = TRUE) {

  # One folder for every data-quality flag file, if the caller names one
  if (!is.null(review_dir)) {
    dir.create(review_dir, recursive = TRUE, showWarnings = FALSE)
    temp_data_dir <- review_dir
    state_dir     <- review_dir
  }

  # ---- PART 0: Vaccine type filter --------------------------------------------
  if ("vaccine_type" %in% names(kinder_dat)) {
    kinder_dat <- kinder_dat %>%
      dplyr::filter(tolower(vaccine_type) == tolower(vaccine_type_to_keep))
    message("Filtered to vaccine_type == '", vaccine_type_to_keep,
            "' (n = ", nrow(kinder_dat), ")")
  } else {
    message("Column 'vaccine_type' not found — skipping filter")
  }

  # Every row is tagged so the rows left out below can be saved with the reason.
  # (.row_id is dropped again by format_select_columns().)
  kinder_dat$.row_id <- seq_len(nrow(kinder_dat))
  original_rows <- kinder_dat
  removed <- list()

  # ---- PART 1: Automatic DQA corrections -------------------------------------
  message("\n=== PART 1: Running data quality checks ===")
  
  dqa_report <- list()
  dqa_report$total_records_start <- nrow(kinder_dat)
  
  before <- kinder_dat
  result <- dqa_remove_zero_enrollment(
    kinder_dat,
    dqa_report,
    temp_data_dir = temp_data_dir,
    state = state
  )
  kinder_dat <- result$data
  dqa_report <- result$report
  removed$enrollment <- .removed_rows(before, kinder_dat, function(g) {
    list(exclusion_reason = ifelse(is.na(g$enrollment), "missing_enrollment", "zero_enrollment"))
  })

  before_fix <- kinder_dat
  result <- dqa_fix_invalid_values(
    kinder_dat,
    dqa_report,
    temp_data_dir = temp_data_dir,
    state = state
  )
  kinder_dat <- result$data
  dqa_report <- result$report
  
  dqa_report$total_records_end     <- nrow(kinder_dat)
  dqa_report$total_records_removed <- dqa_report$total_records_start - dqa_report$total_records_end
  
  print_dqa_summary(dqa_report)
  
  # ---- Remove rows with NAs in key columns ------------------------------------
  # current and enrollment must be non-missing. Exemptions must be present
  # either as both med_exempt and rel_exempt, or (for states that report only
  # a combined count) as total_exempt.
  has_total_exempt <- "total_exempt" %in% names(kinder_dat)
  exempt_ok <- !is.na(kinder_dat$med_exempt) & !is.na(kinder_dat$rel_exempt)
  if (has_total_exempt) {
    exempt_ok <- exempt_ok | !is.na(kinder_dat$total_exempt)
  }
  key_ok <- !is.na(kinder_dat$current) & !is.na(kinder_dat$enrollment) & exempt_ok
  
  if (sum(!key_ok) > 0) {
    message("  Rows with NA in key columns (to be removed): ", sum(!key_ok))
  }
  before <- kinder_dat
  kinder_dat <- dplyr::filter(kinder_dat, .env$key_ok)
  # A count that was present before dqa_fix_invalid_values() but is NA now was
  # blanked as impossible; anything else was already missing.
  removed$missing <- .removed_rows(before, kinder_dat, function(g) {
    blanked <- .blanked_columns(g, before_fix)
    list(
      exclusion_reason = ifelse(nzchar(blanked), "invalid_count", "missing_count"),
      exclusion_detail = ifelse(nzchar(blanked), paste0("blanked as impossible: ", blanked),
                                NA_character_)
    )
  })
  
  # ---- Remove rows with all-zero key values -----------------------------------
  before <- kinder_dat
  kinder_dat <- kinder_dat %>%
    dplyr::filter(!dplyr::if_all(c(current, enrollment, med_exempt, rel_exempt), ~ . == 0))
  
  # ---- Remove remaining rows with zero current --------------------------------
  kinder_dat <- kinder_dat %>%
    dplyr::filter(current != 0)
  removed$zero <- .removed_rows(before, kinder_dat, function(g) {
    list(exclusion_reason = rep("zero_vaccinated", nrow(g)))
  })

  excluded_rows <- .assemble_excluded_rows(original_rows, removed)
  
  # ---- PART 3: Final formatting -----------------------------------------------
  message("\n=== PART 3: Final formatting ===")
  
  kinder_dat <- format_select_columns(
    kinder_dat,
    required_cols = c("school_id", "year", "school_name", "county_name",
                      "enrollment", "current", "med_exempt", "rel_exempt"),
    optional_cols = c("total_exempt", "enrollment_source", "nces_k_enrollment",
                      "school_type", "school_level", "excluded_note",
                      "addr_clean", "city", "zip", "state", "business_status",
                      "lat", "lon", "district", "district_std")
  )
  
  kinder_dat <- format_fix_column_classes(kinder_dat)
  
  cleaned_data <- kinder_dat
  write_pipeline_table(cleaned_data, file.path(clean_data_dir, "cleaned_data"), final_format)

  # ---- Rows left out of the cleaned data, and years of data by school ---------
  if (write_series_extras) {
    write_pipeline_table(excluded_rows,
                         file.path(clean_data_dir, "cleaned_data_excluded_rows"), final_format)
  }
  message("Rows left out of the cleaned data: ", nrow(excluded_rows), " (",
          paste(names(table(excluded_rows$exclusion_reason)),
                table(excluded_rows$exclusion_reason), sep = ": ", collapse = "; "), ")")

  years_by_school <- summarise_years_by_school(kinder_dat, vaccine_type = vaccine_type_to_keep)
  if (write_series_extras) {
    write_pipeline_table(years_by_school,
                         file.path(clean_data_dir, "cleaned_data_years_by_school"), final_format)
  }

  # With several series (or series_subfolder) the table is written once, stacked,
  # at the top level, like the excluded rows and the years by school.
  enrollment_sources <- summarise_enrollment_sources(kinder_dat)
  if (!is.null(enrollment_sources) && write_series_extras) {
    write_pipeline_table(enrollment_sources,
                         file.path(clean_data_dir, "cleaned_data_enrollment_sources"), final_format)
    src_tab <- table(ifelse(is.na(kinder_dat$enrollment_source), "none",
                            kinder_dat$enrollment_source))
    message("Enrollment source (rows): ",
            paste(names(src_tab), as.integer(src_tab), sep = " ", collapse = "; "),
            ". By year: cleaned_data_enrollment_sources")
  } else {
    # Don't leave an earlier run's table behind in a reused folder.
    unlink(file.path(clean_data_dir,
                     paste0("cleaned_data_enrollment_sources", c(".csv", ".parquet", ".rds"))))
  }
  
  # ---- PART 4: Additional flagging DQA checks ---------------------------------
  message("\n=== PART 4: Additional data quality checks ===")
  
  dqa_check_duplicates(kinder_dat, state_dir, state)
  
  n_before <- nrow(kinder_dat)
  n_dup_occurrences <- kinder_dat %>%
    dplyr::group_by(school_id, year, school_name) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup() %>%
    nrow()
  message("  Duplicate school_id-year-school_name rows (total occurrences): ", n_dup_occurrences)
  
  kinder_dat <- kinder_dat %>%
    dplyr::group_by(school_id, year, school_name) %>%
    dplyr::slice_max(enrollment, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup()
  n_dupes_removed <- n_before - nrow(kinder_dat)
  dqa_report$part4$duplicates <- n_dupes_removed
  message("  Duplicate school_id-year-school_name combos removed (kept highest enrollment): ",
          n_dupes_removed)
  
  result <- dqa_check_negatives(kinder_dat, state_dir, state)
  kinder_dat <- result$data
  dqa_report$part4$negatives <- result$n_flagged
  message("  Negative values: ", result$n_flagged, " rows flagged")
  
  result <- dqa_check_too_high(kinder_dat, state_dir, state)
  kinder_dat <- result$data
  dqa_report$part4$too_high <- result$n_flagged
  message("  Values exceeding enrollment: ", result$n_flagged, " rows flagged")
  
  result <- dqa_check_coverage_outliers(kinder_dat, state_dir, state)
  kinder_dat <- result$data
  dqa_report$part4$coverage_outliers <- result$n_flagged
  message("  Coverage outliers (<0 or >105%): ", result$n_flagged, " rows flagged")
  
  result <- dqa_check_over_coverage(kinder_dat, state_dir, state)
  kinder_dat <- result$data
  dqa_report$part4$over_coverage <- result$n_flagged
  message("  Over-coverage (current + exempt > enrollment): ", result$n_flagged, " rows flagged")
  
  # Cap current so current + med_exempt + rel_exempt <= enrollment. Applied
  # only where both med_exempt and rel_exempt are present; records kept on
  # total_exempt alone keep their current value (they are still flagged by
  # dqa_check_over_coverage() above).
  kinder_dat <- kinder_dat %>%
    dplyr::mutate(current = dplyr::if_else(
      !is.na(med_exempt) & !is.na(rel_exempt) &
        current + med_exempt + rel_exempt > enrollment,
      enrollment - med_exempt - rel_exempt,
      current
    ))
  
  result <- dqa_check_enrollment_deviation(
    df        = kinder_dat,
    state_dir = state_dir,
    state     = state,
    threshold = 1.0
  )
  kinder_dat <- result$data
  dqa_report$part4$enrollment_deviation <- result$n_flagged
  message("  Enrollment deviation >100% from school mean: ", result$n_flagged, " rows flagged",
          .count_by_source(result$flagged))
  
  result <- dqa_check_current_deviation(
    df            = kinder_dat,
    temp_data_dir = temp_data_dir,
    state         = state,
    threshold     = 0.75
  )
  kinder_dat <- result$data
  dqa_report$part4$current_deviation <- result$n_flagged
  message("  Current vaccination deviation >75% from school mean: ", result$n_flagged, " rows flagged")
  
  result <- dqa_check_extreme_outliers(
    df            = kinder_dat,
    temp_data_dir = temp_data_dir,
    state         = state,
    threshold     = 10
  )
  kinder_dat <- result$data
  dqa_report$part4$extreme_outliers <- result$n_flagged
  message("  Extreme enrollment outliers (10x median): ", result$n_flagged, " rows flagged",
          .count_by_source(result$flagged))
  
  message("\n========================================")
  message("PART 4 DQA SUMMARY (flagged for review, not removed)")
  message("========================================")
  p4 <- dqa_report$part4
  fmt_n <- function(x) if (is.na(x)) "skipped" else as.character(x)
  message("  Duplicate school_id-year combos:       ", fmt_n(p4$duplicates))
  message("  Negative values:                       ", fmt_n(p4$negatives))
  message("  Values exceeding enrollment:           ", fmt_n(p4$too_high))
  message("  Coverage outliers (<0 or >105%):       ", fmt_n(p4$coverage_outliers))
  message("  Over-coverage (current+exempt>enroll): ", fmt_n(p4$over_coverage))
  message("  Enrollment deviation >100% from mean:  ", fmt_n(p4$enrollment_deviation))
  message("  Vaccination deviation >75% from mean:  ", fmt_n(p4$current_deviation))
  message("  Extreme enrollment outliers (10x):     ", fmt_n(p4$extreme_outliers))
  message("========================================")
  message("Check CSVs in ", temp_data_dir, " for detailed results.")
  
  
  # ---- Build observation tables for modelling pipeline ------------------------
  
  df_na_id <- dplyr::filter(kinder_dat, is.na(school_id))
  message("Schools with NA school_id: ", nrow(df_na_id))
  kinder_dat <- dplyr::filter(kinder_dat, !is.na(school_id))
  
  obs <- data.table::as.data.table(kinder_dat)[, .(
    row_id      = .I,
    positive    = current,
    sample_n    = enrollment,
    school_name = school_name
  )]
  
  kinder_dat <- data.table::as.data.table(kinder_dat)
  kinder_dat[, county_name := stringr::str_to_sentence(stringr::str_trim(county_name))]
  kinder_dat[, row_id := .I]
  
  state_row <- data.table::data.table(id = 1L, parent_id = NA_integer_)
  
  county_locs <- data.table::data.table(
    county_name = sort(unique(kinder_dat$county_name))
  )
  county_locs[, id        := .I + 1L]
  county_locs[, parent_id := 1L]
  
  school_locs <- unique(kinder_dat[!is.na(school_id), .(school_id, county_name)])
  school_locs <- merge(school_locs,
                       county_locs[, .(county_name, county_loc_id = id)],
                       by = "county_name", all.x = TRUE)
  data.table::setorder(school_locs, county_loc_id, school_id)
  school_locs[, id        := .I + max(county_locs$id)]
  school_locs[, parent_id := county_loc_id]
  
  locations <- data.table::rbindlist(list(
    state_row,
    county_locs[, .(id, parent_id)],
    school_locs[, .(id, parent_id)]
  ))
  
  kinder_dat <- merge(
    kinder_dat,
    county_locs[, .(county_name, county_loc_id = id)],
    by = "county_name", all.x = TRUE
  )
  kinder_dat <- merge(
    kinder_dat,
    school_locs[, .(school_id, school_loc_id = id)],
    by = "school_id", all.x = TRUE
  )
  
  obs_populations <- kinder_dat[, list(
    obs_id   = row_id,
    location = school_loc_id,
    cohort   = year,
    age      = 5L,
    dose     = 2L,
    weight   = 1L
  )]
  
  

  
  # ---- PART 7: Incorporate VaxView observations -------------------------------
  vaxview <- arrow::read_parquet(file.path(vaxview_dir, "vax_view.parquet"))
  
  vaxview <- vaxview %>%
    dplyr::filter(stringr::str_detect(vaccine, stringr::regex("mmr", ignore_case = TRUE))) %>%
    dplyr::filter(!stringr::str_detect(vaccine, stringr::regex("PAC", ignore_case = TRUE))) %>%
    dplyr::filter(!age_range %in% c("13 Months", "19 Months")) %>%
    dplyr::filter(!is.na(n), !is.na(p))

  # VaxView coverage here is MMR-only, so it does not belong with other series.
  if (!include_vaxview) {
    vaxview <- vaxview[0, ]
    message("VaxView observations not added (include_vaxview = FALSE).")
  }
  
  # ---- Expand rows: child = 2 rows per year, teen = 6 rows per year ----
  row_id_start <- if ("row_id" %in% names(obs) &&
                      nrow(obs) > 0 &&
                      any(!is.na(obs$row_id))) {
    max(obs$row_id, na.rm = TRUE)
  } else {
    0L
  }
  
  vaxview_child <- vaxview %>%
    dplyr::filter(pop == "child") %>%
    dplyr::mutate(row_id = row_id_start + dplyr::row_number()) %>%
    .expand_rows(2L)
  
  n_child <- nrow(vaxview %>% dplyr::filter(pop == "child"))
  
  vaxview_teen <- vaxview %>%
    dplyr::filter(pop == "teen") %>%
    dplyr::mutate(row_id = row_id_start + n_child + dplyr::row_number()) %>%
    .expand_rows(6L)
  
  n_teen <- nrow(vaxview %>% dplyr::filter(pop == "teen"))
  
  vaxview_school <- vaxview %>%
    dplyr::filter(pop == "school") %>%
    dplyr::mutate(
      row_id  = row_id_start + n_child + n_teen + dplyr::row_number(),
      row_num = 1L
    )
  
  vaxview_expanded <- dplyr::bind_rows(vaxview_child, vaxview_teen, vaxview_school)
  
  vaxview_expanded <- vaxview_expanded %>%
    dplyr::mutate(cohort = dplyr::case_when(
      pop == "child" & row_num == 1 ~ year,
      pop == "child" & row_num == 2 ~ year - 1,
      pop == "teen"  & row_num == 1 ~ year - 19,
      pop == "teen"  & row_num == 2 ~ year - 18,
      pop == "teen"  & row_num == 3 ~ year - 17,
      pop == "teen"  & row_num == 4 ~ year - 16,
      pop == "teen"  & row_num == 5 ~ year - 15,
      pop == "teen"  & row_num == 6 ~ year - 14,
      TRUE ~ as.numeric(year)
    ))
  
  vaxview_expanded <- vaxview_expanded %>%
    dplyr::mutate(life_year = dplyr::case_when(
      age_range == "24 Months" ~ 2L,
      age_range == "35 Months" ~ 3L,
      pop == "school"          ~ 5L,
      pop == "teen"            ~ as.integer(year - cohort - 1),
      TRUE                     ~ NA_integer_
    ))
  
  vaxview_expanded <- vaxview_expanded %>%
    dplyr::mutate(
      wts = dplyr::case_when(
        pop == "school"                  ~ 1,
        pop == "child"  & row_num == 1  ~ 0.67,
        pop == "child"  & row_num == 2  ~ 0.33,
        pop == "teen"   & row_num == 1  ~ 0.052941176,
        pop == "teen"   & row_num == 2  ~ 0.196078431,
        pop == "teen"   & row_num == 3  ~ 0.196078431,
        pop == "teen"   & row_num == 4  ~ 0.196078431,
        pop == "teen"   & row_num == 5  ~ 0.196078431,
        pop == "teen"   & row_num == 6  ~ 0.162745098
      ),
      dose = dplyr::case_when(
        pop == "child"               ~ 1L,
        pop %in% c("school", "teen") ~ 2L
      )
    )
  
  # ---- Clean up columns (row_id already assigned above) ----
  vaxview_obs <- vaxview_expanded %>%
    dplyr::select(row_id, pop, year, cohort, life_year, n, p, x, sd, se, wts, dose) %>%
    dplyr::mutate(positive = x, sample_n = n)
  
  # ---- Append to obs (one row per obs_id) ----
  obs <- data.table::rbindlist(list(
    obs,
    data.table::as.data.table(
      vaxview_obs %>%
        dplyr::group_by(row_id) %>%
        dplyr::slice(1) %>%
        dplyr::ungroup() %>%
        dplyr::select(row_id, positive, sample_n)
    )
  ), fill = TRUE) %>%
    dplyr::select(row_id, positive, sample_n)
  
  # ---- Build vaxview obs_populations (multiple rows per obs_id, weights sum to 1) ----
  vaxview_obs_pop <- vaxview_obs %>%
    dplyr::mutate(location = 1L) %>%
    dplyr::select(
      obs_id   = row_id,
      location,
      cohort,
      age      = life_year,
      dose,
      weight   = wts
    )
  
  # ---- Append to obs_populations ----
  obs_populations <- data.table::rbindlist(list(
    obs_populations,
    data.table::as.data.table(vaxview_obs_pop)
  ), fill = TRUE)

  # ---- PART 8: BUILD LINKAGE KEY ---------------------------------------------
  # Links kinder_dat rows to their obs, obs_populations, and location IDs
  
  message("\n=== PART 8: Building linkage key ===")
  
  # ---- School-level key (one row per kinder_dat row) ----
  school_key <- kinder_dat[, .(
    # original identifiers
    school_id,
    school_name,
    county_name,
    year,
    # location ids
    county_loc_id,
    school_loc_id,
    # obs id (row_id = obs$row_id for kinder rows)
    obs_id = row_id
  )] 
  
  # Join obs_populations id back in (obs_id is the link)
  school_key <- merge(
    school_key,
    obs_populations[, .(obs_id, location, cohort, age, dose, weight)],
    by = "obs_id",
    all.x = TRUE
  )
  
  # ---- Vaxview key (one row per expanded vaxview obs_populations row) ----
  vaxview_key <- vaxview_obs_pop %>%
    mutate(
      school_id     = NA_character_,
      school_name   = NA_character_,
      county_name   = NA_character_,
      county_loc_id = NA_integer_,
      school_loc_id = NA_integer_
    ) %>%
    rename(obs_id = obs_id)
  
  # ---- Combine into full linkage key ----
  linkage_key <- data.table::rbindlist(list(
    school_key,
    data.table::as.data.table(vaxview_key)
  ), fill = TRUE)
  
  # ---- Save ----
  write_pipeline_table(linkage_key, file.path(outputs_data_dir, "linkage_key"), model_input_format)
  
  message("Linkage key saved: ", nrow(linkage_key), " rows")
  message("  School rows: ", sum(!is.na(linkage_key$school_id)))
  message("  VaxView rows: ", sum(is.na(linkage_key$school_id)))
  
  
  # ---- PART 9: Export --------------------------------------------------------  
  # ----- Final Formating to match model input specs ----
  obs <- obs %>%
    rename(obs_id = row_id) 
  obs_populations <- obs_populations %>%
    rename(loc_id = location)
  locations <- locations %>%
    rename(loc_id = id) 
  
  # ----- Export ----
  write_pipeline_table(obs, file.path(outputs_data_dir, "obs"), model_input_format)
  write_pipeline_table(locations, file.path(outputs_data_dir, "locations"), model_input_format)
  write_pipeline_table(obs_populations, file.path(outputs_data_dir, "obs_populations"), model_input_format)
  
  invisible(list(
    kinder_dat       = kinder_dat,
    cleaned_data     = cleaned_data,
    obs              = obs,
    locations        = locations,
    obs_populations  = obs_populations,
    excluded_rows    = excluded_rows,
    years_by_school  = years_by_school,
    enrollment_sources = enrollment_sources
  ))
}