# ==============================================================================
# googleapi_utils.R
# Purpose: Reusable utility functions for geocoding and school status lookup
# Includes: Manual API safety limit to prevent exceeding monthly quota
# ==============================================================================


# ------------------------------------------------------------------------------
# STANDARDIZING MISSING DATA
# ------------------------------------------------------------------------------

#' Normalize empty strings to \code{NA} across all character columns
#'
#' Trims whitespace from every character column and replaces empty strings
#' with \code{NA_character_}.
#'
#' @param df A data frame.
#'
#' @return The same data frame with empty-string character values replaced by
#'   \code{NA}.
#' @export
normalize_missing_strings <- function(df) {
  
  df %>%
    dplyr::mutate(
      dplyr::across(
        where(is.character),
        ~ dplyr::na_if(stringr::str_trim(.x), "")
      )
    )
}

# ==============================================================================
# Updated Geocoding Functions - Three-Step Workflow
# ==============================================================================

# ------------------------------------------------------------------------------
# Helper Functions
# ------------------------------------------------------------------------------

#' Check whether an address string starts with a digit
#'
#' Returns \code{TRUE} for each element of \code{addr} that is non-\code{NA}
#' and begins with a numeric digit (i.e., looks like a street address).
#'
#' @param addr Character vector of address strings.
#'
#' @return A logical vector the same length as \code{addr}.
#' @keywords internal
has_valid_address <- function(addr) {
  !is.na(addr) & stringr::str_detect(addr, "^\\d")
}

#' Validate that a data frame has the columns required for geocoding
#'
#' Stops with an informative error if \code{school_name} or \code{state} are
#' absent and issues a warning for missing optional columns.
#'
#' @param df A data frame to validate.
#'
#' @return \code{TRUE} invisibly when validation passes.
#' @keywords internal
validate_input_data <- function(df) {
  # Check for required columns
  required_cols <- c("school_name", "state")
  missing_required <- setdiff(required_cols, names(df))
  
  if (length(missing_required) > 0) {
    stop("Missing required columns: ", paste(missing_required, collapse = ", "),
         "\nRequired columns are: ", paste(required_cols, collapse = ", "))
  }
  
  # Warn about missing optional columns
  optional_cols <- c("addr_clean", "city", "zip", "county_std")
  missing_optional <- setdiff(optional_cols, names(df))
  
  if (length(missing_optional) > 0) {
    warning("Missing optional columns: ", paste(missing_optional, collapse = ", "),
            "\nThese columns help improve geocoding accuracy.")
  }
  
  # Check for empty school_name
  if (all(is.na(df$school_name))) {
    stop("All school_name values are NA. Cannot geocode without school names.")
  }
  
  return(TRUE)
}

#' Consolidate duplicate API response columns into one
#'
#' When the Google Geocoding API returns duplicate columns such as
#' \code{place_id} and \code{place_id...33}, this function coalesces all
#' columns whose name starts with \code{col_name} into a single canonical
#' column and drops the extras.
#'
#' @param df A data frame returned by \code{tidygeocoder::geocode}.
#' @param col_name Character scalar naming the canonical column (e.g.
#'   \code{"place_id"}).
#'
#' @return The data frame with duplicate columns merged.
#' @keywords internal
consolidate_api_cols <- function(df, col_name) {
  matching_cols <- grep(paste0("^", col_name), names(df), value = TRUE)
  if (length(matching_cols) <= 1) return(df)
  
  df[[col_name]] <- do.call(dplyr::coalesce,
                             lapply(matching_cols, function(cn) df[[cn]]))
  extra_cols <- setdiff(matching_cols, col_name)
  df[, !names(df) %in% extra_cols, drop = FALSE]
}

# Internal: geocode `df$query` with Google and return `df` with four new
# columns -- lat_temp, lon_temp, place_id_google, formatted_address_google.
# Only the query is sent to tidygeocoder: handing it the whole table, which
# can already hold Google result columns (address_components, types,
# geometry.*, ...) from earlier runs, made it add a second copy of each, and R
# renamed both with ...N suffixes ("New names:" messages; and caches that grew
# by hundreds of columns). Only these four fields are used anywhere.
.google_geocode <- function(df) {
  q <- tibble::tibble(.geo_row = seq_len(nrow(df)), query = df$query)
  res <- tidygeocoder::geocode(q, address = query, method = "google",
                               lat = lat_temp, long = lon_temp, full_results = TRUE)
  res <- consolidate_api_cols(res, "place_id")
  res <- consolidate_api_cols(res, "formatted_address")
  pick <- function(col) {
    if (col %in% names(res)) res[[col]][match(seq_len(nrow(df)), res$.geo_row)] else NA_character_
  }
  df$lat_temp <- as.numeric(pick("lat_temp"))
  df$lon_temp <- as.numeric(pick("lon_temp"))
  df$place_id_google          <- as.character(pick("place_id"))
  df$formatted_address_google <- as.character(pick("formatted_address"))
  df
}

# Internal: names of Google geocoding result columns the package doesn't use
# (and their ...N copies), dropped before the cache is saved.
.unused_google_cols <- function(nms) {
  nms[grepl("^(address_components|types|geometry\\.|plus_code\\.|partial_match|postcode_localities|navigation_points)", nms) |
        grepl("\\.\\.\\.[0-9]+$", nms)]
}

# Internal: merge .google_geocode()'s place_id and formatted_address into the
# existing columns, keeping an existing value (as the old ...N consolidation did).
.merge_google_ids <- function(df) {
  for (col in c("place_id", "formatted_address")) {
    new <- df[[paste0(col, "_google")]]
    df[[col]] <- if (col %in% names(df)) dplyr::coalesce(as.character(df[[col]]), new) else new
  }
  df[, setdiff(names(df), c("place_id_google", "formatted_address_google")), drop = FALSE]
}

# ------------------------------------------------------------------------------
# STEP 1: Load Cache and Merge
# ------------------------------------------------------------------------------

#' Load a geocoding cache and merge it into the unique-schools table
#'
#' Reads a previously saved \code{.rds} cache file (if it exists) and fills
#' in \code{place_id}, coordinates, and address fields for any schools that
#' were already geocoded.  Schools not found in the cache are left untouched
#' so that subsequent geocoding steps can handle them.
#'
#' @param unique_schools A data frame of unique schools with at least a
#'   \code{school_name} column.
#' @param save_path Character scalar.  Full path to the \code{.rds} cache file
#'   written by \code{run_full_geocoding}.
#' @param max_dist_m A cached \code{place_id} is only copied onto a school
#'   that already has coordinates when the cached place is within this many
#'   metres of them.  Cached \code{place_id}s seen at locations further apart
#'   than this are never copied (see \code{.ambiguous_place_ids()}).  Either
#'   way the school is left without a \code{place_id}, so the next step looks
#'   it up from the school's own address.
#'
#' @return The \code{unique_schools} data frame augmented with cached geocoding
#'   columns where available.
#' @keywords internal
load_and_merge_cache <- function(unique_schools, save_path, max_dist_m = 1000) {

  # Prefer a composite (school_name, county_std) cache key when both frames
  # have county_std, so two different schools that happen to share a name in
  # different counties don't collide on a bare school_name join. Falls back
  # to school_name alone for older cache files that predate county_std.
  .cache_key_cols <- function(a, b) {
    if ("county_std" %in% names(a) && "county_std" %in% names(b)) {
      c("school_name", "county_std")
    } else {
      "school_name"
    }
  }

  result <- unique_schools
  if (!("place_id"          %in% names(result))) result$place_id          <- NA_character_
  if (!("lat"               %in% names(result))) result$lat               <- NA_real_
  if (!("lon"               %in% names(result))) result$lon               <- NA_real_
  if (!("addr_clean"        %in% names(result))) result$addr_clean        <- NA_character_
  if (!("city"              %in% names(result))) result$city              <- NA_character_
  if (!("zip"               %in% names(result))) result$zip               <- NA_character_
  if (!("formatted_address" %in% names(result))) result$formatted_address <- NA_character_
  if (!("geo_source"        %in% names(result))) result$geo_source        <- NA_character_
  
  result <- result %>%
    dplyr::mutate(
      dplyr::across(dplyr::any_of(c("place_id", "addr_clean", "city",
                                    "zip", "formatted_address", "geo_source")),
                    as.character),
      dplyr::across(dplyr::any_of(c("lat", "lon")), as.numeric)
    )
  
  # ── Early exit when no cache exists ──────────────────────────────────────────
  if (!file.exists(save_path)) {
    cat("  No cache file found. Proceeding straight to geocoding.\n")
    return(result)
  }
  
  cache_raw  <- readRDS(save_path)
  key_cols_1 <- .cache_key_cols(result, cache_raw)
  cache <- cache_raw %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(key_cols_1)), .keep_all = TRUE)

  # --------------------------------------------------------------------------
  # Step 1a: Copy place_id (and formatted_address) for ALL schools from cache
  # --------------------------------------------------------------------------
  if ("place_id" %in% names(cache)) {

    # Build cache_1a with only columns that actually exist in the cache
    has_fmt_1a <- "formatted_address" %in% names(cache)
    has_ll_1a  <- all(c("lat", "lon") %in% names(cache))
    cache_1a <- cache %>%
      dplyr::select(dplyr::all_of(key_cols_1),
                    place_id_cache = place_id,
                    dplyr::any_of(c(formatted_address_cache = "formatted_address",
                                    lat_1a = "lat", lon_1a = "lon")))

    # A cached place_id is only copied when it belongs where this school is.
    # It is matched on name + county, and a name-only geocode can return a
    # same-named school in another town (MA: Plymouth's Cold Spring received
    # Belchertown's place_id). Copied onto a school whose own coordinates are
    # elsewhere, it then carries that other school's NCES link and status.
    bad_ids <- if (has_ll_1a) {
      .ambiguous_place_ids(cache_raw$place_id, cache_raw$lat, cache_raw$lon,
                           max_spread_m = max_dist_m)
    } else character(0)

    result <- result %>%
      dplyr::left_join(cache_1a, by = key_cols_1) %>%
      dplyr::mutate(
        dplyr::across(dplyr::any_of(c("place_id_cache", "formatted_address_cache")),
                      as.character),
        # A cached row far from the school's own coordinates describes some
        # other place: neither its place_id nor its address is copied. (A
        # school with no coordinates of its own is never "far".)
        too_far_1a = if (has_ll_1a) {
          !is.na(lat) & !is.na(lon) & !is.na(lat_1a) & !is.na(lon_1a) &
            .haversine_m(lat, lon, as.numeric(lat_1a), as.numeric(lon_1a)) > max_dist_m
        } else FALSE,
        place_id_cache = dplyr::if_else(too_far_1a | place_id_cache %in% bad_ids,
                                        NA_character_, place_id_cache),
        got_place_id_from_cache = is.na(place_id) & !is.na(place_id_cache),
        place_id = dplyr::coalesce(place_id, place_id_cache),
        # Only coalesce formatted_address if the cache column was actually joined
        formatted_address = if (has_fmt_1a)
          dplyr::coalesce(formatted_address,
                          dplyr::if_else(too_far_1a, NA_character_, formatted_address_cache))
        else
          formatted_address,
        geo_source = dplyr::if_else(
          got_place_id_from_cache,
          "cache",
          geo_source
        )
      ) %>%
      dplyr::select(-place_id_cache,
                    -dplyr::any_of(c("formatted_address_cache", "lat_1a", "lon_1a",
                                     "too_far_1a")),
                    -got_place_id_from_cache)
  }
  
  # --------------------------------------------------------------------------
  # Step 1b: For schools without valid addr_clean OR without lat/lon,
  # copy addr_clean, city, zip, lat, lon, formatted_address from cache
  # --------------------------------------------------------------------------
  result <- result %>%
    dplyr::mutate(
      needs_cache_data = !has_valid_address(addr_clean) | is.na(lat) | is.na(lon)
    )
  
  cache_cols_map <- c(
    addr_clean_cache        = "addr_clean",
    city_cache              = "city",
    zip_cache               = "zip",
    lat_cache               = "lat",
    lon_cache               = "lon",
    formatted_address_cache = "formatted_address"
  )
  available_cache_cols <- cache_cols_map[cache_cols_map %in% names(cache)]
  
  if (length(available_cache_cols) > 0) {
    key_cols_1b  <- .cache_key_cols(result, cache)
    n_key        <- length(key_cols_1b)
    cache_subset <- cache %>%
      dplyr::select(dplyr::all_of(key_cols_1b), dplyr::any_of(available_cache_cols))
    names(cache_subset)[-seq_len(n_key)] <- names(available_cache_cols)

    result <- result %>%
      dplyr::left_join(cache_subset, by = key_cols_1b) %>%
      dplyr::mutate(
        dplyr::across(dplyr::any_of(c("addr_clean_cache", "city_cache",
                                      "zip_cache", "formatted_address_cache")),
                      as.character),
        dplyr::across(dplyr::any_of(c("lat_cache", "lon_cache")),
                      as.numeric)
      )
    
    # A cached row describing a place far from this school's own coordinates
    # is not copied onto it. An ambiguous place_id is NOT a reason to skip
    # the row's coordinates and address: what goes wrong in such rows is the
    # place_id (rejected in step 1a), and without the cached coordinates a
    # school with none of its own falls back to a name-only geocode, which
    # can land on a same-named school far away (MA: "Center", Longmeadow).
    if (all(c("lat_cache", "lon_cache") %in% names(result))) {
      far_1b <- !is.na(result$lat) & !is.na(result$lon) &
        !is.na(result$lat_cache) & !is.na(result$lon_cache) &
        .haversine_m(result$lat, result$lon, result$lat_cache, result$lon_cache) > max_dist_m
      result$needs_cache_data <- result$needs_cache_data & !far_1b
    }

    fill_pairs <- list(
      list(cache_col = "lat_cache",               orig_col = "lat"),
      list(cache_col = "lon_cache",               orig_col = "lon"),
      list(cache_col = "addr_clean_cache",        orig_col = "addr_clean"),
      list(cache_col = "formatted_address_cache", orig_col = "formatted_address")
    )
    fill_pairs <- Filter(function(p) p$cache_col %in% names(result), fill_pairs)
    
    if (length(fill_pairs) > 0) {
      got_data_flags <- lapply(fill_pairs, function(p) {
        !is.na(result[[p$cache_col]]) & is.na(result[[p$orig_col]])
      })
      result$got_data_from_cache <- result$needs_cache_data &
        Reduce(`|`, got_data_flags)
    } else {
      result$got_data_from_cache <- FALSE
    }
    
    has_addr <- "addr_clean_cache"        %in% names(result)
    has_city <- "city_cache"              %in% names(result)
    has_zip  <- "zip_cache"               %in% names(result)
    has_lat  <- "lat_cache"               %in% names(result)
    has_lon  <- "lon_cache"               %in% names(result)
    has_fmt  <- "formatted_address_cache" %in% names(result)
    
    result <- result %>%
      dplyr::mutate(
        addr_clean = if (has_addr) dplyr::if_else(
          needs_cache_data & !is.na(.data[["addr_clean_cache"]]),
          .data[["addr_clean_cache"]], addr_clean) else addr_clean,
        city = if (has_city) dplyr::if_else(
          needs_cache_data & !is.na(.data[["city_cache"]]),
          .data[["city_cache"]], city) else city,
        zip = if (has_zip) dplyr::if_else(
          needs_cache_data & !is.na(.data[["zip_cache"]]),
          .data[["zip_cache"]], zip) else zip,
        lat = if (has_lat) dplyr::if_else(
          needs_cache_data & !is.na(.data[["lat_cache"]]),
          .data[["lat_cache"]], lat) else lat,
        lon = if (has_lon) dplyr::if_else(
          needs_cache_data & !is.na(.data[["lon_cache"]]),
          .data[["lon_cache"]], lon) else lon,
        formatted_address = if (has_fmt) dplyr::if_else(
          needs_cache_data & !is.na(.data[["formatted_address_cache"]]),
          .data[["formatted_address_cache"]], formatted_address) else formatted_address,
        geo_source = dplyr::if_else(
          got_data_from_cache & is.na(geo_source),
          "cache",
          geo_source
        )
      ) %>%
      dplyr::select(-needs_cache_data, -got_data_from_cache,
                    -dplyr::any_of(names(available_cache_cols)))
  } else {
    result <- result %>% dplyr::select(-needs_cache_data)
  }
  
  return(result)
}
# Internal: place_ids recorded at locations more than max_spread_m apart. A
# place has one location, so such a place_id was attached to some school
# whose coordinates came from somewhere else, and neither its location nor
# what it links to can be trusted.
.ambiguous_place_ids <- function(place_id, lat, lon, max_spread_m = 1000) {
  d <- tibble::tibble(place_id = as.character(place_id),
                      lat = suppressWarnings(as.numeric(lat)),
                      lon = suppressWarnings(as.numeric(lon)))
  d <- d[!is.na(d$place_id) & d$place_id != "" & !is.na(d$lat) & !is.na(d$lon), ]
  if (nrow(d) == 0) return(character(0))
  # Largest distance between any two recorded locations (a bounding box's
  # diagonal would overstate it: three points 800 m apart span ~1.06 km).
  d <- d[d$place_id %in% d$place_id[duplicated(d$place_id)], , drop = FALSE]
  if (nrow(d) == 0) return(character(0))
  max_pair <- vapply(split(d, d$place_id), function(g) {
    ij <- utils::combn(nrow(g), 2)
    max(.haversine_m(g$lat[ij[1, ]], g$lon[ij[1, ]], g$lat[ij[2, ]], g$lon[ij[2, ]]))
  }, numeric(1))
  names(max_pair)[max_pair > max_spread_m]
}

# ------------------------------------------------------------------------------
# STEP 2: Geocode schools WITH valid address but missing coords or place_id
# ------------------------------------------------------------------------------

#' Geocode a chunk of schools that have a valid street address
#'
#' Filters the input chunk to rows that have a street address (starts with a
#' digit) but are missing coordinates or a Place ID, calls the Google
#' Geocoding API via \code{tidygeocoder::geocode}, and returns the full chunk
#' with new values filled in.
#'
#' @param chunk_df A data frame (a chunk of the unique-schools table).
#' @param google_api_key Character scalar.  Google Geocoding API key.
#'
#' @return The \code{chunk_df} with geocoded rows updated.
#' @importFrom tidygeocoder geocode
#' @keywords internal
geocode_chunk_step2 <- function(chunk_df, google_api_key) {
  # Filter: has valid addr_clean BUT missing lat/lon OR missing place_id
  # This covers both: (a) has address but no coords, (b) has address+coords but no place_id
  to_geocode <- chunk_df %>%
    dplyr::filter(has_valid_address(addr_clean) & (is.na(lat) | is.na(lon) | is.na(place_id)))
  
  already_done <- chunk_df %>%
    dplyr::filter(!(has_valid_address(addr_clean) & (is.na(lat) | is.na(lon) | is.na(place_id))))
  
  if (nrow(to_geocode) == 0) {
    return(already_done)
  }
  
  Sys.setenv(GOOGLEGEOCODE_API_KEY = google_api_key)
  
  # Build search query: school_name, addr_clean, city, state, zip
  to_geocode <- to_geocode %>%
    dplyr::mutate(
      query = stringr::str_squish(paste(
        dplyr::coalesce(school_name, ""),
        dplyr::coalesce(addr_clean, ""),
        dplyr::coalesce(city, ""),
        dplyr::coalesce(state, ""),
        dplyr::coalesce(zip, "")
      ))
    )

  if (.api_dry_run()) {
    # schools at the same address share a synthetic place_id, as they would on Google
    return(.dry_run_geocoded(to_geocode, already_done, "geocode_chunk_step2",
                             place_key = stringr::str_squish(paste(
                               dplyr::coalesce(to_geocode$addr_clean, ""),
                               dplyr::coalesce(to_geocode$city, ""),
                               dplyr::coalesce(to_geocode$state, ""),
                               dplyr::coalesce(to_geocode$zip, "")))))
  }

  geocoded <- .google_geocode(to_geocode)
  .log_geocoding_calls(geocoded, "geocode_chunk_step2")
  geocoded <- .merge_google_ids(geocoded)

  geocoded <- geocoded %>%
    dplyr::mutate(
      # Use new coords only if existing ones are missing; preserve existing coords if present
      lat               = dplyr::coalesce(lat, lat_temp),
      lon               = dplyr::coalesce(lon, lon_temp),
      # Always take new place_id and formatted_address from API (overwrite old)
      place_id          = dplyr::coalesce(place_id, NA_character_),
      formatted_address = dplyr::coalesce(formatted_address, NA_character_),
      # Mark as google only when new data was actually retrieved
      geo_source      = dplyr::if_else(
        !is.na(place_id) | !is.na(lat),
        "google",
        geo_source
      )
    ) %>%
    dplyr::select(-lat_temp, -lon_temp, -query)
  
  return(dplyr::bind_rows(already_done, geocoded))
}

# ------------------------------------------------------------------------------
# STEP 3: Geocode schools WITHOUT valid address
# ------------------------------------------------------------------------------

#' Geocode a chunk of schools that lack a valid street address
#'
#' Filters the input chunk to rows that are missing coordinates and do not
#' have a street-numbered address, builds a query from school name, county,
#' state, and ZIP, calls the Google Geocoding API via
#' \code{tidygeocoder::geocode}, and returns the full chunk with updated
#' values.  Address fields are extracted from the returned
#' \code{formatted_address} where possible.
#'
#' @param chunk_df A data frame (a chunk of the unique-schools table).
#' @param google_api_key Character scalar.  Google Geocoding API key.
#'
#' @return The \code{chunk_df} with geocoded rows updated.
#' @importFrom tidygeocoder geocode
#' @keywords internal
geocode_chunk_step3 <- function(chunk_df, google_api_key) {
  # Filter: missing lat/lon AND (no addr_clean OR addr_clean doesn't start with number)
  to_geocode <- chunk_df %>%
    dplyr::filter((is.na(lat) | is.na(lon)) & !has_valid_address(addr_clean))
  
  already_done <- chunk_df %>%
    dplyr::filter(!((is.na(lat) | is.na(lon)) & !has_valid_address(addr_clean)))
  
  if (nrow(to_geocode) == 0) {
    return(already_done)
  }
  
  Sys.setenv(GOOGLEGEOCODE_API_KEY = google_api_key)
  
  # Build search query: school_name, county_std, state, zip
  to_geocode <- to_geocode %>%
    dplyr::mutate(
      query = stringr::str_squish(paste(
        dplyr::coalesce(school_name, ""),
        dplyr::coalesce(county_std, ""),
        dplyr::coalesce(state, ""),
        dplyr::coalesce(zip, "")
      ))
    )

  if (.api_dry_run()) {
    return(.dry_run_geocoded(to_geocode, already_done, "geocode_chunk_step3",
                             place_key = to_geocode$query))
  }

  geocoded <- .google_geocode(to_geocode)
  .log_geocoding_calls(geocoded, "geocode_chunk_step3")
  geocoded <- .merge_google_ids(geocoded)

  geocoded <- geocoded %>%
    dplyr::mutate(
      lat               = dplyr::coalesce(lat_temp, lat),
      lon               = dplyr::coalesce(lon_temp, lon),
      place_id          = dplyr::coalesce(place_id, NA_character_),
      formatted_address = dplyr::coalesce(formatted_address, NA_character_),
      # Mark as google only when new data was actually retrieved
      geo_source      = dplyr::if_else(
        !is.na(lat) | !is.na(place_id),
        "google",
        geo_source
      )
    ) %>%
    dplyr::select(-lat_temp, -lon_temp, -query)
  
  # Apply address cleaning ONLY to Step 3 results
  geocoded <- clean_geocoded_addresses_step3(geocoded)
  
  return(dplyr::bind_rows(already_done, geocoded))
}

# ------------------------------------------------------------------------------
# Clean Step 3 Results - Extract address from formatted_address
# ------------------------------------------------------------------------------

#' Extract street address components from a Google formatted address
#'
#' For rows geocoded in Step 3 (no prior street address), attempts to parse
#' \code{addr_clean}, \code{city}, and \code{zip} out of the
#' \code{formatted_address} field returned by the API.  Only rows whose
#' \code{formatted_address} begins with a digit are updated.
#'
#' @param geocoded_df A data frame containing at least \code{formatted_address},
#'   \code{addr_clean}, \code{city}, and \code{zip} columns.
#'
#' @return The same data frame with address columns updated where possible.
#' @keywords internal
clean_geocoded_addresses_step3 <- function(geocoded_df) {
  geocoded_df %>%
    dplyr::mutate(
      # Check if formatted_address starts with a number (valid street address)
      has_numbered_address = !is.na(formatted_address) & 
        stringr::str_detect(formatted_address, "^\\d"),
      
      # Only update addr_clean, city, zip if we have a numbered address
      addr_clean = dplyr::if_else(
        has_numbered_address,
        stringr::str_trim(stringr::str_extract(formatted_address, "^[^,]+")),
        addr_clean
      ),
      
      city = dplyr::if_else(
        has_numbered_address,
        stringr::str_trim(stringr::str_match(formatted_address, "^[^,]+,\\s*([^,]+)")[,2]),
        city
      ),
      
      zip = dplyr::if_else(
        has_numbered_address,
        stringr::str_extract(formatted_address, "(\\d{5})(?=, USA)"),
        zip
      )
    ) %>%
    dplyr::select(-has_numbered_address)
}

# ------------------------------------------------------------------------------
# Process one chunk through all steps
# ------------------------------------------------------------------------------

# Internal: the dry-run stand-in for the Google call in geocode_chunk_step2/3.
# Counts the requests tidygeocoder would send (one per distinct non-blank query),
# logs them, and answers every query as if Google had found a place: rows keep any
# existing place_id and otherwise get a synthetic one keyed on `place_key`. Rows
# that already have coordinates keep them; nothing else is filled in.
.dry_run_geocoded <- function(to_geocode, already_done, caller, place_key) {
  sent <- !is.na(to_geocode$query) & nzchar(to_geocode$query)
  n    <- dplyr::n_distinct(to_geocode$query[sent])
  .log_api_calls("geocoding", caller, n_requests = n, n_succeeded = n)

  synthetic <- ifelse(sent, paste0("dryrun:", place_key), NA_character_)
  to_geocode$place_id <- dplyr::coalesce(to_geocode$place_id, synthetic)
  to_geocode$geo_source <- dplyr::coalesce(to_geocode$geo_source,
                                           ifelse(sent, "dry_run", NA_character_))
  dplyr::bind_rows(already_done, dplyr::select(to_geocode, -query))
}


#' Run Steps 2 and 3 geocoding on a single chunk
#'
#' Convenience wrapper that calls \code{geocode_chunk_step2} followed by
#' \code{geocode_chunk_step3} on the same data frame.
#'
#' @param chunk_df A data frame (a chunk of the unique-schools table).
#' @param google_api_key Character scalar.  Google Geocoding API key.
#'
#' @return The \code{chunk_df} with geocoded rows updated by both steps.
#' @keywords internal
process_chunk <- function(chunk_df, google_api_key) {
  # Step 2: Geocode schools with address
  chunk_df <- geocode_chunk_step2(chunk_df, google_api_key)
  
  # Step 3: Geocode schools without address
  chunk_df <- geocode_chunk_step3(chunk_df, google_api_key)
  
  return(chunk_df)
}

# Internal: canonical paths for the three geocoding cache files, single-sourced
# here so run_full_geocoding(), run_school_status_with_cache(), and
# clear_geocoding_cache() can't drift out of sync on filenames.
#' @keywords internal
.geocoding_cache_paths <- function(geo_dir) {
  c(
    geocoded = file.path(geo_dir, "geocoded_cache.rds"),
    progress = file.path(geo_dir, "geocoding_progress.rds"),
    status   = file.path(geo_dir, "status_cache.rds")
  )
}


# ------------------------------------------------------------------------------
# MAIN ORCHESTRATION FUNCTION
# ------------------------------------------------------------------------------

#' Geocode a table of unique schools using the Google Geocoding API
#'
#' Orchestrates a three-step geocoding workflow for a table of unique schools:
#' \enumerate{
#'   \item Loads any previously saved cache and merges cached coordinates /
#'         Place IDs.
#'   \item Geocodes schools that have a street address but are missing
#'         coordinates or a Place ID.
#'   \item Geocodes schools that lack a street address entirely.
#' }
#' Results are saved to an \code{.rds} cache after each API chunk so that the
#' function can be resumed after an interruption.  Chunks whose schools are
#' all fully cached (no API calls needed) are optionally processed in parallel
#' via \pkg{furrr}.
#'
#' @param unique_schools A data frame of unique schools.  Must contain
#'   \code{school_name} and \code{state} columns; \code{addr_clean},
#'   \code{city}, \code{zip}, and \code{county_std} are optional but improve
#'   accuracy.
#' @param geo_dir Character scalar.  Path to the directory used for cache files
#'   (\code{geocoded_cache.rds} and \code{geocoding_progress.rds}).
#' @param google_api_key Character scalar.  Google Geocoding API key (typically
#'   read from \code{Sys.getenv("GOOGLEGEO_API_KEY")}).
#' @param parallel_cache Logical scalar.  When \code{TRUE} (default), chunks
#'   whose schools are all already geocoded (no API call required) are
#'   processed in parallel using the \pkg{furrr} back-end configured via
#'   \code{\link[future]{plan}}.  Set to \code{FALSE} for sequential
#'   processing, which is useful for reproducibility or debugging.
#' @param api_qps Positive numeric scalar.  Maximum Google Geocoding API
#'   queries per second.  Defaults to \code{50} (the standard rate limit).
#'   A \code{Sys.sleep(nrow(chunk) / api_qps)} pause is inserted between
#'   consecutive API chunks to stay within this limit.
#'
#' @return A data frame with the same rows as \code{unique_schools} and
#'   additional columns \code{lat}, \code{lon}, \code{place_id},
#'   \code{formatted_address}, and \code{geo_source}.  The result is also
#'   written to \code{file.path(geo_dir, "geocoded_cache.rds")}.
#'
#' @export
run_full_geocoding <- function(unique_schools, geo_dir, google_api_key,
                               parallel_cache = TRUE, api_qps = 50) {
  cache_paths   <- .geocoding_cache_paths(geo_dir)
  save_path     <- cache_paths[["geocoded"]]
  progress_path <- cache_paths[["progress"]]
  
  # Validate input data
  validate_input_data(unique_schools)
  
  # ============================================================================
  # STEP 1: Load cache and merge
  # ============================================================================
  cat("Step 1: Loading cache and merging place_id and address data...\n")
  prepped_df <- load_and_merge_cache(unique_schools, save_path)
  
  # Count remaining work
  needs_step2_coords    <- sum( has_valid_address(prepped_df$addr_clean) & (is.na(prepped_df$lat) | is.na(prepped_df$lon)), na.rm = TRUE)
  needs_step2_place_id  <- sum( has_valid_address(prepped_df$addr_clean) & !is.na(prepped_df$lat) & !is.na(prepped_df$lon) & is.na(prepped_df$place_id), na.rm = TRUE)
  needs_step3           <- sum((is.na(prepped_df$lat) | is.na(prepped_df$lon)) & !has_valid_address(prepped_df$addr_clean), na.rm = TRUE)
  needs_step2           <- needs_step2_coords + needs_step2_place_id
  
  cat(sprintf("  - Schools needing Step 2 - have address, missing coords:   %d\n", needs_step2_coords))
  cat(sprintf("  - Schools needing Step 2 - have address+coords, no place_id: %d\n", needs_step2_place_id))
  cat(sprintf("  - Schools needing Step 3 - no address or coords:            %d\n", needs_step3))
  
  # ============================================================================
  # STEP 2 & 3: Chunk processing with intermediate saves
  # ============================================================================
  if (needs_step2 > 0 || needs_step3 > 0) {
    cat("\nStep 2 & 3: Geocoding in chunks with progress saves...\n")
    
    # Split into chunks of 250
    chunks <- split(prepped_df, (seq_len(nrow(prepped_df)) - 1) %/% 250)
    n_chunks <- length(chunks)
    
    # Check for previous progress
    # results_list is a named list: names are chunk indices (as character strings)
    processed_chunks <- c()
    results_list <- list()
    
    if (file.exists(progress_path)) {
      progress_data <- readRDS(progress_path)
      processed_chunks <- progress_data$processed_chunks
      if (!is.null(progress_data$results_list)) {
        results_list <- progress_data$results_list
        # Convert old-style unnamed list (positional) to named list.
        # The old sequential loop always appended chunk results in chunk-index
        # order, so position j in results_list corresponds to
        # processed_chunks[j].
        if (is.null(names(results_list)) && length(results_list) > 0) {
          names(results_list) <- as.character(
            processed_chunks[seq_along(results_list)]
          )
        }
      } else if (!is.null(progress_data$results)) {
        # Oldest backward compat: progress file stored one cumulative data
        # frame containing all previously processed chunks combined.  Store
        # it under key "1"; missing keys for other processed chunks will be
        # NULL and silently dropped by dplyr::bind_rows at combine time.
        results_list <- list("1" = progress_data$results)
      }
      cat(sprintf("Resuming from chunk %d of %d (processed: %d)\n",
                  length(processed_chunks) + 1, n_chunks, length(processed_chunks)))
    }
    
    # Predicate: does a chunk contain any school that still needs an API call?
    chunk_needs_api_call <- function(chunk_df) {
      any(
        is.na(chunk_df$lat) | is.na(chunk_df$lon) |
          (has_valid_address(chunk_df$addr_clean) & is.na(chunk_df$place_id)),
        na.rm = TRUE
      )
    }
    
    # Partition remaining chunks into cache-only vs. those needing API calls
    remaining <- setdiff(seq_along(chunks), processed_chunks)
    cache_indices <- Filter(function(i) !chunk_needs_api_call(chunks[[i]]), remaining)
    api_indices   <- Filter(function(i)  chunk_needs_api_call(chunks[[i]]), remaining)
    
    # ---- Cache-only chunks --------------------------------------------------
    if (length(cache_indices) > 0) {
      if (parallel_cache) {
        cat(sprintf("\n  Parallelising %d fully-cached chunk(s) via furrr...\n",
                    length(cache_indices)))
        cache_results <- furrr::future_map(
          cache_indices,
          function(i) process_chunk(chunks[[i]], google_api_key),
          # globals = TRUE exports all needed variables (chunks, google_api_key,
          # process_chunk, etc.) automatically to each worker.
          .options = furrr::furrr_options(globals = TRUE)
        )
        for (j in seq_along(cache_indices)) {
          results_list[[as.character(cache_indices[[j]])]] <- cache_results[[j]]
        }
      } else {
        for (i in cache_indices) {
          cat(sprintf("  Processing chunk %d of %d (cache)...", i, n_chunks))
          results_list[[as.character(i)]] <- process_chunk(chunks[[i]], google_api_key)
          cat(" Done\n")
        }
      }
      processed_chunks <- c(processed_chunks, cache_indices)
    }
    
    # ---- API chunks (sequential, rate-limited) ------------------------------
    for (i in api_indices) {
      cat(sprintf("  Processing chunk %d of %d (API)...", i, n_chunks))
      
      chunk_result <- tryCatch({
        process_chunk(chunks[[i]], google_api_key = google_api_key)
      }, error = function(e) {
        cat(sprintf(" ERROR\n"))
        cat(sprintf("    Error message: %s\n", e$message))
        cat("    Saving progress and stopping...\n")
        
        # Save partial results before stopping
        progress_data <- list(
          processed_chunks = processed_chunks,
          results_list = results_list,
          error_chunk = i,
          error_message = e$message,
          timestamp = Sys.time()
        )
        if (!.api_dry_run()) saveRDS(progress_data, progress_path)
        cat(sprintf("    Progress saved to: %s\n", progress_path))
        cat("    Run the function again to resume from this point.\n\n")
        
        stop(e)
      })
      
      results_list[[as.character(i)]] <- chunk_result
      processed_chunks <- c(processed_chunks, i)
      
      # Save progress after each API chunk (not in a dry run)
      progress_data <- list(
        processed_chunks = processed_chunks,
        results_list = results_list,
        chunks_remaining = n_chunks - length(processed_chunks),
        timestamp = Sys.time()
      )
      if (!.api_dry_run()) saveRDS(progress_data, progress_path)
      
      cat(sprintf(" Done (%d/%d chunks)\n", length(processed_chunks), n_chunks))
      
      # Rate-limit: pause proportional to chunk size to stay within api_qps
      if (!.api_dry_run() && i != api_indices[[length(api_indices)]]) {
        Sys.sleep(nrow(chunks[[i]]) / api_qps)
      }
    }
    
    # Combine all chunks in original order – O(n) total
    results <- dplyr::bind_rows(results_list[as.character(seq_along(chunks))])
    
    # All chunks processed - clean up progress file
    if (file.exists(progress_path)) {
      file.remove(progress_path)
      cat("Geocoding progress file cleaned up.\n")
    }
    
  } else {
    cat("\nAll schools already geocoded from cache!\n")
    results <- prepped_df
  }
  
  # ============================================================================
  # STEP 4: Save final results as cache for next run
  # ============================================================================
  cat("\nSaving final results as cache...\n")
  # Merge into whatever's already on disk rather than overwriting wholesale:
  # this call only ever sees the schools passed in `unique_schools`, but the
  # cache file accumulates across many separate calls (one per source, plus
  # standardized-name retries, in the geocode-first pipeline) — writing just
  # `results` would silently discard every previously cached school this
  # call didn't happen to touch. Rows from this call win over stale entries
  # for the same school; everything else in the existing cache is preserved.
  results_to_save <- results
  if (file.exists(save_path)) {
    existing_cache <- tryCatch(readRDS(save_path), error = function(e) NULL)
    if (!is.null(existing_cache) && nrow(existing_cache) > 0) {
      key_cols <- if ("county_std" %in% names(results) && "county_std" %in% names(existing_cache)) {
        c("school_name", "county_std")
      } else {
        "school_name"
      }
      results_to_save <- dplyr::bind_rows(results, existing_cache) %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(key_cols)), .keep_all = TRUE)
    }
  }
  # Keep the cache to the columns the package uses (older caches can carry
  # hundreds of unused or ...N-suffixed Google columns).
  results_to_save <- results_to_save[, setdiff(names(results_to_save),
                                               .unused_google_cols(names(results_to_save))),
                                     drop = FALSE]
  if (.api_dry_run()) {
    cat("Dry run: cache not written.\n")
  } else {
    saveRDS(results_to_save, save_path)
    cat(sprintf("Cache saved to: %s\n", save_path))
  }
  
  # Summary statistics
  cat("\n=== Geocoding Summary ===\n")
  cat(sprintf("Total schools:          %d\n", nrow(results)))
  cat(sprintf("Successfully geocoded:  %d\n", sum(!is.na(results$lat) & !is.na(results$lon))))
  cat(sprintf("With valid address:     %d\n", sum(has_valid_address(results$addr_clean))))
  cat(sprintf("With place_id:          %d\n", sum(!is.na(results$place_id))))
  
  if ("geo_source" %in% names(results)) {
    cat("\nBy geo_source:\n")
    source_counts <- table(results$geo_source, useNA = "ifany")
    for (i in seq_along(source_counts)) {
      cat(sprintf("  %-10s: %d\n", names(source_counts)[i], source_counts[i]))
    }
  }
  
  return(results)
}


# ------------------------------------------------------------------------------
# Get business status from Google Places API / Reasons if no status returned
# ------------------------------------------------------------------------------

#' Retrieve the current name and business status of a place from the Google
#' Places API
#'
#' Calls the Places Details endpoint once with the given \code{place_id} and
#' returns a list with the \code{business_status} string, the place's current
#' \code{google_place_name} (Google's authoritative name for that physical
#' location today — the mechanism used elsewhere in this package to detect
#' when a school has been renamed), and a \code{status_reason} code
#' explaining the outcome.  Requesting both fields in a single call keeps API
#' usage the same as the previous status-only lookup.
#'
#' @param place_id Character scalar.  Google Place ID.
#' @param google_api_key Character scalar.  Google Places API key.
#'
#' @return A named list with four elements:
#' \describe{
#'   \item{business_status}{Character.  One of \code{"OPERATIONAL"},
#'     \code{"CLOSED_TEMPORARILY"}, \code{"CLOSED_PERMANENTLY"}, or
#'     \code{NA_character_} when the status could not be retrieved.}
#'   \item{google_place_name}{Character.  Google's current name for this
#'     place, or \code{NA_character_} when unavailable.}
#'   \item{status_reason}{Character.  One of \code{"success"},
#'     \code{"missing_place_id"}, \code{"transient_error"}, or
#'     \code{"not_available"}.}
#'   \item{http_status}{Integer.  Google's HTTP status code, or
#'     \code{NA_integer_} when no response was received.}
#' }
#' @keywords internal
get_place_details <- function(place_id, google_api_key) {
  if (is.na(place_id) || place_id == "") {
    return(list(business_status = NA_character_, google_place_name = NA_character_,
                status_reason = "missing_place_id", http_status = NA_integer_))
  }
  
  # Migrated from the legacy REST endpoint (maps.googleapis.com/.../place/details/json)
  # to Places API v1 -- the legacy endpoint bills every call under the "Places
  # Details" SKU ($17/1000 after a 5,000/month free cap) REGARDLESS of which
  # fields are requested; the "Basic Data" free SKU shown alongside it on the
  # bill does not offset that charge, it's just a parallel zero-cost line item.
  # v1's field-mask-based billing genuinely does route a basic-fields-only
  # request to the cheaper "Place Details Essentials" SKU ($5/1000, 10,000/month
  # free). Confirmed via Cloud Billing screenshot: 12,279 legacy calls cost
  # $123.74; the same call volume under Essentials would be ~$10.
  url <- paste0("https://places.googleapis.com/v1/places/", URLencode(place_id))
  
  res <- tryCatch(
    httr::GET(
      url,
      httr::add_headers(
        "X-Goog-Api-Key"   = google_api_key,
        "X-Goog-FieldMask" = "id,displayName,businessStatus"
      )
    ),
    error = function(e) NULL
  )
  
  if (is.null(res)) {
    return(list(business_status = NA_character_, google_place_name = NA_character_,
                status_reason = "transient_error", http_status = NA_integer_))
  }
  
  code <- httr::status_code(res)
  
  # v1 uses HTTP status itself to signal outcome, unlike the legacy endpoint's
  # always-200-with-a-status-field pattern -- 404 means Google has no record
  # of this place_id (e.g. permanently deleted), which is a real "not
  # available" outcome, not a transient failure worth retrying.
  if (code == 404) {
    return(list(business_status = NA_character_, google_place_name = NA_character_,
                status_reason = "not_available", http_status = code))
  }
  if (code != 200) {
    return(list(business_status = NA_character_, google_place_name = NA_character_,
                status_reason = "transient_error", http_status = code))
  }
  
  parsed <- tryCatch(
    {
      json <- httr::content(res, as = "parsed", simplifyVector = TRUE)
      list(
        business_status   = if (!is.null(json$businessStatus)) json$businessStatus else NA_character_,
        google_place_name = if (!is.null(json$displayName$text)) json$displayName$text else NA_character_,
        status_reason     = "success",
        http_status       = code
      )
    },
    error = function(e) NULL
  )
  if (is.null(parsed)) {
    return(list(business_status = NA_character_, google_place_name = NA_character_,
                status_reason = "transient_error", http_status = code))
  }
  parsed
}

#' @rdname get_place_details
#' @description \code{get_business_status()} is a deprecated, status-only
#'   wrapper kept for backward compatibility; new code should call
#'   \code{\link{get_place_details}} directly.
#' @keywords internal
get_business_status <- function(place_id, google_api_key) {
  res <- get_place_details(place_id, google_api_key)
  list(business_status = res$business_status, status_reason = res$status_reason)
}
# ------------------------------------------------------------------------------
# Retrieve operational status
# ------------------------------------------------------------------------------

# Internal: one get_place_details() call per place_id, at most places_qps per
# second. Sequential because workers can't share a rate limit.
.get_place_details_paced <- function(place_ids, google_api_key, places_qps) {
  if (!is.numeric(places_qps) || length(places_qps) != 1L ||
      !is.finite(places_qps) || places_qps <= 0) {
    stop("`places_qps` must be a positive, finite numeric scalar.", call. = FALSE)
  }
  min_gap <- 1 / places_qps
  lapply(place_ids, function(id) {
    started <- Sys.time()
    res <- get_place_details(id, google_api_key)
    wait <- min_gap - as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (wait > 0) Sys.sleep(wait)
    res
  })
}

# Internal: why each unresolved lookup failed, for the API log and messages.
.place_failure_codes <- function(results) {
  failed <- !(results$status_reason %in% .status_resolved_reasons)
  codes <- if ("http_status" %in% names(results)) results$http_status[failed] else
    rep(NA_integer_, sum(failed))
  dplyr::case_when(
    is.na(codes) ~ "no response",
    codes == 200 ~ "unreadable response",
    TRUE         ~ paste("HTTP", codes)
  )
}

#' Look up school operational status via Google Places, with caching
#'
#' Merges any previously saved status cache, then calls the Google Places API
#' once per unique \code{place_id}, at most \code{places_qps} per second, for
#' every place that has not yet been resolved.
#' A place is resolved once a lookup returned \code{"success"} (even when
#' Google reports no \code{business_status}, e.g. a street address rather
#' than a business) or \code{"not_available"}; only never-tried places and
#' \code{"transient_error"} failures are queried again.
#'
#' The cache at \code{file.path(geo_dir, "status_cache.rds")} is one row per
#' \code{place_id} and is merged (upserted) on every call rather than
#' overwritten, so callers passing different sets of places (e.g.
#' \code{\link{add_google_name_variants}} and the final enrichment step in
#' \code{\link{standardize_schools}}) don't evict each other's results.
#'
#' @param df A data frame containing at least a \code{place_id} column.
#' @param geo_dir Character scalar.  Path to the directory used for
#'   \code{status_cache.rds}.
#' @param google_api_key Character scalar.  Google Places API key (typically
#'   read from \code{Sys.getenv("GOOGLEGEO_API_KEY")}).
#' @param nces_ref Optional NCES reference from
#'   \code{\link{load_nces_reference}}.  When supplied, place_ids that match
#'   an NCES school with a known status (see \code{\link{match_places_to_nces}})
#'   take their status and name from NCES (\code{status_reason = "nces"},
#'   \code{business_source = "nces_ccd"} or \code{"nces_pss"}) and are not
#'   sent to Google.  NCES values are not written to the Google status cache,
#'   so dropping \code{nces_ref} later falls back to Google cleanly.
#' @param places_qps Positive numeric.  Maximum Google Places requests per
#'   second (default \code{8}, or 480 per minute).  Requests over a project's
#'   per-minute quota are rejected; raise this only if your quota in the Google
#'   Cloud console allows it.
#'
#' @return The input data frame with additional columns \code{business_status},
#'   \code{google_place_name} (the place's current name, from Google or
#'   NCES — the signal used elsewhere in the package to detect school
#'   renames), \code{status_reason}, \code{business_source}, and
#'   \code{nces_id}.  Newly looked-up places are merged into
#'   \code{file.path(geo_dir, "status_cache.rds")}.
#'
#' @importFrom furrr future_map
#' @export
run_school_status_with_cache <- function(df, geo_dir, google_api_key, nces_ref = NULL,
                                         places_qps = 8) {
  status_path <- .geocoding_cache_paths(geo_dir)[["status"]]
  status_cols <- c("business_status", "google_place_name", "status_reason", "business_source")
  df <- df %>% dplyr::mutate(orig_sort_id = dplyr::row_number())

  # ── Merge from cache ───────────────────────────────────────────────────────
  status_cache <- .read_status_cache(status_path)
  for (col in status_cols) {
    if (!col %in% names(df)) df[[col]] <- NA_character_
  }
  # NCES answers from an earlier call don't carry over: only a match made
  # below counts, so dropping nces_ref really does fall back to Google.
  inherited <- df$status_reason %in% "nces"
  df[inherited, status_cols] <- NA_character_
  df$nces_id <- NA_character_
  cache_for_join <- status_cache %>%
    dplyr::rename_with(~ paste0(.x, ".cache"), dplyr::all_of(status_cols))
  df <- dplyr::left_join(df, cache_for_join, by = "place_id")
  for (col in status_cols) {
    df[[col]] <- dplyr::coalesce(df[[paste0(col, ".cache")]], df[[col]])
  }
  df <- df %>% dplyr::select(-dplyr::all_of(paste0(status_cols, ".cache")))
  has_id <- !is.na(df$place_id) & df$place_id != ""

  # ── NCES first: schools NCES covers never go to Google ─────────────────────
  # NCES wins over cached Google values so results don't depend on cache
  # history.
  if (!is.null(nces_ref) && any(has_id)) {
    nces <- .nces_status_for_place_ids(unique(df$place_id[has_id]), df, geo_dir, nces_ref)
    idx  <- match(df$place_id, nces$place_id)
    hit  <- !is.na(idx)
    df$business_status[hit]   <- nces$business_status[idx[hit]]
    df$google_place_name[hit] <- nces$nces_name[idx[hit]]
    df$status_reason[hit]     <- "nces"
    df$business_source[hit]   <- nces$nces_source[idx[hit]]
    df$nces_id[hit]           <- nces$nces_id[idx[hit]]
  }

  # ── Look up each unresolved place_id once ──────────────────────────────────
  # "success" and "not_available" are final answers from Google -- a success
  # with no business_status just means the place_id isn't a business (e.g. a
  # street address) and re-asking will return the same thing every run.
  from_nces <- df$status_reason %in% "nces"
  resolved  <- df$status_reason %in% .status_resolved_reasons | from_nces
  ids_to_search <- unique(df$place_id[has_id & !resolved])

  message(sprintf(
    "Place status: %d place_id(s) from NCES, %d from cache, %d to look up via Google.",
    dplyr::n_distinct(df$place_id[has_id & from_nces]),
    dplyr::n_distinct(df$place_id[has_id & resolved & !from_nces]),
    length(ids_to_search)
  ))

  if (.api_dry_run() && length(ids_to_search) > 0) {
    # count the lookups a real run would send; nothing is looked up or cached
    .log_api_calls("place_details_pro", "run_school_status_with_cache",
                   n_requests = length(ids_to_search), n_succeeded = length(ids_to_search))
    ids_to_search <- character()
  }

  if (length(ids_to_search) > 0) {
    search_list <- .get_place_details_paced(ids_to_search, google_api_key, places_qps)
    results_df <- dplyr::bind_rows(lapply(search_list, tibble::as_tibble)) %>%
      dplyr::mutate(place_id = ids_to_search)
    failures <- .place_failure_codes(results_df)
    .log_api_calls("place_details_pro", "run_school_status_with_cache",
                   n_requests  = length(ids_to_search),
                   n_succeeded = sum(results_df$status_reason %in% .status_resolved_reasons),
                   failure_codes = failures)
    if (length(failures) > 0) {
      message(sprintf("Place status: %d of %d Google lookup(s) failed (%s); they will be tried again next run.",
                      length(failures), length(ids_to_search), .format_failure_counts(failures)))
    }

    # Keep any previously known values when this attempt came back empty.
    prior <- df %>%
      dplyr::filter(place_id %in% ids_to_search) %>%
      dplyr::select(place_id, dplyr::all_of(status_cols)) %>%
      dplyr::group_by(place_id) %>%
      dplyr::summarise(
        dplyr::across(dplyr::all_of(status_cols), ~ {
          values <- .x[!is.na(.x)]
          if (length(values)) values[[1]] else .x[[1]]
        }),
        .groups = "drop"
      )
    new_status <- results_df %>%
      dplyr::left_join(prior, by = "place_id", suffix = c("", ".prior")) %>%
      dplyr::mutate(
        business_status   = dplyr::coalesce(business_status, business_status.prior),
        google_place_name = dplyr::coalesce(google_place_name, google_place_name.prior),
        status_reason     = dplyr::coalesce(status_reason, status_reason.prior),
        # Tag rows that were actually answered by Google — NA status with
        # "success" means Google has no business status for this place.
        business_source   = dplyr::if_else(status_reason == "success", "google",
                                           business_source)
      ) %>%
      dplyr::select(place_id, dplyr::all_of(status_cols))

    update_idx <- match(df$place_id, new_status$place_id)
    matched <- !is.na(update_idx)
    for (col in status_cols) {
      df[[col]][matched] <- dplyr::coalesce(
        new_status[[col]][update_idx[matched]],
        df[[col]][matched]
      )
    }

    status_cache <- dplyr::bind_rows(
      new_status,
      status_cache %>% dplyr::filter(!place_id %in% ids_to_search)
    )
    saveRDS(status_cache, status_path)
  }

  df$status_reason[!has_id]   <- "missing_place_id"
  df$business_source[!has_id] <- NA_character_

  df %>%
    dplyr::arrange(orig_sort_id) %>%
    dplyr::select(-orig_sort_id)
}

# Status lookup outcomes that are final answers from Google and are never
# re-queried by run_school_status_with_cache().
.status_resolved_reasons <- c("success", "not_available")

# Internal: read status_cache.rds as one row per place_id with the four
# status columns. Accepts both the current place_id-keyed format and older
# caches that saved the whole per-school data frame.
.read_status_cache <- function(status_path) {
  empty <- tibble::tibble(
    place_id          = character(),
    business_status   = character(),
    google_place_name = character(),
    status_reason     = character(),
    business_source   = character()
  )
  if (!file.exists(status_path)) return(empty)

  status_cache <- readRDS(status_path)
  if (!all(c("place_id", "business_status") %in% names(status_cache))) {
    message("Cache file found but missing required columns — skipping cache merge.")
    return(empty)
  }

  # Caches written before google_place_name or status_reason existed get
  # status_reason = NA, so each place is re-queried once to fill them in.
  if (!"google_place_name" %in% names(status_cache) ||
      !"status_reason" %in% names(status_cache)) {
    status_cache$status_reason <- NA_character_
  }
  if (!"google_place_name" %in% names(status_cache)) {
    status_cache$google_place_name <- NA_character_
  }
  if (!"business_source" %in% names(status_cache)) {
    status_cache$business_source <- NA_character_
  }

  status_cache %>%
    dplyr::select(place_id, business_status, google_place_name,
                  status_reason, business_source) %>%
    dplyr::mutate(business_source = dplyr::coalesce(business_source, "cache")) %>%
    dplyr::filter(!is.na(place_id), place_id != "") %>%
    # Prefer a resolved row when an old per-school cache repeats a place_id.
    dplyr::arrange(!status_reason %in% .status_resolved_reasons) %>%
    dplyr::distinct(place_id, .keep_all = TRUE)
}
# ------------------------------------------------------------------------------
# Re-try Retrieving operational status only for transient errors
# ------------------------------------------------------------------------------

#' Retry Google Places status lookup for rows with transient errors
#'
#' Iterates up to \code{max_attempts} times, each time re-querying the Google
#' Places API for any row whose \code{status_reason} is
#' \code{"transient_error"} and whose \code{business_status} is still
#' \code{NA}.  Stops early when no retryable rows remain.
#'
#' @param df A data frame previously processed by
#'   \code{run_school_status_with_cache}, containing \code{place_id},
#'   \code{business_status}, and \code{status_reason} columns.
#' @param google_api_key Character scalar.  Google Places API key.
#' @param max_attempts Integer scalar.  Maximum number of retry passes
#'   (default \code{5}).
#' @param places_qps Maximum Google Places requests per second; see
#'   \code{\link{run_school_status_with_cache}}.
#'
#' @return The \code{df} with updated \code{business_status} and
#'   \code{status_reason} values for previously-failing rows.
#' @export
retry_transient_errors <- function(df,
                                   google_api_key,
                                   max_attempts = 5,
                                   places_qps = 8) {
  
  attempt <- 1
  
  while (attempt <= max_attempts) {
    
    message("Retry attempt: ", attempt)
    
    retry_idx <- which(
      is.na(df$business_status) &
        df$status_reason == "transient_error"
    )
    
    # Stop condition
    if (length(retry_idx) == 0) {
      message("No retryable NA remaining. Stopping.")
      break
    }
    
    retry_list    <- .get_place_details_paced(df$place_id[retry_idx], google_api_key, places_qps)
    retry_results <- dplyr::bind_rows(lapply(retry_list, tibble::as_tibble))
    .log_api_calls("place_details_pro", "retry_transient_errors",
                   n_requests  = length(retry_idx),
                   n_succeeded = sum(retry_results$status_reason %in% .status_resolved_reasons),
                   failure_codes = .place_failure_codes(retry_results))

    df$business_status[retry_idx] <- retry_results$business_status
    if (!"google_place_name" %in% names(df)) df$google_place_name <- NA_character_
    df$google_place_name[retry_idx] <- retry_results$google_place_name
    df$status_reason[retry_idx]   <- retry_results$status_reason

    attempt <- attempt + 1
  }
  
  df
}

# ------------------------------------------------------------------------------
# Clear the geocoding cache
# ------------------------------------------------------------------------------

#' Clear the geocoding cache
#'
#' Deletes some or all of the three cache files a state's \code{state_geo_dir}
#' accumulates: \code{geocoded_cache.rds} (place_id/coordinates/address, from
#' \code{\link{run_full_geocoding}} and \code{\link{resolve_school_place_ids}}),
#' \code{status_cache.rds} (\code{business_status}/\code{google_place_name},
#' from \code{\link{run_school_status_with_cache}} and
#' \code{\link{add_google_name_variants}}), and \code{geocoding_progress.rds}
#' (resume state for an interrupted geocoding run).
#'
#' @details
#' You do \strong{not} need to clear the cache for correctness — cached rows
#' are read back into every function that consults them regardless of when
#' they were written; clearing is only useful when you specifically want
#' stale data (e.g. addresses that have since changed, or a school-status
#' lookup that predates a rename) re-fetched from Google.
#'
#' Clearing is deliberately asymmetric in cost, and the defaults reflect that:
#' \itemize{
#'   \item \strong{\code{"status"}} (the default) only forces
#'     \code{business_status}/\code{google_place_name} to be re-fetched — a
#'     single Places Details call per school, no coordinates lost. Safe to
#'     clear whenever you want fresher names/statuses.
#'   \item \strong{\code{"geocoded"}} forces every school to be fully
#'     re-geocoded from scratch next run — proportional to your school count
#'     in both Google API quota and wall-clock time. Requires
#'     \code{force = TRUE} so it can't be cleared by accident.
#'   \item \strong{\code{"progress"}} discards the resume checkpoint for an
#'     \emph{interrupted} \code{\link{run_full_geocoding}} call. If you leave
#'     this file alone, simply re-running the pipeline resumes the unfinished
#'     batch instead of starting over; only clear it if you want to abandon
#'     that partial progress. If the file exists and looks like real
#'     in-progress state, a message reports how many chunks would be
#'     discarded before removing it.
#' }
#'
#' @param state_geo_dir Character scalar. The state's geocoding cache
#'   directory (the \code{state_geo_dir} used elsewhere in this package,
#'   e.g. from \code{\link{setup_paths}}).
#' @param what Character vector of which cache(s) to clear: any combination
#'   of \code{"status"}, \code{"geocoded"}, \code{"progress"}, or
#'   \code{"all"} (shorthand for all three). Defaults to \code{"status"}.
#' @param force Logical. Must be \code{TRUE} to include \code{"geocoded"} in
#'   \code{what}, given the API-quota/time cost of rebuilding it. Ignored for
#'   \code{"status"}/\code{"progress"}. Defaults to \code{FALSE}.
#'
#' @return Invisibly, a list with \code{removed} and \code{skipped} (file
#'   paths that didn't exist, so there was nothing to remove).
#' @export
clear_geocoding_cache <- function(state_geo_dir,
                                  what  = "status",
                                  force = FALSE) {
  what <- match.arg(what, c("status", "geocoded", "progress", "all"),
                    several.ok = TRUE)
  if ("all" %in% what) what <- c("status", "geocoded", "progress")

  if ("geocoded" %in% what && !isTRUE(force)) {
    stop(
      "Clearing 'geocoded_cache.rds' forces every school to be re-geocoded ",
      "via the Google API next run (API quota + time, proportional to your ",
      "school count). Pass force = TRUE to confirm you want that.",
      call. = FALSE
    )
  }

  cache_paths <- .geocoding_cache_paths(state_geo_dir)[what]

  if ("progress" %in% what && file.exists(cache_paths[["progress"]])) {
    progress_data <- tryCatch(readRDS(cache_paths[["progress"]]), error = function(e) NULL)
    n_done <- length(progress_data$processed_chunks)
    if (!is.null(progress_data) && n_done > 0) {
      message(
        "geocoding_progress.rds has ", n_done, " chunk(s) already completed ",
        "from an interrupted run. Removing it means the next run starts that ",
        "geocoding batch over from scratch instead of resuming — re-running ",
        "the pipeline without clearing this file resumes automatically."
      )
    }
  }

  removed <- character(0)
  skipped <- character(0)
  for (path in cache_paths) {
    if (file.exists(path)) {
      file.remove(path)
      removed <- c(removed, path)
    } else {
      skipped <- c(skipped, path)
    }
  }

  if (length(removed) > 0) {
    message("Cleared: ", paste(basename(removed), collapse = ", "))
  }
  if (length(skipped) > 0) {
    message("Already clear (not found): ", paste(basename(skipped), collapse = ", "))
  }

  invisible(list(removed = removed, skipped = skipped))
}

# ==============================================================================
# Produce reports for manual review of schools with missing status or repeated transient errors
# ==============================================================================

#' Write a data frame to a CSV report file
#'
#' Creates \code{out_dir} if it does not exist, writes \code{df} to a CSV
#' named \code{<report_name>.csv}, and emits a message.
#'
#' @param df A data frame to write.
#' @param report_name Character scalar.  Base name for the output file
#'   (without extension).
#' @param out_dir Character scalar.  Directory path for the output file.
#'
#' @return Invisibly returns \code{NULL}.
#' @keywords internal
write_report <- function(df, report_name, out_dir) {
  
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  
  csv_path <- file.path(out_dir, paste0(report_name, ".csv"))
  
  write.csv(df, csv_path, row.names = FALSE)

  message("Saved report: ", report_name)
}

# 1. Report: Remaining missing addresses, coordinates, or status

#' Report schools with missing geocoding data or operational status
#'
#' Identifies rows that are missing a street address, coordinates, or a
#' \code{business_status} value, writes a CSV to \code{out_dir}, and returns
#' the filtered data frame for further inspection.
#'
#' @param df A data frame containing columns \code{addr_clean}, \code{lat},
#'   \code{lon}, and \code{business_status}.
#' @param out_dir Character scalar.  Directory for the output CSV
#'   (\code{missing_geocode_or_status.csv}).
#'
#' @return A data frame of rows with at least one missing geocoding or status
#'   field.
#' @export
report_missing_geo_status <- function(df, out_dir) {
  
  report <- df %>%
    dplyr::mutate(
      # Checks the cleaned columns we worked on
      missing_address = is.na(addr_clean) | addr_clean == "",
      missing_coords  = is.na(lat) | is.na(lon),
      missing_status  = is.na(business_status)
    ) %>%
    dplyr::filter(missing_address | missing_coords | missing_status) %>%
    # No select() here - keeps all variables for QC
    dplyr::arrange(missing_status, missing_coords, missing_address)
  
  write_report(
    report,
    report_name = "missing_geocode_or_status",
    out_dir = out_dir
  )
  
  return(report) # Returns to environment when assigned
}

# 2. Report schools that should have the same IDs (Proximity Check)

#' Report pairs of schools that may be duplicates based on proximity
#'
#' Computes a Haversine distance matrix for all geocoded schools and reports
#' every pair whose locations are within \code{distance_meters} of each other
#' but that have different \code{school_id} values.  Writes a CSV to
#' \code{out_dir}.
#'
#' @param df A data frame containing \code{school_id}, \code{school_name},
#'   \code{lat}, and \code{lon} columns.
#' @param out_dir Character scalar.  Directory for the output CSV
#'   (\code{potential_duplicate_schools.csv}).
#' @param distance_meters Numeric scalar.  Maximum distance in meters between
#'   two schools to flag them as potential duplicates (default \code{50}).
#'
#' @return A data frame of school pairs that are potential duplicates.
#' @importFrom tidyr unpack
#' @export
report_potential_duplicate_schools <- function(df, out_dir, distance_meters = 50) {
  if (!requireNamespace("geosphere", quietly = TRUE)) {
    stop("Package 'geosphere' is required for duplicate school detection. ",
         "Install with: install.packages('geosphere')")
  }

  # Prepare data for distance matrix
  geo_df <- df %>%
    dplyr::filter(!is.na(lat), !is.na(lon)) %>%
    dplyr::distinct(school_id, school_name, .keep_all = TRUE)
  
  coords <- as.matrix(geo_df[, c("lon", "lat")])
  
  dist_matrix <- geosphere::distm(coords, fun = geosphere::distHaversine)
  
  # Only keep upper triangle (avoid A-B and B-A duplicates)
  idx <- which(
    dist_matrix <= distance_meters &
      dist_matrix > 0 &
      row(dist_matrix) < col(dist_matrix),
    arr.ind = TRUE
  )
  
  # Build report
  report <- tibble::tibble(
    match_1    = geo_df[idx[,1], ],
    match_2    = geo_df[idx[,2], ],
    distance_m = round(dist_matrix[idx], 1)
  ) %>%
    tidyr::unpack(cols = c(match_1, match_2), names_sep = "_") %>%
    dplyr::filter(match_1_school_id != match_2_school_id)
  
  write_report(
    report,
    report_name = "potential_duplicate_schools",
    out_dir = out_dir
  )
  
  return(report)
}

# 3. Report closed schools and last year of data available

#' Report schools identified as closed and their last year of data
#'
#' Filters to schools whose \code{business_status} is
#' \code{"closed_temporarily"} or \code{"closed_permanently"}, computes the
#' latest year each appeared in the data, writes a CSV to \code{out_dir}, and
#' returns the filtered data frame.
#'
#' @param df A data frame containing at least \code{business_status},
#'   \code{school_id}, \code{school_name}, and the column named by
#'   \code{year_col}.
#' @param out_dir Character scalar.  Directory for the output CSV
#'   (\code{closed_schools_summary.csv}).
#' @param year_col Character scalar.  Name of the column holding the numeric
#'   year (default \code{"year2"}).
#'
#' @return A data frame of closed schools with a \code{latest_year} column.
#' @export
report_closed_schools <- function(df, out_dir, year_col = "year2") {
  
  report <- df %>%
    dplyr::filter(
      business_status %in% c("closed_temporarily", "closed_permanently")
    ) %>%
    dplyr::group_by(school_id, school_name) %>%
    dplyr::mutate(
      # Correctly use the string variable for the column name
      latest_year = max(.data[[year_col]], na.rm = TRUE)
    ) %>%
    dplyr::ungroup() %>%
    # Arrange so latest closed schools are at top
    dplyr::arrange(business_status, desc(latest_year))
  
  write_report(
    report,
    report_name = "closed_schools_summary",
    out_dir = out_dir
  )
  
  return(report)
}

# 4. Report: Unique schools that have missing addresses

#' Report unique schools that are missing geocoding information
#'
#' Identifies distinct schools (by \code{school_name_std_vacc}) that are
#' missing coordinates or whose address does not start with a street number,
#' keeping only one row per \code{school_id}.  Writes a CSV to \code{out_dir}
#' and returns the filtered data frame.
#'
#' @param df A data frame containing \code{school_name_std_vacc},
#'   \code{school_id}, \code{lat}, and \code{addr_clean} columns.
#' @param out_dir Character scalar.  Directory for the output CSV
#'   (\code{unique_missing_addresses.csv}).
#'
#' @return A data frame of unique schools needing address attention.
#' @export
report_unique_missing_addresses <- function(df, out_dir) {
  
  report <- df %>%
    # Filter for schools where lat/lon is missing 
    # OR the address does not start with a number
    dplyr::filter(
      (is.na(lat) | lat == "") | 
      !grepl("^\\d", addr_clean)
    ) %>%
    # Group by Name to catch unique schools
    dplyr::distinct(school_name_std_vacc, .keep_all = TRUE) %>%
    # If there is a school_id, keep only the first instance of it
    dplyr::group_by(school_id) %>%
    dplyr::filter(is.na(school_id) | dplyr::row_number() == 1) %>%
    dplyr::ungroup() %>%
    # Sort for easier review
    dplyr::arrange(school_name_std_vacc)
  
  message(paste("Found", nrow(report), "unique schools requiring address attention."))
  
  write_report(
    report,
    report_name = "unique_missing_addresses",
    out_dir = out_dir
  )

  return(report)
}

# 5. Report: schools that never matched, after every matching stage

#' Report schools that remained unmatched after every matching stage
#'
#' The final catch-all report for the geocode-first matching pipeline:
#' whatever a source's location-key rows are left in \code{unmatched_dat1}
#' after exact matching, place_id matching, geocoding on both the original
#' and standardized name, and the last-resort fuzzy pass — nothing left to
#' try. Follows the same \code{\link{write_report}} convention as the other
#' \code{report_*()} functions in this file.
#'
#' @param df A data frame of still-unmatched schools (e.g. the
#'   \code{unmatched_dat1} left over from the last stage of matching), any
#'   shape — typically a location-key table
#'   (\code{\link{build_location_key_table}}) or a source data frame.
#' @param out_dir Directory for the output CSV
#'   (\code{unmatched_schools_final.csv}).
#'
#' @return \code{df}, arranged by \code{county_std}/\code{school_name_std}
#'   when those columns are present, unchanged otherwise.
#' @export
report_unmatched_schools <- function(df, out_dir) {

  sort_cols <- intersect(c("county_std", "district_std", "school_name_std"), names(df))

  report <- if (length(sort_cols) > 0) {
    df %>% dplyr::arrange(dplyr::across(dplyr::all_of(sort_cols)))
  } else {
    df
  }

  message("Found ", nrow(report), " school(s) still unmatched after all matching stages.")

  write_report(
    report,
    report_name = "unmatched_schools_final",
    out_dir = out_dir
  )

  return(report)
}

# ------------------------------------------------------------------------------
# Merge geocoding results back to long file
# ------------------------------------------------------------------------------

#' Merge geocoded school data back into the long-form vaccination table
#'
#' Drops stale coordinate and address columns from \code{school_vax_long},
#' then patches in the cleaned values from \code{schools_status} in two
#' passes: first by \code{school_id}, then by \code{school_name} for rows
#' whose \code{school_id} is \code{NA}.
#'
#' @param school_vax_long A data frame of vaccination records in long format,
#'   containing at least \code{school_id} and \code{school_name} columns.
#' @param schools_status A data frame of geocoded/status results (e.g. from
#'   \code{run_school_status_with_cache}) containing \code{school_id},
#'   \code{school_name}, \code{lat}, \code{lon}, \code{addr_clean},
#'   \code{city}, \code{zip}, \code{state}, and \code{business_status}.
#'   If it also has \code{nces_id} (and \code{business_source}), those are
#'   carried through as \code{nces_id} and \code{nces_source}.
#'
#' @return \code{school_vax_long} with geocoding and status columns added,
#'   including \code{nces_id} and \code{nces_source} (\code{NA} when the
#'   school was not linked to NCES).
#' @export
merge_geocoding_results <- function(school_vax_long, schools_status) {
  
  # 1. DROP the old/wrong coordinates from the long-form data
  # This ensures the new coordinates from schools_status actually flow in
  school_vax_long <- school_vax_long %>%
    dplyr::select(-dplyr::any_of(c("lat", "lon", "addr_clean", "city", "zip", "state",
                                   "nces_id", "nces_source")))
  
  # 2. Create the clean lookup table from schools_status.
  # nces_id is set by run_school_status_with_cache() when a school's
  # place_id was linked to NCES; its source (CCD vs PSS) is in
  # business_source for those rows.
  if (!"nces_id" %in% names(schools_status)) schools_status$nces_id <- NA_character_
  schools_status$nces_source <- if ("business_source" %in% names(schools_status)) {
    ifelse(is.na(schools_status$nces_id), NA_character_,
           as.character(schools_status$business_source))
  } else {
    NA_character_
  }

  geo_lookup <- schools_status %>%
    dplyr::select(
      school_id, school_name, lat, lon, 
      addr_clean, city, zip, state, business_status, nces_id, nces_source
    ) %>%
    # Ensure character types to avoid the "Logical vs Character" error
    dplyr::mutate(across(c(addr_clean, city, zip, state, business_status,
                           nces_id, nces_source), as.character)) %>%
    dplyr::distinct()
  
  # 3. Preparation: Create empty target columns in school_vax_long 
  # We initialize them as NAs so rows_patch has a "hole" to fill
  target_char_cols <- c("addr_clean", "city", "zip", "state", "business_status",
                        "nces_id", "nces_source")
  target_num_cols  <- c("lat", "lon")
  
  for(col in target_char_cols) { school_vax_long[[col]] <- NA_character_ }
  for(col in target_num_cols)  { school_vax_long[[col]] <- NA_real_ }
  
  # 4. Pass 1: Patch by school_id
  lookup_id <- geo_lookup %>% 
    dplyr::filter(!is.na(school_id)) %>% 
    dplyr::distinct(school_id, .keep_all = TRUE) %>%
    dplyr::select(-school_name)
  
  result <- school_vax_long %>%
    dplyr::rows_patch(lookup_id, by = "school_id", unmatched = "ignore")
  
  # 5. Pass 2: Patch by school_name (for rows where school_id was NA)
  lookup_name <- geo_lookup %>% 
    dplyr::filter(is.na(school_id)) %>%
    dplyr::distinct(school_name, .keep_all = TRUE) %>%
    dplyr::select(-school_id)
  
  result <- result %>%
    dplyr::rows_patch(lookup_name, by = "school_name", unmatched = "ignore")
  
  return(result)
}
