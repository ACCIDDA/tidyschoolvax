
# ==============================================================================
# town_check.R
# Purpose: Step 2 town check (#59, #61 item 6b). When a state reports the
#   town on its vaccination records, a match is only accepted if the matched
#   reference school is in (or within max_dist_m of) that town. Towns are
#   Census county subdivisions (the towns of New England, townships
#   elsewhere) and places (cities, villages and CDPs, e.g. Hyannis), so a
#   village or a town's own name both work without per-state alias lists.
#   A record town that isn't a Census town (e.g. Boston's neighbourhoods)
#   gives no evidence either way, and the match is kept.
# ==============================================================================


# Internal: town names in one comparable form ("Town of Plymouth",
# "Plymouth town", "PLYMOUTH" -> "plymouth").
.normalize_town <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[^a-z0-9 ]", " ", x)
  x <- gsub("^\\s*(town|city|village|borough|township) of\\s+", "", x)
  x <- gsub("\\s+(town|city|cdp|village|borough|township|municipality)\\s*$", "", x)
  x <- gsub("\\s+", " ", trimws(x))
  x[x == ""] <- NA_character_
  x
}

# Internal: Census town boundaries for a state, one (multi)polygon per
# normalized name and county (\code{county}, in standardized_county_name()
# form, so same-named townships in different counties stay apart), in a
# metre-based projection. A place (a village or CDP,
# e.g. East Falmouth) also covers the county subdivision it lies in (the
# town of Falmouth), since a record may name the village and the school be
# elsewhere in the town. Cached in geo_dir. Returns NULL with a warning if
# they can't be loaded, which turns the check off.
.load_town_boundaries <- function(state_abbr, geo_dir = NULL, year = 2023) {
  path <- if (!is.null(geo_dir)) {
    file.path(geo_dir, sprintf("town_boundaries_v3_%s.rds", tolower(state_abbr)))
  }
  if (!is.null(path) && file.exists(path)) return(readRDS(path))

  towns <- tryCatch({
    get <- function(f) {
      x <- suppressMessages(f(state = toupper(state_abbr), cb = TRUE, year = year,
                              progress_bar = FALSE))
      sf::st_sf(town = .normalize_town(x$NAME),
                county = if ("COUNTYFP" %in% names(x)) .county_from_fips(x$STATEFP, x$COUNTYFP)
                         else NA_character_,
                geometry = sf::st_geometry(x))
    }
    prep <- function(x) sf::st_transform(sf::st_make_valid(x[!is.na(x$town), ]), 5070)
    mcd <- prep(get(tigris::county_subdivisions))
    places <- .places_with_parent_town(prep(get(tigris::places)), mcd)
    rbind(mcd, places)
  }, error = function(e) {
    warning("Town boundaries for ", toupper(state_abbr), " could not be loaded (",
            conditionMessage(e), "); step 2's town check is skipped.", call. = FALSE)
    NULL
  })
  if (!is.null(towns)) {
    towns <- .union_by_town(towns)
    if (!is.null(path)) {
      if (!dir.exists(dirname(path))) dir.create(dirname(path), recursive = TRUE)
      saveRDS(towns, path)
    }
  }
  towns
}

# Internal: each place's polygon joined with the county subdivision it
# overlaps most, so a village name covers its whole town.
.places_with_parent_town <- function(places, mcd) {
  if (!"county" %in% names(places)) places$county <- NA_character_
  if (!"county" %in% names(mcd)) mcd$county <- NA_character_
  if (nrow(places) == 0 || nrow(mcd) == 0) return(places)
  hits <- sf::st_intersects(places, mcd)
  parent <- vapply(seq_len(nrow(places)), function(k) {
    cand <- hits[[k]]
    if (length(cand) == 0) return(NA_integer_)
    g <- sf::st_geometry(places)[k]
    area <- vapply(cand, function(m) {
      a <- suppressWarnings(sf::st_area(sf::st_intersection(g, sf::st_geometry(mcd)[m])))
      if (length(a) == 0) 0 else as.numeric(sum(a))
    }, numeric(1))
    as.integer(cand[which.max(area)])
  }, integer(1))
  geoms <- lapply(seq_len(nrow(places)), function(k) {
    g <- sf::st_geometry(places)[k]
    if (is.na(parent[k])) g else sf::st_union(c(g, sf::st_geometry(mcd)[parent[k]]))
  })
  # A place takes its parent town's county (places themselves have none).
  sf::st_sf(town = places$town, county = mcd$county[parent],
            geometry = do.call(c, geoms), crs = sf::st_crs(places))
}

# Internal: one geometry per town name and county. Same-named towns in
# different counties (e.g. Pennsylvania's many Washington Townships) are kept
# apart, so a record in one isn't satisfied by a school in another.
.union_by_town <- function(x) {
  if (!"county" %in% names(x)) x$county <- NA_character_
  key <- paste(x$town, ifelse(is.na(x$county), "", x$county), sep = "\r")
  groups <- split(seq_len(nrow(x)), key)
  first <- vapply(groups, `[`, integer(1), 1L)
  geoms <- lapply(groups, function(g) sf::st_union(sf::st_geometry(x)[g]))
  sf::st_sf(town = x$town[first], county = x$county[first],
            geometry = do.call(c, unname(geoms)), crs = sf::st_crs(x))
}

# Internal: county names, in standardized_county_name() form, for Census
# state + county FIPS codes.
.county_from_fips <- function(statefp, countyfp) {
  f <- tigris::fips_codes
  hit <- match(paste0(statefp, countyfp), paste0(f$state_code, f$county_code))
  standardized_county_name(f$county[hit])
}

# Internal: for each element, the rows of `towns` named `town`, narrowed to
# those in `county` when any are (otherwise every same-named town is a
# candidate). Returns a list of integer vectors (empty: not a Census town).
.town_candidates <- function(town, county, towns) {
  tn <- .normalize_town(town)
  has_cty <- "county" %in% names(towns) && !is.null(county)
  cty <- if (has_cty) standardized_county_name(as.character(county)) else NULL
  by_name <- split(seq_len(nrow(towns)), towns$town)
  lapply(seq_along(tn), function(k) {
    if (is.na(tn[k])) return(integer(0))
    cand <- by_name[[tn[k]]]
    if (is.null(cand)) return(integer(0))
    if (has_cty && length(cand) > 1 && !is.na(cty[k])) {
      own <- cand[towns$county[cand] %in% cty[k]]
      if (length(own) > 0) cand <- own
    }
    cand
  })
}

# Internal: does a matched reference school agree with the record's town?
# TRUE when the school (lat/lon) is inside or within max_dist_m of the
# record's town; without coordinates, when the school's own town (ref_town)
# is within max_dist_m of it. FALSE when it is further. NA when there is no
# evidence (no record town, a record town that isn't a Census town, no
# location for the school, or no boundaries loaded): callers keep those.
.town_agrees <- function(record_town, lat, lon, ref_town, towns, max_dist_m = 2000,
                         record_county = NULL, ref_county = NULL) {
  n <- length(record_town)
  out <- rep(NA, n)
  if (is.null(towns) || n == 0) return(out)
  lat <- suppressWarnings(as.numeric(lat)); lon <- suppressWarnings(as.numeric(lon))
  geom <- sf::st_geometry(towns)
  ci <- .town_candidates(record_town, record_county, towns)
  has_i <- lengths(ci) > 0

  # Distance to the nearest candidate boundary (one, in almost every case).
  by_point <- has_i & !is.na(lat) & !is.na(lon)
  if (any(by_point)) {
    pts <- sf::st_transform(sf::st_as_sf(data.frame(lon = lon[by_point], lat = lat[by_point]),
                                         coords = c("lon", "lat"), crs = 4326), sf::st_crs(towns))
    pg <- sf::st_geometry(pts)
    out[by_point] <- vapply(seq_along(pg), function(k) {
      min(as.numeric(sf::st_distance(pg[k], geom[ci[by_point][[k]]]))) <= max_dist_m
    }, logical(1))
  }

  cj <- .town_candidates(ref_town, ref_county, towns)
  by_town <- !by_point & has_i & lengths(cj) > 0
  if (any(by_town)) {
    out[by_town] <- vapply(which(by_town), function(k) {
      min(as.numeric(sf::st_distance(geom[ci[[k]]], geom[cj[[k]]]))) <= max_dist_m
    }, logical(1))
  }

  # The same town name on both sides is agreement, whatever the coordinates:
  # a school's coordinates can be wrong (MA: Plymouth's South Elementary
  # placed at a same-named school elsewhere), its listed town rarely is.
  # But a name can belong to several towns (Washington, PA has many), so
  # when both sides resolve to Census towns the counties must point at a
  # common one; with no candidates on either side the name alone decides.
  same <- .normalize_town(record_town) == .normalize_town(ref_town)
  overlap <- vapply(seq_len(n), function(k) {
    length(ci[[k]]) == 0 || length(cj[[k]]) == 0 || any(ci[[k]] %in% cj[[k]])
  }, logical(1))
  out[(same %in% TRUE) & overlap] <- TRUE
  out
}

# Internal: drop matches (orig_id_1 = record group, orig_id_2 = reference
# school_id) whose town disagrees; returns list(kept, rejected).
.filter_matches_by_town <- function(matches, records, master, towns, stage,
                                    max_dist_m = 2000) {
  empty_rej <- tibble::tibble(stage = character(), orig_id_1 = character(),
                              orig_id_2 = character(), record_name = character(),
                              record_town = character(), matched_name = character(),
                              matched_town = character())
  if (is.null(towns) || nrow(matches) == 0 || !"town_vacc" %in% names(records)) {
    return(list(kept = matches, rejected = empty_rej))
  }
  r <- match(matches$orig_id_1, as.character(records$orig_id))
  m <- match(as.character(matches$orig_id_2), as.character(master$school_id))
  col <- function(d, nm, idx) if (nm %in% names(d)) d[[nm]][idx] else rep(NA, length(idx))
  agree <- .town_agrees(col(records, "town_vacc", r), col(master, "lat", m),
                        col(master, "lon", m), col(master, "city", m), towns, max_dist_m,
                        record_county = col(records, "county_std", r),
                        ref_county = col(master, "county_std", m))
  bad <- agree %in% FALSE
  rejected <- tibble::tibble(
    stage        = stage,
    orig_id_1    = matches$orig_id_1[bad],
    orig_id_2    = as.character(matches$orig_id_2[bad]),
    record_name  = as.character(col(records, "school_name_std", r)[bad]),
    record_town  = as.character(col(records, "town_vacc", r)[bad]),
    matched_name = as.character(col(master, "school_name", m)[bad]),
    matched_town = as.character(col(master, "city", m)[bad])
  )
  list(kept = matches[!bad, , drop = FALSE], rejected = rejected)
}
