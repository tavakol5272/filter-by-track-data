library("move2")
library("units")

## Filter by Track or Event Attribute
## Keeps or drops whole tracks, based on one track attribute (e.g. the track ID, sex or group),
## or single locations, based on one event attribute (e.g. GPS satellite count or ground speed).
## Tracks without locations left are removed. The values themselves are never changed.

## ---------------------------------------------------------------------------
## Helper functions
## ---------------------------------------------------------------------------

# TRUE if a setting was left empty (NULL, {}, NA or blank text)
is_empty_setting <- function(v) {
  is.null(v) || length(v) == 0 ||
    (length(v) == 1 && (is.na(v) || trimws(as.character(v)) == ""))
}

# Kind of attribute: "number" (also with units), "time", "text" or "unsupported"
attribute_kind <- function(x) {
  if (inherits(x, "sfc")) return("unsupported")
  if (inherits(x, "POSIXt") || inherits(x, "Date")) return("time")
  if (inherits(x, "units") || inherits(x, "integer64") || is.numeric(x)) return("number")
  if (is.character(x) || is.factor(x) || is.logical(x)) return("text")
  "unsupported"
}

# Split a comma-separated setting into trimmed, non-empty values
split_values <- function(v) {
  vals <- trimws(strsplit(as.character(v), ",", fixed = TRUE)[[1]])
  vals[vals != ""]
}

parse_numbers <- function(v) {
  num <- suppressWarnings(as.numeric(v))
  if (any(is.na(num))) {
    stop(paste0("Setting 'Filter Value': '", paste(v[is.na(num)], collapse = "', '"),
                "' is not a number, but the selected track attribute is numeric."), call. = FALSE)
  }
  num
}

parse_times <- function(v) {
  secs <- vapply(v, function(s) {
    t <- as.POSIXct(s, tz = "UTC", optional = TRUE,
                    tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d"))
    as.numeric(t)
  }, numeric(1), USE.NAMES = FALSE)
  if (any(is.na(secs))) {
    stop(paste0("Setting 'Filter Value': '", paste(v[is.na(secs)], collapse = "', '"),
                "' is not a valid timestamp. Please use the format 'YYYY-mm-dd HH:MM:SS' (UTC)."),
         call. = FALSE)
  }
  .POSIXct(secs, tz = "UTC")
}

# Convert setting text to values of the same kind as the attribute
parse_values <- function(v, kind) {
  switch(kind,
         number = parse_numbers(v),
         time = parse_times(v),
         text = v)
}

# Attribute values in a form that can be compared with the parsed settings
comparable <- function(x, kind) {
  switch(kind,
         number = as.numeric(x),   # values in the attribute's own units
         time = as.POSIXct(x, tz = "UTC"),
         text = as.character(x))
}

value_as_text <- function(v, kind) {
  if (length(v) == 0) return(character(0))
  if (kind == "time") return(format(v, "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  if (inherits(v, "units")) {
    out <- paste(format(as.numeric(v)), units::deparse_unit(v))
    out[is.na(v)] <- NA
    return(out)
  }
  as.character(v)
}

# Warning text for entered values that do not occur in the data (or NULL)
values_not_in_data <- function(entered, vals, xc, kind) {
  present <- if (kind == "text") vals %in% xc else as.numeric(vals) %in% as.numeric(xc)
  if (all(present)) return(NULL)
  paste0("The value(s) '", paste(entered[!present], collapse = "', '"),
         "' do not occur in the data (see the list of values above; ",
         "text values must match exactly, including upper/lower case).")
}

# Returns a list with
#   hit:   TRUE for every track or location that meets the condition (NA values never meet it)
#   label: short text describing the condition, for the logs
#   notes: warnings for the logs
find_matches <- function(x, kind, rel, valu) {
  xc <- comparable(x, kind)
  notes <- NULL

  if (rel == "%in%") {
    entered <- split_values(valu)
    if (length(entered) == 0) {
      stop("Please enter one or more comma-separated values (setting 'Filter Value').", call. = FALSE)
    }
    vals <- parse_values(entered, kind)
    hit <- if (kind == "text") xc %in% vals else as.numeric(xc) %in% as.numeric(vals)
    notes <- c(notes, values_not_in_data(entered, vals, xc, kind))
    label <- paste0("is one of: ", paste(entered, collapse = ", "))

  } else if (rel %in% c("==", ">", ">=", "<", "<=")) {
    if (kind == "text" && rel != "==") {
      stop(paste0("The relation '", rel, "' can only be used for numeric or timestamp ",
                  "track attributes. For text attributes use '=', 'is one of' or 'contains'."),
           call. = FALSE)
    }
    entered <- trimws(as.character(valu))
    if (grepl(",", entered, fixed = TRUE) && kind != "text") {
      stop(paste0("Please enter a single value for the relation '", rel, "', or use ",
                  "'is one of' for a comma-separated list of values."), call. = FALSE)
    }
    val <- parse_values(entered, kind)
    hit <- switch(rel,
                  "==" = xc == val,
                  ">"  = xc >  val, ">=" = xc >= val,
                  "<"  = xc <  val, "<=" = xc <= val)
    if (rel == "==") notes <- c(notes, values_not_in_data(entered, val, xc, kind))
    label <- paste(if (rel == "==") "=" else rel, entered)

  } else if (rel == "contains") {
    if (kind != "text") {
      stop("The relation 'contains' can only be used for text track attributes.", call. = FALSE)
    }
    entered <- split_values(valu)
    if (length(entered) == 0) {
      stop("Please enter the text to search for (setting 'Filter Value').", call. = FALSE)
    }
    hit <- Reduce(`|`, lapply(entered, function(txt) grepl(tolower(txt), tolower(xc), fixed = TRUE)))
    label <- paste0("contains '", paste(entered, collapse = "' or '"), "' (not case-sensitive)")

  } else {
    stop(paste0("Unknown relation '", rel, "'."), call. = FALSE)
  }

  hit[is.na(hit) | is.na(x)] <- FALSE
  list(hit = as.vector(hit), label = label, notes = notes)
}

# Name written the same way apart from case and separators (space, dot, hyphen, underscore)
normalise_name <- function(txt) gsub("[ ._-]+", "_", tolower(trimws(txt)))

# Attributes that can be used for filtering: no location columns and not all NA.
# attrs: named list of columns (track data, or event data without the geometry)
usable_attributes <- function(attrs) {
  ok <- vapply(attrs, function(x) attribute_kind(x) != "unsupported" && !all(is.na(x)), logical(1))
  names(attrs)[ok]
}

# "name (value1, value2, value3, ...)" for each attribute, to show what the fields contain
describe_attributes <- function(attrs, attr_names, n_examples = 3, max_chars = 30) {
  vapply(attr_names, function(a) {
    x <- attrs[[a]]
    kind <- attribute_kind(x)
    vals <- unique(value_as_text(comparable(utils::head(x[!is.na(x)], 10000), kind), kind))
    if (kind == "time") vals <- sub(" 00:00:00$", "", vals)
    shown <- utils::head(vals, n_examples)
    shown <- ifelse(nchar(shown) > max_chars, paste0(substr(shown, 1, max_chars - 3), "..."), shown)
    paste0(a, " (", paste(shown, collapse = ", "), if (length(vals) > n_examples) ", ..." else "", ")")
  }, character(1), USE.NAMES = FALSE)
}

# Find the attribute meant by the user, in the track data and in the event data.
# preferred: where to look first ("track" or "event").
# 1. exact name -> use it (preferred level first)
# 2. exactly one attribute that differs only in case or separators -> use it and warn
# 3. otherwise stop, suggesting the most similar usable attributes with example values
# Returns a list with name and level ("track" or "event").
find_attribute <- function(name, track_data, event_attrs, preferred = "track") {
  sets <- list(track = track_data, event = event_attrs)
  levels <- if (preferred == "track") c("track", "event") else c("event", "track")

  for (lv in levels) {
    if (name %in% names(sets[[lv]])) return(list(name = name, level = lv))
  }
  for (lv in levels) {
    nm <- names(sets[[lv]])
    same <- nm[normalise_name(nm) == normalise_name(name)]
    if (length(same) == 1) {
      logger.warn(paste0("There is no attribute '", name, "', so the attribute '", same,
                         "' (same name, written differently) is used. Please correct the setting to '",
                         same, "'."))
      return(list(name = same, level = lv))
    }
    if (length(same) > 1) {
      stop(paste0("Several attributes have the name '", name, "', written differently: '",
                  paste(same, collapse = "', '"), "'. Please select 'Other' and enter the exact name."),
           call. = FALSE)
    }
  }

  usable_track <- usable_attributes(track_data)
  usable <- unique(c(usable_track, usable_attributes(event_attrs)))
  norm_attrs <- normalise_name(usable)
  norm_name <- normalise_name(name)
  dist <- as.vector(utils::adist(norm_name, norm_attrs))
  close <- usable[dist <= max(2, ceiling(nchar(norm_name) / 3))]
  close <- close[order(dist[match(close, usable)])]
  containing <- if (nchar(norm_name) >= 3) usable[grepl(norm_name, norm_attrs, fixed = TRUE)] else character(0)
  suggestions <- utils::head(unique(c(close, containing)), 3)

  hint <- if (length(suggestions) > 0) {
    described <- vapply(suggestions, function(s) {
      describe_attributes(if (s %in% usable_track) track_data else event_attrs, s)
    }, character(1))
    paste0("Did you mean: ", paste(described, collapse = "; "), "?")
  } else {
    # the names of all usable attributes are already in the log (start of rFunction)
    "No similar attribute was found. See the lists of attributes available for filtering in the log above."
  }
  stop(paste0("The attribute '", name, "' is not in the input data ",
              "(it may not be populated in this data set). ", hint), call. = FALSE)
}

# Log a short overview of the attribute, so the settings can be checked against the data
# unit_word: "tracks" or "locations"
summarise_attribute <- function(x, kind, attr_name, level, unit_word, max_shown = 50) {
  n_na <- sum(is.na(x))
  na_txt <- paste0(n_na, " of ", length(x), " ", unit_word, " have no value (NA)")
  label <- paste0(if (level == "track") "Track" else "Event", " attribute '", attr_name, "'")
  if (n_na == length(x)) {
    logger.warn(paste0(label, ": all ", length(x), " ", unit_word,
                       " have no value (NA), so none can meet the condition."))
    return(invisible(NULL))
  }
  if (kind == "number") {
    v <- as.numeric(x)
    unit_txt <- if (inherits(x, "units")) paste0(" [", units::deparse_unit(x), "]") else ""
    logger.info(paste0(label, unit_txt, ": min ", format(min(v, na.rm = TRUE)),
                       ", median ", format(stats::median(v, na.rm = TRUE)),
                       ", max ", format(max(v, na.rm = TRUE)), "; ", na_txt, "."))
  } else if (kind == "time") {
    xt <- comparable(x, kind)
    logger.info(paste0(label, ": earliest ", value_as_text(min(xt, na.rm = TRUE), kind),
                       ", latest ", value_as_text(max(xt, na.rm = TRUE), kind), " (UTC); ", na_txt, "."))
  } else {
    counts <- sort(table(as.character(x)), decreasing = TRUE)
    shown <- utils::head(counts, max_shown)
    more <- length(counts) - length(shown)
    logger.info(paste0(label, " has ", length(counts), " different values: ",
                       paste0(names(shown), " (", shown, " ", unit_word, ")", collapse = ", "),
                       if (more > 0) paste0(" ... and ", more, " more values") else "",
                       "; ", na_txt, "."))
  }
}

# Artefact: one row per input track, with the filter settings and its number of locations
# before and after filtering
write_selection_csv <- function(track_ids, before, after, settings, values = NULL) {
  selection <- data.frame(track_id = track_ids, attribute = settings$attribute,
                          attribute_type = settings$attribute_type,
                          condition = settings$condition, action = settings$action)
  if (!is.null(values)) selection$value <- values
  selection$locations_before <- as.vector(before)
  selection$locations_after <- as.vector(after)
  selection$result <- ifelse(after == 0, "dropped", ifelse(after == before, "kept", "partly kept"))
  utils::write.csv(selection, appArtifactPath("track_selection.csv"), row.names = FALSE)
}

## ---------------------------------------------------------------------------
## Main function
## ---------------------------------------------------------------------------

# Dropdown values of the setting 'Attribute'
TRACK_FIELDS <- c("track_id", "individual_local_identifier", "nick_name", "sex", "group_id",
                  "study_site", "manufacturer_name", "manipulation_type")
EVENT_FIELDS <- c("timestamp", "argos_lc", "gps_satellite_count", "gps_dop", "ground_speed",
                  "heading", "height_above_ellipsoid")

rFunction <- function(data, variab = "track_id", other = NULL, rel = "%in%", valu = NULL,
                      action = "keep", ...) {

  if (is.null(data) || nrow(data) == 0) {
    logger.warn("The input data contain no locations, so there is nothing to filter. Returning NULL.")
    return(NULL)
  }

  ## check the settings
  if (is_empty_setting(variab)) {
    stop("Please select the attribute to filter by (setting 'Attribute').", call. = FALSE)
  }
  variab <- trimws(as.character(variab))
  if (is_empty_setting(rel)) {
    stop("Please select a relation (setting 'Filter Relation').", call. = FALSE)
  }
  if (is_empty_setting(valu)) {
    stop("Please enter the value(s) to filter by (setting 'Filter Value').", call. = FALSE)
  }
  action <- if (is_empty_setting(action)) "keep" else as.character(action)
  if (!(action %in% c("keep", "drop"))) {
    stop(paste0("Unknown option '", action, "' for 'Keep or drop'. Use 'keep' or 'drop'."), call. = FALSE)
  }

  track_data <- mt_track_data(data)
  id_col <- mt_track_id_column(data)
  time_col <- mt_time_column(data)
  event_names <- setdiff(names(data), attr(data, "sf_column"))
  event_attrs <- lapply(stats::setNames(event_names, event_names), function(a) data[[a]])
  usable_track <- usable_attributes(track_data)
  usable_event <- usable_attributes(event_attrs)
  logger.info(paste0("Track attributes available for filtering (", length(usable_track), "): ",
                     paste(usable_track, collapse = ", "), "."))
  logger.info(paste0("Event attributes available for filtering (", length(usable_event), "): ",
                     paste(usable_event, collapse = ", "), "."))

  ## find the attribute and its level (track or event)
  if (variab == "other" && is_empty_setting(other)) {
    stop("You selected 'Other' as Attribute, please enter the name of the attribute (setting 'Other').",
         call. = FALSE)
  }

  if (variab == "track_id") {
    level <- "track"
    attr_name <- id_col
    logger.info(paste0("The track ID is the attribute '", id_col, "' in this data set."))
  } else if (variab == "timestamp") {
    level <- "event"
    attr_name <- time_col
    logger.info(paste0("The timestamp is the attribute '", time_col, "' in this data set."))
  } else if (variab %in% c(TRACK_FIELDS, EVENT_FIELDS, "other")) {
    preferred <- if (variab %in% EVENT_FIELDS) "event" else "track"
    found_attr <- find_attribute(if (variab == "other") trimws(as.character(other)) else variab,
                                 track_data, event_attrs, preferred)
    attr_name <- found_attr$name
    level <- found_attr$level
  } else {
    stop(paste0("Unknown option '", variab, "' for the setting 'Attribute'."), call. = FALSE)
  }
  if (level == "track") {
    logger.info(paste0("'", attr_name, "' describes whole tracks, so whole tracks are kept or dropped."))
  } else {
    logger.info(paste0("'", attr_name, "' describes single locations, so single locations are kept ",
                       "or dropped; tracks without locations left are removed."))
  }

  x <- if (level == "track") track_data[[attr_name]] else data[[attr_name]]
  kind <- attribute_kind(x)
  if (kind == "unsupported") {
    stop(paste0("The ", level, " attribute '", attr_name, "' is of type '", class(x)[1],
                "', which this App cannot filter by. Supported are numbers, timestamps and text."),
         call. = FALSE)
  }
  if (inherits(x, "units")) {
    logger.info(paste0("Numbers in 'Filter Value' are read in the unit of the attribute: ",
                       units::deparse_unit(x), "."))
  }
  unit_word <- if (level == "track") "tracks" else "locations"
  summarise_attribute(x, kind, attr_name, level, unit_word)

  ## find the tracks or locations that meet the condition
  found <- find_matches(x, kind, as.character(rel), valu)
  for (note in found$notes) logger.warn(note)
  hit <- found$hit
  kept <- if (action == "keep") hit else !hit
  n_na <- sum(is.na(x))
  if (n_na > 0) {
    logger.info(paste0(n_na, " ", unit_word, " without a value for '", attr_name,
                       "' do not meet the condition and are ",
                       if (action == "keep") "removed." else "kept."))
  }
  logger.info(paste0("Condition: '", attr_name, "' ", found$label, ". ",
                     sum(hit), " of ", length(hit), " ", unit_word, " meet it and are ",
                     if (action == "keep") "kept" else "dropped", "."))

  ## filter
  track_ids <- as.character(track_data[[id_col]])
  all_ids <- factor(as.character(mt_track_id(data)), levels = track_ids)
  before <- table(all_ids)
  settings <- list(attribute = attr_name, attribute_type = level,
                   condition = paste(attr_name, found$label), action = action)
  if (level == "track") {
    after <- ifelse(kept, before, 0)
    write_selection_csv(track_ids, before, after, settings, values = value_as_text(x, kind))
  } else {
    after <- table(all_ids[kept])
    write_selection_csv(track_ids, before, after, settings)
  }
  removed_tracks <- track_ids[as.vector(after) == 0]
  if (length(removed_tracks) > 0 && length(removed_tracks) < length(track_ids)) {
    logger.info(paste0("Removed tracks", if (level == "event") " (no locations left)" else "",
                       ": ", paste(removed_tracks, collapse = ", ")))
  }

  if (!any(kept)) {
    logger.warn(paste0("Nothing is left with these settings, so NULL is returned. Please check the ",
                       "settings (attribute, relation, value(s) and 'Keep or drop')."))
    return(NULL)
  }
  if (all(kept)) {
    logger.warn(paste0("All ", unit_word, " are kept with these settings, the data are returned unchanged."))
    return(data)
  }

  result <- if (level == "track") {
    filter_track_data(data, .track_id = track_data[[id_col]][kept])
  } else {
    data[kept, ]   # move2 also removes the track data of tracks without locations
  }
  logger.info(paste0("Kept ", sum(as.vector(after) > 0), " of ", length(track_ids), " tracks and ",
                     nrow(result), " of ", nrow(data), " locations."))
  result
}
