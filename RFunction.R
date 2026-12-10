library("move2")
library("units")

## Filter by Track Data
## Keeps or drops whole tracks, based on one track attribute (e.g. the track ID, sex,
## group or tag manufacturer). The locations themselves are never changed.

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
         "' do not occur in the track data (see the list of values above; ",
         "text values must match exactly, including upper/lower case).")
}

# Returns a list with
#   hit:   TRUE for every track that meets the condition (NA values never meet it)
#   label: short text describing the condition, for the logs
#   notes: warnings for the logs
find_matching_tracks <- function(x, kind, rel, valu) {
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

# Track attributes that can be used for filtering: no location columns and not all NA
usable_attributes <- function(track_data) {
  ok <- vapply(track_data, function(x) attribute_kind(x) != "unsupported" && !all(is.na(x)), logical(1))
  names(track_data)[ok]
}

# "name (value1, value2, value3, ...)" for each attribute, to show what the fields contain
describe_attributes <- function(track_data, attr_names, n_examples = 3, max_chars = 30) {
  vapply(attr_names, function(a) {
    x <- track_data[[a]]
    kind <- attribute_kind(x)
    vals <- unique(value_as_text(comparable(x[!is.na(x)], kind), kind))
    if (kind == "time") vals <- sub(" 00:00:00$", "", vals)
    shown <- utils::head(vals, n_examples)
    shown <- ifelse(nchar(shown) > max_chars, paste0(substr(shown, 1, max_chars - 3), "..."), shown)
    paste0(a, " (", paste(shown, collapse = ", "), if (length(vals) > n_examples) ", ..." else "", ")")
  }, character(1), USE.NAMES = FALSE)
}

# Find the track attribute meant by the user.
# 1. exact name -> use it
# 2. exactly one attribute that differs only in case or separators -> use it and warn
# 3. otherwise stop, suggesting the most similar usable attributes with example values;
#    if none is similar, list all usable attributes with example values
match_attribute <- function(name, track_data) {
  track_attributes <- names(track_data)
  if (name %in% track_attributes) return(name)

  same <- track_attributes[normalise_name(track_attributes) == normalise_name(name)]
  if (length(same) == 1) {
    logger.warn(paste0("There is no track attribute '", name, "', so the attribute '", same,
                       "' (same name, written differently) is used. Please correct the setting to '",
                       same, "'."))
    return(same)
  }

  usable <- usable_attributes(track_data)
  norm_attrs <- normalise_name(usable)
  norm_name <- normalise_name(name)
  dist <- as.vector(utils::adist(norm_name, norm_attrs))
  close <- usable[dist <= max(2, ceiling(nchar(norm_name) / 3))]
  close <- close[order(dist[match(close, usable)])]
  containing <- if (nchar(norm_name) >= 3) usable[grepl(norm_name, norm_attrs, fixed = TRUE)] else character(0)
  suggestions <- utils::head(unique(c(intersect(same, usable), close, containing)), 3)

  hint <- if (length(same) > 1) {
    paste0("Several track attributes have this name, written differently: '",
           paste(same, collapse = "', '"), "'. Please enter the exact name under 'Other'.")
  } else if (length(suggestions) > 0) {
    paste0("Did you mean: ", paste(describe_attributes(track_data, suggestions), collapse = "; "), "?")
  } else {
    # the names of all usable attributes are already in the log (start of rFunction)
    paste0("No similar attribute was found. See the list of track attributes available ",
           "for filtering in the log above, and enter one of them under 'Other'.")
  }
  stop(paste0("The field '", name, "' is not a track attribute of the input data ",
              "(it may not be populated in this data set). ", hint), call. = FALSE)
}

# Log a short overview of the attribute, so the settings can be checked against the data
summarise_attribute <- function(x, kind, attr_name, max_shown = 50) {
  n_na <- sum(is.na(x))
  na_txt <- paste0(n_na, " of ", length(x), " tracks have no value (NA)")
  if (n_na == length(x)) {
    logger.warn(paste0("Track attribute '", attr_name, "': all ", length(x),
                       " tracks have no value (NA), so no track can meet the condition."))
    return(invisible(NULL))
  }
  if (kind == "number") {
    v <- as.numeric(x)
    unit_txt <- if (inherits(x, "units")) paste0(" [", units::deparse_unit(x), "]") else ""
    logger.info(paste0("Track attribute '", attr_name, "'", unit_txt, ": min ", format(min(v, na.rm = TRUE)),
                       ", max ", format(max(v, na.rm = TRUE)), "; ", na_txt, "."))
  } else if (kind == "time") {
    xt <- comparable(x, kind)
    logger.info(paste0("Track attribute '", attr_name, "': earliest ",
                       value_as_text(min(xt, na.rm = TRUE), kind), ", latest ",
                       value_as_text(max(xt, na.rm = TRUE), kind), " (UTC); ", na_txt, "."))
  } else {
    counts <- sort(table(as.character(x)), decreasing = TRUE)
    shown <- utils::head(counts, max_shown)
    more <- length(counts) - length(shown)
    logger.info(paste0("Track attribute '", attr_name, "' has ", length(counts), " different values: ",
                       paste0(names(shown), " (", shown, " tracks)", collapse = ", "),
                       if (more > 0) paste0(" ... and ", more, " more values") else "",
                       "; ", na_txt, "."))
  }
}

# Artefact: one row per input track, with its value and whether it was kept
write_selection_csv <- function(track_ids, values, n_locations, kept) {
  selection <- data.frame(
    track_id = track_ids,
    value = values,
    n_locations = as.vector(n_locations),
    result = ifelse(kept, "kept", "dropped")
  )
  utils::write.csv(selection, appArtifactPath("track_selection.csv"), row.names = FALSE)
}

## ---------------------------------------------------------------------------
## Main function
## ---------------------------------------------------------------------------

rFunction <- function(data, variab = "track_id", other = NULL, rel = "%in%", valu = NULL,
                      action = "keep", ...) {

  if (is.null(data) || nrow(data) == 0) {
    logger.warn("The input data contain no locations, so there is nothing to filter. Returning NULL.")
    return(NULL)
  }

  ## check the settings
  if (is_empty_setting(variab)) {
    stop("Please select the track data field to filter by (setting 'Track Data Field').", call. = FALSE)
  }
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
  usable <- usable_attributes(track_data)
  logger.info(paste0("Track attributes available for filtering (", length(usable), "): ",
                     paste(usable, collapse = ", "), "."))

  variab <- trimws(as.character(variab))
  if (variab == "track_id") {
    attr_name <- id_col
    logger.info(paste0("Filtering by the track ID, which is the track attribute '", id_col, "' in this data set."))
  } else if (variab == "other") {
    if (is_empty_setting(other)) {
      stop("You selected 'Other' as Track Data Field, please enter the name of the field (setting 'Other').",
           call. = FALSE)
    }
    attr_name <- match_attribute(trimws(as.character(other)), track_data)
  } else {
    attr_name <- match_attribute(variab, track_data)
  }

  x <- track_data[[attr_name]]
  kind <- attribute_kind(x)
  if (kind == "unsupported") {
    stop(paste0("The track attribute '", attr_name, "' is of type '", class(x)[1],
                "', which this App cannot filter by. Supported are numbers, timestamps and text."),
         call. = FALSE)
  }
  if (inherits(x, "units")) {
    logger.info(paste0("Numbers in 'Filter Value' are read in the unit of the attribute: ",
                       units::deparse_unit(x), "."))
  }
  summarise_attribute(x, kind, attr_name)

  ## find the tracks that meet the condition
  found <- find_matching_tracks(x, kind, as.character(rel), valu)
  for (note in found$notes) logger.warn(note)
  hit <- found$hit
  kept <- if (action == "keep") hit else !hit
  if (action == "drop" && any(is.na(x))) {
    logger.info(paste0(sum(is.na(x)), " track(s) without a value for '", attr_name,
                       "' do not meet the condition and are kept."))
  } else if (action == "keep" && any(is.na(x))) {
    logger.info(paste0(sum(is.na(x)), " track(s) without a value for '", attr_name,
                       "' do not meet the condition and are dropped."))
  }

  ## filter
  track_ids <- track_data[[id_col]]
  locs_per_track <- table(factor(as.character(mt_track_id(data)), levels = as.character(track_ids)))
  write_selection_csv(as.character(track_ids), value_as_text(x, kind), locs_per_track, kept)

  logger.info(paste0("Condition: '", attr_name, "' ", found$label, ". ",
                     sum(hit), " of ", length(hit), " tracks meet it and are ",
                     if (action == "keep") "kept" else "dropped", "."))
  if (any(!kept)) {
    logger.info(paste0("Dropped tracks: ", paste(as.character(track_ids)[!kept], collapse = ", ")))
  }

  if (!any(kept)) {
    logger.warn(paste0("No track is left with these settings, so NULL is returned. Please check the ",
                       "settings (field, relation, value(s) and 'Keep or drop')."))
    return(NULL)
  }
  if (all(kept)) {
    logger.warn("All tracks are kept with these settings, the data are returned unchanged.")
    return(data)
  }

  result <- filter_track_data(data, .track_id = track_ids[kept])
  logger.info(paste0("Kept ", sum(kept), " of ", length(kept), " tracks (",
                     nrow(result), " of ", nrow(data), " locations)."))
  result
}
