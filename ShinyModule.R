library("shiny")
library("move2")
library("units")

## Filter by Attribute
## Keeps or drops whole tracks, based on one track attribute (e.g. the track ID, sex or group),
## or single locations, based on one event attribute (e.g. GPS satellite count or ground speed).
## Tracks without locations left are removed. The values themselves are never changed.
## Numbers stored as integer64 are converted with as.numeric(), which needs the package bit64.

## ---------------------------------------------------------------------------
## Helper functions
## ---------------------------------------------------------------------------

# Stop with a message about the settings. These errors are shown in the App (red message)
# instead of stopping it; all other errors are not caught.
settings_stop <- function(msg) {
  stop(structure(class = c("settingsError", "error", "condition"),
                 list(message = msg, call = NULL)))
}

# Kind of attribute: "number" (also with units), "time", "text" or "unsupported"
attribute_kind <- function(x) {
  if (inherits(x, "sfc")) return("unsupported")
  if (inherits(x, "POSIXt") || inherits(x, "Date")) return("time")
  if (inherits(x, "units") || inherits(x, "integer64") || is.numeric(x)) return("number")
  if (is.character(x) || is.factor(x) || is.logical(x)) return("text")
  "unsupported"
}

# Trimmed, non-empty values from the 'Value(s)' input
clean_values <- function(v) {
  if (is.null(v)) return(character(0))
  vals <- trimws(as.character(v))
  vals[!is.na(vals) & vals != ""]
}

parse_numbers <- function(v) {
  num <- suppressWarnings(as.numeric(v))
  if (any(is.na(num))) {
    settings_stop(paste0("Value(s): '", paste(v[is.na(num)], collapse = "', '"),
                         "' is not a number, but the selected attribute is numeric."))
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
    settings_stop(paste0("Value(s): '", paste(v[is.na(secs)], collapse = "', '"),
                         "' is not a valid timestamp. Please use the format 'YYYY-mm-dd HH:MM:SS' (UTC)."))
  }
  .POSIXct(secs, tz = "UTC")
}

# Convert entered text to values of the same kind as the attribute
parse_values <- function(v, kind) {
  switch(kind,
         number = parse_numbers(v),
         time = parse_times(v),
         text = v)
}

# Attribute values in a form that can be compared with the parsed values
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
         "' do not occur in the data (text values must match exactly, including upper/lower case).")
}

# Returns a list with
#   hit:   TRUE for every track or location that meets the condition (NA values never meet it)
#   label: short text describing the condition, for the logs
#   notes: warnings for the logs
find_matches <- function(x, kind, rel, valu) {
  xc <- comparable(x, kind)
  notes <- NULL
  entered <- clean_values(valu)

  if (rel == "%in%") {
    if (length(entered) == 0) {
      settings_stop("Please select or type one or more values (setting 'Value(s)').")
    }
    vals <- parse_values(entered, kind)
    hit <- if (kind == "text") xc %in% vals else as.numeric(xc) %in% as.numeric(vals)
    notes <- c(notes, values_not_in_data(entered, vals, xc, kind))
    label <- paste0("is one of: ", paste(entered, collapse = ", "))

  } else if (rel %in% c("==", ">", ">=", "<", "<=")) {
    if (kind == "text" && rel != "==") {
      settings_stop(paste0("The relation '", rel, "' can only be used for numeric or timestamp ",
                           "attributes. For text attributes use '=', 'is one of' or 'contains'."))
    }
    if (length(entered) == 0) {
      settings_stop("Please select or type a value (setting 'Value(s)').")
    }
    if (length(entered) > 1) {
      settings_stop(paste0("Please select a single value for the relation '", rel, "', or use ",
                           "'is one of' for several values."))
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
      settings_stop("The relation 'contains' can only be used for text attributes.")
    }
    if (length(entered) == 0) {
      settings_stop("Please type the text to search for (setting 'Value(s)').")
    }
    hit <- Reduce(`|`, lapply(entered, function(txt) grepl(tolower(txt), tolower(xc), fixed = TRUE)))
    label <- paste0("contains '", paste(entered, collapse = "' or '"), "' (not case-sensitive)")

  } else {
    settings_stop(paste0("Unknown relation '", rel, "'."))
  }

  hit[is.na(hit) | is.na(x)] <- FALSE
  list(hit = as.vector(hit), label = label, notes = notes)
}

# Attributes that can be used for filtering: no location columns and not all NA.
# attrs: named list of columns (track data, or event data without the geometry)
usable_attributes <- function(attrs) {
  ok <- vapply(attrs, function(x) attribute_kind(x) != "unsupported" && !all(is.na(x)), logical(1))
  names(attrs)[ok]
}

# Values offered in the 'Value(s)' input: all different values of the attribute, as long as
# there are not too many (other values can always be typed)
value_choices <- function(x, kind, max_text = 1000, max_other = 200) {
  xc <- comparable(x[!is.na(x)], kind)
  vals <- sort(unique(xc))
  if (length(vals) > (if (kind == "text") max_text else max_other)) return(character(0))
  out <- switch(kind,
                number = as.character(vals),
                time = sub(" 00:00:00$", "", value_as_text(vals, kind)),
                text = as.character(vals))
  unique(out)
}

# Short overview of the attribute, so the settings can be checked against the data.
# unit_word: "tracks" or "locations". Returns list(text, all_na)
attribute_overview <- function(x, kind, attr_name, level, unit_word, max_shown = 50) {
  n_na <- sum(is.na(x))
  na_txt <- paste0(n_na, " of ", length(x), " ", unit_word, " have no value (NA)")
  label <- paste0(if (level == "track") "Track" else "Event", " attribute '", attr_name, "'")
  if (n_na == length(x)) {
    return(list(text = paste0(label, ": all ", length(x), " ", unit_word,
                              " have no value (NA), so none can meet the condition."),
                all_na = TRUE))
  }
  text <- if (kind == "number") {
    v <- as.numeric(x)
    unit_txt <- if (inherits(x, "units")) paste0(" [", units::deparse_unit(x), "]") else ""
    paste0(label, unit_txt, ": min ", format(min(v, na.rm = TRUE)),
           ", median ", format(stats::median(v, na.rm = TRUE)),
           ", max ", format(max(v, na.rm = TRUE)), "; ", na_txt, ".")
  } else if (kind == "time") {
    xt <- comparable(x, kind)
    paste0(label, ": earliest ", value_as_text(min(xt, na.rm = TRUE), kind),
           ", latest ", value_as_text(max(xt, na.rm = TRUE), kind), " (UTC); ", na_txt, ".")
  } else {
    counts <- sort(table(as.character(x)), decreasing = TRUE)
    shown <- utils::head(counts, max_shown)
    more <- length(counts) - length(shown)
    paste0(label, " has ", length(counts), " different values: ",
           paste0(names(shown), " (", shown, " ", unit_word, ")", collapse = ", "),
           if (more > 0) paste0(" ... and ", more, " more values") else "",
           "; ", na_txt, ".")
  }
  list(text = text, all_na = FALSE)
}

# Overview of the selected attribute as a table (Item / Value), shown with 'Show attribute values'
# a: result of attribute_info()
attribute_info_table <- function(a, max_shown = 50) {
  x <- a$x; kind <- a$kind; unit_word <- a$unit_word
  n_na <- sum(is.na(x))
  rows <- list(
    "Attribute" = a$name,
    "Level" = if (a$level == "track") "Track attribute: whole tracks are kept or dropped"
              else "Event attribute: single locations are kept or dropped",
    "Type" = switch(kind, number = "Number", time = "Timestamp (UTC)", text = "Text")
  )
  if (inherits(x, "units")) {
    rows[["Unit"]] <- paste0(units::deparse_unit(x), " (numbers in 'Value(s)' are read in this unit)")
  }
  if (n_na < length(x)) {
    if (kind == "number") {
      v <- as.numeric(x)
      counts <- table(v[!is.na(v)])
      if (length(counts) < 10) {
        # few different numbers (less than 10, e.g. IDs): list them, from small to large, with
        # their counts (minimum, median and maximum would add nothing)
        counts <- counts[order(as.numeric(names(counts)))]
        rows[["Different values"]] <- as.character(length(counts))
        rows[[paste0("Values (number of ", unit_word, ")")]] <-
          paste0(names(counts), " (", counts, ")", collapse = ", ")
      } else {
        rows[["Minimum"]] <- format(min(v, na.rm = TRUE))
        rows[["Median"]] <- format(stats::median(v, na.rm = TRUE))
        rows[["Maximum"]] <- format(max(v, na.rm = TRUE))
      }
    } else if (kind == "time") {
      xt <- comparable(x, kind)
      rows[["Earliest"]] <- value_as_text(min(xt, na.rm = TRUE), kind)
      rows[["Latest"]] <- value_as_text(max(xt, na.rm = TRUE), kind)
    } else {
      counts <- sort(table(as.character(x)), decreasing = TRUE)
      shown <- utils::head(counts, max_shown)
      more <- length(counts) - length(shown)
      rows[["Different values"]] <- as.character(length(counts))
      rows[[paste0("Values (number of ", unit_word, ")")]] <-
        paste0(paste0(names(shown), " (", shown, ")", collapse = ", "),
               if (more > 0) paste0(" ... and ", more, " more values") else "")
    }
  }
  rows[["Without a value (NA)"]] <- paste0(n_na, " of ", length(x), " ", unit_word,
                                           if (n_na == length(x)) " (none can meet a condition)" else "")
  data.frame(Item = names(rows), Value = unlist(rows, use.names = FALSE))
}

# One row per input track, with the filter settings and its number of locations
# before and after filtering (artefact track_selection.csv)
selection_table <- function(track_ids, before, after, settings, values = NULL) {
  selection <- data.frame(track_id = track_ids, attribute = settings$attribute,
                          attribute_type = settings$attribute_type,
                          condition = settings$condition, action = settings$action)
  if (!is.null(values)) selection$value <- values
  selection$locations_before <- as.vector(before)
  selection$locations_after <- as.vector(after)
  selection$result <- ifelse(after == 0, "dropped", ifelse(after == before, "kept", "partly kept"))
  selection
}

# Information about the input data that does not change while the App is open
data_context <- function(data) {
  track_data <- mt_track_data(data)
  event_names <- setdiff(names(data), attr(data, "sf_column"))
  event_attrs <- lapply(stats::setNames(event_names, event_names), function(a) data[[a]])
  usable_track <- usable_attributes(track_data)
  usable_event <- usable_attributes(event_attrs)
  list(track_data = track_data, event_attrs = event_attrs,
       id_col = mt_track_id_column(data),
       usable_track = usable_track, usable_event = usable_event,
       # an attribute in both the track and the event data is used as track attribute
       event_only = setdiff(usable_event, usable_track))
}

# Level ("track" or "event") and values of the selected attribute
attribute_info <- function(ctx, data, variab) {
  if (is.null(variab) || trimws(variab) == "") {
    settings_stop("Please select the attribute to filter by (setting 'Attribute').")
  }
  if (variab %in% ctx$usable_track) {
    level <- "track"
    x <- ctx$track_data[[variab]]
  } else if (variab %in% ctx$usable_event) {
    level <- "event"
    x <- data[[variab]]
  } else {
    settings_stop(paste0("The attribute '", variab, "' is not in the input data or has no values. ",
                         "Please select another attribute."))
  }
  list(name = variab, level = level, x = x, kind = attribute_kind(x),
       unit_word = if (level == "track") "tracks" else "locations")
}

# Apply the filter. Returns a list with
#   result:    the filtered data (NULL if nothing is left, the input data if everything is kept)
#   selection: the table of the artefact track_selection.csv
#   summary:   short table shown in the App
#   notes:     warnings shown in the App
run_filter <- function(data, ctx, variab, rel, valu, action) {
  if (is.null(rel) || rel == "") settings_stop("Please select a relation (setting 'Relation').")
  action <- if (is.null(action) || action == "") "keep" else as.character(action)
  if (!(action %in% c("keep", "drop"))) {
    settings_stop(paste0("Unknown option '", action, "' for 'Keep or drop'. Use 'keep' or 'drop'."))
  }
  if (length(clean_values(valu)) == 0) {
    settings_stop("Please select or type the value(s) to filter by (setting 'Value(s)').")
  }

  a <- attribute_info(ctx, data, variab)
  x <- a$x; kind <- a$kind; attr_name <- a$name; level <- a$level; unit_word <- a$unit_word
  if (level == "track") {
    logger.info(paste0("'", attr_name, "' describes whole tracks, so whole tracks are kept or dropped."))
  } else {
    logger.info(paste0("'", attr_name, "' describes single locations, so single locations are kept ",
                       "or dropped; tracks without locations left are removed."))
  }
  if (inherits(x, "units")) {
    logger.info(paste0("Numbers in 'Value(s)' are read in the unit of the attribute: ",
                       units::deparse_unit(x), "."))
  }
  overview <- attribute_overview(x, kind, attr_name, level, unit_word)
  if (overview$all_na) logger.warn(overview$text) else logger.info(overview$text)

  ## find the tracks or locations that meet the condition
  found <- find_matches(x, kind, as.character(rel), valu)
  notes <- found$notes
  for (note in notes) logger.warn(note)
  hit <- found$hit
  kept <- if (action == "keep") hit else !hit
  n_na <- sum(is.na(x))
  na_fate <- if (action == "keep") "removed" else "kept"
  if (n_na > 0) {
    logger.info(paste0(n_na, " ", unit_word, " without a value for '", attr_name,
                       "' do not meet the condition and are ", na_fate, "."))
  }
  logger.info(paste0("Condition: '", attr_name, "' ", found$label, ". ",
                     sum(hit), " of ", length(hit), " ", unit_word, " meet it and are ",
                     if (action == "keep") "kept" else "dropped", "."))

  ## filter
  track_data <- ctx$track_data
  id_col <- ctx$id_col
  track_ids <- as.character(track_data[[id_col]])
  all_ids <- factor(as.character(mt_track_id(data)), levels = track_ids)
  before <- table(all_ids)
  settings <- list(attribute = attr_name, attribute_type = level,
                   condition = paste(attr_name, found$label), action = action)
  if (level == "track") {
    after <- ifelse(kept, before, 0)
    selection <- selection_table(track_ids, before, after, settings, values = value_as_text(x, kind))
  } else {
    after <- table(all_ids[kept])
    selection <- selection_table(track_ids, before, after, settings)
  }
  removed_tracks <- track_ids[as.vector(after) == 0]
  if (length(removed_tracks) > 0 && length(removed_tracks) < length(track_ids)) {
    logger.info(paste0("Removed tracks", if (level == "event") " (no locations left)" else "",
                       ": ", paste(removed_tracks, collapse = ", ")))
  }

  if (!any(kept)) {
    msg <- paste0("Nothing is left with these settings, so NULL is returned. Please check the ",
                  "settings (attribute, relation, value(s) and 'Keep or drop').")
    logger.warn(msg)
    notes <- c(notes, msg)
    result <- NULL
    output_txt <- "Nothing left: no data (NULL) are passed on"
  } else if (all(kept)) {
    msg <- paste0("All ", unit_word, " are kept with these settings, the data are returned unchanged.")
    logger.warn(msg)
    notes <- c(notes, msg)
    result <- data
    output_txt <- "Everything kept: the input data are passed on unchanged"
  } else {
    result <- if (level == "track") {
      filter_track_data(data, .track_id = track_data[[id_col]][kept])
    } else {
      data[kept, ]   # move2 also removes the track data of tracks without locations
    }
    logger.info(paste0("Kept ", sum(as.vector(after) > 0), " of ", length(track_ids), " tracks and ",
                       nrow(result), " of ", nrow(data), " locations."))
    output_txt <- "The filtered data are passed on"
  }

  n_after <- as.vector(after); n_before <- as.vector(before)
  # tracks with locations left; for event attributes, partly kept tracks are marked
  kept_tracks <- track_ids[n_after > 0]
  if (level == "event") {
    partly <- n_after > 0 & n_after < n_before
    kept_tracks <- paste0(kept_tracks, ifelse(partly[n_after > 0], " (partly)", ""))
  }
  summary <- data.frame(
    Item = c("Level", "Condition", "Keep or drop", "Meet the condition",
             "Without a value (NA)", "Tracks", "Locations", "Kept tracks", "Removed tracks", "Output"),
    Value = c(
      # the attribute name is in the title of the summary
      if (level == "track") "Track attribute: whole tracks are kept or dropped"
      else "Event attribute: single locations are kept or dropped",
      paste(attr_name, found$label),
      paste0(if (action == "keep") "Keep" else "Drop", " the ", unit_word, " that meet the condition"),
      paste0(sum(hit), " of ", length(hit), " ", unit_word),
      paste0(n_na, " ", unit_word, if (n_na > 0) paste0(" (", na_fate, ")") else ""),
      paste0(sum(n_after > 0), " of ", length(track_ids), " kept",
             if (level == "event") paste0(" (", sum(n_after > 0 & n_after < n_before), " partly kept)") else "",
             ", ", sum(n_after == 0), " removed"),
      paste0(sum(n_after), " of ", nrow(data), " kept, ", nrow(data) - sum(n_after), " removed"),
      if (length(kept_tracks) == 0) "none" else paste(kept_tracks, collapse = ", "),
      if (length(removed_tracks) == 0) "none" else paste(removed_tracks, collapse = ", "),
      output_txt
    )
  )
  list(result = result, selection = selection, summary = summary, notes = notes)
}

## ---------------------------------------------------------------------------
## User interface
## ---------------------------------------------------------------------------

REL_CHOICES <- c("is one of" = "%in%",
                 "= (equals)" = "==",
                 "> (is greater than)" = ">",
                 ">= (is greater than or equal to)" = ">=",
                 "< (is less than)" = "<",
                 "<= (is less than or equal to)" = "<=",
                 "contains (not case-sensitive)" = "contains")

# Relations that fit the kind of attribute
rel_choices <- function(kind) if (kind == "text") REL_CHOICES[c(1, 2, 7)] else REL_CHOICES[1:6]

# The relation if it fits the kind of attribute, otherwise 'is one of'
fit_rel <- function(rel, kind) {
  if (!is.null(rel) && length(rel) == 1 && rel %in% rel_choices(kind)) rel else "%in%"
}

shinyModuleUserInterface <- function(id, label) {
  # all IDs of UI functions need to be wrapped in ns()
  ns <- NS(id)
  tagList(
    titlePanel("Filter by Attribute"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        h4("Attribute"),
        uiOutput(ns("variab_ui")),
        actionButton(ns("attr_info"), "Show attribute values", icon = icon("table"),
                     class = "btn-sm"),
        hr(),
        h4("Condition"),
        uiOutput(ns("rel_ui")),
        uiOutput(ns("valu_ui")),
        radioButtons(ns("action"), "Keep or drop",
                     choices = c("Keep" = "keep", "Drop" = "drop"),
                     selected = "keep", inline = TRUE),
        actionButton(ns("apply"), "Apply Condition", class = "btn-primary btn-block"),
        uiOutput(ns("pending_msg")),
        uiOutput(ns("status_msg")),
        hr(),
        h4("Download"),
        downloadButton(ns("dl_selection"), "Download track_selection.csv", class = "btn-sm btn-block",
                       style = "white-space: normal;")
      ),
      mainPanel(
        width = 9,
        uiOutput(ns("attr_info_panel")),
        h4(textOutput(ns("summary_title"), inline = TRUE)),
        shinycssloaders::withSpinner(tableOutput(ns("summary"))),
        uiOutput(ns("notes"))
      )
    )
  )
}

## ---------------------------------------------------------------------------
## Server
## ---------------------------------------------------------------------------

# The parameter "data" is reserved for the data object passed on from the previous app
shinyModule <- function(input, output, session, data) {
  # all IDs of UI functions need to be wrapped in ns()
  ns <- session$ns

  if (missing(data) || is.null(data) || nrow(data) == 0) {
    logger.warn("The input data contain no locations, so there is nothing to filter. Returning NULL.")
    output$variab_ui <- renderUI(p(style = "color:#c0392b;",
                                   "The input data contain no locations, so there is nothing to filter."))
    return(reactive(NULL))
  }

  ctx <- data_context(data)
  logger.info(paste0("Track attributes available for filtering (", length(ctx$usable_track), "): ",
                     paste(ctx$usable_track, collapse = ", "), "."))
  logger.info(paste0("Event attributes available for filtering (", length(ctx$usable_event), "): ",
                     paste(ctx$usable_event, collapse = ", "), "."))

  #### attribute: dropdown of the attribute names in the data, grouped by track / event
  variab_choices <- list()
  if (length(ctx$usable_track) > 0) {
    variab_choices[["Track attributes (whole tracks)"]] <- as.list(ctx$usable_track)
  }
  if (length(ctx$event_only) > 0) {
    variab_choices[["Event attributes (single locations)"]] <- as.list(ctx$event_only)
  }
  output$variab_ui <- renderUI({
    selectInput(ns("variab"), "Select attribute", choices = variab_choices, selected = ctx$id_col)
  })

  # the selected attribute (NULL as long as it is not valid)
  attr_sel <- reactive({
    req(input$variab)
    tryCatch(attribute_info(ctx, data, input$variab), settingsError = function(e) NULL)
  })

  #### 'Show attribute values' button: shows (or hides again) an overview of the values of the
  #### selected attribute in the main panel, above the summary; it follows the selected attribute
  show_info <- reactiveVal(FALSE)
  observeEvent(input$attr_info, {
    show_info(!show_info())
    updateActionButton(session, "attr_info",
                       label = if (show_info()) "Hide attribute values" else "Show attribute values")
  }, ignoreInit = TRUE)

  output$attr_info_panel <- renderUI({
    if (!show_info()) return(NULL)
    a <- attr_sel()
    tagList(
      h4(if (is.null(a)) "Values of the selected attribute" else paste0("Values of attribute '", a$name, "'")),
      if (is.null(a)) tags$p("Please select an attribute first.")
      else tableOutput(ns("attr_info_table"))
    )
  })

  output$attr_info_table <- renderTable({
    a <- attr_sel()
    req(a)
    attribute_info_table(a)
  }, striped = TRUE, bordered = TRUE, width = "100%")

  #### relation: only the relations that fit the kind of attribute
  output$rel_ui <- renderUI({
    a <- attr_sel()
    req(a)
    choices <- rel_choices(a$kind)
    # the current relation; when the App opens, the stored (restored) relation
    current <- isolate(input$rel)
    if (is.null(current)) current <- restoreInput(ns("rel"), NULL)
    selectInput(ns("rel"), "Relation", choices = choices, selected = fit_rel(current, a$kind))
  })

  #### value(s): the values of the attribute; other values can be typed
  valu_rendered <- FALSE
  output$valu_ui <- renderUI({
    a <- attr_sel()
    req(a)
    # keep the stored (restored) values when the App opens; clear them when the attribute changes
    first <- !valu_rendered
    selected <- if (first) restoreInput(ns("valu"), NULL) else character(0)
    valu_rendered <<- TRUE
    if (first) {
      # when the App opens, the stored settings (or the defaults) are applied once automatically
      rel <- isolate(input$rel)
      if (is.null(rel)) rel <- restoreInput(ns("rel"), NULL)
      action <- isolate(input$action)
      applied_settings(list(variab = a$name, rel = fit_rel(rel, a$kind), valu = clean_values(selected),
                            action = if (is.null(action)) "keep" else action))
    }
    choices <- unique(c(value_choices(a$x, a$kind), clean_values(selected)))
    hint <- switch(a$kind,
                   number = "Select or type numbers",
                   time = "Select or type YYYY-mm-dd HH:MM:SS (UTC)",
                   text = "Select or type values")
    selectizeInput(ns("valu"), "Value(s)", choices = choices, selected = selected, multiple = TRUE,
                   # createOnBlur: a typed value is kept when the user clicks elsewhere (without Enter)
                   options = list(create = TRUE, createOnBlur = TRUE, delimiter = ",", persist = FALSE,
                                  placeholder = hint))
  })

  # relations that compare with a single value (=, >, >=, <, <=): a newly selected or typed value
  # replaces the previous one
  observeEvent(input$valu, {
    v <- input$valu
    if (!is.null(input$rel) && input$rel %in% c("==", ">", ">=", "<", "<=") && length(v) > 1) {
      updateSelectizeInput(session, "valu", selected = v[length(v)])
    }
  }, ignoreInit = TRUE)

  #### settings in use: the stored settings when the App opens, afterwards the settings at the
  #### last click on 'Apply Condition'. Changed inputs have no effect until it is clicked.
  current_settings <- reactive({
    list(variab = input$variab, rel = input$rel, valu = clean_values(input$valu),
         action = input$action)
  })
  applied_settings <- reactiveVal(NULL)
  observeEvent(input$apply, applied_settings(current_settings()), ignoreInit = TRUE)
  used_settings <- reactive(applied_settings())

  output$pending_msg <- renderUI({
    s <- applied_settings()
    req(s, input$variab, input$rel)
    if (identical(current_settings(), s)) return(NULL)
    p(style = "color:#b9770e; margin-top:6px;",
      "The settings were changed. Click 'Apply Condition' to filter with the new settings.")
  })

  filtered <- reactive({
    s <- used_settings()
    req(s, s$variab, s$rel)
    tryCatch(
      c(run_filter(data, ctx, s$variab, s$rel, s$valu, s$action), list(error = NULL)),
      settingsError = function(e) {
        if (length(clean_values(s$valu)) == 0) {
          # no value selected: a deliberate way to run the App without filtering
          logger.info("No value selected: no filter is applied and the input data are passed on unchanged.")
        } else {
          logger.warn(paste0("No filter applied, the input data are passed on unchanged: ",
                             conditionMessage(e)))
        }
        list(result = data, selection = NULL, summary = NULL, notes = NULL,
             error = conditionMessage(e))
      }
    )
  })

  # artefact, saved with every run
  observe({
    sel <- filtered()$selection
    if (!is.null(sel)) utils::write.csv(sel, appArtifactPath("track_selection.csv"), row.names = FALSE)
  })

  # no value entered yet (e.g. when the App is opened for the first time)
  no_value <- reactive(length(clean_values(used_settings()$valu)) == 0)

  output$status_msg <- renderUI({
    err <- filtered()$error
    if (is.null(err)) return(NULL)
    if (no_value()) {
      # not an error: a grey hint what to do
      return(p(style = "color:#6c757d; margin-top:6px;",
               "Select or type a value and click 'Apply Condition' to filter the data."))
    }
    p(style = "color:#c0392b; margin-top:6px;", err)
  })

  # title of the summary table, with the attribute of the filter in use
  output$summary_title <- renderText({
    v <- used_settings()$variab
    if (is.null(filtered()$error) && !is.null(v)) paste0("Summary of filtering by attribute '", v, "'")
    else "Summary of filtering"
  })

  output$summary <- renderTable({
    f <- filtered()
    if (!is.null(f$error)) {
      return(data.frame(Item = "Output",
                        Value = paste0(if (no_value()) "No value selected" else "No filter applied",
                                       ": the input data are passed on unchanged")))
    }
    f$summary
  }, striped = TRUE, bordered = TRUE, width = "100%")

  output$notes <- renderUI({
    notes <- filtered()$notes
    if (length(notes) == 0) return(NULL)
    tags$div(style = "color:#b9770e;", lapply(notes, tags$p))
  })

  output$dl_selection <- downloadHandler(
    filename = function() "track_selection.csv",
    content = function(file) {
      sel <- filtered()$selection
      if (is.null(sel)) {
        sel <- data.frame(message = "No filter applied: the settings are not complete or not valid.")
      }
      utils::write.csv(sel, file, row.names = FALSE)
    }
  )

  # data must be returned. Either the unmodified input data, or the modified data by the app
  return(reactive({ filtered()$result }))
}
