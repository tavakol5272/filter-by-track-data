library(move2)

# input3: 1 stork, 5 tracks (one per deployment) with 24, 38, 302, 573 and 2232 locations
test_data <- test_data("input3_move2loc_LatLon.rds") |>
  mutate_track_data(
    sex = c("f", "f", "f", NA, "m"),
    test_date_str = format(deploy_off_timestamp),
    study_number_of_deployments = c(5, 5, 5, 5, 3),
    nickname = c("dog2", "Dog3", "cat1", "cat2", "cat3")
  )
ids <- as.character(mt_track_data(test_data)$individual_name_deployment_id)
n_tracks <- function(x) length(unique(mt_track_id(x)))


## --- keep / drop single tracks by track ID --------------------------------

test_that("keep tracks by track ID", {
  actual <- rFunction(data = test_data, variab = "track_id", rel = "%in%",
                      valu = paste(ids[c(1, 3)], collapse = ","), action = "keep")
  expect_equal(n_tracks(actual), 2)
  expect_equal(nrow(actual), 24 + 302)
  expect_setequal(as.character(unique(mt_track_id(actual))), ids[c(1, 3)])
})

test_that("drop tracks by track ID, spaces around commas are ignored", {
  actual <- rFunction(data = test_data, variab = "track_id", rel = "%in%",
                      valu = paste0(" ", ids[1], " ,  ", ids[5], ", "), action = "drop")
  expect_equal(n_tracks(actual), 3)
  expect_equal(nrow(actual), 38 + 302 + 573)
  expect_equal(nrow(mt_track_data(actual)), 3)
})

test_that("drop a single track with '='", {
  actual <- rFunction(data = test_data, variab = "track_id", rel = "==", valu = ids[5], action = "drop")
  expect_equal(nrow(actual), 3169 - 2232)
})

test_that("unknown track IDs are reported, known ones still used", {
  expect_warning(
    actual <- rFunction(data = test_data, variab = "track_id", rel = "%in%",
                        valu = paste(ids[2], "no_such_track", sep = ","), action = "keep"),
    NA
  )
  expect_equal(nrow(actual), 38)
})

test_that("default action is keep", {
  actual <- rFunction(data = test_data, variab = "track_id", rel = "%in%", valu = ids[4])
  expect_equal(nrow(actual), 573)
})

test_that("artefact lists every track as kept or dropped", {
  rFunction(data = test_data, variab = "track_id", rel = "%in%", valu = ids[4], action = "drop")
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_equal(nrow(sel), 5)
  expect_equal(sel$result[sel$track_id == ids[4]], "dropped")
  expect_true(all(sel$attribute_type == "track"))
  expect_true(all(sel$action == "drop"))
  expect_true("value" %in% names(sel))
  expect_equal(sum(sel$result == "kept"), 4)
  expect_equal(sum(sel$locations_before), 3169)
})


## --- other field types ----------------------------------------------------

test_that("number tag_id == / > / <", {
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "tag_id", rel = "==", valu = "1898887")), 573)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "tag_id", rel = ">", valu = "1898887")), 2232)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "tag_id", rel = "<", valu = "1898887")), 364)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "tag_id", rel = ">=", valu = "1898887")), 573 + 2232)
})

test_that("number with drop", {
  actual <- rFunction(data = test_data, variab = "other", other = "tag_id", rel = "<", valu = "1898887", action = "drop")
  expect_equal(nrow(actual), 573 + 2232)
})

test_that("factor tag_local_identifier ==", {
  actual <- rFunction(data = test_data, variab = "other", other = "tag_local_identifier", rel = "==", valu = "40534")
  expect_equal(nrow(actual), 2232)
})

test_that("timestamps are detected automatically", {
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                              rel = "==", valu = "2006-12-23")), 2232)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                              rel = ">", valu = "2004-01-01")), 2805)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                              rel = "<", valu = "2006-01-01 00:00:00")), 937)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                              rel = "%in%", valu = "2006-12-23, 1999-05-20")), 2534)
})

test_that("old 'time' setting is ignored", {
  actual <- rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                      rel = "==", valu = "2006-12-23", time = TRUE)
  expect_equal(nrow(actual), 2232)
})

test_that("'Other' numeric field", {
  actual <- rFunction(data = test_data, variab = "other", other = "study_number_of_deployments",
                      rel = "==", valu = 5)
  expect_equal(nrow(actual), 937)
})

test_that("'Other' field name with different case and separators is corrected", {
  actual <- rFunction(data = test_data, variab = "other", other = "Study.Number Of-Deployments",
                      rel = "==", valu = "3")
  expect_equal(nrow(actual), 2232)
})

test_that("sex %in% with NA: NA tracks are dropped on keep and kept on drop", {
  expect_equal(nrow(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = "m,f")), 3169 - 573)
  expect_equal(nrow(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = "f")), 364)
  expect_equal(nrow(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = "f", action = "drop")), 573 + 2232)
})

test_that("contains is not case-sensitive and accepts several texts", {
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "nickname",
                              rel = "contains", valu = "dog")), 24 + 38)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "nickname",
                              rel = "contains", valu = "dog, cat1")), 24 + 38 + 302)
  expect_equal(nrow(rFunction(data = test_data, variab = "other", other = "nickname",
                              rel = "contains", valu = "dog", action = "drop")), 3169 - 24 - 38)
})

test_that("values with quotes or regex characters are taken literally", {
  d <- mutate_track_data(test_data, nickname = c("O'Brien", "a.b", "a(b", "axb", "c"))
  expect_equal(nrow(rFunction(data = d, variab = "other", other = "nickname", rel = "==", valu = "O'Brien")), 24)
  expect_equal(nrow(rFunction(data = d, variab = "other", other = "nickname", rel = "contains", valu = "a.b")), 38)
  expect_equal(nrow(rFunction(data = d, variab = "other", other = "nickname", rel = "contains", valu = "a(b")), 302)
})


## --- empty results and errors ---------------------------------------------

test_that("no track left returns NULL", {
  expect_null(rFunction(data = test_data, variab = "track_id", rel = "%in%", valu = "no_such_track"))
  expect_null(rFunction(data = test_data, variab = "other", other = "tag_id", rel = ">", valu = "0", action = "drop"))
})

test_that("all tracks kept returns the data unchanged", {
  actual <- rFunction(data = test_data, variab = "other", other = "tag_id", rel = ">", valu = "0")
  expect_identical(actual, test_data)
})

test_that("empty input returns NULL", {
  expect_null(rFunction(data = test_data[0, ], variab = "track_id", rel = "%in%", valu = ids[1]))
})

test_that("errors for missing settings", {
  expect_error(rFunction(data = test_data, variab = " ", rel = "%in%", valu = "a"), "Attribute")
  expect_error(rFunction(data = test_data, variab = "sex", rel = NULL, valu = "f"), "Filter Relation")
  expect_error(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = " "), "Filter Value")
  expect_error(rFunction(data = test_data, variab = "other", other = NULL, rel = "%in%", valu = "f"), "Other")
  expect_error(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = "f", action = "maybe"), "Keep or drop")
})

test_that("errors for unknown field, with suggestions", {
  expect_error(rFunction(data = test_data, variab = "other", other = "tag_idd", rel = "==", valu = "1"),
               "Did you mean")
  expect_error(rFunction(data = test_data, variab = "group_id", rel = "==", valu = "1"),
               "is not in the input data")
})

test_that("errors for relation not fitting the field type", {
  expect_error(rFunction(data = test_data, variab = "sex", rel = ">", valu = "f"), "numeric or timestamp")
  expect_error(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                         rel = "contains", valu = "2006"), "only be used for text")
  expect_error(rFunction(data = test_data, variab = "other", other = "tag_id", rel = "==", valu = "abc"),
               "not a number")
  expect_error(rFunction(data = test_data, variab = "other", other = "deploy_off_timestamp",
                         rel = "<", valu = "23.12.2006"), "not a valid timestamp")
  expect_error(rFunction(data = test_data, variab = "other", other = "capture_location",
                         rel = "==", valu = "1"), "cannot filter by")
})

test_that("suggestions show example values", {
  expect_error(rFunction(data = test_data, variab = "other", other = "sexx", rel = "==", valu = "f"),
               "Did you mean: sex \\(f, m\\)")
})

test_that("without similar names, usable attributes are listed; location and empty columns are left out", {
  d <- mutate_track_data(test_data, empty_field = NA_character_)
  err <- tryCatch(rFunction(data = d, variab = "other", other = "zzzzzzzzzz", rel = "==", valu = "1"),
                  error = conditionMessage)
  expect_match(err, "No similar attribute was found. See the list")
  expect_lt(nchar(err), 500)   # short enough not to be cut off by R

  td <- mt_track_data(d)
  usable <- usable_attributes(td)
  expect_false("capture_location" %in% usable)
  expect_false("empty_field" %in% usable)
  listed <- describe_attributes(td, usable)
  expect_true("deploy_off_timestamp (1995-06-21, 1998-04-28, 1999-05-20, ...)" %in% listed)
})

test_that("several attributes with the same name written differently: stop and list them", {
  d <- mutate_track_data(test_data, Sex = sex, SEX = sex)
  expect_error(rFunction(data = d, variab = "other", other = "sEx", rel = "==", valu = "f"),
               "Several attributes have the name")
})


## --- event attributes -----------------------------------------------------

# input4: 3 geese, GPS, gps_satellite_count [count], ground_speed [m/s], heading with NA
geese <- test_data_raw <- readRDS(test_path("..", "..", "data", "raw", "input4_move2loc_LatLon.rds"))
sats <- as.numeric(geese$gps_satellite_count)
geese_ids <- as.character(mt_track_id(geese))

test_that("keep locations by a numeric event attribute with units", {
  actual <- rFunction(data = geese, variab = "gps_satellite_count", rel = ">=", valu = "8")
  expect_equal(nrow(actual), sum(sats >= 8))
  expect_true(all(as.numeric(actual$gps_satellite_count) >= 8))
  expect_equal(nrow(mt_track_data(actual)), length(unique(mt_track_id(actual))))
})

test_that("drop locations by a numeric event attribute", {
  actual <- rFunction(data = geese, variab = "gps_satellite_count", rel = "<", valu = "5", action = "drop")
  expect_equal(nrow(actual), sum(!(sats < 5)))
  expect_true(all(as.numeric(actual$gps_satellite_count) >= 5))
})

test_that("ground speed is read in m/s", {
  actual <- rFunction(data = geese, variab = "ground_speed", rel = "<=", valu = "1")
  expect_equal(nrow(actual), sum(as.numeric(geese$ground_speed) <= 1))
})

test_that("NA locations never meet the condition: removed with keep, kept with drop", {
  h <- as.numeric(geese$heading)
  expect_equal(nrow(rFunction(data = geese, variab = "heading", rel = ">", valu = "2")),
               sum(h > 2, na.rm = TRUE))
  expect_equal(nrow(rFunction(data = geese, variab = "heading", rel = ">", valu = "2", action = "drop")),
               sum(!(h > 2) | is.na(h)))
})

test_that("timestamp is found automatically and filters locations", {
  actual <- rFunction(data = geese, variab = "timestamp", rel = "<", valu = "2014-01-01")
  expect_equal(nrow(actual), sum(mt_time(geese) < as.POSIXct("2014-01-01", tz = "UTC")))
})

test_that("text event attribute (argos_lc) with 'is one of'", {
  lc <- as.character(test_data$argos_lc)
  actual <- rFunction(data = test_data, variab = "argos_lc", rel = "%in%", valu = "1, 2,3")
  expect_equal(nrow(actual), sum(lc %in% c("1", "2", "3")))
})

test_that("artefact shows locations before and after for event filtering", {
  rFunction(data = geese, variab = "gps_satellite_count", rel = ">=", valu = "8")
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_equal(names(sel), c("track_id", "attribute", "attribute_type", "condition", "action",
                             "locations_before", "locations_after", "result"))
  expect_true(all(sel$attribute == "gps_satellite_count"))
  expect_true(all(sel$attribute_type == "event"))
  expect_true(all(sel$condition == "gps_satellite_count >= 8"))
  expect_true(all(sel$action == "keep"))
  expect_equal(sum(sel$locations_before), nrow(geese))
  expect_equal(sum(sel$locations_after), sum(sats >= 8))
  expect_true(all(sel$result %in% c("kept", "partly kept", "dropped")))
})

test_that("'Other event attribute' with spelling correction", {
  actual <- rFunction(data = geese, variab = "other", other = "GPS.Satellite.Count", rel = ">=", valu = "8")
  expect_equal(nrow(actual), sum(sats >= 8))
})


test_that("'Other' finds an event attribute automatically and filters locations", {
  actual <- rFunction(data = geese, variab = "other", other = "ground_speed", rel = ">", valu = "10", action = "drop")
  expect_equal(nrow(actual), sum(!(as.numeric(geese$ground_speed) > 10)))
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_true(all(sel$attribute_type == "event"))
})

test_that("'Other' finds a track attribute automatically and filters whole tracks", {
  actual <- rFunction(data = test_data, variab = "other", other = "tag_id", rel = "==", valu = "1898887")
  expect_equal(nrow(actual), 573)
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_true(all(sel$attribute_type == "track"))
})

test_that("an attribute in both track and event data is used as track attribute", {
  rFunction(data = geese, variab = "other", other = "individual_local_identifier", rel = "==", valu = "X746")
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_true(all(sel$attribute_type == "track"))
})

test_that("event filtering removes tracks without locations left, with their track data", {
  g <- geese
  g$flag <- ifelse(as.character(mt_track_id(g)) == "X746", "a", "b")
  actual <- rFunction(data = g, variab = "other", other = "flag", rel = "==", valu = "a")
  expect_equal(unique(as.character(mt_track_id(actual))), "X746")
  expect_equal(nrow(mt_track_data(actual)), 1)
  sel <- read.csv(appArtifactPath("track_selection.csv"))
  expect_true(all(sel$attribute_type == "event"))
  expect_equal(sel$result[sel$track_id == "X746"], "kept")
  expect_equal(sort(sel$result[sel$track_id != "X746"]), c("dropped", "dropped"))
})

test_that("a predefined track entry that only exists as event attribute filters locations", {
  g <- geese
  g$nick_name <- ifelse(as.character(mt_track_id(g)) == "X742", "Hilde", NA)
  actual <- rFunction(data = g, variab = "nick_name", rel = "==", valu = "Hilde")
  expect_equal(unique(as.character(mt_track_id(actual))), "X742")
})

test_that("predefined attribute missing in the data gives an error", {
  expect_error(rFunction(data = geese, variab = "argos_lc", rel = "==", valu = "1"), "is not in the input data")
})

test_that("suggestions come from track and event attributes", {
  expect_error(rFunction(data = geese, variab = "other", other = "ground_sped", rel = ">", valu = "1"),
               "Did you mean: ground_speed")
})
