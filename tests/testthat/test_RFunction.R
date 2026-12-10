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
  expect_equal(sum(sel$result == "kept"), 4)
  expect_equal(sum(sel$n_locations), 3169)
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
  expect_error(rFunction(data = test_data, variab = " ", rel = "%in%", valu = "a"), "Track Data Field")
  expect_error(rFunction(data = test_data, variab = "sex", rel = NULL, valu = "f"), "Filter Relation")
  expect_error(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = " "), "Filter Value")
  expect_error(rFunction(data = test_data, variab = "other", other = NULL, rel = "%in%", valu = "f"), "Other")
  expect_error(rFunction(data = test_data, variab = "sex", rel = "%in%", valu = "f", action = "maybe"), "Keep or drop")
})

test_that("errors for unknown field, with suggestions", {
  expect_error(rFunction(data = test_data, variab = "other", other = "tag_idd", rel = "==", valu = "1"),
               "Did you mean")
  expect_error(rFunction(data = test_data, variab = "group_id", rel = "==", valu = "1"),
               "not a track attribute")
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
               "Several track attributes have this name")
})
