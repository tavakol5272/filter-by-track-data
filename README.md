# Filter by Track Data

MoveApps

Github repository: *https://github.com/smthfrmn/filter-by-track-data*

## Description
Keeps or drops whole tracks based on their track data, for example single tracks by their track ID, all females, or all tracks of a given herd or tag manufacturer.

## Documentation
Often entire studies are downloaded, and only at some point of the analysis it becomes clear that a few tracks should be dropped, or that only a few tracks should be kept. This App lets you select one or more tracks and either keep them (all other tracks are removed) or drop them (all other tracks are kept).

Tracks are selected by a condition on one field of the track data. Track data are the attributes of a whole track (e.g. track ID, sex of the animal, animal group ID, deployment ID), not of the single locations (event attributes). You can read more about the distinction in the [move2 documentation](https://cran.r-project.org/web/packages/move2/vignettes/programming_move2_object.html). In Movebank terminology, the track data are a combination of reference data (animals, deployments and tags) and study data; see the [Movebank Attribute Dictionary](https://www.movebank.org/cms/movebank-content/movebank-attribute-dictionary) for the fields that may be available, depending on whether they are populated in your study.

The most common use is to select tracks by their **Track ID**: choose `Track ID`, the relation `is one of these values`, enter the IDs separated by commas, and choose whether to keep or drop them. Before filtering, the App lists all values of the selected field in the logs, so you can copy the exact track IDs from there.

The type of the selected field (text, number or timestamp) is detected automatically. The locations of the remaining tracks are not changed.

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group and any kind of tracking data.

#### Required data properties
The field to filter by must be present in the track data. For fields other than the track ID, use the App after a Movebank Location App, so that the track data are populated from Movebank.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
`track_selection.csv`: one row per input track, with the track ID, its value of the selected field, its number of locations and whether it was `kept` or `dropped`.

### Settings
**Track Data Field (`variab`):** the field by which tracks are selected. `Track ID` (default) uses the track identifier of the data set, whatever its name (e.g. `individual_local_identifier` or `individual_name_deployment_id`). Some common fields are provided (animal ID, nickname, sex, group ID, study site, tag manufacturer, manipulation type); select `Other` to use any other track data field.

**Other (`other`):** the name of the track data field, if `Other` was selected above. Default: empty.

**Filter Relation (`rel`):** how the field is compared with the Filter Value. Default: `is one of these values`.
- `is one of these values`: the value is one of the comma-separated values.
- `=`: the value equals the Filter Value.
- `>`, `>=`, `<`, `<=`: numbers and timestamps only.
- `contains this text`: the value contains the text, not case-sensitive; several texts can be given separated by commas (text only).

**Filter Value (`valu`):** the value or comma-separated values to compare with. Spaces around the commas are ignored. Text must match exactly, including upper/lower case (except for `contains`). Numbers are read in the unit of the field. Timestamps must be in UTC in the format `YYYY-mm-dd HH:MM:SS` or `YYYY-mm-dd`. Default: empty.

**Keep or drop (`action`):** `Keep these tracks` keeps the tracks that meet the condition and removes all others; `Drop these tracks` removes the tracks that meet the condition and keeps all others. Default: `Keep these tracks`.

### Changes in output data
Tracks are removed from the data, together with their track data. The remaining tracks and their locations are not changed.

### Most common errors
A track ID or value that is written slightly differently than in the data (e.g. different upper/lower case). The App warns in the logs about every entered value that does not occur in the data; copy the values from the list in the logs.

### Null or error handling
**Setting `Track Data Field` / `Other`:** if the field is not in the track data, the App stops with an error. Small spelling differences in `Other` (upper/lower case, spaces, dots or hyphens) are corrected with a warning; otherwise similar field names are suggested ("Did you mean ...?"). Location fields (e.g. `capture_location`) cannot be used.

**Other settings:** the App stops with an error if a required setting is empty, if a value does not fit the field type (e.g. text for a numeric field, or a wrongly formatted timestamp), or if the relation does not fit the field type (e.g. `>` on text, `contains` on numbers).

**Tracks without a value (NA)** for the selected field never meet the condition: they are removed with `Keep these tracks` and kept with `Drop these tracks`. The logs report how many such tracks there are.

**Data:** if no track is left after filtering, a warning is given and NULL is returned. If all tracks are kept, a warning is given and the data are returned unchanged. If the input data contain no locations, NULL is returned.

### Changes from earlier versions
- New setting `Keep or drop`, so tracks can also be dropped.
- New default field `Track ID`, and new relations `>=` and `<=`; `contains` is no longer case-sensitive.
- The setting `Time field?` was removed: timestamps are detected automatically.
- Values are compared literally, so values containing quotes, dots or brackets work as expected.
- Errors in the settings now stop the App with a message, instead of returning NULL.
