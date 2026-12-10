# Filter by Track Data

MoveApps

Github repository: *https://github.com/smthfrmn/filter-by-track-data*

## Description
Keeps or drops whole tracks based on their track data, for example single tracks by their track ID, all females, or all tracks of a given herd or tag manufacturer.

## Documentation
Use this App to keep or drop one or more tracks, e.g. when a whole study was downloaded but some tracks should not be analysed.

Tracks are selected by a condition on one field of the track data: attributes of the whole track (e.g. track ID, sex, group ID), not of single locations. Available fields depend on what is populated in your study (see the [Movebank Attribute Dictionary](https://www.movebank.org/cms/movebank-content/movebank-attribute-dictionary)).

To select single tracks, choose `Track ID`, the relation `is one of` and enter the IDs separated by commas; the logs list all track IDs to copy from. The field type (text, number or timestamp) is detected automatically. To combine conditions, add the App several times in a row.

### Application scope
#### Generality of App usability
Any taxonomic group and any kind of tracking data.

#### Required data properties
The selected field must be in the track data. For fields other than the track ID, use the App after a Movebank Location App.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
`track_selection.csv`: each input track with its value, number of locations and whether it was `kept` or `dropped`.

### Settings
**Track Data Field:** field to select tracks by. `Track ID` (default) finds the track ID column automatically; `Other` allows any track data field.

**Other:** field name if `Other` is selected. Usable fields are listed at the start of the logs.

**Filter Relation:** `is one of` (default, comma-separated), `=`, `>`, `>=`, `<`, `<=` (numbers and timestamps), or `contains` (text, not case-sensitive).

**Filter Value:** value(s) to compare with, comma-separated for several. Text must match exactly, except for `contains`. Timestamps in UTC as `YYYY-mm-dd HH:MM:SS` or `YYYY-mm-dd`.

**Keep or drop:** keep (default) or drop the tracks that meet the condition.

### Changes in output data
Selected tracks are removed together with their track data. Remaining tracks are not changed.

### Most common errors
Track IDs or values written differently than in the data (e.g. upper/lower case). The logs warn about values not found in the data and list the existing values.

### Null or error handling
**Track Data Field / Other:** small spelling differences (e.g. `SEX` for `sex`) are corrected with a warning. Unknown fields stop the App with suggestions, e.g. `Did you mean: sex (f, m)?`. Location fields cannot be used.

**Other settings:** the App stops with an error if a setting is empty or does not fit the field type (e.g. `>` on text, a wrong timestamp format).

**Tracks without a value (NA)** never meet the condition: they are removed with `Keep these tracks` and kept with `Drop these tracks`.

**Data:** if no track is left, NULL is returned with a warning. If all tracks are kept, the data are returned unchanged. Empty input returns NULL.

### Changes from earlier versions
- New `Keep or drop` setting and `Track ID` field.
- `Time field?` removed: field types are detected automatically.
- New relations `>=`, `<=`; `contains` is no longer case-sensitive.
- Setting errors stop the App with a clear message.
- More helpful logs and the new artefact `track_selection.csv`.
