# Filter by Track or Event Attribute

MoveApps

Github repository: *https://github.com/smthfrmn/filter-by-track-data*

## Description
Keeps or drops whole tracks based on a track attribute (e.g. track ID, sex, group), or single locations based on an event attribute (e.g. GPS satellite count, ground speed, Argos location class).

## Documentation
Use this App to remove tracks that should not be analysed (e.g. after downloading a whole study), or locations that do not fulfil a condition (e.g. fewer than 4 GPS satellites).

The `Attribute` dropdown has two kinds of entries:
- **`Track:`** attributes describe a whole track (e.g. track ID, sex). Whole tracks are kept or dropped.
- **`Event:`** attributes describe single locations (e.g. timestamp, ground speed). Single locations are kept or dropped; tracks without locations left are removed.

Any other attribute can be used with `Other`: the App finds it in the track or event data and says in the logs whether whole tracks or single locations are filtered. Available attributes depend on your data (see the [Movebank Attribute Dictionary](https://www.movebank.org/cms/movebank-content/movebank-attribute-dictionary)). The attribute type (text, number or timestamp) is detected automatically. To combine conditions, add the App several times in a row.

### Application scope
#### Generality of App usability
Any taxonomic group and any kind of tracking data.

#### Required data properties
The selected attribute must be in the data. For track attributes other than the track ID, use the App after a Movebank Location App.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
`track_selection.csv`: each input track with the filter used (attribute, attribute type, condition, keep or drop), its number of locations before and after filtering, and whether it was `kept`, `partly kept` or `dropped` (for track attributes also its value).

### Settings
**Attribute:** attribute to filter by, a `Track:` or an `Event:` attribute. `Track ID` (default) and `Timestamp` find their columns automatically.

**Other:** attribute name if `Other` is selected. Usable attributes are listed at the start of the logs.

**Filter Relation:** `is one of` (default, comma-separated), `=`, `>`, `>=`, `<`, `<=` (numbers and timestamps), or `contains` (text, not case-sensitive).

**Filter Value:** value(s) to compare with, comma-separated for several. Text must match exactly, except for `contains`. Numbers are read in the unit of the attribute (e.g. m/s for ground speed). Timestamps in UTC as `YYYY-mm-dd HH:MM:SS` or `YYYY-mm-dd`.

**Keep or drop:** keep (default) or drop the tracks or locations that meet the condition.

### Changes in output data
Tracks or locations are removed; tracks without locations left are removed together with their track data. All values are unchanged.

### Most common errors
- Values written differently than in the data (e.g. upper/lower case). The logs warn about values not found in the data and list the existing values.
- A number in another unit than the attribute's (e.g. km/h instead of m/s). The logs show the unit.

### Null or error handling
**Attribute / Other:** small spelling differences (e.g. `SEX` for `sex`) are corrected with a warning. Unknown attributes stop the App with suggestions, e.g. `Did you mean: sex (f, m)?`. Location columns cannot be used.

**Other settings:** the App stops with an error if a setting is empty or does not fit the attribute type (e.g. `>` on text, a wrong timestamp format).

**Missing values (NA)** never meet the condition: such tracks or locations are removed with `Keep` and kept with `Drop`. The logs report how many there are.

**Data:** if nothing is left, NULL is returned with a warning. If everything is kept, the data are returned unchanged. Empty input returns NULL.

### Changes from earlier versions
- Renamed from "Filter by Track Data": event attributes can now be used to filter single locations.
- New `Keep or drop` setting and `Track ID` and `Timestamp` options.
- `Time field?` removed: attribute types are detected automatically.
- New relations `>=`, `<=`; `contains` is no longer case-sensitive.
- Setting errors stop the App with a clear message.
- More helpful logs and the new artefact `track_selection.csv`.
