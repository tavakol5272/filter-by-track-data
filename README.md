# Filter by Attribute

MoveApps

Github repository: https://github.com/smthfrmn/filter-by-track-data

## Description
Interactively keep or drop whole tracks based on a track attribute (e.g. track ID, sex, deployment ID), or single locations based on an event attribute (e.g. GPS satellite count, ground speed, timestamp).

## Documentation
Use this App to remove tracks that should not be analysed (e.g. animals of one sex) or locations that do not meet a condition (e.g. too few GPS satellites).

Choose one of the attributes in your data, look at its values and set a condition. Then keep or drop what meets it:  
- **Track attributes** (e.g. sex, tag ID) keep or drop whole tracks.  
- **Event attributes** (e.g. ground speed, time) keep or drop single locations; tracks without locations left are removed.  

A summary shows what is kept and removed, and the filtered data are passed on to the next App. To combine several conditions, add the App several times in a row.

### Application scope
#### Generality of App usability
This App was developed for any taxonomic group and any kind of tracking data.

#### Required data properties
Any location data. The attribute to filter by must be in the data and have at least one value.

### Input type
`move2::move2_loc`

### Output type
`move2::move2_loc`

### Artefacts
`track_selection.csv`: one row per track with the filter used, the number of locations before and after filtering, and the result (`kept`, `partly kept` or `dropped`). You get it in two ways: it is saved automatically with every run (in the artefacts of the App), and it can be downloaded directly in the App with the `Download track_selection.csv` button.

### Settings
`Select attribute`: attribute to filter by, listed as track attributes (whole tracks) or event attributes (single locations). Default: the track ID.

`Show attribute values`: shows the type, unit and values of the selected attribute. Click again to hide.

`Relation`: `is one of` (default), `=`, `>`, `>=`, `<`, `<=` (numbers and timestamps), or `contains` (text, not case-sensitive).

`Value(s)`: value(s) to compare with, selected from the list or typed. Several values only for `is one of` and `contains`. Text must match exactly, numbers are in the unit of the attribute, timestamps in UTC as `YYYY-mm-dd HH:MM:SS`. Default: empty (no filter).

`Keep or drop`: keep (default) or drop the tracks or locations that meet the condition.

`Apply Condition`: applies the settings. Changes have no effect until it is clicked; stored settings are applied when the App opens.

### Changes in output data
The App filters the input data as selected by the user. Values and projection remain unchanged.

### Errors and null handling
**Invalid settings** (e.g. `>` on text, a wrong timestamp format): a red message explains the problem and the data are passed on unchanged.

**No value** (default): no filter is applied and the data are passed on unchanged. Use this to run the App without filtering.

**Values not in the data** are reported in a note; check the spelling with `Show attribute values`.

**Missing values (NA)** never meet the condition: removed with `Keep`, kept with `Drop`.

**Output:** NULL if nothing is left or the input is empty; the input data unchanged if everything is kept.

### Technical details
- Based on `move2`: tracks are filtered with `filter_track_data()`, locations by row.
- The attribute type is detected from its class; numbers with `units` are compared in their own unit, timestamps in UTC.
- The steps and warnings are written to the logs.
