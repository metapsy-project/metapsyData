# Changelog

## metapsyData 0.3.2

### Wrong numbers in `getData()`

Numbers with a decimal point were returned without it (e.g. `1546`
instead of `15.46`). This is now fixed. If you used one of these
columns, please repeat the analysis:

| Database                       | Versions                                   | Columns                                                                                             |
|--------------------------------|--------------------------------------------|-----------------------------------------------------------------------------------------------------|
| `borderline-psyctr`            | 23.0.0                                     | `time_weeks`                                                                                        |
| `depression-childadol-psyctr`  | 23.0.1, 23.0.2                             | `n_sessions_ig`                                                                                     |
| `depression-inpatients`        | 22.1.0                                     | most numeric columns, including `.g` and `.g_se`                                                    |
| `depression-psyctr`            | 24.0.0, 24.0.1                             | `n_sessions_arm1_not.rounded`                                                                       |
| `depression-selfguided-psyctr` | 24.0.2, 24.0.3                             | `bl_mean_arm1`, `bl_mean_arm2`, `bl_sd_arm1`, `bl_sd_arm2`, `n_sessions_received`                   |
| `gad-psyctr`                   | 23.0.0                                     | `mean_arm2`                                                                                         |
| `gambling-psyctr`              | 23.0.1 to 23.0.5, 24.0.0 to 24.0.2, 26.0.1 | `mean_age`                                                                                          |
| `gambling-psyctr`              | 24.0.0, 24.0.1                             | `baseline_m_arm1`, `baseline_m_arm2`, `baseline_sd_arm1`, `baseline_sd_arm2`                        |
| `ocd-psyctr`                   | 24.0.0, 24.0.1                             | `baseline_mean_arm1`, `baseline_mean_arm2`, `baseline_sd_arm1`, `baseline_sd_arm2`, `percent_women` |
| `psychosis-psyctr`             | 23.0.1 to 26.0.1                           | `dur_ill_arm1`, `dur_ill_arm2`                                                                      |
| `psychosis-psyctr`             | 26.0.2, 26.0.3                             | `n_sessions_arm1`                                                                                   |
| `suicide-psyctr`               | 24.0.0, 24.0.1                             | `percent_women`                                                                                     |

### Other changes

- Numbers are no longer extracted from text (e.g. `60` from “60 to 90
  minutes”). A column is numeric only if all its values are numbers.
  Some columns that used to be numeric are therefore text now, such as
  `year` in `grief-psyctr`.
- [`getData()`](../reference/getData.md) also works if Zenodo is not
  available. The metadata are then taken from
  [docs.metapsy.org](https://docs.metapsy.org).
- A saved Zenodo API access token is no longer deleted if Zenodo does
  not answer.
- `downloadZip()` works again.
- The `license` of a database is always returned as text.
- The `readr` package is no longer required.
