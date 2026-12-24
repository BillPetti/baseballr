`feed_live_778035.json.gz` is MLB.com's `feed/live` response for game 778035 (2025), cut to five at-bats and to the
`gameData` fields `mlb_pbp()` reads. No value is changed. Each at-bat covers one case for `last.pitch.of.ab`:

| `atBatIndex` | Case |
|---|---|
| 0 | pitches and events that are not pitches |
| 1 | pitches only |
| 32 | events with no pitch number, no pitch |
| 77 | an automatic call with the same number as the last pitch |
| 79 | automatic calls only |

`feed_live_317873.json.gz` is the same cut of game 317873 (2012), at-bats 15 to 19, for `mlb_pbp_diff()`. The last pitch
of each of these at-bats has no `endTime`, so matching events to at-bats by time puts it in the next one.
