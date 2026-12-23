`feed_live_778035.json.gz` is MLB.com's `feed/live` response for game 778035 (2025), cut to five at-bats and to the
`gameData` fields `mlb_pbp()` reads. No value is changed. Each at-bat covers one case for `last.pitch.of.ab`:

| `atBatIndex` | Case |
|---|---|
| 0 | pitches and events that are not pitches |
| 1 | pitches only |
| 32 | events with no pitch number, no pitch |
| 77 | an automatic call with the same number as the last pitch |
| 79 | automatic calls only |
