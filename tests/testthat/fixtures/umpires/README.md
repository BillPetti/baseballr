# Umpire fixtures

Five real games, from both sources of `load_umpire_ids()`. Built by
`data-raw/umpires_fixture.R` on 2026-12-23; run it again to rebuild them.

- `mlb_officials.rds`: rows of `mlb_officials_{season}.rds` in the
  `mlb_officials` release of sportsdataverse-data, the current source.
- `box_umpires.csv`: rows of the Box CSV the function read before 2.1.0, which
  stopped at 2022-09-07.

| game_pk | date | why it is here |
|---|---|---|
| 233760 | 2008-03-31 | first season, same in both |
| 317938 | 2012-04-21 | postponed a day: the old file lists both crews, the release the one that worked it |
| 563411 | 2018-10-28 | World Series, six umpires |
| 632191 | 2021-04-10 | night game the old file dates a day late |
| 663463 | 2022-05-03 | same in both |
