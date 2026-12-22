# AFL momentum

Shows which team was on top at each point of an AFL match, for matches from 2021 to 2026.

- `index.html`: the website
- `export.R`: calculates the momentum for every match and saves it in `data`
- `data/matches.csv`: one row per match
- `data/CD_M...csv`: momentum and margin every 20 seconds for one match

To rebuild the data, run `export.R` in R with the `torp` and `dplyr` packages installed.

Play by play data comes from [torpdata](https://github.com/peteowen1/torpdata). Its licence is in `THIRD_PARTY_LICENCE.txt`. This project is not affiliated with the AFL.
