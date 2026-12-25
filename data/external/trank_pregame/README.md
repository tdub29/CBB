# T-Rank season files for the comparison

`scripts/run_game_model.py compare` reads the pregame win percentages that Bart Torvik's T-Rank saved for each
game. They are in the season schedule files on [barttorvik.com](https://barttorvik.com), one per season:

- `2016_super_sked.csv` to `2019_super_sked.csv`
- `2021_super_sked.csv` to `2025_super_sked.csv`

Download each one by hand from `https://barttorvik.com/YYYY_super_sked.csv`, in line with the site's terms, and
put it in this folder under the same name. The site also offers the schedule as JSON; the script reads the CSV.
The 2026 file is already in this repository at `data/raw/torvik_2026/2026_super_sked.csv` and is used from there.
`--trank-dir` points the script at another folder.

The published results use files downloaded on December 25, 2026. T-Rank can recompute old seasons, so a later
download may differ. [SHA256SUMS](SHA256SUMS) lists their hashes, and `sha256sum -c SHA256SUMS` in this folder checks
yours.

The files have no header. The script uses the last field, which holds the saved pregame line, for example
`Iowa St. -9.7, 77-68 (79%)`. The similar line near the start of each row is recomputed later and is not used.
For 2016 to 2018 the last field was probably recomputed later too.

The files for the other seasons belong to barttorvik.com and are not copied here, so git ignores them. The 2026
file was committed earlier as the source record of the 2026 data build.
