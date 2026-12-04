# pendeln
I want to measure travel times for the main commuting routes to Linz.

## Layout
- `codes/travel_time_google_sleeper.R` - the script that collects the data, run by the workflow
  `.github/workflows/pendelzeit_sleeper.yml` (started once a day from outside GitHub).
- `output_git/` - collected CSV files (not in the repo; uploaded to Dropbox).
- `analysis/` - local plots (not in the repo).
- `archive/` - earlier versions; not used.

The Google API key is read from `GOOGLE_API_KEY` (`.Renviron` locally, Actions secret on GitHub).
Do not write keys or tokens into files in this repo.
