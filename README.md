# Who-Goes-to-the-Beach

Code to support the California beach visitation paper *Who Goes to the Beach*.

This repository contains code only. No data, results, or API keys are included.

**Paper:** _[citation / DOI placeholder]_

## Scripts

| Script | Purpose |
| --- | --- |
| [`CombineOrigins_March2026.R`](CombineOrigins_March2026.R) | Combines Placer.ai origin CSVs, builds the county/bay beach groupings (`POI`), and writes `combined_origins_withCountygroups_March2026.csv`. |
| [`WhoGoesToTheBeach.R`](WhoGoesToTheBeach.R) | Main analysis: visitor origins, ACS demographics, disadvantaged-community (SB 535) shares, tables, Sankey diagram, and optional GIS exports. |

Run `CombineOrigins_March2026.R` first, then `WhoGoesToTheBeach.R`.

## Data sources

| Data | Source | Access |
| --- | --- | --- |
| Visitor origins (foot traffic by census block group, by beach) | Placer.ai | **Proprietary; not redistributed.** _[Placeholder: purchase/licensing details, dataset name, date range delivered, and how qualified researchers can request access.]_ |
| Census block group and county boundaries (`tl_2024_*`) | US Census Bureau TIGER/Line | Public: <https://www.census.gov/geographies/mapping-files/time-series/geo/tiger-line-file.html> |
| ACS demographics | US Census Bureau ACS via `tidycensus` | Public; requires your own API key (below) |
| SB 535 Disadvantaged Communities (2022, census tracts) | CalEPA / CalEnviroScreen | Public: _[placeholder: download URL]_ |

### Expected format of the Placer.ai origins files

`CombineOrigins_March2026.R` reads every `.csv` under the origins folder. Each file needs these columns:

`entity_name`, `start_time`, `end_time`, `cbg`, `foottraffic`

where `entity_name` is the beach/segment name (e.g. `Santa_Cruz_County_Beaches`), `cbg` is the 12-digit origin census block group, and `foottraffic` is the visit count. Files missing any of these columns are skipped with a message.

## Requirements

R with these packages: `dplyr`, `readr`, `ggplot2`, `sf`, `tidycensus`, `tidyr`, `matrixStats`, `networkD3`, `htmlwidgets`.

## Configuration

Paths are set with environment variables; none are hard-coded.

| Variable | Used by | Default | Meaning |
| --- | --- | --- | --- |
| `WGTB_ORIGINS_DIR` | `CombineOrigins_March2026.R` | `data/origins` | Folder of Placer origin CSVs (searched recursively). |
| `WGTB_OUTPUT_DIR` | both | `output` | Where outputs are written. `WhoGoesToTheBeach.R` creates a timestamped `results_*` folder inside it. |
| `WGTB_INPUT_DIR` | `WhoGoesToTheBeach.R` | `data` | Folder containing the inputs listed below. |
| `CENSUS_API_KEY` | `WhoGoesToTheBeach.R` | none (required) | Your own Census API key. |

Inputs expected in `WGTB_INPUT_DIR`:

- `combined_origins_withCountygroups_March2026.csv` (output of `CombineOrigins_March2026.R`; copy it here)
- `tl_2024_06_bg/tl_2024_06_bg.shp`
- `tl_2024_us_county/tl_2024_us_county.shp`
- `SB_535_Disadvantaged_Communities_2022_(Census_Tracts).csv`

Example:

```sh
export WGTB_ORIGINS_DIR=/path/to/placer/origins
export WGTB_OUTPUT_DIR=/path/to/output
Rscript CombineOrigins_March2026.R

export WGTB_INPUT_DIR=/path/to/inputs
export CENSUS_API_KEY=your_key_here
Rscript WhoGoesToTheBeach.R
```

## Census API key

1. Request a free key at <https://api.census.gov/data/key_signup.html>.
2. Provide it as `CENSUS_API_KEY`, either by exporting it in your shell (as above) or by adding this line to your user-level `~/.Renviron` (never inside the repo):

   ```
   CENSUS_API_KEY=your_key_here
   ```

3. Restart R. The script stops with an error if the variable is not set.

Never commit a key. `.Renviron` is in `.gitignore`.

## License

No license has been chosen yet. Until one is added, all rights are reserved by the authors.
