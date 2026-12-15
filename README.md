# Car Break-in Risk Across San Francisco

Author: Nazeem Kamel
Date: December 14, 2026

## Project structure

* `analysis/01_download_data.R`: downloads the source data from DataSF into `data/raw`.
* `analysis/02_clean_join.R`: cleans the data and builds the monthly panels.
* `analysis/03_models.R`: fits the negative binomial, Poisson and linear models.
* `analysis/04_figures.R`: builds the figures and tables used in the report.
* `data/attractions.csv`: the list of tourist attractions and their coordinates.
* `data/neighborhood_month.csv` and `data/zone_month.csv`: the cleaned monthly panels.
* `data/neighborhood_spaces.csv` and `data/zone_spaces.csv`: parking spaces and meters per area.
* `paper/`: the Quarto report, the references file, and the rendered PDF.

Run the scripts in order from the project root, or render `paper/paper.qmd`, which runs scripts 03 and 04. The first run of the download script takes about 30 minutes.

## Data

The data come from San Francisco Open Data ([DataSF](https://data.sf.gov)). The datasets used are:

* SFPD "Police Department Incident Reports: 2018 to Present"
* SFMTA "Parking Meter Detailed Revenue Transactions"
* SFMTA "Parking Meters"
* SFMTA "On-Street Parking Census"

The data are provided under the [Open Data Commons Public Domain Dedication and License](https://opendatacommons.org/licenses/pddl/1-0/).

Raw downloads are not stored in the repository. They are re-created by the download script (`analysis/01_download_data.R`).

## External Resources

Claude Code was used to generate the R code. The intention and structure of the data cleaning, and entirety of the experiment methodology were decided by me, and Claude Code was used to ensure the quality of the code.

A guideline of the paper was generated with AI and then used as inspiration for the final text. Parts of the paper were given to AI to validate the quality of the analysis, as well as the writing and structure.
