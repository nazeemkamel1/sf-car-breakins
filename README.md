# Car Break-in Risk Across San Francisco

Author: Nazeem Kamel
Date: December 14, 2026

## Project structure

* `analysis/01_download_data.R`: downloads the source data from DataSF into `data/raw`.
* `analysis/02_clean_join.R`: cleans the data and builds the monthly panels.
* `data/`: the attractions list and the cleaned monthly panels.
* `paper/`: the Quarto report, the references file, and the rendered PDF.

## Data

The data come from San Francisco Open Data ([DataSF](https://data.sf.gov)). The datasets used are:

* SFPD "Police Department Incident Reports: 2018 to Present"
* SFMTA "Parking Meter Detailed Revenue Transactions"
* SFMTA "Parking Meters"

The data are provided under the [Open Data Commons Public Domain Dedication and License](https://opendatacommons.org/licenses/pddl/1-0/).

Raw downloads are not stored in the repository. They are re-created by the download script (`analysis/01_download_data.R`).

## External Resources
