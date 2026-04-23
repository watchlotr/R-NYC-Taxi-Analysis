# NYC Taxi Analysis

## Project Description

This project analyses taxi trip and business data from multiple providers in New York City, with a focus on a Green Taxi operator. The analysis was carried out on data from **2021** to answer the following questions:

- How did the Green Taxi provider perform compared to other providers?
- Are there spatial and temporal patterns in taxi trips?
- What factors affect the revenue of each provider?
- How much missing data is there in the dataset?

## Folder Contents

The project contains three main directories:

1. Data – stores input and derived datasets, separated into *Raw* and *Clean* folders.
2. Programs – contains all R scripts (`.R` files), including user-defined functions.
3. Reports – stores output files (e.g., aggregated datasets).

Additionally, `nyc_taxis.qmd` and `nyc_taxis.html` provide a user-friendly presentation of the project pipeline.

## Project Set-up and Execution

Open the `.Rproj` file before running any scripts. The project uses the `here` package for file paths, which relies on the project root.

To run the project:

1. Open `nyc_taxis.Rproj`.
2. Install required packages (if not already installed).
3. Run scripts in the `Programs` folder sequentially (A–C), or render `nyc_taxis.qmd` to execute the full analysis pipeline.

## View the Report

The full analysis and results can be viewed in `nyc_taxis.html`.

## Project Dependencies

- tidyverse – data manipulation and visualisation
- here – file path management
