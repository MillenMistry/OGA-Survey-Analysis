# OGA Survey Analysis

R scripts that analyse the OGA end-of-season surveys and produce charts, tables and PowerPoint slides.

| Script | Survey | Output folder |
|---|---|---|
| `championship_survey_analysis.R` | Championships | `output/` |
| `tour_survey_analysis.R` | OGA Tour | `output_tour/` |
| `interclub_written_responses.R` | Women's Interclub – written responses / themes | `output_interclub/` |
| `interclub_crosstabs.R` | Women's Interclub – cross-tabs by age group and seasons played | `output_interclub/` |
| `staff_helpful_chart.R`, `value_chart_example.R` | Single-chart examples in the deck style | — |

The two `GUIDE - ...md` files explain how the scripts work, step by step.

## Data not included (privacy)

**This repo contains code only.** The survey data and everything made from it were left out on purpose:

- raw survey exports (`Survey Responses/*.xlsx` and the HubSpot `.xlsx` export)
- PowerPoint decks (`*.pptx`)
- the `output/`, `output_tour/` and `output_interclub/` folders (charts and tables, including CSVs that quote respondents' written comments)

The exports have no name or email columns, but the free-text answers may still identify respondents or the people they mention, and some groups (e.g. Interclub players under 65, n = 16) are small enough to pick out individuals. Respondents also answered expecting their feedback to stay within the OGA. These files stay on the local machine and are excluded in `.gitignore`.

To run the scripts, put the Championship and Tour exports in `Survey Responses/` and the HubSpot Interclub export in the project root. The scripts then recreate the output folders.

## Running

Open a script in RStudio (or run `Rscript <script>.R`). Required packages:
`tidyverse`, `readxl`, `officer`, `ggrepel`. File paths at the top of each script point to
`~/Desktop/OGA Survey Analysis/` — update them if the folder moves.
