# Oncology TFL

An R Shiny portfolio application for interactive tables, figures, and listings using CDISC ADaM demonstration datasets. It uses Shiny and bslib for the interface, Plotly for charts, and DT for report tables and listings.

**Live demo:** [01a21a77-3ea9-b98e-a358-2d291b8a59dc.share.connect.posit.cloud](https://01a21a77-3ea9-b98e-a358-2d291b8a59dc.share.connect.posit.cloud/)

[![Study overview with the default cohort and progression-free survival endpoint](screenshots/study-overview.png)](https://01a21a77-3ea9-b98e-a358-2d291b8a59dc.share.connect.posit.cloud/)

## Run

Open R in the directory containing `app.R` and run:

```r
install.packages(c("shiny", "bslib", "plotly", "DT", "survival"))
shiny::runApp(".")
```

The application includes its demonstration CSV files and loads them from disk at startup.

## Reports

| View | Outputs |
| --- | --- |
| Study overview | Cohort counts, baseline table, interactive PFS and OS curves with at-risk counts, per-arm endpoint summaries, TEAE incidence and CSV exports |
| Efficacy | PFS and OS, optional censor marks, endpoint records, and a best overall response table |
| Safety | Common MedDRA preferred terms, participant incidence, and seriousness and severity summaries |
| Subject listings | Searchable participant, endpoint, response, and event rows; cohort CSV exports |
| Dataset guide | Sources, analysis rules, denominators, and traceability fields |

Treatment and sex filters apply across views. The survival endpoint and censor-mark controls are shared by Study overview and Efficacy. The common demonstration cohort is `ADSL.SAFFL = Y`. Efficacy and baseline group by planned treatment, and safety groups by actual treatment. Response categories include missing and not evaluable as separate outcomes. In the all-arm view there are 6 PFS events and 3 OS events. `NR` means the Kaplan–Meier curve did not reach the median.

## Reproduce and verify

The included CSVs retain selected fields from the Pharmaverse package `pharmaverseadam` 1.4.0. The upstream CDISC pilot records and template-generated oncology endpoints are demonstration data. [Pharmaverse data documentation](https://pharmaverse.github.io/pharmaverseadam/)

From this directory, `Rscript tools/refresh-data.R` regenerates the CSV extracts with `pharmaverseadam` 1.4.0 installed. `Rscript tools/smoke-test.R` checks all rendered outputs, planned- and actual-arm filtering, the endpoint switch, censor marks, listings, CSV file contents, and an empty selection. Data license and attribution are in `data/`.
