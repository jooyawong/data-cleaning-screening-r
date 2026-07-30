# Data Cleaning and Screening in R

**SEMReadyR Open-Source Core**

SEMReadyR is an open-source R workflow for cleaning and screening questionnaire
and survey data before advanced statistical modelling.

**[Launch the live Shiny app](https://jooyawong.shinyapps.io/semreadyr/)**

It supports transparent, reproducible preparation of survey data through:

- data import and configuration
- reverse scoring
- coding and range checks
- duplicate detection
- missing-data screening
- careless or low-effort response flags
- scale-score calculation
- Cronbach's alpha
- item diagnostics
- univariate and multivariate outlier screening
- distribution diagnostics
- correlations
- collinearity screening
- transparent decision log
- reproducible export

CSV, Excel, SPSS SAV, and RDS inputs are supported. The workflow produces a
screened dataset, checklist, decision log, diagnostic tables, and HTML report
without automatically deleting cases or items.

## Scope and limitations

This public edition focuses on data cleaning, data screening, and scale
diagnostics. It does not estimate CFA or SEM models.

SEMReadyR flags possible data-quality issues and does not replace methodological
judgment. CFA, SEM, higher-order measurement models, mediation, moderation,
path estimation, and automatic model modification are outside the scope of
this release.

## Live Demo

[Launch the live SEMReadyR Shiny app](https://jooyawong.shinyapps.io/semreadyr/).

This is the public online demonstration of SEMReadyR. Use only simulated or
de-identified data. Do not upload personally identifiable information,
confidential data, or sensitive unpublished data.

## Quick start

From a fresh clone, run the self-contained synthetic example:

```r
source("run_example.R")
```

The script generates synthetic inputs in a temporary directory and writes the
screening results to `outputs/quick-start/`.

To load the core functions for your own data:

```r
source("semreadyr-core.R")

results <- semready_run(
  data_path = "path/to/your_data.csv",
  config_path = "path/to/your_config_directory",
  output_dir = "outputs"
)

results$checklist
browseURL(results$report_path)
```

## Configuration files

The minimum required configuration is `constructs.csv`:

```csv
construct,item
MentoringQuality,MQ1
MentoringQuality,MQ2
SelfEfficacy,SE1
SelfEfficacy,SE2
```

Optional files:

- `value_ranges.csv`: `variable,min,max`
- `settings.csv`: `setting,value`
- `reverse_items.csv`: `item,min,max`
- `structural_paths.csv`: `outcome,predictor` for VIF screening only

A configuration can be supplied as a directory of CSV files, a ZIP containing
the CSV files, or an Excel workbook whose sheet names match the filenames.

## Installation

The CSV-only workflow uses base R. Optional import formats require:

```r
install.packages(c("readxl", "haven", "zip"))
```

## Repository contents

- `R/`: source functions
- `semreadyr-core.R`: ordered loader for the source functions
- `run_example.R`: self-contained synthetic example
- `CITATION.cff`: citation metadata
- `LICENSE`: MIT License

Repository: <https://github.com/jooyawong/data-cleaning-screening-r>

## Privacy

Do not upload personally identifiable or confidential data to a public web
demo. De-identify data before analysis and retain a protected read-only copy of
the original dataset.

## License

MIT License. See `LICENSE`.
