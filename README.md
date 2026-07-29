# Data Cleaning and Screening in R

**SEMReadyR Open-Source Core**

SEMReadyR is an open-source R workflow for cleaning and screening questionnaire
and survey data before advanced statistical modelling.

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

## Quick start

```r
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
invisible(lapply(r_files, source))

results <- semready_run(
  data_path = "inst/example/example_data.csv",
  config_path = "inst/example/config",
  output_dir = "outputs"
)

results$checklist
browseURL(results$report_path)
```

You may also run:

```r
source("run_example.R")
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
- `inst/example/`: synthetic example data and configuration
- `tests/`: basic tests
- `run_example.R`: one-command example
- `CITATION.cff`: citation metadata
- `LICENSE`: MIT License

Repository: <https://github.com/jooyawong/data-cleaning-screening-r>

## Privacy

Do not upload personally identifiable or confidential data to a public web
demo. De-identify data before analysis and retain a protected read-only copy of
the original dataset.

## License

MIT License. See `LICENSE`.
