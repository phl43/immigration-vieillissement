# replication package

This folder contains the code and public input data needed to rerun the project, except for the restricted French census microdata distributed through Progedo.

## contents

- `src/`: the three R scripts used in the project
- `data/external/`: public local input files used by the France model
- `data/RP/2019/` and `data/RP/2020/`: placeholders for the missing RP microdata
- `results/`: output folder created and overwritten by the orchestrator

## missing restricted data

The France model needs the RP2019 and RP2020 microdata files, which are not included here because Progedo terms do not allow public redistribution.

Put the missing `.sav` files in the following folders, keeping the original filenames:

- `data/RP/2019/`: files matching `^rp19indreg.*\\.sav$`
- `data/RP/2020/`: files matching `^rp20indreg.*\\.sav$`

In the working version of the project, the files are:

- `data/RP/2019/rp19indreg1.sav`
- `data/RP/2019/rp19indreg2.sav`
- `data/RP/2019/rp19indreg3.sav`
- `data/RP/2019/rp19indreg4.sav`
- `data/RP/2019/rp19indreg5.sav`
- `data/RP/2019/rp19indreg6.sav`
- `data/RP/2020/rp20indreg1.sav`
- `data/RP/2020/rp20indreg2.sav`
- `data/RP/2020/rp20indreg3.sav`
- `data/RP/2020/rp20indreg4.sav`
- `data/RP/2020/rp20indreg5.sav`
- `data/RP/2020/rp20indreg6.sav`

## software requirements

- R
- an internet connection
- either `pdflatex` or the R package `tinytex` to build `model_parameter_estimation_documentation.pdf`

Install the R packages used by the scripts before running:

```r
install.packages(c(
  "countrycode",
  "dplyr",
  "eurostat",
  "furrr",
  "future",
  "ggplot2",
  "haven",
  "purrr",
  "readr",
  "readxl",
  "scales",
  "stringr",
  "tidyr"
))
```

## how to replicate the results

From the root of this `replication_package` folder, run:

```sh
Rscript src/oasr_projection_orchestrator.R
```

The script:

- sources the France and Europe model scripts from `src/`
- uses the local files in `data/external/`
- downloads the Eurostat, ONS, and Destatis inputs needed by the multi-country model at run time
- clears previous files in `results/` before writing new outputs
- writes figure files to `results/`
- writes chart-data tables to `results/csv/`
- rewrites `model_parameter_estimation_documentation.tex` and `model_parameter_estimation_documentation.pdf` in the package root

## note on reproducibility

Because some multi-country inputs are downloaded at run time from Eurostat, ONS, and Destatis, rerunning the code later may reflect revisions to those upstream sources unless you manually cache and freeze them.
