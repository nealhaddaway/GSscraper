# GSscraper <img src="inst/extdata/GSscraper_hex.png" align="right" width="15%"/>

This package contains a suite of functions to scrape search results from Google Scholar by using a function that pauses before downloading each page of results to avoid IP blocking. It then scrapes relevant citation information and produces a data frame and optionally a RIS file.

## Requirements

- R 4.0 or newer
- RStudio or another R development environment
- Internet access
- The packages used by the package and Shiny app

## Installation

Install `devtools` and all required packages:

```r
install.packages("devtools")

install.packages(c(
  "shiny", "RCurl", "purrr", "dplyr", "shinyjs", "shinyWidgets",
  "textclean", "stringi", "magrittr", "zen4R", "shinyalert",
  "shinybusy", "strex", "mgsub", "rcrossref", "stringr", "tibble",
  "tm", "xml2"
))

devtools::install_github("hrbrmstr/cfhttr")
```

## Run the Shiny app

The quickest way to run the published version is:

```r
shiny::runGitHub(
  "GSscraper",
  "nealhaddaway",
  subdir = "inst/shiny-examples/GSscraper"
)
```

## Run a local clone

```sh
git clone https://github.com/nealhaddaway/GSscraper.git
cd GSscraper
```

Then, in R:

```r
devtools::install_local(".")
shiny::runApp("inst/shiny-examples/GSscraper")
```

Alternatively, open `GSscraper.Rproj` in RStudio and run `app.R` from the `inst/shiny-examples/GSscraper` directory.

## Package installation

To install GSscraper directly from GitHub:

```r
devtools::install_github("nealhaddaway/GSscraper")
```

## Troubleshooting

- If an R package cannot be installed, update R and RStudio and retry in a clean R session.
- If `cfhttr` fails to install, make sure Git is available and `devtools` is installed.
- Google Scholar may temporarily block repeated requests. Increase the download delay in the app and solve the CAPTCHA before retrying.
- A blank or incomplete table may indicate that Google Scholar returned a CAPTCHA or an access error.
- Publishing to Zenodo requires a valid Zenodo account and API configuration in the app.
