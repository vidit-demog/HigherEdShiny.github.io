# Continuing Education Among Scientists & Engineers

Dashboards exploring continuing-education patterns among U.S. scientists and engineers, built on
IPUMS Higher Ed microdata (SESTAT National Survey of College Graduates, Survey of Doctorate
Recipients, and National Survey of Recent College Graduates, 2010 and 2013, over 223,000
respondents).

## Live sites

- Home / static dashboard: https://vidit-demog.github.io/HigherEdShiny.github.io/
- Interactive R Shiny app: https://vidit-demog.shinyapps.io/Continuing_Education_Among_Scientists_and_Engineers/

## What's in this repo

- `index.html`, `about.html`, `dashboard.html`: the static site (plain HTML/CSS/JS, Chart.js for
  the charts). Served directly by GitHub Pages, no build step.
- `app.R`: the R Shiny version. Same filters and underlying data, rendered with ggplot2 and made
  interactive with ggiraph, hosted on shinyapps.io.

## Data

Data comes from [IPUMS Higher Ed](https://highered.ipums.org). Per IPUMS's terms of use, the raw
extract files are not redistributed in this repo. To reproduce this project, register for a free
account at highered.ipums.org and build an extract with the following variables: PERSONID, YEAR,
WEIGHT, SAMPLE, SURID, ACFPT, ACDRG, NACEDMG, ACADV, ACCAR, ACCHG, ACINT, ACLIC, ACOTP, ACSKL,
ACCCEP, for the 2010 and 2013 SESTAT NSCG/SDR/NSRCG samples.

## Running the Shiny app locally

```r
install.packages(c("shiny", "bslib", "ipumsr", "dplyr", "tidyr", "forcats",
                    "ggplot2", "scales", "haven", "stringr", "ggiraph"))
```

Place your own `highered_00001.xml` (DDI) and `highered_00001.dat.gz` (data) next to `app.R`,
then run:

```r
shiny::runApp()
```

## Citation

Data source: Minnesota Population Center. IPUMS Higher Ed: Version 1.0 [dataset]. Minneapolis,
MN: University of Minnesota, 2016. https://doi.org/10.18128/D100.V1.0

Built by Vidit Tripathi.
