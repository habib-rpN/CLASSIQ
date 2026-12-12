# CLASSIQ v1.0

**Classical Item, Attenuation, and Score-Equating Interactive Suite**

`CLASSIQ` is an open-source, code-free R Shiny application providing a unified psychometric environment for dichotomous Classical Test Theory (CTT) item and distractor calibration, conditional standard error of measurement (CSEM) profiling, Spearman-Brown test-length prophecy, true-score attenuation correction, and test equating method comparison.

## Live Hosted Application
- Launch directly in browser: `https://USERNAME_ANDA.shinyapps.io/CLASSIQ/`

## Local Installation & Execution
Requires R >= 4.0.0. Install dependencies and run locally:
```r
install.packages(c("shiny", "shinydashboard", "DT", "plotly", "ggplot2", "CTT", "psych", "equate", "dplyr", "tidyr", "readxl", "writexl"))
shiny::runApp()