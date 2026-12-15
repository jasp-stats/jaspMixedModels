source("renv/activate.R")

# renv 1.3.1 can test-load forecast before vctrs when ggplot2 comes from cache.
# Remove once CI uses a renv release containing rstudio/renv#2451.
if (identical(Sys.getenv("GITHUB_ACTIONS"), "true") && identical(Sys.info()[["sysname"]], "Linux"))
  options(install.opts.forecast = "--no-test-load")
