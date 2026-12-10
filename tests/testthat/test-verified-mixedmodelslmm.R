context("Linear Mixed Models -- Verification project")

## Testing standard LMM ---

options <- jaspTools::analysisOptions("MixedModelsLMM")
options$contrasts <- list(list(isContrast=TRUE, levels=list(), name="Contrast 1", values=list()))
options$bootstrap_samples <- 500
options$dependent <- "rt"
options$modelSummary <- TRUE

options$fixedEffects <- list(list(components="task"),
                             list(components="stimulus"),
                             list(components=c("task", "stimulus")))
options$includeIntercept <- TRUE
options$factorContrast <- "sum"
options$fixedVariables <- c("task", "stimulus")
options$testMethod <- "satterthwaite"

# Probably not necessary
options$plotTransparency <- 0.7
options$plotdodge <- 0.3
options$plotElementWidth <- 1
options$plotJitterHeight <- 0
options$plotJitterWidth <- 0.1
options$plotLegendPosition <- "none"
options$plotRelativeSizeData <- 1
options$plotRelativeSizeText <- 1.5
options$plotBackgroundData <- "id"
options$plotBackgroundColor <- "darkgrey"
options$plotCiType <- "model"
options$plotCiLevel <- 0.95
options$plotEstimatesTable <- FALSE
options$plotBackgroundElement <- "jitter"
options$plotLevelsByColor <- FALSE
options$plotLevelsByFill <- FALSE
options$plotLevelsByLinetype <- TRUE
options$plotLevelsByShape <- TRUE
options$plotSeparatePlots <- list()
options$plotTheme <- "jasp"
options$plotSeparateLines <- list()
options$plotHorizontalAxis <- list()

options$vovkSellke <- FALSE

randomComponents <- list(list(randomSlopes=TRUE, value="Intercept"),
                         list(randomSlopes=FALSE, value="task"),
                         list(randomSlopes=TRUE, value="stimulus"),
                         list(randomSlopes=FALSE, value=c("task", "stimulus"))
)


options$randomEffects <- list(list(correlations=TRUE, randomComponents=randomComponents, value="id"))
options$randomVariables <- "id"
options$seed <- 1
options$setSeed <- FALSE
options$fixedEffectEstimate <- TRUE
options$randomEffectEstimate <- FALSE
options$varianceCorrelationEstimate <- FALSE
options$interceptTest <- FALSE
options$trendsTrendVariable <- list()
options$trendsContrasts <- list(list(isContrast=TRUE, levels=list(), name="Contrast 1", values=list()))
options$type <- "3"

results <- jaspTools::runAnalysis("MixedModelsLMM", "LMM.csv", options)

# The macOS LMM fit differs slightly in the ANOVA and fixed-effect tables.
macOSColumnTolerances <- function(columns) {
  if (Sys.info()[["sysname"]] == "Darwin")
    stats::setNames(rep(list(list(atol = 1e-5, rtol = 0)), length(columns)), columns)
}

# Main table

# https://jasp-stats.github.io/jasp-verification-project/mixed-models.html
test_that("ANOVA Summary table results match R, SPSS, SAS, Minitab", {
  resultTable <- results$results$ANOVAsummary
  jaspTools::expect_snapshot_table(resultTable, "anova-summary-table-results-match-r-spss-sas-minitab",
    columns = macOSColumnTolerances(c("stat", "pval")))
})

# Model summary

# https://jasp-stats.github.io/jasp-verification-project/mixed-models.html
test_that("Model Summary table results match R, SPSS, SAS, Minitab", {
  resultTable <- results$results$fitSummary$collection$fitSummary_modelSummary
  jaspTools::expect_snapshot_table(resultTable, "model-summary-table-results-match-r-spss-sas-minitab")
})

# Sample sizes table

# https://jasp-stats.github.io/jasp-verification-project/mixed-models.html
test_that("Sample sizes table results match R, SPSS, SAS, Minitab", {
  resultTable <- results$results$fitSummary$collection$fitSummary_fitSizes
  jaspTools::expect_snapshot_table(resultTable, "sample-sizes-table-results-match-r-spss-sas-minitab")
})


# https://jasp-stats.github.io/jasp-verification-project/mixed-models.html
test_that("Fixed effects estimates results match R, SPSS, SAS, Minitab", {
  resultTable <- results$results$FEsummary
  jaspTools::expect_snapshot_table(resultTable, "fixed-effects-estimates-results-match-r-spss-sas-minitab",
    columns = macOSColumnTolerances(c("estimate", "se", "df", "stat", "pval")))
})
