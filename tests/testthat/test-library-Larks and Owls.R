context("Library: Larks and Owls")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

libraryExamplePath <- function(filename) {
  path <- testthat::test_path("..", "..", "inst", "examples", filename)
  if (file.exists(path))
    return(path)

  system.file("examples", filename, package = "jaspMixedModels", mustWork = TRUE)
}

test_that("MixedModelsGLMM results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- libraryExamplePath("Larks and Owls.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspMixedModels::MixedModelsGLMM(
          data = NULL,
          version = "0.96.4",
          formula = MWCount ~ Chronotype * TimeOfDay + Sleep + (1 | Subject),
          contrasts = list(list(isContrast = FALSE, levels = list("1", "2", "3", "4", "5", "6"), name = "Chronotype", values = list("Morning", "Intermediate", "Evening", "Morning", "Intermediate", "Evening")), list(isContrast = FALSE, levels = list("1", "2", "3", "4", "5", "6"), name = "TimeOfDay", values = list("Morning", "Morning", "Morning", "Evening", "Evening", "Evening")), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 1", values = list(-1, 0, 0, 1, 0, 0)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 2", values = list(0, -1, 0, 0, 1, 0)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 3", values = list(0, 0, -1, 0, 0, 1)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 4", values = list(0, -1, 1, 0, -1, 1)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 5", values = list(-1, 0, 1, -1, 0, 1)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 6", values = list(1, -1, 0, -1, 1, 0)), list(isContrast = TRUE, levels = list("1", "2", "3", "4", "5", "6"), name = "Contrast 7", values = list(1, 0, -1, -1, 0, 1))),
          family = "poisson",
          link = "log",
          marginalMeansContrast = TRUE,
          marginalMeansPAdjustment = "none",
          marginalMeansTerms = ~ Chronotype + TimeOfDay,
          plotBackgroundData = ~ Subject,
          plotHorizontalAxis = ~ TimeOfDay,
          plotLegendPosition = "right",
          plotLevelsByColor = TRUE,
          plotLevelsByLinetype = FALSE,
          plotSeparateLines = ~ Chronotype,
          trendsContrasts = list(list(isContrast = TRUE, levels = list(), name = "Contrast 1", values = list()))))

  snapshotTableNode <- results[["results"]][["ANOVAsummary"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "anova-summary")

  snapshotTableNode <- results[["results"]][["EMMsummary"]]
  table <- snapshotTableNode[["data"]]
  # The fitted covariance matrix varies slightly across platforms.
  jaspTools::expect_snapshot_table(snapshotTableNode, "estimated-marginal-means",
    columns = list(se = list(rtol = 1e-6), lowerCI = list(rtol = 2e-7), upperCI = list(rtol = 2e-7)))

  snapshotTableNode <- results[["results"]][["contrastsMeans"]]
  table <- snapshotTableNode[["data"]]
  jaspTools::expect_snapshot_table(snapshotTableNode, "contrasts-means",
    columns = list(se = list(rtol = 1e-6), stat = list(rtol = 1e-6), pval = list(rtol = 5e-6),
                   lowerCI = list(atol = 5e-6), upperCI = list(atol = 5e-6)))

  plotName <- results[["results"]][["plots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_plot")

})

