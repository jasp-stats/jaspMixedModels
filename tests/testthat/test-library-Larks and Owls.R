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

  table <- results[["results"]][["ANOVAsummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(1, "Sleep", 0.000238028249063972, 13.5042145974344, 2, "Chronotype",
     0.0287579328829713, 7.09768324687047, 1, "TimeOfDay", 0.101821925962753,
     2.67677214302921, 2, "Chronotype<unicode><unicode><unicode>TimeOfDay",
     8.15168944103982e-08, 32.6449110896056))

  table <- results[["results"]][["EMMsummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Morning", "Morning", 14.0490866218235, 11.4625367410051, 1, 1.45850363809652,
     17.2192979064941, "Intermediate", "Morning", 17.8559629966794,
     15.7813247518368, 2, 1.12522193415675, 20.203336510243, "Evening",
     "Morning", 23.0130834963019, 20.2441283017607, 3, 1.50524899963796,
     26.1607713660707, "Morning", "Evening", 19.6991511644507, 16.1975399470061,
     4, 1.96709861552528, 23.9577465386408, "Intermediate", "Evening",
     17.3972790527184, 15.3418855517792, 5, 1.11599481889463, 19.7280391263937,
     "Evening", "Evening", 19.888713608896, 17.5312143638432, 6,
     1.28030310131194, 22.5632361117264))

  table <- results[["results"]][["contrastsMeans"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Contrast 1", "<unicode>", 5.6500645426272, 3.07779314389431,
     1.66899355013517e-05, 1.31240748249592, 4.30511454558455, 8.22233594136009,
     "Contrast 2", "<unicode>", -0.458683943961073, -2.03253073881959,
     0.567854293265076, 0.802997813874552, -0.571214436746563, 1.11516285089745,
     "Contrast 3", "<unicode>", -3.12436988740588, -5.09078012082561,
     0.00184489661933618, 1.00328896292509, -3.11412763706357, -1.15795965398616,
     "Contrast 4", "<unicode>", 7.64855505580008, 1.08508769539961,
     0.0223721309514, 3.34876937136206, 2.28398979075981, 14.2120224162005,
     "Contrast 5", "<unicode>", 9.15355931892359, 1.01348415960481,
     0.0275250271039504, 4.15317588666254, 2.20399028808754, 17.2936344782424,
     "Contrast 6", "<unicode>", -6.10874848658828, -9.08954890128113,
     5.9023313105767e-05, 1.52084448398288, -4.01668188360081, -3.12794807189542,
     "Contrast 7", "<unicode>", -8.77443443003309, -11.9552394953863,
     6.4205916365127e-08, 1.6228895481973, -5.40667381817801, -5.5936293646799
    ))

  plotName <- results[["results"]][["plots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_plot")

})

