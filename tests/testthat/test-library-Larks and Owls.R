context("Library: Larks and Owls")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in inst/examples/.

test_that("MixedModelsGLMM results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Larks and Owls.jasp")
  if (!file.exists(jaspFile)) # the tests run on the installed module (covr): inst/examples is examples there
    jaspFile <- system.file("examples", "Larks and Owls.jasp", package = "jaspMixedModels")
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
    list(1, "Sleep", 0.00023802759312517, 13.5042197686359, 2, "Chronotype",
     0.0287581354046195, 7.09766916234389, 1, "TimeOfDay", 0.101821747648071,
     2.67677493131214, 2, "Chronotype<unicode><unicode><unicode>TimeOfDay",
     8.1516909267373e-08, 32.6449107250928))

  table <- results[["results"]][["EMMsummary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Morning", "Morning", 14.0509975069996, 11.4679452251782, 1, 1.45629521447705,
     17.2158592550864, "Intermediate", "Morning", 17.8561818856954,
     15.7843305754057, 2, 1.12361232988629, 20.1999844093382, "Evening",
     "Morning", 23.0122562341969, 20.2463808758062, 3, 1.50346644483238,
     26.1559801841496, "Morning", "Evening", 19.7011609618681, 16.2035518076844,
     4, 1.96459466428814, 23.9537447006753, "Intermediate", "Evening",
     17.3976449570148, 15.3451363105676, 5, 1.11432435633455, 19.7246895644649,
     "Evening", "Evening", 19.8880938333248, 17.5329915762118, 6,
     1.27891838222134, 22.5595429395964))

  table <- results[["results"]][["contrastsMeans"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list("Contrast 1", "<unicode>", 5.65016345486856, 3.08870856433384,
     1.53663796243471e-05, 1.30688875445628, 4.32336986266231, 8.21161834540328,
     "Contrast 2", "<unicode>", -0.458536928680534, -2.02523454725302,
     0.566213406243784, 0.799350207927494, -0.573637091894178, 1.10816068989196,
     "Contrast 3", "<unicode>", -3.12416240087208, -5.08263540438296,
     0.00176875948580394, 0.999239281414893, -3.12654081857987, -1.16568939736121,
     "Contrast 4", "<unicode>", 7.6465232248115, 1.08834210627714,
     0.0222997212949533, 3.34607225962541, 2.28522357902322, 14.2047043433459,
     "Contrast 5", "<unicode>", 9.14819159865398, 1.01488469325207,
     0.0274870322089245, 4.14972263243427, 2.20453085879804, 17.2814985040559,
     "Contrast 6", "<unicode>", -6.1087003835491, -9.07670210420756,
     5.48420991309864e-05, 1.51431441805548, -4.03397095788947, -3.14069866289063,
     "Contrast 7", "<unicode>", -8.77432585574065, -11.9419891344698,
     5.66587854873234e-08, 1.61618443181368, -5.4290374805146, -5.60666257701151
    ))

  plotName <- results[["results"]][["plots"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_plot")

})

