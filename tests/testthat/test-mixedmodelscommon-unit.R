context("Mixed Models Common -- Unit tests")

test_that(".rstanPlotScat computes finite axis breaks from df$x and df$y", {
  withr::local_options(lifecycle_verbosity = "quiet")
  withr::local_seed(1)
  val1 <- rnorm(20, mean = 5, sd = 2)
  val2 <- rnorm(20, mean = -3, sd = 1)
  plotData <- list(
    samp = data.frame(
      parameter = factor(rep(c("alpha", "beta"), each = 20), levels = c("alpha", "beta")),
      value     = c(val1, val2),
      chain     = factor(rep(1L, 40)),
      iteration = rep(seq_len(20), 2)
    )
  )

  expect_no_warning(plot <- jaspMixedModels:::.rstanPlotScat(plotData))
  xBreaks <- plot$scales$scales[[1]]$breaks
  yBreaks <- plot$scales$scales[[2]]$breaks
  expect_true(length(xBreaks) > 0 && all(is.finite(xBreaks)))
  expect_true(length(yBreaks) > 0 && all(is.finite(yBreaks)))
  expect_lte(min(xBreaks), min(val1))
  expect_gte(max(xBreaks), max(val1))
  expect_lte(min(yBreaks), min(val2))
  expect_gte(max(yBreaks), max(val2))
})

test_that(".mmPlot and .mmTrends unwrap Type II LMM full_model lists", {
  withr::local_options(lifecycle_verbosity = "quiet")
  withr::local_seed(1)
  withr::local_options(afex.lmer_function = "lmerTest", afex.set_data_arg = FALSE)
  data <- expand.grid(Worker = factor(1:6), Machine = factor(c("A", "B", "C")), rep = 1:3)
  data$x <- rnorm(nrow(data))
  data$y <- rnorm(nrow(data)) + as.numeric(data$Machine) + data$x
  model <- suppressMessages(suppressWarnings(
    afex::mixed(y ~ Machine * x + (1 | Worker), data = data, type = 2, method = "LRT", check_contrasts = FALSE)
  ))
  expect_true(is.list(model$full_model))
  expectedInner <- model$full_model[[length(model$full_model)]]

  seenPlotObject <- NULL
  seenTrendsObject <- NULL
  newStub <- function(...) {
    env <- new.env(parent = emptyenv())
    env$dependOn <- function(...) NULL
    env$addColumnInfo <- function(...) NULL
    env$addFootnote <- function(...) NULL
    env$addRows <- function(...) NULL
    env$setError <- function(msg) { env$error <- msg }
    env
  }
  testthat::local_mocked_bindings(
    createJaspPlot = newStub,
    createJaspTable = newStub,
    createJaspState = newStub,
    .package = "jaspMixedModels"
  )
  testthat::local_mocked_bindings(
    afex_plot = function(object, ...) {
      seenPlotObject <<- object
      list(means = data.frame(x = 1, y = 1, panel = 1, lower = 0, upper = 2),
           data  = data.frame(x = 1, y = 1, panel = 1))
    },
    .package = "afex"
  )
  testthat::local_mocked_bindings(
    emtrends = function(object, ...) {
      seenTrendsObject <<- object
      stop("stop after capturing object")
    },
    .package = "emmeans"
  )

  plotOptions <- list(
    dependent = "y", plotHorizontalAxis = "Machine", plotSeparateLines = character(),
    plotSeparatePlots = character(), plotLegendPosition = "right", plotBackgroundData = "Worker",
    plotLevelsByColor = TRUE, plotLevelsByShape = FALSE, plotLevelsByLinetype = FALSE,
    plotLevelsByFill = FALSE, plotBackgroundElement = "jitter", plotBackgroundColor = "none",
    plotJitterWidth = 0.1, plotJitterHeight = 0, plotDodge = 0.5, plotCiType = "model",
    plotCiLevel = 0.95, plotTransparency = 0.5, plotRelativeSizeData = 1,
    plotRelativeSizeText = 1, plotTheme = "jasp", plotEstimatesTable = FALSE
  )
  results <- new.env(parent = emptyenv())
  results$mmModel <- list(object = list(model = model))
  jaspMixedModels:::.mmPlot(results, data, plotOptions, type = "LMM")
  expect_identical(seenPlotObject, expectedInner)

  trendsOptions <- list(
    trendsVariables = list(list(variable = "Machine")),
    trendsTrendVariable = list(list(variable = "x")),
    trendsSd = 1, trendsDfEstimated = FALSE, trendsCiLevel = 0.95,
    trendsDf = "satterthwaite", trendsComparison = FALSE, trendsComparisonWith = 0,
    vovkSellke = FALSE, trendsContrast = FALSE
  )
  results <- new.env(parent = emptyenv())
  results$mmModel <- list(object = list(model = model))
  jaspMixedModels:::.mmTrends(results, data, trendsOptions, type = "LMM")
  expect_identical(seenTrendsObject, expectedInner)
})

test_that(".mmMarginalMeans and .mmTrends set lmerTest.limit instead of mmrTest.limit", {
  oldPbkr <- emmeans::get_emm_option("pbkrtest.limit")
  oldLmer <- emmeans::get_emm_option("lmerTest.limit")
  oldMmr  <- emmeans::get_emm_option("mmrTest.limit")
  withr::defer(emmeans::emm_options(pbkrtest.limit = oldPbkr, lmerTest.limit = oldLmer, mmrTest.limit = oldMmr))
  emmeans::emm_options(pbkrtest.limit = 3000, lmerTest.limit = 3000, mmrTest.limit = NULL)

  newStub <- function(...) {
    env <- new.env(parent = emptyenv())
    env$dependOn <- function(...) NULL
    env$addColumnInfo <- function(...) NULL
    env$addFootnote <- function(...) NULL
    env$addRows <- function(...) NULL
    env$setError <- function(msg) { env$error <- msg }
    env
  }
  testthat::local_mocked_bindings(
    createJaspTable = newStub,
    createJaspState = newStub,
    .package = "jaspMixedModels"
  )
  testthat::local_mocked_bindings(
    emmeans = function(...) stop("stop after emm_options"),
    emtrends = function(...) stop("stop after emm_options"),
    .package = "emmeans"
  )

  data <- data.frame(grp = factor(c("A", "B")), x = c(1, 2), y = c(1, 2))
  results <- new.env(parent = emptyenv())
  results$mmModel <- list(object = list(model = list(full_model = NULL)))

  emmOpts <- list(
    marginalMeansTerms = list(list(variable = "grp")),
    marginalMeansSd = 1, marginalMeansDfEstimated = TRUE,
    marginalMeansCiLevel = 0.95, marginalMeansDf = "satterthwaite",
    marginalMeansComparison = FALSE, marginalMeansComparisonWith = 0,
    marginalMeansContrast = FALSE, vovkSellke = FALSE
  )
  expect_error(jaspMixedModels:::.mmMarginalMeans(results, data, emmOpts, type = "LMM"), "stop after emm_options")
  expect_identical(emmeans::get_emm_option("pbkrtest.limit"), Inf)
  expect_identical(emmeans::get_emm_option("lmerTest.limit"), Inf)
  expect_null(emmeans::get_emm_option("mmrTest.limit"))

  emmeans::emm_options(pbkrtest.limit = 3000, lmerTest.limit = 3000, mmrTest.limit = NULL)
  trendsOpts <- list(
    trendsVariables = list(list(variable = "grp")),
    trendsTrendVariable = list(list(variable = "x")),
    trendsSd = 1, trendsDfEstimated = TRUE, trendsCiLevel = 0.95,
    trendsDf = "satterthwaite", trendsComparison = FALSE, trendsComparisonWith = 0,
    vovkSellke = FALSE, trendsContrast = FALSE
  )
  jaspMixedModels:::.mmTrends(results, data, trendsOpts, type = "LMM")
  expect_identical(emmeans::get_emm_option("pbkrtest.limit"), Inf)
  expect_identical(emmeans::get_emm_option("lmerTest.limit"), Inf)
  expect_null(emmeans::get_emm_option("mmrTest.limit"))
})

test_that(".mmTrends checks EMTresults rather than contrastsTrends for caching", {
  calls <- 0L
  newStub <- function(...) {
    env <- new.env(parent = emptyenv())
    env$dependOn <- function(...) NULL
    env$addColumnInfo <- function(...) NULL
    env$addFootnote <- function(...) NULL
    env$addRows <- function(...) NULL
    env$setError <- function(msg) { env$error <- msg }
    env
  }
  testthat::local_mocked_bindings(
    createJaspTable = newStub,
    createJaspState = newStub,
    .package = "jaspMixedModels"
  )
  testthat::local_mocked_bindings(
    emtrends = function(...) {
      calls <<- calls + 1L
      stop("emtrends invoked")
    },
    .package = "emmeans"
  )

  data <- data.frame(grp = factor(c("A", "B")), x = c(1, 2), y = c(1, 2))
  trendsOpts <- list(
    trendsVariables = list(list(variable = "grp")),
    trendsTrendVariable = list(list(variable = "x")),
    trendsSd = 1, trendsDfEstimated = FALSE, trendsCiLevel = 0.95,
    trendsDf = "satterthwaite", trendsComparison = FALSE, trendsComparisonWith = 0,
    vovkSellke = FALSE, trendsContrast = FALSE
  )

  # contrastsTrends present but EMTresults missing -> must still run emtrends
  results1 <- new.env(parent = emptyenv())
  results1$mmModel <- list(object = list(model = list(full_model = NULL)))
  results1$contrastsTrends <- list(dummy = TRUE)
  jaspMixedModels:::.mmTrends(results1, data, trendsOpts, type = "LMM")
  expect_identical(calls, 1L)

  # EMTresults present -> must return early without calling emtrends
  results2 <- new.env(parent = emptyenv())
  results2$mmModel <- list(object = list(model = list(full_model = NULL)))
  results2$EMTresults <- list(object = list())
  jaspMixedModels:::.mmTrends(results2, data, trendsOpts, type = "LMM")
  expect_identical(calls, 1L)
})

test_that(".mmParseContrastValue parses numeric expressions safely and .mmContrasts handles invalid inputs and footnotes once", {
  parseVal <- jaspMixedModels:::.mmParseContrastValue
  expect_identical(parseVal(1), 1)
  expect_identical(parseVal("-1"), -1)
  expect_identical(parseVal(" 1/2 "), 0.5)
  expect_equal(parseVal("-(1 + 1)/4"), -0.5)
  expect_equal(parseVal("1e-2"), 0.01)
  expect_identical(parseVal(""), NA_real_)
  expect_identical(parseVal(NA_character_), NA_real_)
  expect_identical(parseVal(NA_real_), NA_real_)
  expect_identical(parseVal("abc"), NA_real_)
  expect_identical(parseVal("1/0"), Inf)
  expect_identical(parseVal("stop('should not execute')"), NA_real_)
  expect_identical(parseVal("e"), NA_real_)

  footnoteCalls <- 0L
  lastError <- NULL
  newTable <- function(...) {
    env <- new.env(parent = emptyenv())
    env$dependOn <- function(...) NULL
    env$addColumnInfo <- function(...) NULL
    env$setColumnTitle <- function(...) NULL
    env$addRows <- function(...) NULL
    env$addFootnote <- function(...) { footnoteCalls <<- footnoteCalls + 1L }
    env$setError <- function(msg) { lastError <<- msg }
    env
  }
  testthat::local_mocked_bindings(
    createJaspTable = newTable,
    .package = "jaspMixedModels"
  )
  testthat::local_mocked_bindings(
    contrast = function(object, method, adjust = NULL) {
      data.frame(
        contrast = names(method),
        estimate = rep(1.0, length(method)),
        SE       = rep(0.5, length(method)),
        df       = rep(10.0, length(method)),
        t.ratio  = rep(2.0, length(method)),
        p.value  = rep(0.05, length(method))
      )
    },
    .package = "emmeans"
  )

  # Invalid contrast weight reports a clean error instead of evaluating arbitrary code
  resultsInvalid <- new.env(parent = emptyenv())
  resultsInvalid$EMMresults <- list(object = list(emm = NULL, emmTable = data.frame()))
  optsInvalid <- list(
    marginalMeansCiLevel = 0.95, vovkSellke = FALSE,
    marginalMeansPAdjustment = "holm",
    contrasts = list(
      list(isContrast = TRUE, name = "Bad", values = c("1", "stop('boom')", "-1"))
    )
  )
  jaspMixedModels:::.mmContrasts(resultsInvalid, optsInvalid, type = "LMM", what = "Means")
  expect_true(is.character(lastError) && grepl("Bad", lastError, fixed = TRUE))

  # Empty contrast list and all-zero fraction contrast are skipped; multiple valid contrasts add adjustment footnote once
  lastError <- NULL
  footnoteCalls <- 0L
  resultsValid <- new.env(parent = emptyenv())
  resultsValid$EMMresults <- list(object = list(emm = NULL, emmTable = data.frame()))
  optsValid <- list(
    marginalMeansCiLevel = 0.95, vovkSellke = FALSE,
    marginalMeansPAdjustment = "holm",
    contrasts = list(
      list(isContrast = TRUE, name = "Empty", values = list()),
      list(isContrast = TRUE, name = "Zero", values = c("0/2", "0", "0")),
      list(isContrast = TRUE, name = "C1", values = c("1/2", "-1/2", "0")),
      list(isContrast = TRUE, name = "C2", values = c("0", "1/2", "-1/2"))
    )
  )
  jaspMixedModels:::.mmContrasts(resultsValid, optsValid, type = "LMM", what = "Means")
  expect_null(lastError)
  expect_identical(footnoteCalls, 1L)
})

test_that(".mmFormatStanovaLevel formats interactions cleanly and .mmSummaryStanova does not overwrite varName", {
  fmt <- jaspMixedModels:::.mmFormatStanovaLevel
  sep <- jaspBase::interactionSymbol

  expect_identical(fmt("cond Control", "cond"), "Control")
  expect_identical(fmt("cond Control time Pre", "cond:time"), paste0("Control", sep, "Pre"))
  expect_identical(fmt("cond Group 1 time Pre Test", "cond:time"), paste0("Group 1", sep, "Pre Test"))
  expect_identical(fmt("cond Control, x2 M   ", "cond:x1:x2"), paste0("Control", sep, "M"))
  expect_identical(fmt("cond Control", "x:cond"), "Control")
  expect_identical(fmt("a cat b ab", "a:b"), paste0("cat", sep, "ab"))
  expect_identical(fmt("cond A cond2 B", "cond:cond2"), paste0("A", sep, "B"))

  # Verify .mmSummaryStanova keeps setting row$level even when row 1's level is literally "Intercept"
  fakeSummary <- list(
    cond = data.frame(
      Variable = c("cond Intercept", "cond Other"),
      Mean = c(1, 2), MAD_SD = c(0.1, 0.2),
      `2.5%` = c(0.8, 1.6), `50%` = c(1, 2), `97.5%` = c(1.2, 2.4),
      rhat = c(1, 1), ess_bulk = c(500, 500), ess_tail = c(500, 500),
      check.names = FALSE
    ),
    `cond:time` = data.frame(
      Variable = c("cond Control time Pre", "cond Treatment time Post"),
      Mean = c(1, 2), MAD_SD = c(0.1, 0.2),
      `2.5%` = c(0.8, 1.6), `50%` = c(1, 2), `97.5%` = c(1.2, 2.4),
      rhat = c(1, 1), ess_bulk = c(500, 500), ess_tail = c(500, 500),
      check.names = FALSE
    )
  )
  addedRows <- list()
  newTable <- function(title = "") {
    env <- new.env(parent = emptyenv())
    env$title <- title
    env$rows <- list()
    env$dependOn <- function(...) NULL
    env$addColumnInfo <- function(...) NULL
    env$addFootnote <- function(...) NULL
    env$addRows <- function(row) {
      env$rows[[length(env$rows) + 1L]] <<- row
      addedRows[[title]] <<- env$rows
    }
    env
  }
  testthat::local_mocked_bindings(
    createJaspContainer = newTable,
    createJaspTable = newTable,
    .package = "jaspMixedModels"
  )
  testthat::local_mocked_bindings(
    get_num_divergent = function(...) 0L,
    get_low_bfmi_chains = function(...) integer(0),
    get_num_max_treedepth = function(...) 0L,
    summary = function(...) list(summary = cbind(n_eff = 500, Rhat = 1)),
    .package = "rstan"
  )

  fakeModel <- structure(list(stanfit = NULL), class = "fakeStanovaForTest")
  registerS3method("summary", "fakeStanovaForTest", function(object, ...) fakeSummary)
  results <- new.env(parent = emptyenv())
  results$mmModel <- list(object = list(model = fakeModel))
  results$nMissing <- list(object = 0L)
  opts <- list(ciLevel = 0.95, estimateType = "marginalMeans", randomVariables = "id", mcmcChains = 2)
  jaspMixedModels:::.mmSummaryStanova(results, data.frame(), opts, type = "BLMM")

  expect_identical(vapply(addedRows[["cond (marginal means)"]], `[[`, character(1), "level"),
                   c("Intercept", "Other"))
  expect_identical(vapply(addedRows[[paste0("cond", sep, "time (marginal means)")]], `[[`, character(1), "level"),
                   c(paste0("Control", sep, "Pre"), paste0("Treatment", sep, "Post")))
})
