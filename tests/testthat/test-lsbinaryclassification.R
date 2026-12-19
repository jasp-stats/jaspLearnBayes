context("Learn Bayes - Binary Classification")

# Point estimates ----
options <- jaspTools::analysisOptions("LSbinaryclassification")
options$introductoryText   <- FALSE
options$inputType   <- "pointEstimates"
options$prevalence  <- 0.1
options$sensitivity <- 0.8
options$specificity <- 0.8

options$probabilityPositivePlot                                 <- TRUE
options$iconPlot                                                <- TRUE
options$rocPlot                                                 <- TRUE
options$testCharacteristicsPlot                                 <- TRUE
options$predictiveValuesByPrevalence                            <- TRUE
options$alluvialPlot                                            <- TRUE
options$signalDetectionPlot                                     <- TRUE
options$estimatesPlot                                           <- TRUE
options$estimatesPlotPrevalence                                 <- TRUE
options$estimatesPlotSensitivity                                <- TRUE
options$estimatesPlotSpecificity                                <- TRUE
options$estimatesPlotTruePositive                               <- TRUE
options$estimatesPlotTrueNegative                               <- TRUE
options$estimatesPlotFalsePositive                              <- TRUE
options$estimatesPlotFalseNegative                              <- TRUE
options$estimatesPlotPositivePredictiveValue                    <- TRUE
options$estimatesPlotNegativePredictiveValue                    <- TRUE
options$estimatesPlotFalseDiscoveryRate                         <- TRUE
options$estimatesPlotFalseOmissionRate                          <- TRUE
options$estimatesPlotFalsePositiveRate                          <- TRUE
options$estimatesPlotFalseNegativeRate                          <- TRUE
options$estimatesPlotAccuracy                                   <- TRUE

options$statistics                    <- FALSE
options$confusionMatrix               <- TRUE
options$confusionMatrixAdditionalInfo <- TRUE
options$confusionMatrixType           <- "both"

options$colorTruePositive <- "darkgreen"
options$colorFalseNegative <- "red"
options$colorFalsePositive <- "darkorange"
options$colorTrueNegative <- "steelblue"

set.seed(1)
results <- jaspTools::runAnalysis(name    = "LSbinaryclassification",
                                  dataset = "binaryClassification.csv",
                                  options = options)

test_that("Alluvial plot matches", {
  testthat::skip_on_os(c("windows", "linux")) # see https://github.com/jasp-stats/jaspLearnBayes/pull/120
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_alluvialPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "alluvial-plot", dir="LSbinaryclassification")
})

test_that("Estimates plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_estimatesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "estimates", dir="LSbinaryclassification")
})

test_that("Icon plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_iconPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal_plots_fixed_labels(testPlot, "icon-plot")
})

test_that("Probability positive plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_probabilityPositivePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-positive", dir="LSbinaryclassification")
})

test_that("Receiving Operating Characteristic Curve plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_rocPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "receiving-operating-characteristic-curve", dir="LSbinaryclassification")
})

test_that("Signal detection plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_signalDetectionPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal_plots_fixed_labels(testPlot, "signal-detection")
})

test_that("Test characteristics plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_testCharacteristicsPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "test-characteristics", dir="LSbinaryclassification")
})

test_that("PPV and NPV by prevalence plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_predictiveValuesByPrevalence"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "ppv-and-npv-by-prevalence", dir="LSbinaryclassification")
})

test_that("Confusion matrix table results match", {
  table <- results[["results"]][["tables"]][["collection"]][["tables_confusionMatrix"]]
  jaspTools::expect_snapshot_table(table, "confusion-matrix")
})


# Using data ----
options <- jaspTools::analysisOptions("LSbinaryclassification")
options$introductoryText <- FALSE
options$inputType <- "data"
options$marker    <- "marker"
options$labels    <- "condition"
options$threshold <- "0"
options$priorPrevalenceAlpha  <- 1
options$priorPrevalenceBeta   <- 9
options$priorSensitivityAlpha <- 8
options$priorSensitivityBeta  <- 2
options$priorSpecificityAlpha <- 8
options$priorSpecificityBeta  <- 2

options$probabilityPositivePlot                 <- TRUE
options$iconPlot                                <- FALSE
options$rocPlot                                 <- TRUE
options$testCharacteristicsPlot                 <- TRUE
options$predictiveValuesByPrevalence            <- TRUE
options$alluvialPlot                            <- TRUE
options$signalDetectionPlot                     <- TRUE
options$estimatesPlot                           <- TRUE
options$estimatesPlotPrevalence                 <- TRUE
options$estimatesPlotSensitivity                <- TRUE
options$estimatesPlotSpecificity                <- TRUE
options$estimatesPlotTruePositive               <- TRUE
options$estimatesPlotTrueNegative               <- TRUE
options$estimatesPlotFalsePositive              <- TRUE
options$estimatesPlotFalseNegative              <- TRUE
options$estimatesPlotPositivePredictiveValue    <- TRUE
options$estimatesPlotNegativePredictiveValue    <- TRUE
options$estimatesPlotFalseDiscoveryRate         <- TRUE
options$estimatesPlotFalseOmissionRate          <- TRUE
options$estimatesPlotFalsePositiveRate          <- TRUE
options$estimatesPlotFalseNegativeRate          <- TRUE
options$estimatesPlotAccuracy                   <- TRUE
options$plotEstimatesType <- "interval"

options$statistics                    <- TRUE
options$confusionMatrix               <- TRUE
options$confusionMatrixAdditionalInfo <- TRUE
options$confusionMatrixType           <- "both"

options$colorTruePositive <- "darkgreen"
options$colorFalseNegative <- "red"
options$colorFalsePositive <- "darkorange"
options$colorTrueNegative <- "steelblue"

options$samples <- 1e4
options$burnin <- 500
options$thinning <- 1
options$chains <- 4

options$varyingThresholdSamples <- 1e3
options$varyingThresholdBurnin <- 500
options$varyingThresholdThinning <- 1
options$varyingThresholdChains <- 2

options$setSeed <- TRUE
options$seed <- 1
options(BINARY_CLASSIFICATION_SAMPLES = normalizePath(testthat::test_path("bc-data-samples.Rds")))
options(BINARY_CLASSIFICATION_SUMMARY_BY_THRESHOLD = normalizePath(testthat::test_path("bc-data-summary-by-threshold.Rds")))
set.seed(1)
# temporarily replace functions that rely on JAGS to avoid seed issues
testthat::with_mocked_bindings(
  results <- jaspTools::runAnalysis(name    = "LSbinaryclassification",
                                    dataset = "binaryClassification.csv",
                                    options = options),
  .bcSamplesByThreshold = .bcLoadSamplesByThreshold,
  .bcRunJags = .bcLoadRunJags,
  # in principle .package should be NULL, but since jaspTools::runAnalysis installs the module we gotta do it this way
  .package = "jaspLearnBayes"
)

test_that("Alluvial plot matches", {
  testthat::skip_on_os(c("windows", "linux")) # see https://github.com/jasp-stats/jaspLearnBayes/pull/120
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_alluvialPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "alluvial-plot-data", dir="LSbinaryclassification")
})

test_that("Estimates plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_estimatesPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "estimates-data", dir="LSbinaryclassification")
})

test_that("Probability positive plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_probabilityPositivePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-positive-data", dir="LSbinaryclassification")
})


test_that("Receiving Operating Characteristic Curve plot matches", {
  testthat::skip_on_os(c("linux")) # fails on linux, no idea why
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_rocPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "receiving-operating-characteristic-curve-data", dir="LSbinaryclassification")
})



test_that("Signal detection plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_signalDetectionPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  expect_equal_plots_fixed_labels(testPlot, "signal-detection-data")
})

test_that("Test characteristics plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_testCharacteristicsPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "test-characteristics-data", dir="LSbinaryclassification")
})

test_that("PPV and NPV by prevalence plot matches", {
  plotName <- results[["results"]][["plots"]][["collection"]][["plots_predictiveValuesByPrevalence"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "ppv-and-npv-by-prevalence-data", dir="LSbinaryclassification")
})

test_that("Confusion Matrix table results match", {
  table <- results[["results"]][["tables"]][["collection"]][["tables_confusionMatrix"]]
  jaspTools::expect_snapshot_table(table, "confusion-matrix-2")
})

test_that("Statistics table results match", {
  table <- results[["results"]][["tables"]][["collection"]][["tables_statistics"]]
  jaspTools::expect_snapshot_table(table, "statistics")
})

# Errors ----
test_that("Analysis handles errors", {
  set.seed(1)
  data <- data.frame(bin = factor(sample(1:2, 100, TRUE)), three = factor(sample(1:3, 100, TRUE)))
  data$marker <- rnorm(100, as.numeric(data$bin))
  data$badMarker <- 1-data$marker
  data$miss99 <- NA
  data$miss99[1] <- data$marker[1]

  # More than two levels
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "three"
  options$marker <- "marker"

  options$colorTruePositive <- "darkgreen"
  options$colorFalseNegative <- "red"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"

  options$samples <- 1e4
  options$burnin <- 500
  options$thinning <- 1
  options$chains <- 4

  options$varyingThresholdSamples <- 1e3
  options$varyingThresholdBurnin <- 500
  options$varyingThresholdThinning <- 1
  options$varyingThresholdChains <- 2

  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "The 'Positive condition (binary)' variable must have two levels!")

  # Less than one observation per level
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "bin"
  options$marker <- "miss99"

  options$colorTruePositive <- "darkgreen"
  options$colorFalseNegative <- "red"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"


  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "Each condition needs at least one observation.")

  # Bad group means
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "bin"
  options$marker <- "badMarker"

  options$colorTruePositive <- "darkgreen"
  options$colorFalseNegative <- "red"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"


  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "Mean of marker in positive condition (2) needs to be larger than the mean of marker in negative condition (1).")

  # Bad colors
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "bin"
  options$marker <- "badMarker"

  options$colorTruePositive <- "darkgree"
  options$colorFalseNegative <- "ref"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"

  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "Some of the specified colors are not valid colors.")

  # All illegal prior parameters
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "bin"
  options$marker <- "badMarker"

  options$colorTruePositive <- "darkgree"
  options$colorFalseNegative <- "red"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"

  options$priorPrevalenceAlpha  <- 0
  options$priorPrevalenceBeta   <- 0
  options$priorSensitivityAlpha <- 0
  options$priorSensitivityBeta  <- 0
  options$priorSpecificityAlpha <- 0
  options$priorSpecificityBeta  <- 0

  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "JAGS requires strictly positive parameters for Beta priors. Set {\u03B1, \u03B2} > 0 for the prior distributions of Prevalence, Sensitivity, and Specificity.")

  # Some illegal prior parameters
  options <- jaspTools::analysisOptions("LSbinaryclassification")
  options$inputType <- "data"
  options$labels <- "bin"
  options$marker <- "badMarker"

  options$colorTruePositive <- "darkgree"
  options$colorFalseNegative <- "red"
  options$colorFalsePositive <- "darkorange"
  options$colorTrueNegative <- "steelblue"

  options$priorPrevalenceAlpha  <- 1
  options$priorPrevalenceBeta   <- 1
  options$priorSensitivityAlpha <- 1
  options$priorSensitivityBeta  <- 0
  options$priorSpecificityAlpha <- 1
  options$priorSpecificityBeta  <- 0

  results <- jaspTools::runAnalysis("LSbinaryclassification", data, options)

  testthat::expect_true(results[["results"]][["error"]])
  testthat::expect_identical(results[["results"]][["errorMessage"]],
                             "JAGS requires strictly positive parameters for Beta priors. Set {\u03B1, \u03B2} > 0 for the prior distributions of Prevalence, Sensitivity, and Specificity.")

})

test_that(".bcTexts provides notation and interpretation for all statistics", {
  statNames <- names(jaspLearnBayes:::.bcTexts("statistic"))
  expect_setequal(names(jaspLearnBayes:::.bcTexts("notation")), statNames)
  expect_setequal(names(jaspLearnBayes:::.bcTexts("interpretation")), statNames)
  expect_false(anyNA(jaspLearnBayes:::.bcTexts("notation")[statNames]))
  expect_false(anyNA(jaspLearnBayes:::.bcTexts("interpretation")[statNames]))
})

test_that(".bcFillPlotROC uses prevalence rather than sensitivity", {
  summary <- data.frame(
    variable = c("prevalence", "sensitivity", "specificity", "falsePositiveRate"),
    estimate = c(0.1, 0.8, 0.8, 0.2),
    stringsAsFactors = FALSE
  )
  opts <- jaspTools::analysisOptions("LSbinaryclassification")
  opts$ci <- FALSE
  opts$inputType <- "pointEstimates"

  captured <- NULL
  testthat::with_mocked_bindings(
    jaspLearnBayes:::.bcFillPlotROC.default(NULL, summary, NULL, opts),
    .bcVaryingThreshold = function(prevalence, sensitivity, specificity) {
      captured <<- list(prevalence = prevalence, sensitivity = sensitivity, specificity = specificity)
      data.frame(falsePositiveRate = c(0, 1), sensitivity = c(0, 1))
    },
    .package = "jaspLearnBayes"
  )
  expect_equal(captured$prevalence, 0.1)
  expect_equal(captured$sensitivity, 0.8)
  expect_equal(captured$specificity, 0.8)
})

test_that("Rare-event icon plot uses merged rectangles matching the serpentine grid", {
  outs <- factor(c("True positive", "False positive", "False negative", "True negative"),
                 levels = c("False negative", "True positive", "True negative", "False positive"))
  counts <- c(13L, 25L, 2L, 60L)
  xside <- 10L
  yside <- 10L
  rects <- jaspLearnBayes:::.bcIconPlotRects(counts, outs, xside, yside)
  expect_lte(nrow(rects), 12L)

  # Expand merged rectangles back into integer grid cells and verify exact equality.
  expanded <- do.call(rbind, lapply(seq_len(nrow(rects)), function(i) {
    xs <- seq(rects$xmin[i] + 0.5, rects$xmax[i] - 0.5)
    ys <- seq(rects$ymin[i] + 0.5, rects$ymax[i] - 0.5)
    grid <- expand.grid(x = as.integer(xs), y = as.integer(ys), KEEP.OUT.ATTRS = FALSE)
    grid$outcome <- rects$outcome[i]
    grid
  }))
  expected <- data.frame(
    x = rep(c(1:xside, xside:1), times = yside / 2L),
    y = rep(seq_len(yside), each = xside),
    outcome = rep(outs, counts)
  )
  expanded <- expanded[order(expanded$y, expanded$x), ]
  expected <- expected[order(expected$y, expected$x), ]
  rownames(expanded) <- rownames(expected) <- NULL
  expect_equal(expanded, expected)

  opts <- jaspTools::analysisOptions("LSbinaryclassification")
  opts$colorTruePositive <- "darkgreen"
  opts$colorFalseNegative <- "red"
  opts$colorFalsePositive <- "darkorange"
  opts$colorTrueNegative <- "steelblue"

  for (est in list(c(0.008, 0.198, 0.002, 0.792), c(0.00008, 0.1999, 0.00002, 0.8000))) {
    summaryRare <- data.frame(
      variable = c("truePositive", "falsePositive", "falseNegative", "trueNegative"),
      estimate = est,
      stringsAsFactors = FALSE
    )
    p <- jaspLearnBayes:::.bcFillPlotIconPlot.default(NULL, summaryRare, NULL, opts)
    expect_true(inherits(p$layers[[1]]$geom, "GeomRect"))
    expect_lte(nrow(p$data), 12L)
    expect_no_error(ggplot2::ggplot_build(p))
  }
})
