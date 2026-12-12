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
  jaspTools::expect_equal_plots(testPlot, "icon-plot", dir="LSbinaryclassification")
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
  jaspTools::expect_equal_plots(testPlot, "signal-detection", dir="LSbinaryclassification")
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
  jaspTools::expect_equal_plots(testPlot, "signal-detection-data", dir="LSbinaryclassification")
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
