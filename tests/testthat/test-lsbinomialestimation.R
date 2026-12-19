context("Learn Bayes - Binomial Estimation")

### output for all default settings (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- TRUE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- TRUE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "stacked"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "overlying"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mean"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- TRUE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models Spike", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.5", type = "spike", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Beta", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.5", type = "beta", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Sequential Updating Plot matches", {
    plotName <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_plotsIterative"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-plot-2-default-3", dir="LSbinomialestimation")
  })

  test_that("Sequential Interval Updating Plot matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequantial-interval-plot-3-default-4", dir="LSbinomialestimation")
  })

  test_that("Updating Table results match", {
    table <- results[["results"]][["containerIterativeUpdating"]][["collection"]][["containerIterativeUpdating_estimatesSequentialTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-beta-1-updating")
  })

  test_that("Posterior Plots matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "posterior-plot-5-default-5", dir="LSbinomialestimation")
  })

  test_that("Prior Plots matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prior-plot-6-default-6", dir="LSbinomialestimation")
  })

  test_that("Predictions Plots matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "predictions-plot-7-default-7", dir="LSbinomialestimation")
  })

  test_that("Predictions Table results match", {
    table <- results[["results"]][["containerPredictions"]][["collection"]][["containerPredictions_predictionsTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-beta-1-predictions")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-beta-1-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-beta-1-data-summary")
  })
}
### more options vol. 1 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- TRUE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "median"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "HPD"
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "stacked"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- TRUE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "stacked"
  options$posteriorPredictionSummaryTable <- TRUE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)



  test_that("Sequential Updating plot matches", {
    plotName <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_plotsIterative"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-plot-2-vol1-3", dir="LSbinomialestimation")
  })

  test_that("Sequential Updating Table results match", {
    table <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_tableIterative"]]
    # Models Beta intervals: 95% HPD of the beta(2 + successes, 2 + failures) posterior, worked out from the
    # equal density of its two ends with uniroot()
    jaspTools::expect_snapshot_table(table, "vol-1-spike-beta-2-sequential-updating")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol1-3", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol1-4", dir="LSbinomialestimation")
  })

  test_that("Sequential Interval Updating Table results match", {
    table <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_tableIterativeInterval"]]
    jaspTools::expect_snapshot_table(table, "vol-1-spike-beta-2-sequential-interval-updating")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    expect_equal_plots_fixed_labels(testPlot, "models-beta-vol1-5")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    expect_equal_plots_fixed_labels(testPlot, "models-point-vol1-6")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol1-7", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol1-8", dir="LSbinomialestimation")
  })

  test_that("Predictions plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "predictions-plot-11-vol1-9", dir="LSbinomialestimation")
  })

  test_that("Predictions table results match", {
    table <- results[["results"]][["containerPredictions"]][["collection"]][["containerPredictions_predictionsTable"]]
    jaspTools::expect_snapshot_table(table, "vol-1-spike-beta-2-predictions")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-1-spike-beta-2-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-1-spike-beta-2-data-summary")
  })
}
### more options vol. 2 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "median"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "HPD"
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- TRUE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "individual"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerIterativeStacked"]][["collection"]][["containerIterativeStacked_plotsIterative"]][["collection"]][["containerIterativeStacked_plotsIterative_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol2-1", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerIterativeStacked"]][["collection"]][["containerIterativeStacked_plotsIterative"]][["collection"]][["containerIterativeStacked_plotsIterative_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol2-2", dir="LSbinomialestimation")
  })

  test_that("Sequential Interval plot matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-interval-plot-2-vol2-3", dir="LSbinomialestimation")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    expect_equal_plots_fixed_labels(testPlot, "models-beta-vol2-4")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    expect_equal_plots_fixed_labels(testPlot, "models-point-vol2-5")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol2-6", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol2-7", dir="LSbinomialestimation")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol2-8", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol2-9", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-2-spike-beta-3-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-2-spike-beta-3-data-summary")
  })
}
### more options vol. 3 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mode"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "support"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "individual"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point",betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Sequantial Updating plot matches", {
    plotName <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_plotsIterative"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "titleless-plot-0-vol3-1", dir="LSbinomialestimation")
  })

  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol3-2", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol3-3", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-3-spike-beta-4-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-3-spike-beta-4-data-summary")
  })
}
### more options vol. 4 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mode"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "support"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- TRUE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "median"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "HPD"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "individual"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol4-1", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol4-2", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-4-spike-beta-5-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-4-spike-beta-5-data-summary")
  })
}
### more options vol. 5 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mode"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "support"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- TRUE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "median"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "HPD"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "individual"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Models Beta plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Beta"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-beta-vol5-1", dir="LSbinomialestimation")
  })

  test_that("Models Point plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot_Models Point"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "models-point-vol5-2", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-5-spike-beta-6-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-5-spike-beta-6-data-summary")
  })
}
### more options vol. 6 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mode"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "support"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- TRUE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "HPD"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- TRUE
  options$posteriorPredictionDistributionPlotType <- "stacked"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Prediction plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prediction-plot-0-vol6-1", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-6-spike-beta-7-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-6-spike-beta-7-data-summary")
  })
}
### more options vol. 7 (spike + beta)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mode"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "support"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.25
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorDistributionPlotIndividualCiType <- "support"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- TRUE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- TRUE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mode"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "HPD"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.8
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- TRUE
  options$priorDistributionPlotIndividualPointEstimateType <- "median"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 10
  options$posteriorPredictionDistributionPlotAsSampleProportion <- TRUE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mode"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.3", type = "spike", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Prediction plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prediction-plot-0-vol7-1", dir="LSbinomialestimation")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "vol-7-spike-beta-8-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "vol-7-spike-beta-8-data-summary")
  })
}
### output for all default settings (spike only)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- TRUE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "stacked"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "overlying"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "median"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- TRUE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models Spike", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.5", type = "spike", value = "", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Sequential Updating plot matches", {
    plotName <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_plotsIterative"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-plot-1-spike-1", dir="LSbinomialestimation")
  })

  test_that("Sequential Interval Updating  matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequantial-interval-plot-2-spike-2", dir="LSbinomialestimation")
  })

  test_that("Posterior plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "posterior-plot-3-spike-3", dir="LSbinomialestimation")
  })

  test_that("Prior plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prior-plot-4-spike-4", dir="LSbinomialestimation")
  })

  test_that("Predictions plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prediction-plot-5-spike-5", dir="LSbinomialestimation")
  })

  test_that("Predictions Summary table results match", {
    table <- results[["results"]][["containerPredictions"]][["collection"]][["containerPredictions_predictionsTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-only-9-predictions-summary")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-only-9-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-spike-only-9-data-summary")
  })
}
### output for all default settings (beta only)
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "variable"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- TRUE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- "1"
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- "0"
  options$dataCountsFailures <- 0
  options$dataCountsSuccesses <- 0
  options$posteriorDistributionPloPriorDistribution <- TRUE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- TRUE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- TRUE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "stacked"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- TRUE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "overlying"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mode"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- TRUE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "median"
  options$models <- list(list(name = "Models Beta", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- "contBinom"
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)



  test_that("Sequential Updating plot matches", {
    plotName <- results[["results"]][["containerIterativeOverlying"]][["collection"]][["containerIterativeOverlying_plotsIterative"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-plot-1-beta-2", dir="LSbinomialestimation")
  })

  test_that("Sequential Interval Updating plot matches", {
    plotName <- results[["results"]][["containerIterativeInterval"]][["collection"]][["containerIterativeInterval_sequentialAnalysisIntervalEstimatePlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "sequential-interval-plot-2-beta-3", dir="LSbinomialestimation")
  })

  test_that("Posterior plot matches", {
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "posterior-plot-3-beta-4", dir="LSbinomialestimation")
  })

  test_that("Prior plot matches", {
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "prior-plot-4-beta-5", dir="LSbinomialestimation")
  })

  test_that("Predictions plot matches", {
    plotName <- results[["results"]][["containerPredictionPlots"]][["collection"]][["containerPredictionPlots_posteriorPredictionDistributionPlot"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(testPlot, "predictions-plot-5-beta-6", dir="LSbinomialestimation")
  })

  test_that("Predictions Summary table results match", {
    table <- results[["results"]][["containerPredictions"]][["collection"]][["containerPredictions_predictionsTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-beta-only-10-predictions-summary")
  })

  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-beta-only-10-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "default-settings-beta-only-10-data-summary")
  })
}
### different input types
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "counts"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- FALSE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- list()
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- list()
  options$dataCountsFailures <- 6
  options$dataCountsSuccesses <- 3
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "overlying"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- FALSE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "overlying"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mean"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models 1", betaPriorAlpha = "1", betaPriorBeta = "1", spikePoint = "0.5",
                              type = "spike", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 2", betaPriorAlpha = "1", betaPriorBeta = "1", spikePoint = "0.5",
                              type = "beta", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- ""
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)
  test_that("Count input estimates table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "different-input-types-11-count-input-estimates")
  })
}
{
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "sequence"
  options$dataSequenceSequenceOfObservations <- "1;0;0,10,1,1,0 ,1 ,
1
"
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- FALSE
  options$dataSequenceFailures <- "0"
  options$dataVariableFailures <- list()
  options$dataSequenceSuccesses <- "1"
  options$dataVariableSuccesses <- list()
  options$dataCountsFailures <- 6
  options$dataCountsSuccesses <- 3
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- TRUE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- FALSE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "overlying"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- FALSE
  options$priorDistributionPlot <- FALSE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- FALSE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "overlying"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mean"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models 1", betaPriorAlpha = "1", betaPriorBeta = "1", spikePoint = "0.5",
                              type = "spike", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 2", betaPriorAlpha = "1", betaPriorBeta = "1", spikePoint = "0.5",
                              type = "beta", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- ""
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)


  test_that("Estimation Summary table results match", {
    table <- results[["results"]][["estimatesContainer"]][["collection"]][["estimatesContainer_estimatesTable"]]
    jaspTools::expect_snapshot_table(table, "sequence-input-12-estimation-summary")
  })

  test_that("Data Summary table results match", {
    table <- results[["results"]][["summaryContainer"]][["collection"]][["summaryContainer_summaryTable"]]
    jaspTools::expect_snapshot_table(table, "sequence-input-12-data-summary")
  })
}
### credible intervals that contain no point of the plotted density (jasp-stats/INTERNAL-jasp#1293)
{
  # the 95% central interval of the beta(0.5, 50000) prior lies below .001, the first point of the plotted density,
  # and the 95% central interval of the beta(5005000 + 3, 4995000 + 6) posterior lies between the points .500 and .501
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "counts"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- FALSE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- list()
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- list()
  options$dataCountsFailures <- 6
  options$dataCountsSuccesses <- 3
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "central"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- FALSE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "central"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mean"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models 1", betaPriorAlpha = "5005000", betaPriorBeta = "4995000",
                              spikePoint = "0.5", type = "beta", value = "", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 2", betaPriorAlpha = "0.5", betaPriorBeta = "50000",
                              spikePoint = "0.5", type = "beta", value = "2", truncationLower = 0, truncationUpper = 1))
  options$dataVariableSelected <- ""
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)

  # the interval bar is the first segment layer of the plot and the shaded interval its polygon layer
  getLayerData <- function(plot, geom) Filter(function(l) inherits(l$geom, geom), plot$layers)[[1]]$data

  test_that("Prior plot shades a central interval below the first point of the plotted density", {
    # central interval of the beta(0.5, 50000) prior
    ci <- qbeta(c(.025, .975), 0.5, 50000)
    plotName <- results[["results"]][["containerPlotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior"]][["collection"]][["containerPlotsPrior_plotsPrior_Models 2"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    interval <- getLayerData(testPlot, "GeomSegment")
    expect_equal(c(interval$xStart, interval$xEnd), ci)
    expect_equal(range(getLayerData(testPlot, "GeomPolygon")$x), ci)
  })

  test_that("Posterior plot shades a central interval between two points of the plotted density", {
    # central interval of the beta(5005000 + 3, 4995000 + 6) posterior; the plotted density at x is
    # (pbeta(x + .001) - pbeta(x - .001)) / .002, so at the interval ends the shading takes the straight line between .500 and .501
    a <- 5005003
    b <- 4995006
    ci <- qbeta(c(.025, .975), a, b)
    line <- (pbeta(c(.500, .501) + .001, a, b) - pbeta(c(.500, .501) - .001, a, b)) / .002
    height <- line[1] + (ci - .500) / .001 * (line[2] - line[1])
    plotName <- results[["results"]][["containerPlotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior"]][["collection"]][["containerPlotsPosterior_plotsPosterior_Models 1"]][["data"]]
    testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    shade <- getLayerData(testPlot, "GeomPolygon")
    expect_equal(shade$x, rep(ci, each = 2))
    expect_equal(shade$y, c(0, height, 0), tolerance = 1e-6)
  })
}
### HPD intervals from the quantile function instead of the .001 grid of the plotted density
{
  # 95% HPD intervals of the priors and of the posteriors after 3 successes and 6 failures
  options <- analysisOptions("LSbinomialestimation")
  options$colorPalette <- "colorblind"
  options$dataSummary <- TRUE
  options$dataInputType <- "counts"
  options$dataSequenceSequenceOfObservations <- ""
  options$sequentialAnalysisPosteriorUpdatingTable <- FALSE
  options$introductoryText <- FALSE
  options$dataSequenceFailures <- list()
  options$dataVariableFailures <- list()
  options$dataSequenceSuccesses <- list()
  options$dataVariableSuccesses <- list()
  options$dataCountsFailures <- 6
  options$dataCountsSuccesses <- 3
  options$posteriorDistributionPloPriorDistribution <- FALSE
  options$posteriorDistributionPlotObservedProportion <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiBf <- 1
  options$sequentialAnalysisPointEstimatePlotCiMass <- 0.95
  options$sequentialAnalysisPointEstimatePlotType <- "mean"
  options$sequentialAnalysisPointEstimatePlotCi <- FALSE
  options$sequentialAnalysisPointEstimatePlotCiType <- "central"
  options$sequentialAnalysisIntervalEstimatePlot <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotLower <- 0.25
  options$sequentialAnalysisIntervalEstimatePlotType <- "overlying"
  options$sequentialAnalysisIntervalEstimatePlotUpdatingTable <- FALSE
  options$sequentialAnalysisIntervalEstimatePlotUpper <- 0.75
  options$sequentialAnalysisPointEstimatePlot <- FALSE
  options$sequentialAnalysisStackedDistributionsPlot <- FALSE
  options$sequentialAnalysisPointEstimatePlotUpdatingTable <- FALSE
  options$posteriorDistributionPlot <- TRUE
  options$posteriorDistributionPlotIndividualCiBf <- 1
  options$posteriorDistributionPlotIndividualCiMass <- 0.95
  options$posteriorDistributionPlotIndividualCi <- TRUE
  options$posteriorDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorDistributionPlotIndividualCiType <- "HPD"
  options$posteriorDistributionPlotIndividualCiLower <- 0.25
  options$posteriorDistributionPlotType <- "individual"
  options$posteriorDistributionPlotIndividualCiUpper <- 0.75
  options$posteriorPredictionDistributionPlotIndividualCi <- FALSE
  options$posteriorPredictionDistributionPlotIndividualCiMass <- 0.95
  options$posteriorPredictionDistributionPlotIndividualPointEstimate <- FALSE
  options$posteriorPredictionDistributionPlotIndividualPointEstimateType <- "mean"
  options$posteriorPredictionDistributionPlotIndividualCiLower <- 0
  options$posteriorPredictionDistributionPlotIndividualCiType <- "central"
  options$posteriorPredictionDistributionPlotIndividualCiUpper <- 1
  options$posteriorPredictionDistributionPlot <- FALSE
  options$priorDistributionPlot <- TRUE
  options$priorDistributionPlotIndividualCiMass <- 0.95
  options$priorDistributionPlotIndividualCi <- TRUE
  options$priorDistributionPlotIndividualPointEstimate <- FALSE
  options$priorDistributionPlotIndividualPointEstimateType <- "mean"
  options$priorDistributionPlotIndividualCiType <- "HPD"
  options$priorDistributionPlotIndividualCiLower <- 0.25
  options$priorDistributionPlotType <- "individual"
  options$priorDistributionPlotIndividualCiUpper <- 0.75
  options$priorAndPosteriorPointEstimate <- "mean"
  options$posteriorPredictionNumberOfFutureTrials <- 1
  options$posteriorPredictionDistributionPlotAsSampleProportion <- FALSE
  options$posteriorPredictionDistributionPlotType <- "overlying"
  options$posteriorPredictionSummaryTable <- FALSE
  options$posteriorPredictionDistributionPlotPredictionsTable <- FALSE
  options$posteriorPredictionSummaryTablePointEstimate <- "mean"
  options$models <- list(list(name = "Models 1", betaPriorAlpha = "0.5", betaPriorBeta = "50000",
                              spikePoint = "0.5", type = "beta", value = "1", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 2", betaPriorAlpha = "2", betaPriorBeta = "2",
                              spikePoint = "0.5", type = "beta", value = "2", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 3", betaPriorAlpha = "0.5", betaPriorBeta = "0.5",
                              spikePoint = "0.5", type = "beta", value = "3", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 4", betaPriorAlpha = "3", betaPriorBeta = "4",
                              spikePoint = "0.5", type = "beta", value = "4", truncationLower = 0.2, truncationUpper = 0.6),
                         list(name = "Models 5", betaPriorAlpha = "0.001", betaPriorBeta = "0.001",
                              spikePoint = "0.5", type = "beta", value = "5", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 6", betaPriorAlpha = "8", betaPriorBeta = "85",
                              spikePoint = "0.5", type = "beta", value = "6", truncationLower = 0.47, truncationUpper = 1),
                         list(name = "Models 7", betaPriorAlpha = "1e20", betaPriorBeta = "0.5",
                              spikePoint = "0.5", type = "beta", value = "7", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 8", betaPriorAlpha = "0.5", betaPriorBeta = "0.999999",
                              spikePoint = "0.5", type = "beta", value = "8", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models 9", betaPriorAlpha = "3", betaPriorBeta = "1e13",
                              spikePoint = "0.5", type = "beta", value = "9", truncationLower = 0, truncationUpper = 1),
                         list(name = "Models Point", betaPriorAlpha = "1", betaPriorBeta = "1",
                              spikePoint = "0.5", type = "spike", value = "10", truncationLower = 0, truncationUpper = 1))
  set.seed(1)
  results <- jaspTools::runAnalysis("LSbinomialestimation", "debug.csv", options)

  getPlot <- function(type, model) {
    container <- paste0("containerPlots", type)
    plotName  <- results[["results"]][[container]][["collection"]][[paste0(container, "_plots", type)]][["collection"]][[paste0(container, "_plots", type, "_", model)]][["data"]]
    return(results[["state"]][["figures"]][[plotName]][["obj"]])
  }
  getInterval <- function(type, model) {
    testPlot <- getPlot(type, model)
    interval  <- Filter(function(l) inherits(l$geom, "GeomSegment"), testPlot$layers)[[1]]$data
    return(c(interval$xStart, interval$xEnd))
  }
  getPriorIntervalLabel <- function(model) {
    testPlot <- getPlot("Prior", model)
    return(Filter(function(l) inherits(l$geom, "GeomText"), testPlot$layers)[[1]]$data$label)
  }
  # one-peaked (truncated) beta: the 95% interval whose two ends have the same density, found with uniroot()
  equalDensityHPD <- function(a, b, lower = 0, upper = 1) {
    C1  <- pbeta(lower, a, b)
    C2  <- pbeta(upper, a, b)
    end <- function(l) qbeta(pbeta(l, a, b) + .95 * (C2 - C1), a, b)
    l   <- uniroot(function(l) dbeta(l, a, b, log = TRUE) - dbeta(end(l), a, b, log = TRUE),
                   c(lower, qbeta(C1 + .05 * (C2 - C1), a, b)), tol = 1e-12)$root
    return(c(l, end(l)))
  }

  test_that("HPD interval of a falling beta density starts at 0 and ends at its 95% quantile", {
    # beta(0.5, 50000) prior: the density falls throughout, so the HPD interval is [0, qbeta(.95)] = [0, 3.8e-5]
    expect_equal(getInterval("Prior", "Models 1"), c(0, qbeta(.95, 0.5, 50000)))
  })

  test_that("HPD interval of a one-peaked beta density has the same density at both ends", {
    # beta(2 + 3, 2 + 6) posterior
    expect_equal(getInterval("Posterior", "Models 2"), equalDensityHPD(5, 8))
  })

  test_that("HPD interval of a beta(0.5, 0.5) density leaves out the middle 5%", {
    # symmetric density with its highest points at 0 and 1: [0, qbeta(.475)] and [qbeta(.525), 1]
    interval <- getInterval("Prior", "Models 3")
    expect_equal(interval, c(0, qbeta(.525, 0.5, 0.5), qbeta(.475, 0.5, 0.5), 1))
  })

  test_that("HPD interval of a truncated beta density has the same density at both ends", {
    # beta(3, 4) prior truncated to [0.2, 0.6]
    expect_equal(getInterval("Prior", "Models 4"), equalDensityHPD(3, 4, 0.2, 0.6))
  })

  test_that("HPD interval of a beta(0.001, 0.001) density keeps both parts", {
    # symmetric density with almost all its mass next to 0 and 1: [0, qbeta(.475)] and [qbeta(.525), 1], where
    # qbeta(.475) = 5.3e-23 and qbeta(.525) is 1 in double precision
    interval <- getInterval("Prior", "Models 5")
    expect_equal(interval, c(0, 1, qbeta(.475, 0.001, 0.001), 1))
    expect_equal(pbeta(interval[3], 0.001, 0.001), .475)
    expect_match(getPriorIntervalLabel("Models 5"), "[0.000, 0.000] and [1.000, 1.000]", fixed = TRUE)
  })

  test_that("HPD interval of a spike prior is labeled with one value", {
    expect_match(getPriorIntervalLabel("Models Point"), "' [0.500] '", fixed = TRUE)
  })

  test_that("HPD interval of a beta posterior truncated far in its upper tail starts at the lower bound", {
    # beta(8 + 3, 85 + 6) posterior truncated to [0.47, 1], which holds a mass of 9e-16: the density falls throughout
    # the range (mode 0.1), so the 95% interval is [0.47, x] with 5% of that mass above x, from the upper tail
    massAbove <- pbeta(0.47, 11, 91, lower.tail = FALSE)
    expect_equal(getInterval("Posterior", "Models 6"), c(0.47, qbeta(.05 * massAbove, 11, 91, lower.tail = FALSE)))
  })

  test_that("HPD interval of a beta density with a shape parameter above 1e15 comes from the grid as before", {
    # beta(1e20, 0.5) prior: qbeta() and pbeta() are not accurate for such shapes, so the interval is the one of the
    # grid of the plotted density, whose last point below 1 is 0.9995
    expect_equal(getInterval("Prior", "Models 7"), c(0.9995, 1))
  })

  test_that("HPD interval of a beta density leaves out a part with almost no mass", {
    # beta(0.5, 0.999999) prior: the density is also highest next to 1, but the part of the HPD set there holds a mass
    # far below the smallest double, so the 95% interval is [0, qbeta(.95)]
    expect_equal(getInterval("Prior", "Models 8"), c(0, qbeta(.95, 0.5, 0.999999)))
  })

  test_that("HPD interval of a beta density with a very large shape parameter matches the gamma limit", {
    # beta(3, 1e13) prior: 1e13 x is close to a gamma(3) variable (relative error about 1e-12), so 1e13 times the 95%
    # interval is the gamma(3) HPD interval, whose two ends have the same gamma density, found with uniroot(); the
    # interval is scaled up because expect_equal() compares values below its tolerance in absolute terms
    end <- function(p) qgamma(p + .95, 3)
    p   <- uniroot(function(p) dgamma(qgamma(p, 3), 3, log = TRUE) - dgamma(end(p), 3, log = TRUE),
                   c(1e-10, .05 - 1e-10), tol = 1e-14)$root
    expect_equal(getInterval("Prior", "Models 9") * 1e13, c(qgamma(p, 3), end(p)))
  })
}

test_that(".evaluatePriors validates truncation bounds and reports the model name", {
  runWithBounds <- function(lower, upper) {
    opts <- jaspTools::analysisOptions("LSbinomialestimation")
    opts$dataInputType <- "counts"
    opts$dataCountsSuccesses <- 3
    opts$dataCountsFailures <- 2
    opts$models <- list(list(
      name = "Model A", type = "beta",
      betaPriorAlpha = "1", betaPriorBeta = "1",
      spikePoint = "0.5",
      truncationLower = lower, truncationUpper = upper
    ))
    jaspTools::runAnalysis("LSbinomialestimation", NULL, opts)
  }

  resUpper <- runWithBounds("0", "1.5")
  expect_true(resUpper[["results"]][["error"]])
  expect_identical(resUpper[["results"]][["errorMessage"]],
                   "The truncation range for model/hypothesis 'Model A' must be within [0, 1] interval.")

  resLower <- runWithBounds("1.5", "1")
  expect_true(resLower[["results"]][["error"]])
  expect_identical(resLower[["results"]][["errorMessage"]],
                   "The truncation range for model/hypothesis 'Model A' must be within [0, 1] interval.")

  resOrder <- runWithBounds("0.8", "0.2")
  expect_true(resOrder[["results"]][["error"]])
  expect_identical(resOrder[["results"]][["errorMessage"]],
                   "The lower truncation limit for model/hypothesis 'Model A' must be less than or equal to the upper truncation limit.")

  valid <- jaspLearnBayes:::.evaluatePriors(list(list(
    name = "Model A", type = "beta",
    betaPriorAlpha = "1", betaPriorBeta = "1",
    truncationLower = "0.2", truncationUpper = "0.2"
  )), "binEst")
  expect_equal(valid[[1]]$truncationLower, 0.2)
  expect_equal(valid[[1]]$truncationUpper, 0.2)
})
