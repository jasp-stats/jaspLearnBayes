context("Learn Bayes - Buffon's Needle Manipulation")

## default settings
options <- jaspTools::analysisOptions("LSBuffonsneedlemanipulation")
options$numberOfCrosses                <- 10
options$numberOfThrows                 <- 100
options$priorAlpha                     <- 1
options$priorBeta                      <- 1
options$lengthToDistanceProportion     <- 80
options$ciLevel                        <- 0.95
options$min                            <- 3
options$max                            <- 3.2
options$highlight                      <- TRUE
options$priorPosteriorProportion       <- TRUE
options$priorPosteriorProportionLegend <- TRUE
options$priorPosteriorPiCi             <- TRUE
options$priorPosteriorProportionLegend <- TRUE
options$priorPosteriorProportionCi                 <- TRUE
options$priorPosteriorPiLegend         <- TRUE

set.seed(1)
dataset <- NULL
results <- jaspTools::runAnalysis("LSBuffonsneedlemanipulation", dataset, options)#, makeTests = TRUE)


test_that("Implied Prior and Posterior for π plot matches", {
  plotName <- results[["results"]][["piDistPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "implied-prior-and-posterior-for-π")
})

test_that("Prior and Posterior for Proportion of Crosses plot matches", {
  plotName <- results[["results"]][["propDistPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "prior-and-posterior-for-proportion-of-crosses")
})

test_that("Summary Table results match", {
  table <- results[["results"]][["summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary")
})
