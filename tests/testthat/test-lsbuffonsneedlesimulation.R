context("Learn Bayes - Buffon's Needle Simulation")

## default settings
options <- jaspTools::analysisOptions("LSBuffonsneedlesimulation")
options$numberOfThrows                   <- 100
options$priorAlpha                       <- 1
options$priorBeta                        <- 1
options$lengthToDistanceProportion       <- 80
options$ciLevel                          <- 0.95
options$min                              <- 3
options$max                              <- 3.2
options$highlight                        <- TRUE
options$needlePlot                       <- TRUE
options$priorPosteriorProportion         <- TRUE
options$priorPosteriorPi                 <- TRUE
options$needlePlotCrossingNeedlesColored <- TRUE
options$priorPosteriorPiCi               <- TRUE
options$priorPosteriorProportionLegend   <- TRUE
options$priorPosteriorProportionCi                   <- TRUE
options$priorPosteriorPiLegend           <- TRUE

set.seed(1)
dataset <- NULL
results <- jaspTools::runAnalysis("LSBuffonsneedlesimulation", dataset, options) #, makeTests = TRUE)

test_that("Needle Plot matches", {
  plotName <- results[["results"]][["needlePlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "needle-plot")
})

test_that("Implied Prior and Posterior for pi plot matches", {
  plotName <- results[["results"]][["piDistPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "implied-prior-and-posterior-for-pi")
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

test_that("The implied interval and mass include the selected beta prior", {
  # With 48 crosses in 100 tosses, a Beta(3, 7) prior gives Beta(51, 59).
  options$priorAlpha <- 3
  options$priorBeta <- 7
  posterior <- jaspLearnBayes:::.buffonsNeedlePosterior(48, options)
  expect_equal(pbeta(posterior$proportion, 51, 59), c(.025, .5, .975))
  expect_equal(pbeta(1.6 / posterior$pi, 51, 59), c(.975, .5, .025))
  expect_equal(posterior$mass, integrate(dbeta, 1.6 / 3.2, 1.6 / 3, 51, 59)$value)
})
