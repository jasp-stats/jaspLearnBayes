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

test_that("Manipulation summary table and CI annotations include the selected beta prior", {
  opts <- options
  opts$numberOfCrosses <- 48
  opts$numberOfThrows <- 100
  opts$priorAlpha <- 3
  opts$priorBeta <- 7
  res <- jaspTools::runAnalysis("LSBuffonsneedlemanipulation", NULL, opts)

  row <- res[["results"]][["summaryTable"]][["data"]][[1]]
  ratio <- 2 * opts$lengthToDistanceProportion / 100
  expectedPi <- ratio / rev(qbeta(c(.025, .5, .975), 51, 59))
  expectedProp <- round(qbeta(c(.025, .975), 51, 59), 2)
  expect_equal(c(row$lowerCI, row$Median, row$upperCI), expectedPi)
  expect_equal(row$Mass, pbeta(ratio / 3, 51, 59) - pbeta(ratio / 3.2, 51, 59))

  propPlot <- res[["state"]][["figures"]][[res[["results"]][["propDistPlot"]][["data"]]]][["obj"]]
  propText <- Filter(function(l) inherits(l$geom, "GeomText"), propPlot$layers)[[1]]
  expect_equal(propText$aes_params$label, sprintf("95%% CI: [%s, %s]", expectedProp[1], expectedProp[2]))

  piPlot <- res[["state"]][["figures"]][[res[["results"]][["piDistPlot"]][["data"]]]][["obj"]]
  piText <- Filter(function(l) inherits(l$geom, "GeomText"), piPlot$layers)[[1]]
  expect_equal(piText$aes_params$label, sprintf("95%% CI: [%s, %s]", round(expectedPi[1], 2), round(expectedPi[3], 2)))
})
