context("Learn Bayes - Game of Skill")

playerTable <- function(...) {
  players <- list(...)
  Map(function(index, values) {
    list(levels = c("Prior skill parameter", "Points gained"), name = paste("", index), values = values)
  }, seq_along(players), players)
}

## two players
options <- jaspTools::analysisOptions("LSgameofskill")
options$pointsToWin <- 4
options$players <- playerTable(c(1, 1), c(2, 3))
set.seed(1)
dataset <- NULL

results <- jaspTools::runAnalysis("LSgameofskill", dataset, options)#, makeTests = TRUE)

test_that("Probability of Player 1 Winning plot matches", {
  plotName <- results[["results"]][["ciPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-of-player-1-winning")
})

test_that("Summary Table results match", {
  table <- results[["results"]][["summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary")
})

## three players
options <- jaspTools::analysisOptions("LSgameofskill")
options$pointsToWin <- 4
options$players <- playerTable(c(1, 1), c(1, 2), c(2, 3))
set.seed(1)
dataset <- NULL
results <- jaspTools::runAnalysis("LSgameofskill", dataset, options)#, makeTests = TRUE)

test_that("Probability of Player 1 Winning plot matches", {
  plotName <- results[["results"]][["ciPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-of-player-1-winning-three players")
})

test_that("Summary Table results match", {
  table <- results[["results"]][["summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary-2")
})





