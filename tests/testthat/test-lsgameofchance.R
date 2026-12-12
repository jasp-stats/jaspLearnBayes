context("Learn Bayes - Game of Chance")

playerTable <- function(...) {
  players <- list(...)
  Map(function(index, values) {
    list(levels = c("p(win 1 point)", "Points gained"), name = paste("", index), values = values)
  }, seq_along(players), players)
}

## two players
options <- jaspTools::analysisOptions("LSgameofchance")
options$players <- playerTable(c(1, 1), c(2, 3))
options$pointsToWin <- 4
options$numberOfSimulatedGames <- 500
options$ci <- TRUE

set.seed(1)
results <- jaspTools::runAnalysis("LSgameofchance", dataset=NULL, options=options)#, makeTests = TRUE)
#jaspTools::makeTestTable(table)

test_that("Game of Chance two-player plot matches", {
  plotName <- results[["results"]][["ciPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-of-player-1-winning-two-players")

})

test_that("Game of Chance summaryTable two-player results match", {
  table <- results[["results"]][["summaryTable"]]
  jaspTools::expect_snapshot_table(table, "game-of-chance-summary-table-two-player")
  })

## three players
options <- jaspTools::analysisOptions("LSgameofchance")
options$pointsToWin <- 4
options$players <- playerTable(c(1, 1), c(1, 2), c(2, 3))

set.seed(1)
dataset <- NULL
results <- jaspTools::runAnalysis("LSgameofchance", dataset, options)#, makeTests = TRUE)

test_that("Probability of Player 1 Winning plot matches", {
  plotName <- results[["results"]][["ciPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "probability-of-player-1-winning")
})

test_that("Summary Table results match", {
  table <- results[["results"]][["summaryTable"]]
  jaspTools::expect_snapshot_table(table, "summary")
})


