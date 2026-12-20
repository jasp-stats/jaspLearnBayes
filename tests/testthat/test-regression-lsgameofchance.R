context("Learn Bayes - Game of Chance input checks")

.gameOfChanceInputOptions <- function(winProbabilities, points, pointsToWin = 4) {
  options <- jaspTools::analysisOptions("LSgameofchance")
  options$players <- Map(function(p, x) list(values = c(p, x)), winProbabilities, points)
  options$pointsToWin <- pointsToWin
  options$numberOfSimulatedGames <- 100
  options$ci <- FALSE
  options
}

test_that("Game of Chance stops with a clear message when all win probabilities are zero", {
  for (winProbabilities in list(c(0, 0), c(0, 0, 0))) {
    options <- .gameOfChanceInputOptions(winProbabilities, seq_along(winProbabilities) - 1)
    results <- jaspTools::runAnalysis("LSgameofchance", dataset = NULL, options = options)
    expect_identical(results[["status"]], "validationError")
    expect_identical(
      results[["results"]][["errorMessage"]],
      "Warning: The probabilities of winning a point must not all be zero! Adjust the inputs!"
    )
  }
})

test_that("Game of Chance still scales win probabilities that do not sum to one", {
  # weights 2 and 6 are the probabilities 0.25 and 0.75; nobody has points yet and 2 points win.
  # By hand, the first player wins with p^2 * (1 + 2 * (1 - p)) = 0.0625 * 2.5 = 0.15625
  options <- .gameOfChanceInputOptions(c(2, 6), c(0, 0), pointsToWin = 2)
  results <- jaspTools::runAnalysis("LSgameofchance", dataset = NULL, options = options)
  expect_identical(results[["status"]], "complete")
  table <- results[["results"]][["summaryTable"]][["data"]]
  expect_equal(table[[1]][["pPoint"]], 0.25)
  expect_equal(table[[2]][["pPoint"]], 0.75)
  expect_equal(table[[1]][["pA"]], 0.15625)
  expect_equal(table[[2]][["pA"]], 0.84375)
})
