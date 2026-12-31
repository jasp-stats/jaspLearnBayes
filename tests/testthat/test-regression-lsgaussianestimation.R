test_that("prediction explanation follows plot type independently of interval type", {
  options <- list(posteriorPredictionDistributionPlotType = "overlying",
                  posteriorPredictionDistributionPlotIndividualCiType = "central")
  phrases <- c(overlying = "The 'All' option", stacked = "The 'Stacked' option",
               individual = "The 'Individual' option")
  for (plotType in names(phrases)) {
    options$posteriorPredictionDistributionPlotType <- plotType
    for (ci in c("central", "HPD", "custom")) {
      options$posteriorPredictionDistributionPlotIndividualCiType <- ci
      text <- jaspLearnBayes:::.explanatoryTextLS("prediction_plots", options, "gaussEst")
      expect_match(text, phrases[[plotType]], fixed = TRUE)
    }
  }
})

test_that("normal predictive point estimates are not described as interval types", {
  options <- list(posteriorPredictionSummaryTablePointEstimate = "mean",
                  posteriorPredictionDistributionPlotIndividualCiType = "central")
  for (point in c("mean", "median", "mode")) {
    options$posteriorPredictionSummaryTablePointEstimate <- point
    for (ci in c("central", "HPD", "custom")) {
      options$posteriorPredictionDistributionPlotIndividualCiType <- ci
      text <- jaspLearnBayes:::.explanatoryTextLS("predictions", options, "gaussEst")
      expect_false(grepl(paste("the", ci, "prediction"), text, fixed = TRUE))
      expect_match(text, "mean, median, and mode of the predictive distribution", fixed = TRUE)
    }
  }
})

test_that("introductory and data help expose complete translation keys", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup

  main <- explain("main", analysis = "gaussEst")
  expect_match(main, "Gaussian Estimation", fixed = TRUE)
  expect_equal(length(gregexpr("<li>", main, fixed = TRUE)[[1]]), 5L)
  for (input in c("variable", "counts", "sequence")) {
    text <- explain("data", list(dataInputType = input), "gaussEst")
    expect_match(text, "The 'Data' section", fixed = TRUE)
  }
  expect_length(keys, 5L)
  expect_false(any(keys %in% c("estimation", "testing", "binomial", "Gaussian", "models", "hypotheses")))
})

test_that("stacked sequential help does not pass unused formatting arguments", {
  expect_warning(
    jaspLearnBayes:::.explanatoryTextLS("sequential_stacked", list(), "gaussEst"),
    NA
  )
})

test_that("estimation explanations do not translate isolated estimate-name fragments", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  fragments <- character()
  lookup$gettextf <- function(fmt, ...) {
    values <- unlist(list(...), use.names = FALSE)
    fragments <<- c(fragments, values[values %in% c("mean", "median", "mode")])
    sprintf(lookup$gettext(fmt), ...)
  }
  environment(explain) <- lookup
  for (point in c("mean", "median", "mode")) {
    keys <- character()
    fragments <- character()
    explain("estimates", list(priorAndPosteriorPointEstimate = point), "gaussEst")
    expect_false(any(keys %in% c("Mean", "Median", "Mode", "mean", "median", "mode")))
    expect_length(fragments, 0L)
  }
})

test_that("combined distribution help translates complete descriptions", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  for (type in c("conditional", "joint", "marginal")) {
    keys <- character()
    text <- explain("both_plots", list(priorAndPosteriorDistributionPlotType = type), "gaussEst")
    expect_false(any(keys %in% c("models", "hypotheses", "beta", "normal", "Observed proportion", "Observed data")))
  }
})

test_that("parameter plot explanations do not translate distribution-name fragments", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  for (type in c("Prior", "Posterior")) {
    for (mode in c("overlying", "stacked", "individual")) {
      keys <- character()
      options <- list(priorDistributionPlotType = mode, posteriorDistributionPlotType = mode)
      text <- explain("parameter_plots", options, "gaussEst", type)
      fragments <- c("Prior distribution", "Posterior distribution", "prior distribution", "posterior distribution",
                     "prior distributions", "posterior distributions", "beta", "normal", "prior", "posterior")
      expect_false(any(keys %in% fragments))
    }
  }
})

test_that("prediction explanations translate complete point-estimate descriptions", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  for (point in c("mean", "median", "mode")) {
    keys <- character()
    options <- list(posteriorPredictionSummaryTablePointEstimate = point,
                    posteriorPredictionDistributionPlotIndividualCiType = "central")
    text <- explain("predictions", options, "gaussEst")
    expect_false(any(keys %in% c("Mean", "Median", "Mode", "mean", "median", "mode", " (Successes)")))
      expect_false(grepl("location of the prior distribution \u03C3\u209A", text, fixed = TRUE))
  }
})

test_that("prediction plot explanations describe predictive data using current controls", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  for (type in c("Posterior")) {
    for (mode in c("overlying", "stacked", "individual")) {
      keys <- character()
      options <- list(priorPredictivePerformanceDistributionPlotType = mode,
                      posteriorPredictionDistributionPlotType = mode,
                      posteriorPredictionDistributionPlotIndividualCiType = "central")
      text <- explain("prediction_plots", options, "gaussEst", type)
      fragments <- c("Prior predictive distribution", "Posterior predictive distribution",
                     "prior predictive distributions", "posterior predictive distributions",
                     "Show sample proportions", "Show sample means", "sample proportions", "sample means")
      expect_false(any(keys %in% fragments))
      expect_match(text, "The 'Distribution plot' option", fixed = TRUE)
      expect_false(grepl("for parameter ", text, fixed = TRUE))
      if (type == "Prior")
        expect_match(text, "based on prior distributions", fixed = TRUE)
      else
        expect_match(text, "Show sample means", fixed = TRUE)
      if (mode %in% c("individual", "conditional", "marginal"))
        expect_match(text, "predictive intervals ('CI')", fixed = TRUE)
    }
  }
})
