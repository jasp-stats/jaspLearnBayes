test_that("posterior parameter help describes the observed-data marker", {
  options <- list(priorDistributionPlotType = "conditional",
                  posteriorDistributionPlotType = "conditional")
  for (plotType in c("conditional", "joint", "marginal")) {
    options$priorDistributionPlotType <- plotType
    options$posteriorDistributionPlotType <- plotType
    prior <- jaspLearnBayes:::.explanatoryTextLS("parameter_plots", options, "gaussTest", "Prior")
    posterior <- jaspLearnBayes:::.explanatoryTextLS("parameter_plots", options, "gaussTest", "Posterior")
    expect_false(grepl("'Observed data'", prior, fixed = TRUE))
    expect_match(posterior, "'Observed data'", fixed = TRUE)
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

  main <- explain("main", analysis = "gaussTest")
  expect_match(main, "Gaussian Testing", fixed = TRUE)
  expect_equal(length(gregexpr("<li>", main, fixed = TRUE)[[1]]), 5L)
  for (input in c("variable", "counts", "sequence")) {
    text <- explain("data", list(dataInputType = input), "gaussTest")
    expect_match(text, "The 'Data' section", fixed = TRUE)
  }
  expect_length(keys, 5L)
  expect_false(any(keys %in% c("estimation", "testing", "binomial", "Gaussian", "models", "hypotheses")))
})

test_that("testing-summary comparisons use complete table descriptions", {
  explain <- jaspLearnBayes:::.explanatoryTextLS
  keys <- character()
  lookup <- new.env(parent = environment(explain))
  lookup$gettext <- function(message) {
    keys <<- c(keys, message)
    message
  }
  lookup$gettextf <- function(fmt, ...) sprintf(lookup$gettext(fmt), ...)
  environment(explain) <- lookup
  for (comparison in c("inclusion", "best", "vs")) {
    keys <- character()
    explain("tests", list(priorPredictivePerformanceBfComparison = comparison), "gaussTest")
    expect_false(any(startsWith(keys, "'BF' -") | startsWith(keys, "'Inclusion BF' -")))
  }
})

test_that("normal testing help does not pass an unused sample-mean symbol", {
  expect_warning(
    jaspLearnBayes:::.explanatoryTextLS("tests", list(priorPredictivePerformanceBfComparison = "inclusion"), "gaussTest"),
    NA
  )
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
    text <- explain("both_plots", list(priorAndPosteriorDistributionPlotType = type), "gaussTest")
    expect_false(any(keys %in% c("models", "hypotheses", "beta", "normal", "Observed proportion", "Observed data")))
    expect_match(text, "'Observed mean'", fixed = TRUE)
    if (type == "joint")
      expect_match(text, "visualization of all distributions on top", fixed = TRUE)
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
    for (mode in c("conditional", "joint", "marginal")) {
      keys <- character()
      options <- list(priorDistributionPlotType = mode, posteriorDistributionPlotType = mode)
      text <- explain("parameter_plots", options, "gaussTest", type)
      fragments <- c("Prior distribution", "Posterior distribution", "prior distribution", "posterior distribution",
                     "prior distributions", "posterior distributions", "beta", "normal", "prior", "posterior")
      expect_false(any(keys %in% fragments))
      if (type == "Posterior" && mode == "marginal")
        expect_false(grepl("probability.The result", text, fixed = TRUE))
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
    text <- explain("predictions", options, "gaussTest")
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
  for (type in c("Prior", "Posterior")) {
    for (mode in c("conditional", "joint", "marginal")) {
      keys <- character()
      options <- list(priorPredictivePerformanceDistributionPlotType = mode,
                      posteriorPredictionDistributionPlotType = mode,
                      posteriorPredictionDistributionPlotIndividualCiType = "central")
      text <- explain("prediction_plots", options, "gaussTest", type)
      fragments <- c("Prior predictive distribution", "Posterior predictive distribution",
                     "prior predictive distributions", "posterior predictive distributions",
                     "Show sample proportions", "Show sample means", "sample proportions", "sample means")
      expect_false(any(keys %in% fragments))
      expect_match(text, if (type == "Posterior") "The 'Predictive distribution plot' option" else "The 'Distribution plot' option", fixed = TRUE)
      expect_false(grepl("for parameter ", text, fixed = TRUE))
      if (type == "Prior")
        expect_match(text, "based on prior distributions", fixed = TRUE)
      else
        expect_match(text, "Sample means", fixed = TRUE)
      if (mode %in% c("individual", "conditional", "marginal"))
        expect_match(text, "predictive intervals ('CI')", fixed = TRUE)
    }
  }
})
