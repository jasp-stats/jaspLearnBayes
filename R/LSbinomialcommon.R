#
# Copyright (C) 2019 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# data load and summary
.readyBinomialLS       <- function(options) {
  # are data ready
  readyData <- length(options[["dataInputType"]]) > 0

  # are priors ready
  readyPriors <- length(options[["models"]]) > 0

  ready <- c("data" = readyData, "models" = readyPriors)

  return(ready)
}
.readDataBinomialLS    <- function(dataset, options) {

  data <- list()

  if (options[["dataInputType"]] == "counts") {

    data$y <- NULL
    data$nSuccesses <- options[["dataCountsSuccesses"]]
    data$nFailures  <- options[["dataCountsFailures"]]

  } else {

    if ((options[["dataInputType"]]== "variable" && options[["dataVariableSelected"]]  == "") |
        (options[["dataInputType"]]== "sequence" && options[["dataSequenceSequenceOfObservations"]] == "")) {

      data$y <- NULL

    } else {

      if (options[["dataInputType"]]== "sequence") {

        tempY <- .cleanSequence(options[["dataSequenceSequenceOfObservations"]])

      } else if (options[["dataInputType"]] == "variable") {

        tempY <- dataset[[ options[["dataVariableSelected"]] ]]

      }

      data$y <- .cleanDataBinomialLS(tempY, options)

    }

    data$nSuccesses  <- sum(data[["y"]] == 1)
    data$nFailures   <- sum(data[["y"]] == 0)

  }

  return(data)

}
.cleanDataBinomialLS   <- function(x, options) {

  # doubling the menu allows to store the keys while user switches between different input methods
  if (options[["dataInputType"]] == "sequence") {
    keySuccess <- options[["dataSequenceSuccesses"]]
    keyFailure <- options[["dataSequenceFailures"]]
  } else {
    keySuccess <- options[["dataVariableSuccesses"]]
    keyFailure <- options[["dataVariableFailures"]]
  }

  x <- na.omit(x)
  x <- as.character(x)

  # treat everything else then success as a failure if only successes are supplied
  if (length(keyFailure) == 0 && length(keySuccess) > 0) {

    tempKs <- x %in% keySuccess

    x[tempKs]  <- 1
    x[!tempKs] <- 0

  } else if (length(keySuccess) == 0 && length(keyFailure) > 0) {

    tempKf <- x %in% keyFailure

    x[!tempKf] <- 1
    x[tempKf]  <- 0

  } else {
    # use only variables specified in successes or failures

    x <- x[x %in% c(keySuccess, keyFailure)]

    tempKs <- x %in% keySuccess
    tempKf <- x %in% keyFailure

    x[tempKs] <- 1
    x[tempKf] <- 0

  }

  return(as.numeric(x))
}
.summaryBinomialLS     <- function(jaspResults, data, options, analysis) {

  if (is.null(jaspResults[["summaryContainer"]])) {
    summaryContainer <- createJaspContainer(gettext("Data Input"))
    summaryContainer$position <- 1
    jaspResults[["summaryContainer"]] <- summaryContainer
  } else {
    summaryContainer <- jaspResults[["summaryContainer"]]
  }


  if (options[["introductoryText"]] && is.null(summaryContainer[['summaryText']])) {

    summaryText <- createJaspHtml()
    summaryText$dependOn(c("introductoryText", "dataInputType"))
    summaryText$position <- 1

    summaryText[['text']] <- .explanatoryTextLS("data", options, analysis)

    summaryContainer[['summaryText']] <- summaryText
  }


  if (options[["dataSummary"]] && options[["dataInputType"]] != "counts" && is.null(summaryContainer[['summaryTable']])) {

    summaryTable <- createJaspTable(title = gettext("Data Summary"))

    summaryTable$position <- 2
    summaryTable$dependOn(c("dataSummary", .dataDependenciesBinomialLS))

    summaryTable$addColumnInfo(name = "variable",   title = "",                     type = "string")
    summaryTable$addColumnInfo(name = "counts",     title = gettext("Counts"),      type = "integer")
    summaryTable$addColumnInfo(name = "proportion", title = gettext("Proportion"),  type = "number")

    summaryTable$setExpectedSize(3)

    summaryContainer[["summaryTable"]] <- summaryTable

    if (.readyBinomialLS(options)[1]) {
      summaryTable$addRows(list(variable   = gettext("Successes"),
                                counts     = data$nSuccesses,
                                proportion = ifelse (is.nan(data$nSuccesses / (data$nSuccesses + data$nFailures)), "",
                                                    data$nSuccesses / (data$nSuccesses + data$nFailures))))
      summaryTable$addRows(list(variable   = gettext("Failures"),
                                counts     = data$nFailures,
                                proportion = ifelse (is.nan(data$nFailures / (data$nSuccesses + data$nFailures)), "",
                                                    data$nFailures / (data$nSuccesses + data$nFailures))))
      summaryTable$addRows(list(variable   = gettext("Total"),
                                counts     = data$nSuccesses + data$nFailures,
                                proportion = ""))
    }
  }

  return()
}

# computational functions
.estimateBinomialLS         <- function(data, prior) {

  if (prior[["type"]] == "spike") {

    output <- list(
      distribution = gettextf("spike at %s", prior[["spikePointInp"]]),
      mean         = prior[["spikePoint"]],
      median       = prior[["spikePoint"]],
      mode         = prior[["spikePoint"]],
      lCI          = prior[["spikePoint"]],
      uCI          = prior[["spikePoint"]]
    )

    return(output)

  } else if (prior[["type"]] == "beta") {

    # extract names for readability
    alpha <- prior[["betaPriorAlpha"]] + data$nSuccesses
    beta  <- prior[["betaPriorBeta"]]  + data$nFailures
    lower <- prior[["truncationLower"]]
    upper <- prior[["truncationUpper"]]

    # use fractions if users used them in the input
    textAlpha <- .formatFractionInput(prior[["betaPriorAlphaInp"]], alpha)
    textBeta  <- .formatFractionInput(prior[["betaPriorBetaInp"]], beta)
    textLower <- .formatFractionInput(prior[["truncationLowerInp"]], lower)
    textUpper <- .formatFractionInput(prior[["truncationUpperInp"]], upper)

    # create distribution name
    if (lower == 0 && upper == 1)
      distributionText <- gettextf("beta(%1$s, %2$s)", textAlpha, textBeta)
    else
      distributionText <- gettextf("beta(%1$s, %2$s)T[%3$s, %4$s]", textAlpha, textBeta, textLower, textUpper)

    output <- list(
      distribution = distributionText,
      mean         = try(.betaMeanLS(alpha, beta, lower, upper)),
      median       = try(.qbetaLS(.5, alpha, beta, lower, upper)),
      mode         = try(.betaModeLS(alpha, beta, lower, upper)),
      lCI          = try(.qbetaLS(.025, alpha, beta, lower, upper)),
      uCI          = try(.qbetaLS(.975, alpha, beta, lower, upper))
    )

    # check and recover from errors
    output <- .checkAndRecoverErrors(output)

    return(output)
  }
}
.testBinomialLS             <- function(data, models) {

  names    <- rep(NA, length(models))
  prior    <- rep(NA, length(models))
  logLik   <- rep(NA, length(models))

  obsProp  <- data$nSuccesses / (data$nSuccesses + data$nFailures)

  for (i in 1:length(models)) {

    tempPrior <- models[[i]]
    prior[i]   <- tempPrior$priorWeight
    names[i]   <- tempPrior$name

    if (data$nSuccesses + data$nFailures > 0) {

      if (tempPrior[["type"]] == "spike") {

        logLik[i]   <- stats::dbinom(data$nSuccesses, data$nSuccesses + data$nFailures, tempPrior[["spikePoint"]], log = TRUE)

      } else if (tempPrior[["type"]] == "beta") {

        logLik[i]   <- extraDistr::dbbinom(data$nSuccesses, data$nSuccesses + data$nFailures, tempPrior[["betaPriorAlpha"]], tempPrior[["betaPriorBeta"]], log = TRUE)

        # truncation adjustment
        if (!(tempPrior[["truncationLower"]] == 0 && tempPrior[["truncationUpper"]] == 1)) {

          # truncation adjustment (using change from prior to posterior samples satisfying the constraint)
          tempPriorLower <- stats::pbeta(tempPrior[["truncationLower"]], tempPrior[["betaPriorAlpha"]], tempPrior[["betaPriorBeta"]])
          tempPriorUpper <- stats::pbeta(tempPrior[["truncationUpper"]], tempPrior[["betaPriorAlpha"]], tempPrior[["betaPriorBeta"]])

          tempPostLower <- stats::pbeta(tempPrior[["truncationLower"]], data$nSuccesses + tempPrior[["betaPriorAlpha"]], data$nFailures + tempPrior[["betaPriorBeta"]])
          tempPostUper  <- stats::pbeta(tempPrior[["truncationUpper"]], data$nSuccesses + tempPrior[["betaPriorAlpha"]], data$nFailures + tempPrior[["betaPriorBeta"]])

          logLik[i]  <- logLik[i] + log(tempPostUper - tempPostLower) - log(tempPriorUpper - tempPriorLower)
        }

      }

      if (is.infinite(logLik[i]))
        logLik[i] <- NA

    } else {
      logLik[i] <- 0
    }

  }

  if (data$nSuccesses + data$nFailures > 0) {

    priorWeightLogLik   <- log(prior) + logLik
    normConst  <- log(sum(exp(priorWeightLogLik), na.rm = TRUE))
    posterior  <- exp(priorWeightLogLik - normConst)

  } else {

    posterior  <- prior

  }

  return(data.frame(
    prior       = prior,
    logLik      = logLik,
    posterior   = posterior,
    name        = names
  ))

}
.predictBinomialLS          <- function(data, prior, options, prop = FALSE) {

  if (prop) d <- options[["posteriorPredictionNumberOfFutureTrials"]] else d <- 1

  if (prior[["type"]] == "spike") {

    output <- list(
      distribution = gettextf("binomial(%1$i, %2$s)", options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePointInp"]]),
      mean         = prior[["spikePoint"]] * options[["posteriorPredictionNumberOfFutureTrials"]] / d,
      median       = stats::qbinom(.5, options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePoint"]]) / d,
      mode         = .binomModeLS(options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePoint"]], prop = prop),
      lCI          = stats::qbinom(0.025, options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePoint"]]) / d,
      uCI          = stats::qbinom(0.975, options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePoint"]]) / d,
      SD           = .binomSdLS(options[["posteriorPredictionNumberOfFutureTrials"]], prior[["spikePoint"]]) / d
    )

    return(output)

  } else if (prior[["type"]] == "beta") {

    # extract names for readability
    alpha <- prior[["betaPriorAlpha"]] + data$nSuccesses
    beta  <- prior[["betaPriorBeta"]]  + data$nFailures
    lower <- prior[["truncationLower"]]
    upper <- prior[["truncationUpper"]]
    n     <- options[["posteriorPredictionNumberOfFutureTrials"]]

    # use fractions if users used them in the input
    textAlpha <- .formatFractionInput(prior[["betaPriorAlphaInp"]], alpha)
    textBeta  <- .formatFractionInput(prior[["betaPriorBetaInp"]], beta)
    textLower <- .formatFractionInput(prior[["truncationLowerInp"]], lower)
    textUpper <- .formatFractionInput(prior[["truncationUpperInp"]], upper)

    # create distribution name
    if (lower == 0 && upper == 1)
      distributionText <- gettextf("beta-binomial(%1$i, %2$s, %3$s)", n, textAlpha, textBeta)
    else
      distributionText <- gettextf("binomial(%1$s, beta(%2$s, %3$s)T[%4$s, %5$s])", n, textAlpha, textBeta, textLower, textUpper)

    output <- list(
      distribution = distributionText,
      mean         = try(.bbinomMeanLS(n, alpha, beta, lower, upper) / d),
      median       = try(.qbbinomLS(.5, n, alpha, beta, lower, upper) / d),
      mode         = try(.bbinomModeLS(n, alpha, beta, lower, upper, prop = prop)),
      lCI          = try(.qbbinomLS(0.025, n, alpha, beta, lower, upper) / d),
      uCI          = try(.qbbinomLS(0.975, n, alpha, beta, lower, upper) / d),
      SD           = try(.bbinomSdLS(n, alpha, beta, lower, upper) / d)
    )

    # check and recover from errors
    output <- .checkAndRecoverErrors(output)

    return(output)
  }
}
.predictBinomialValuesLS    <- function(data, prior, n) {

  x <- 0:n

  if (prior[["type"]] == "spike") {
    y <- stats::dbinom(x, n, prior[["spikePoint"]])
  } else if (prior[["type"]] == "beta") {
    y <- .dbbinomLS(x, n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
  }

  return(y)
}
.betaHDILS                  <- function(alpha, beta, lower, upper, coverage) {

  if (alpha == 1 & beta == 1) {

    # do central in case that alpha & beta == 1, the interval is weird otherwise
    HDI <- c(
      .qbetaLS((1 - coverage)/2,     alpha, beta, lower, upper),
      .qbetaLS(1 - (1 - coverage)/2, alpha, beta, lower, upper)
    )

  } else {

    HDI <- tryCatch(.betaHDIQuantileLS(alpha, beta, lower, upper, coverage), error = function(e) NULL)

  }

  if (is.null(HDI)) {

    # new density approach - instead of pdf, use scaled cdf
    # - more computationally stable then using quantile function
    # - deals with infinities in the parameter boundaries

    denBeta <- .getDensityBetaLS(alpha, beta, lower, upper)
    class(denBeta) <- "density"

    HDI <- HDInterval::hdi(denBeta, coverage, allowSplit = T)
    HDI <- round(HDI, 5) # dealing with precision issues
    HDI[HDI[,1] <= min(denBeta$x),1] <- 0
    HDI[HDI[,2] >= max(denBeta$x),2] <- 1

  }

  HDI <- matrix(as.vector(HDI), ncol = 2)
  return(HDI)
}
.betaHDIQuantileLS          <- function(alpha, beta, lower, upper, coverage) {

  # HPD interval from the quantile function of the (truncated) beta distribution instead of a grid
  # returns NULL (and the grid is used as before) for a mass of 100%, a shape parameter above 1e15 (qbeta and pbeta
  # are wrong together from about 5e18), a truncated distribution with no mass in double precision, a mass inside
  # the truncation range that cannot be computed accurately, and ends that cannot be found, lie outside the
  # truncation range or whose tail probability is not the intended one (for example a quantile below the smallest
  # double)
  if (coverage >= 1 || max(alpha, beta) > 1e15)
    return(NULL)

  FLower <- stats::pbeta(lower, alpha, beta)
  FUpper <- stats::pbeta(upper, alpha, beta)
  if (FUpper <= FLower)
    return(NULL)

  # the mass inside the range is taken from the tail in which it is more accurate
  SLower <- stats::pbeta(lower, alpha, beta, lower.tail = FALSE)
  SUpper <- stats::pbeta(upper, alpha, beta, lower.tail = FALSE)
  if (FUpper <= SLower) {
    mass     <- FUpper - FLower
    massFrom <- FUpper
  } else {
    mass     <- SLower - SUpper
    massFrom <- SLower
  }

  if (!is.finite(mass) || mass <= 1e-8 * massFrom)
    return(NULL)

  # point with mass pL of the truncated distribution to its left and pR = 1 - pL to its right, each given so that a
  # small mass keeps its precision: x, 1 - x and their logs, each from the smaller tail probability; a log below the
  # smallest double comes from the tail of the beta near 0 or 1, for example F(x) = x^alpha / (alpha B(alpha, beta));
  # qbeta's precision warnings are not passed on, the ends of the result are checked by endAccurate()
  qTrunc <- function(pL, pR) {
    if (pL <= 0) return(c(lower, 1 - lower, log(lower), log1p(-lower)))
    if (pR <= 0) return(c(upper, 1 - upper, log(upper), log1p(-upper)))
    pLeft  <- FLower + pL * mass
    pRight <- SUpper + pR * mass
    if (pLeft <= pRight) {
      x  <- suppressWarnings(stats::qbeta(pLeft, alpha, beta))
      xc <- if (x <= 0.5) 1 - x else suppressWarnings(stats::qbeta(pLeft, beta, alpha, lower.tail = FALSE))
    } else {
      xc <- suppressWarnings(stats::qbeta(pRight, beta, alpha))
      x  <- if (xc <= 0.5) 1 - xc else suppressWarnings(stats::qbeta(pRight, alpha, beta, lower.tail = FALSE))
    }
    # the log of the larger of x and 1 - x comes from the smaller one with log1p(), which keeps it precise when it is
    # multiplied by a large shape parameter
    logX  <- if (x > 0.5) log1p(-xc) else if (x > 0)  log(x)  else (log(pLeft)  + log(alpha) + lbeta(alpha, beta)) / alpha
    logXc <- if (xc > 0.5) log1p(-x) else if (xc > 0) log(xc) else (log(pRight) + log(beta)  + lbeta(alpha, beta)) / beta
    return(c(x, xc, logX, logXc))
  }
  # whether the point has the intended mass, checked on the smaller tail probability and the more precise of x and 1 - x
  endAccurate <- function(pL, pR) {
    if (pL <= 0 || pR <= 0)
      return(TRUE)
    x      <- qTrunc(pL, pR)
    pLeft  <- FLower + pL * mass
    pRight <- SUpper + pR * mass
    if (pLeft <= pRight) {
      tailError <- pLeft - (if (x[1] <= 0.5) stats::pbeta(x[1], alpha, beta)
                            else stats::pbeta(x[2], beta, alpha, lower.tail = FALSE))
    } else {
      tailError <- pRight - (if (x[2] <= 0.5) stats::pbeta(x[2], beta, alpha)
                             else stats::pbeta(x[1], alpha, beta, lower.tail = FALSE))
    }
    return(is.finite(tailError) && abs(tailError) <= 1e-6 * mass)
  }
  # log density up to a constant, from the logs of x and 1 - x
  logDensity <- function(x) {
    (if (alpha == 1) 0 else (alpha - 1) * x[3]) + (if (beta == 1) 0 else (beta - 1) * x[4])
  }
  # masses p left of the first end and q right of the second end, p + q = pMax, at which both ends have equal
  # density; the difference of the log densities rises with p for one peak and falls for the U shape, and without a
  # sign change the answer is p = 0 or q = 0, whichever keeps the higher density inside; the root is searched in p
  # or in q, whichever is the smaller, so that a small mass keeps its precision
  equalDensity <- function(pMax, rising) {
    densityDifference <- function(p, q) logDensity(qTrunc(p, 1 - p)) - logDensity(qTrunc(1 - q, q))
    sgn    <- if (rising) 1 else -1
    dStart <- sgn * densityDifference(0, pMax)
    dEnd   <- sgn * densityDifference(pMax, 0)
    if (is.nan(dStart) || is.nan(dEnd))
      return(NULL)
    if (dStart >= 0)
      return(c(0, pMax))
    if (dEnd <= 0)
      return(c(pMax, 0))
    dMid <- sgn * densityDifference(pMax / 2, pMax - pMax / 2)
    if (is.nan(dMid))
      return(NULL)
    if (dMid >= 0) {
      p <- try(suppressWarnings(stats::uniroot(function(p) densityDifference(p, pMax - p), c(0, pMax / 2),
                                               tol = 1e-300, maxiter = 2000)$root), silent = TRUE)
      return(if (inherits(p, "try-error")) NULL else c(p, pMax - p))
    } else {
      q <- try(suppressWarnings(stats::uniroot(function(q) densityDifference(pMax - q, q), c(0, pMax - pMax / 2),
                                               tol = 1e-300, maxiter = 2000)$root), silent = TRUE)
      return(if (inherits(q, "try-error")) NULL else c(pMax - q, q))
    }
  }

  if (alpha < 1 && beta < 1) {

    # the density is highest at both ends: leave out the gap with the remaining mass whose ends have equal density
    # (the density falls before the gap and rises after it); a part with less than 1e-12 of the mass is left out:
    # no plot or label can show it, and the search cannot tell a much smaller mass from zero
    pq <- equalDensity(coverage, rising = FALSE)
    if (is.null(pq))
      return(NULL)
    pq[pq < 1e-12 * coverage] <- 0
    HDI <- rbind(c(lower, qTrunc(pq[1], 1 - pq[1])[1]), c(qTrunc(1 - pq[2], pq[2])[1], upper))
    HDI <- HDI[pq > 0, , drop = FALSE]

  } else {

    # the density has one peak, or falls or rises throughout: take the interval whose ends have equal density,
    # or which starts or ends at a bound
    pq <- equalDensity(1 - coverage, rising = TRUE)
    if (is.null(pq))
      return(NULL)
    HDI <- matrix(c(qTrunc(pq[1], 1 - pq[1])[1], qTrunc(1 - pq[2], pq[2])[1]), ncol = 2)

  }

  if (nrow(HDI) == 0 || any(!is.finite(HDI)) || any(HDI < lower) || any(HDI > upper) || any(HDI[, 1] > HDI[, 2]) ||
      !endAccurate(pq[1], 1 - pq[1]) || !endAccurate(1 - pq[2], pq[2]))
    return(NULL)

  return(HDI)
}
.binomialHDILS              <- function(n, theta, coverage) {

  # this doesn't work in some cases for some reason
  # HDI <- my_hdi(qbinom, coverage, size = n, prob = theta)

  xDensity <- 0:n
  yDensity <- stats::dbinom(xDensity, n, theta)
  yDensity <- round(yDensity, 10)
  denBinom <- list(
    x = xDensity,
    y = yDensity
  )
  class(denBinom) <- "density"
  HDI <- HDInterval::hdi(denBinom, coverage, allowSplit = T)

  HDI <- matrix(as.vector(HDI), ncol = 2)
  return(HDI)
}
.betabinomialHDILS          <- function(n, alpha, beta, lower, upper, coverage) {

  if (alpha == 1 & beta == 1) {

    HDI <-     x <- c(
      .qbbinomLS((1 - coverage)/2 + 1e-5,  n, alpha, beta, lower, upper),
      .qbbinomLS(1 - (1 - coverage)/2,     n, alpha, beta, lower, upper)
    )

  } else {

    xDensity <- 0:n
    yDensity <- sapply(xDensity,function(s) .dbbinomLS(s, n, alpha, beta, lower, upper))
    yDensity <- round(yDensity, 10)
    denBeta <- list(
      x = xDensity,
      y = yDensity
    )
    class(denBeta) <- "density"
    HDI <- HDInterval::hdi(denBeta, coverage, allowSplit = T)

  }

  HDI <- matrix(as.vector(HDI), ncol = 2)
  return(HDI)
}
.betaSupportLS              <- function(alpha, beta, lower, upper, successses, failures, BF) {

  tempPost  <- .getDensityBetaLS(alpha + successses, beta + failures, lower, upper)
  tempPrior <- .getDensityBetaLS(alpha, beta, lower, upper)

  xSeq   <- tempPost$x
  yPost  <- tempPost$y
  yPrior <- tempPrior$y

  bfRes  <- yPost/yPrior
  bfRes[yPrior == 0] <- 0

  seqTF <- bfRes>BF

  support <- .aproximateSupportLS(xSeq, seqTF)

  support$lCI[support$lCI == min(xSeq)] <- 0
  support$uCI[support$uCI == max(xSeq)] <- 1

  return(support)

}

.marginalCentralBinomialLS  <- function(density, spikes, coverage, l.bound = 0, u.bound = 1, densityDiscrete = FALSE) {

  if (!is.null(density)) {
    if (!densityDiscrete)
      density$y <- density$y/nrow(density)
  } else
    density <- data.frame("y" = NULL, "x" = NULL)

  if (length(spikes) != 0) {
    for (i in 1:length(spikes)) {
      density <- rbind(density[density$x <= spikes[[i]]$x,], spikes[[i]], density[spikes[[i]]$x < density$x,])
    }
  }

  cs  <- cumsum(density$y)
  css <- rev(cumsum(rev(density$y)))

  lower <- density$x[cs  > (1-coverage)/2]
  lower <- lower[1]
  if (is.na(lower))lower <- l.bound

  upper <- density$x[(1-coverage)/2  <  css]
  upper <- upper[length(upper)]
  if (length(upper) == 0)upper <- u.bound

  return(cbind.data.frame(xStart = lower, xEnd = upper, g = "central", coverage = coverage))
}
.marginalHPDBinomialLS      <- function(density, spikes, coverage, l.bound = 0, u.bound = 1, densityDiscrete = FALSE) {

  HDI      <- NULL
  temp.cov <- 0

  # spikes have always the highest density - use them first
  if (length(spikes) != 0) {
    spikes.df   <- do.call(rbind, spikes)
    spikes.df   <- spikes.df[order(spikes.df$y),]

    i        <- 1
    while(temp.cov < coverage & i <= nrow(spikes.df)) {
      HDI      <- rbind(HDI, rep(spikes.df$x[i],2))
      temp.cov <- temp.cov + spikes.df$y[i]
      i        <- i + 1
    }

    # remove duplicious spikes
    HDI <- HDI[!duplicated(HDI[,1]),]
    HDI <- matrix(as.vector(HDI), ncol = 2)
  }

  # add continous density
  if (!is.null(density) & temp.cov < coverage) {

    # ifwe have only spikes and density, the probability mass of density is 1 - spikes
    sumDensProb <- 1 - temp.cov
    # proportion of density needed to finish the coverage
    propDensity  <- (coverage-temp.cov)/sumDensProb

    # deal with flat density
    if (all(round(density$y,10) == round(density$y[1],10))) {

      if (densityDiscrete) {
        n.bars  <- u.bound-l.bound+1
        HDI2    <- c((u.bound-l.bound)/2 - propDensity*n.bars/2 + .5, (u.bound-l.bound)/2 + propDensity*n.bars/2 - .5)
        HDI2[1] <- floor(HDI2[1])
        HDI2[2] <- ceiling(HDI2[2])
      } else {
        HDI2 <- c((u.bound-l.bound)/2-(u.bound-l.bound)*propDensity/2, (u.bound-l.bound)/2+(u.bound-l.bound)*propDensity/2)
      }

    } else {

      denMarginal <- list(
        x = density$x,
        y = density$y
      )
      class(denMarginal) <- "density"
      HDI2 <- HDInterval::hdi(denMarginal, propDensity, allowSplit = T)

    }

    HDI2 <- matrix(as.vector(HDI2), ncol = 2)
    HDI2[HDI2 >= u.bound - .001] <- u.bound
    HDI2[HDI2 <= l.bound + .001] <- l.bound

    # remove spikes covered by density
    if (length(spikes) != 0) {
      for (i in nrow(HDI):1) {
        if (any(HDI[i,1] >= HDI2[,1] & HDI2[,2] >= HDI[i,1]))HDI <- HDI[-i,]
      }
    }

    HDI  <- rbind(HDI, HDI2)

  }

  HDI <- HDI[order(HDI[,1]),]
  HDI <- matrix(as.vector(HDI), ncol = 2)

  return(cbind.data.frame(xStart = HDI[,1], xEnd = HDI[,2], g = "HPD", coverage = coverage))
}
.marginalCustomBinomialLS   <- function(density, spikes, lCI, uCI, densityDiscrete = FALSE) {

  if (!is.null(density) && !densityDiscrete)
    density$y <- density$y/nrow(density)
  if (is.null(density))
    density <- data.frame("y" = NULL, "x" = NULL)

  for (i in seq_along(spikes)) {
    density <- rbind(density[density$x <= spikes[[i]]$x,], spikes[[i]], density[spikes[[i]]$x < density$x,])
  }

  coverage <- sum(density$y[density$x >= lCI & density$x <= uCI])

  return(cbind.data.frame(xStart = lCI, xEnd = uCI, g = "custom", coverage = coverage, parameter = "theta"))
}
.marginalSupportBinomialLS  <- function(data, models, postDensity, postSpikes, BF) {

  # posterior spikes and density are already computed, we just need to get models
  priorSpikes   <- list()
  densityI      <- 0
  priorDensity  <- NULL
  tempResults   <- .testBinomialLS(data, models)
  for (i in 1:length(models)) {
    if (models[[i]]$type == "spike") {
      priorSpikes <- c(
        priorSpikes,
        list(data.frame(y = models[[i]]$priorWeight, x = models[[i]]$spikePoint, g = "__marginal"))
      )
    } else if (models[[i]]$type == "beta") {
      dfLinesPP   <- .dataLinesBinomialLS(data, models[[i]])
      dfLinesPP   <- dfLinesPP[dfLinesPP$g == "Prior",]
      dfLinesPP$y <- exp(log(dfLinesPP$y)+log(tempResults[i, "prior"]))
      dfLinesPP$g <- models[[i]]$name

      if (densityI == 0) {
        priorDensity   <- dfLinesPP
      } else {
        priorDensity$y <- priorDensity$y + dfLinesPP$y
      }
      densityI <- densityI + 1
    }
  }


  # compute BFs
  bfSpikes <- list()
  if (!is.null(priorDensity)) {
    bfDensity <- data.frame(
      y = exp(log(postDensity$y) - log(priorDensity$y)),
      x = postDensity$x
    )
    bfDensity$y[postDensity$y == 0] <- 0 # dealing with NaN's due to density aproximation
  } else {
    bfDensity <- data.frame(y = NULL, x = NULL)
  }
  if (length(priorSpikes) != 0) {
    for (i in 1:length(priorSpikes)) {
      bfSpikes[[i]] <- data.frame(
        x = postSpikes[[i]]$x,
        y = postSpikes[[i]]$y / priorSpikes[[i]]$y
      )
    }
  }


  if (length(bfSpikes) != 0) {
    for (i in 1:length(bfSpikes)) {
      bfDensity <- rbind(bfDensity[bfDensity$x <= bfSpikes[[i]]$x,], bfSpikes[[i]], bfDensity[bfSpikes[[i]]$x < bfDensity$x,])
    }
  }


  support <- .aproximateSupportLS(bfDensity$x, bfDensity$y > BF)

  support$lCI[support$lCI == .0005] <- 0
  support$uCI[support$uCI == .9995] <- 1

  if (nrow(support) > 0) {
    lCI      <- support$lCI
    uCI      <- support$uCI
    coverage <- 666 # not implemented
  } else {
    lCI      <- NA
    uCI      <- NA
    coverage <- 0
  }

  dat       <- data.frame(xStart = lCI, xEnd = uCI, g = "support", coverage = coverage, BF = round(BF, 2))

  return(dat)
}
.getDensityBetaLS           <- function(alpha, beta, lower, upper) {

  y <- c(
    .pbetaLS(.001, alpha, beta, lower, upper)*1000,
    .dbetaLS(seq(.0015, .9985, .001), alpha, beta, lower, upper),
    (1-.pbetaLS(.999, alpha, beta, lower, upper))*1000
  )
  x <- c(.0005, seq(.0015, .9985, .001), .9995)

  return(list(
    x = x,
    y = y
  ))
}
.is.wholenumber             <- function(x, tol = .Machine$double.eps^0.5)  abs(x - round(x)) < tol

# custom cdf/pdf/invcdf functions that include truncation
.dbetaLS                    <- function(x, alpha, beta, lower = 0, upper = 1){
  if (lower == 0 && upper == 1) {
    return(stats::dbeta(x, alpha, beta))
  } else {
    num <- stats::dbeta(x, alpha, beta, log = TRUE)
    den <- log(pbeta(upper, alpha, beta) - pbeta(lower, alpha, beta))
    lik <- exp(num  - den)
    lik[x < lower | x > upper] <- 0
    lik[is.nan(lik)] <- NA
    return(lik)
  }
}
.pbetaLS                    <- function(x, alpha, beta, lower = 0, upper = 1){
  if (lower == 0 && upper == 1) {
    return(stats::pbeta(x, alpha, beta))
  } else {
    p  <- stats::pbeta(x, alpha, beta)
    C1 <- stats::pbeta(lower, alpha, beta)
    C2 <- stats::pbeta(upper, alpha, beta)
    p  <- (p - C1) / (C2 - C1)
    p[x < lower] <- 0
    p[x > upper] <- 1
    p[is.nan(p)] <- NA
    return(p)
  }
}
.qbetaLS                    <- function(x, alpha, beta, lower = 0, upper = 1){
  if (lower == 0 && upper == 1) {
    return(stats::qbeta(x, alpha, beta))
  } else {

    q <- sapply(x, function(xi) {
      tempOptim <- stats::optim(
        par     = (lower + upper) / 2 ,
        fn      = function(p) ( .pbetaLS(p, alpha, beta, lower, upper) - xi)^2,
        lower   = lower,
        upper   = upper,
        method  = "Brent"
      )
      if (is.na(tempOptim$value) || tempOptim$value > 1e-5)
        return(NA)
      else
        return(tempOptim$par)
    })
    return(q)
  }
}
.betaMeanLS                 <- function(alpha, beta, lower = 0, upper = 1){
  if (lower == 0 && upper == 1) {
    return(alpha / (alpha + beta))
  } else {
    tempMean <- stats::integrate(function(x) x * .dbetaLS(x, alpha, beta, lower, upper), lower, upper)$value
    if (tempMean < lower || tempMean > upper)
      stop(gettext("Mean is outside of the truncation bounds -- numerical precision error."))
    return(tempMean)
  }
}
.betaModeLS                 <- function(alpha, beta, lower = 0, upper = 1){
  if (lower == 0 && upper == 1) {
    if (alpha == 1 && beta == 1)
      return("[0, 1]")
    else if (alpha < 1 && beta < 1 && alpha == beta)
      return("{0, 1}")
    else if (alpha <= 1 && beta > 1)
      return(0)
    else if (alpha  > 1 && beta <= 1)
      return(1)
    else
      return((alpha-1)/(alpha+beta-2))
  } else {
    if (alpha == 1 && beta == 1)
      return(paste0("[", lower, ", ", upper, "]"))
    else if (alpha < 1 && beta < 1 && alpha == beta && lower == (1-upper))
      return(paste0("{", lower, ", ", upper, "}"))
    else
      return(optim(
        par    = (lower + upper) / 2,
        fn     = function(p) -.dbetaLS(p, alpha, beta, lower, upper),
        lower  = lower,
        upper  = upper,
        method = "L-BFGS-B")$par)
  }
}

.dbbinomLS                  <- function(x, size, alpha, beta, lower = 0, upper = 1) {
  if (lower == 0 && upper == 1) {
    return(extraDistr::dbbinom(x, size, alpha, beta))
  } else {
    return(sapply(x, function(xi) {
      tempInt <- try(integrate(
        f     = function(p) {
          stats::dbinom(x = xi, size = size, prob = p) * .dbetaLS(p, alpha, beta, lower, upper)
        },
        lower = lower,
        upper = upper))
      if (jaspBase::isTryError(tempInt))
        return(NA)
      else
        return(tempInt$value)
    }))
  }
}
.pbbinomLS                  <- function(x, size, alpha, beta, lower = 0, upper = 1) {
  if (lower == 0 && upper == 1) {
    return(extraDistr::pbbinom(x, size, alpha, beta))
  } else {
    return(sapply(x, function(xi) {
      sum(.dbbinomLS(0:xi, size, alpha, beta, lower, upper))
    }))
  }
}
.qbbinomLS                  <- function(x, size, alpha, beta, lower = 0, upper = 1) {
  if (lower == 0 && upper == 1) {
    # return(extraDistr::qbbinom(x, size, alpha, beta))
    # the rounding is due to numerical imprecision in extraDistr::pbbinom
    return(c(0:size)[match(TRUE, round(sapply(0:size, function(s) extraDistr::pbbinom(s, size, alpha, beta)),10) >= x)])
  } else {
    return(c(0:size)[match(TRUE, round(sapply(0:size, function(s) .pbbinomLS(s, size, alpha, beta, lower, upper)),10) >= x)])
  }
}
.bbinomSdLS                 <- function(N, alpha, beta, lower = 0, upper = 1, prop = FALSE) {

  if (prop) d <- N else d <- 1

  if (lower == 0 && upper == 1) {
    return(sqrt( (N*alpha*beta*(N+alpha+beta)) / ( (alpha+beta)^2*(alpha+beta+1) ) ) / d)
  } else {
    return(sqrt(sum(sapply(0:N, function(x) x^2 * .dbbinomLS(x, N, alpha, beta, lower, upper))) - .bbinomMeanLS(N, alpha, beta, lower, upper)^2) / d)
  }
}
.bbinomMeanLS               <- function(N, alpha, beta, lower = 0, upper = 1, prop = FALSE) {

  if (prop) d <- N else d <- 1

  if (lower == 0 && upper == 1) {
    return(alpha * N / (alpha + beta) / d)
  } else {
    return(sum(sapply(0:N, function(x) x * .dbbinomLS(x, N, alpha, beta, lower, upper))) / d)
  }
}
.bbinomModeLS               <- function(N, alpha, beta, lower = 0, upper = 1, prop = FALSE) {

  if (prop) d <- N else d <- 1

  if (lower == 0 && upper == 1) {
    if (alpha == 1 && beta == 1)
      return(paste0("[0, ", N / d,"]"))
    else if (alpha < 1 && beta < 1 && alpha == beta)
      return(paste0("{0", ", ", N / d,"}"))
    else if (alpha <= 1 && beta > 1)
      return(0)
    else if (alpha  > 1 && beta <= 1)
      return(N / d)
  }

  tempD   <- round(.dbbinomLS(0:N, N, alpha, beta, lower, upper), 10)
  tempMed <- c(0:N)[tempD == max(tempD)]
  if (length(tempMed) > 1) {
    return(paste0("{", paste(tempMed / d, collapse = ", "), "}"))
  } else {
    return(tempMed / d)
  }
}

.binomModeLS                <- function(N, p, prop = FALSE) {
  if (prop) d <- N else d <- 1
  if (p == 0)
    return(0)
  else if (p == 1)
    return(N / d)
  else if (.is.wholenumber((N + 1)*p))
    return(paste0("{", ((N + 1)*p-1) / d, ", ", ((N + 1)*p) / d,  "}"))
  else
    return(floor((N + 1)*p) / d)
}
.binomSdLS                  <- function(N, p, prop = FALSE) {
  if (prop) d <- N else d <- 1

  sd <- sqrt( N*p*(1-p) )

  return(sd / d)
}

# plotting functions
.dataLinesBinomialLS        <- function(data, prior) {

  xSeq   <- round(seq(.001, .999, .001), 5)
  yPost  <- round((.pbetaLS(xSeq + .001, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]]) - .pbetaLS(xSeq - .001, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]]))*(1/(.001*2)),10)
  yPrior <- round((.pbetaLS(xSeq + .001, prior[["betaPriorAlpha"]], prior[["betaPriorBeta"]], prior[["truncationLower"]], prior[["truncationUpper"]]) - .pbetaLS(xSeq - .001, prior[["betaPriorAlpha"]], prior[["betaPriorBeta"]], prior[["truncationLower"]], prior[["truncationUpper"]]))*(1/(.001*2)),10)

  linesGroup <- c(yPost, yPrior)
  thetaGroup <- c(xSeq, xSeq)
  nameGroup  <- c(rep("Posterior", length(xSeq)), rep("Prior", length(xSeq)))

  dat        <- data.frame(x = thetaGroup, y = linesGroup, g = nameGroup)
  return(dat)
}
.dataHPDBinomialLS          <- function(data, prior, coverage, n = NULL, type = c("parameter", "prediction")) {

  if (type == "parameter") {

    if (prior[["type"]] == "spike")
      x <- matrix(prior[["spikePoint"]], ncol = 2, nrow = 1)
    else if (prior[["type"]] == "beta")
      x <- .betaHDILS(prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]], coverage)


  } else if (type == "prediction") {

    if (prior[["type"]] == "spike")
      x <- .binomialHDILS(n, prior[["spikePoint"]], coverage)
    else if (prior[["type"]] == "beta")
      x <- .betabinomialHDILS(n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]], coverage)


  }

  dat       <- data.frame(xStart = x[,1], xEnd = x[,2], g = "HPD", coverage = coverage)
  if (type == "parameter" && prior[["type"]] == "beta")
    dat$isContinuous <- TRUE
  return(dat)
}
.dataCentralBinomialLS      <- function(data, prior, coverage, n = NULL, type = c("parameter", "prediction")) {

  if (type == "parameter") {

    if (prior[["type"]] == "spike")
      x <- matrix(prior[["spikePoint"]], ncol = 2, nrow = 1)
    else if (prior[["type"]] == "beta")
      x <- .qbetaLS(c((1 - coverage)/2, 1 - (1 - coverage)/2), prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])


  } else if (type == "prediction") {
    # adding  (+ 1e-5) to the first lower bound because the quantile function is not inverse of cumulative
    # distribution function and the lower boundary is not part of the interval. Wanted to write custom
    # quantile function for the lower bound, however, the approximation in R results in inability to fix
    # the borderline cases: CI for BinomialLS distribution with 3 trials, probability .5 and coverage 75%
    if (prior[["type"]] == "spike")
      x <- qbinom(c((1 - coverage)/2 + 1e-5, 1 - (1 - coverage)/2), n, prior[["spikePoint"]])
    else if (prior[["type"]] == "beta")
      x <- c(
        .qbbinomLS((1 - coverage)/2 + 1e-5,  n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]]),
        .qbbinomLS(1 - (1 - coverage)/2,     n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
      )


  }

  dat       <- data.frame(xStart = x[1], xEnd = x[2], g = "central", coverage = coverage)
  return(dat)
}
.dataCustomBinomialLS       <- function(data, prior, lCI, uCI, n = NULL, type = c("parameter", "prediction")) {

  if (type == "parameter") {

    if (prior[["type"]] == "spike")
      coverage <- ifelse (lCI <= prior[["spikePoint"]] & prior[["spikePoint"]] <= uCI, 1, 0)
    else if (prior[["type"]] == "beta") {
      if (uCI >= prior[["truncationUpper"]] && lCI <= prior[["truncationLower"]])
        coverage <- 1
      else
        coverage <- .pbetaLS(uCI, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]]) -
          .pbetaLS(lCI, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
    }



  } else if (type == "prediction") {

    if (prior[["type"]] == "spike")
      coverage <- sum(sapply(lCI:uCI, function(s)
        stats::dbinom(s, n, prior[["spikePoint"]])))
    else if (prior[["type"]] == "beta")
      coverage <- sum(sapply(lCI:uCI, function(s)
        .dbbinomLS(s, n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])))

  }


  dat       <- data.frame(xStart = lCI, xEnd = uCI, g = "custom", coverage = coverage, parameter = "theta")
  return(dat)
}
.dataSupportBinomialLS      <- function(data, prior, BF) {

  if (prior[["type"]] == "spike") {
    coverage <- 1
    lCI      <- prior[["spikePoint"]]
    uCI      <- prior[["spikePoint"]]
  } else if (prior[["type"]] == "beta") {

    x        <- .betaSupportLS(prior[["betaPriorAlpha"]], prior[["betaPriorBeta"]], prior[["truncationLower"]], prior[["truncationUpper"]], data$nSuccesses, data$nFailures, BF)

    if (nrow(x) > 0) {
      lCI      <- x$lCI
      uCI      <- x$uCI
      coverage <- sum(sapply(1:length(lCI),function(i) {
        .pbetaLS(uCI[i], prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]]) -
          .pbetaLS(lCI[i], prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
      }))
    } else {
      lCI      <- NA
      uCI      <- NA
      coverage <- 0
    }
  }

  dat       <- data.frame(xStart = lCI, xEnd = uCI, g = "support", coverage = coverage, BF = round(BF, 2))
  return(dat)
}
.dataProportionBinomialLS   <- function(data) {

  theta <- data$nSuccesses / (data$nSuccesses + data$nFailures)
  dat   <- data.frame(x = theta, y = 0, g = gettext("Sample proportion"))

  return(dat)
}
.dataHistBinomialLS         <- function(data, prior, n) {

  x <- 0:n

  if (prior[["type"]] == "spike")
    y <- stats::dbinom(x, n, prior[["spikePoint"]])
  else if (prior[["type"]] == "beta")
    y <- .dbbinomLS(x, n, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])


  dat <- data.frame(x = x, y = y)
  return(dat)
}
.dataHistBinomialLS2        <- function(data, prior, n) {

  x <- 0:n
  y <- .predictBinomialValuesLS(data, prior, n)

  xNew <- x[sort(rep(1:length(x),2))] + c(-.5, +.5)
  yNew <- y[sort(rep(1:length(x),2))]

  dat <- data.frame(x = xNew, y = yNew)
  return(dat)
}
.dataArrowBinomialLS        <- function(prior) {
  dat       <- data.frame(x = prior[["spikePoint"]], yStart = 0, yEnd = 1, g = "Prior = Posterior")
  return(dat)
}
.estimateDataPointBinomial  <- function(data, prior, N, type = c("parameter", "prediction"), estimate = c("mean", "median", "mode"), prop = FALSE) {

  if (type == "parameter") {
    l <- .estimateBinomialLS(data, prior)[[estimate]]
    if (prior[["type"]] == "spike") {
      x <- .estimateBinomialLS(data, prior)[[estimate]]
      y <- 1
    } else if (prior[["type"]] == "beta") {
      if (estimate == "mode" && prior[["betaPriorAlpha"]] + data$nSuccesses == 1 && prior[["betaPriorBeta"]] + data$nFailures == 1) {
        x <- NA
        y <- NA
      } else if (estimate == "mode" && prior[["betaPriorAlpha"]] + data$nSuccesses < 1 && prior[["betaPriorBeta"]] + data$nFailures < 1 &&
                 prior[["betaPriorAlpha"]] + data$nSuccesses == prior[["betaPriorBeta"]] + data$nFailures) {
        x <- c(0, 1)
        y <- .getDensityBetaLS(prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
        y <- y$y[c(1, length(y$y))]
      } else {
        x <- .estimateBinomialLS(data, prior)[[estimate]]
        y <- .dbetaLS(x, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
      }
    }

  } else if (type == "prediction") {
    options <- list(posteriorPredictionNumberOfFutureTrials = N)
    l <- .predictBinomialLS(data, prior, options, prop)[[estimate]]
    if (prop) d <- N else d <- 1

    if (prior[["type"]] == "spike") {
      if (.is.wholenumber((N + 1)*prior[["spikePoint"]]) && estimate == "mode")
        x <- c( (N + 1)*prior[["spikePoint"]], (N + 1)*prior[["spikePoint"]]-1) / d
      else
        x <- .predictBinomialLS(data, prior, options, prop)[[estimate]]

      y <- stats::dbinom(x * d, N, prior[["spikePoint"]])
    } else if (prior[["type"]] == "beta") {

      x <- .predictBinomialLS(data, prior, options, prop)[[estimate]]
      if (estimate == "mode" && !is.numeric(x)) {
        if (prior[["betaPriorAlpha"]] + data$nSuccesses == 1 && prior[["betaPriorBeta"]] + data$nFailures == 1)
          x <- c(NA)
        else if (prior[["betaPriorAlpha"]] + data$nSuccesses < 1 && prior[["betaPriorBeta"]] + data$nFailures < 1 &&
                 prior[["betaPriorAlpha"]] + data$nSuccesses == prior[["betaPriorBeta"]] + data$nFailures)
          x <- c(0, N) / d
        else {
          x <- .dbbinomLS(0:N, N, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
          x <- c(0:N)[x == max(x)] / d
        }
      }
      y <- .dbbinomLS(x * d, N, prior[["betaPriorAlpha"]] + data$nSuccesses, prior[["betaPriorBeta"]] + data$nFailures, prior[["truncationLower"]], prior[["truncationUpper"]])
    }

  }

  dat <- data.frame(x = x, y = y, estimate = estimate, l = l)
  return(dat)
}
.dataPointMarginalBinomial  <- function(data, options, allLines, allSpikes, N, type = c("parameter", "prediction"), type2 = c("Prior", "Posterior"), estimate = c("mean", "median", "mode"), prop = FALSE) {

  if (is.null(data))
    data <- list(
      "nSuccesses" = 0,
      "nFailures"  = 0
    )

  if (estimate == "median") {
    if (type == "prediction" && !is.null(allLines))allLines$y <- allLines$y * length(allLines$y)
    tempDf <- .marginalCentralBinomialLS(allLines, allSpikes, coverage = 0)
    if (type == "prediction" && !is.null(allLines))allLines$y <- allLines$y / length(allLines$y)
    x <- tempDf$xStart
    if (length(allSpikes) > 0) {
      spikeY <- sapply(allSpikes, function(s) {
        tempY <- s$y[s$x == x]
        if (length(tempY) == 0)
          return(NA)
        else
          return(tempY)

      })
      if (length(na.omit(spikeY)) != 0) {
        spikeY <- max(spikeY, na.rm = T)
        y       <- spikeY
      } else
        spikeY <- NULL

    } else
      spikeY <- NULL

    if (is.null(spikeY))
      y <- allLines$y[allLines$x == x]


    return(data.frame(x = x, y = y, estimate = estimate, l = x, spike = !is.null(spikeY)))

  } else if (estimate == "mean") {

    tempTests <- .testBinomialLS(data, options[["models"]])

    if (type == "parameter") {

      tempEstimates <- sapply(options[["models"]],function(prior).estimateBinomialLS(data, prior), simplify = F)
      tempEstimates <- do.call(rbind.data.frame, tempEstimates)

      x <- sum(tempTests[,tolower(type2)] * tempEstimates[,"mean"])

      if (length(allSpikes) > 0) {
        spikeY <- sapply(allSpikes, function(s) {
          tempY <- s$y[s$x == x]
          if (length(tempY) == 0)
            return(NA)
          else
            return(tempY)

        })
        if (length(na.omit(spikeY)) != 0) {
          spikeY <- max(spikeY, na.rm = T)
          y       <- spikeY
        } else
          spikeY <- NULL

      } else
        spikeY <- NULL

      if (is.null(spikeY)) {
        if (any(allLines$x == x))
          y <- allLines$y[allLines$x == x]
        else
          y <- allLines$y[which.max(allLines$x > x)]/2 + allLines$y[which.max(allLines$x > x)-1]/2
      }

      if (length(y) == 0)y <- 0
      return(data.frame(x = x, y = y, estimate = estimate, l = x, spike = !is.null(spikeY)))

    } else if (type == "prediction") {

      options[["posteriorPredictionNumberOfFutureTrials"]] <- N
      tempPredictions <- sapply(options[["models"]],function(prior).predictBinomialLS(data, prior, options, prop), simplify = F)
      tempPredictions <- do.call(rbind.data.frame, tempPredictions)

      x <- sum(tempTests[,tolower(type2)] * tempPredictions[,"mean"])

      if (any(allLines$x == x))
        y <- allLines$y[allLines$x == x]
      else
        y <- 0

      return(data.frame(x = x, y = y, estimate = estimate, l = x, spike = FALSE))
    }

  } else if (estimate == "mode") {

    if (prop) d <- N else d <- 1

    if (length(allSpikes) > 0) {
      spikeY <- max(sapply(allSpikes, function(s)s[["y"]]))
      y       <- spikeY
      x       <- unique(unlist(sapply(allSpikes, function(s)s[["x"]][s[["y"]] == spikeY])))
      if (length(x) > 1)
        l <-  paste0("{", paste(x, collapse = ", "), "}")
      else
        l <- x

    } else
      spikeY <- NULL

    if (is.null(spikeY)) {
      if (all(round(allLines$y,10) == round(allLines$y[1],10))) {
        y <- NA
        x <- NA
        if (prop)
          l <- paste0("[", 0, ", ", 1, "]")
        else {
          if (type == "prediction")
            l <- paste0("[", 0, ", ", N, "]")
          else
            l <- paste0("[", 0, ", ", 1, "]")
        }
      } else {
        y <- allLines$y[allLines$y == max(allLines$y)]
        x <- allLines$x[allLines$y == max(allLines$y)]
        x[x == .0005] <- 0
        x[x == .9995] <- 1
        if (length(x) > 1)
          l <- paste0("{", paste(x, collapse = ", "), "}")
        else
          l <- x
      }

    }

    return(data.frame(x = x, y = y, estimate = estimate, l = l, spike = !is.null(spikeY)))
  }
}

# all settings dependent on data input
.dataDependenciesBinomialLS <- c("dataInputType",
                                   "dataCountsSuccesses", "dataCountsFailures", # for Counts
                                   "dataSequenceSequenceOfObservations",    "dataSequenceSuccesses", "dataSequenceFailures",  # for Sequence
                                   "dataVariableSelected", "dataVariableSuccesses", "dataVariableFailures",  # for Variable
                                   "models")

