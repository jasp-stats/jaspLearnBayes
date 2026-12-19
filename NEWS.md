# jaspLearnBayes Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspLearnBayes (development version)


## Fixed
* Fixed Binomial Testing and Binomial Estimation stopping with an error when the credible interval of a prior or posterior plot contains no point of the plotted density line, as with very narrow distributions ([INTERNAL-jasp#1293](https://github.com/jasp-stats/INTERNAL-jasp/issues/1293)).
* Fixed the HPD intervals of beta priors and posteriors in Binomial Testing and Binomial Estimation being found on a grid with .001 spacing, which shifted their ends by up to about .001 and made the intervals of very narrow distributions too wide or shrink to one point; they are now computed from the quantile function of the (truncated) beta distribution, with the grid kept for extreme cases such as shape parameters above 1e15.
* Binary classification: the credible interval of the "Rareness" in the confusion matrix is now the complement of the prevalence interval with swapped bounds (the lower bound was larger than the upper bound).
* Fixed Game of Chance stopping with an unclear error when all win probabilities are zero ([jasp-stats/INTERNAL-jasp#2607](https://github.com/jasp-stats/INTERNAL-jasp/issues/2607)).
* Fixed `.evaluatePriors()` not validating `truncationUpper > 1` or `truncationLower <= truncationUpper` and passing the parameter name instead of the model/hypothesis name to the truncation range error message in Binomial Estimation and Binomial Testing.
* Fixed `.marginalHPDBinomialLS()` sorting spikes in ascending instead of descending order of probability mass, which could include low-mass spikes in marginal HPD sets.
* Fixed Binomial Testing posterior predictive marginal central credible intervals reading the prior predictive CI mass option instead of the posterior predictive CI mass option.
* Fixed Buffon's Needle Manipulation omitting `priorAlpha` and `priorBeta` from the summary table posterior interval/median/mass and from the CI annotations of both distribution plots (reusing the shared `.buffonsNeedlePosterior()` helper).
* Fixed Binary Classification ROC computation extracting `sensitivity` instead of `prevalence`, added missing `Notation` and `Interpretation` entries for the four additional statistics (`pretestOdds`, `positiveLikelihoodRatio`, `negativeLikelihoodRatio`, `fMeasure`), and replaced rare-event icon-plot tiles with exact merged rectangles so large grids render and convert to interactive plots quickly.

---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
