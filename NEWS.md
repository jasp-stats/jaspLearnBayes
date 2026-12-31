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
* Make learning-analysis explanations translatable as complete messages, align prediction guidance with the actual controls and predicted data, and correct missing observed-data guidance, plot/interval selection, and unused formatting arguments.
- Localize learning-analysis selectors, standalone plot labels and validation messages.

* Binomial Estimation now preserves the probability label on sequential interval plots during code coverage runs.
* Fixed Binomial Testing and Binomial Estimation stopping with an error when the credible interval of a prior or posterior plot contains no point of the plotted density line, as with very narrow distributions ([INTERNAL-jasp#1293](https://github.com/jasp-stats/INTERNAL-jasp/issues/1293)).
* Fixed the HPD intervals of beta priors and posteriors in Binomial Testing and Binomial Estimation being found on a grid with .001 spacing, which shifted their ends by up to about .001 and made the intervals of very narrow distributions too wide or shrink to one point; they are now computed from the quantile function of the (truncated) beta distribution, with the grid kept for extreme cases such as shape parameters above 1e15.
* Binary classification: the credible interval of the "Rareness" in the confusion matrix is now the complement of the prevalence interval with swapped bounds (the lower bound was larger than the upper bound).
* Fixed Game of Chance stopping with an unclear error when all win probabilities are zero ([jasp-stats/INTERNAL-jasp#2607](https://github.com/jasp-stats/INTERNAL-jasp/issues/2607)).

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
