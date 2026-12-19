# jaspMixedModels Changelog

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

# jaspMixedModels (development version)

## Fixed
* Fixed several bugs in `MixedModelsCommon.R`:
  * Bayesian diagnostic scatterplots now compute axis breaks from the plotted `x`/`y` columns instead of missing `val1`/`val2` columns.
  * `.mmPlot` and `.mmTrends` now check for `"LMM"` instead of `"LMN"` when unwrapping Type II `full_model` lists.
  * `.mmMarginalMeans` and `.mmTrends` now set `emmeans`'s `lmerTest.limit` option instead of `mmrTest.limit` when forcing df estimation.
  * `.mmTrends` now checks `EMTresults` instead of `contrastsTrends` when reusing cached results.
  * `.mmContrasts` now safely parses numeric and simple arithmetic contrast weights (reporting invalid entries instead of evaluating arbitrary expressions) and adds footnotes once per table instead of once per row.
  * `.mmSummaryStanova` no longer overwrites `varName` across rows and now preserves interaction separators and spaces in factor level names.
* Linear and Generalized Linear Mixed Models: unticking *Correlations* now also removes the correlations for factor random slopes. Previously, lme4's `||` syntax still estimated a correlated random effect for every level of the factor. The random slopes are now entered as their numeric contrast columns, as in `afex::mixed(expand_re = TRUE)`.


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
