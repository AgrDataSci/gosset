gosset (development version)
=========================

### BUG FIXES

These fixes come from issue #48, found while porting gosset to Python 
(pygosset). All but the first change results.

* DESCRIPTION parses again. `Authors@R` missed a closing parenthesis, so 
  the package did not install from GitHub.
* `crossvalidation()` pairs each observed ranking with the prediction of 
  its own participant when computing Kendall's tau. With 
  `rank_tricot(..., additional.rank)` the rankings of a participant sit 
  together, while the predictions were stacked as four blocks of all 
  participants, so most rows compared one participant's rankings with 
  another's prediction. With the beans data (folds by season) tau per fold 
  changes from 0.072, 0.093, 0.188, -0.071 and 0.103 to 0.085, 0.103, 
  0.167, -0.030 and 0.088.
* `AIC()` and `deviance()` of a gnm model on `newdata` no longer refit the 
  model on `newdata`. The misspelled `contrain` and `contrainTo` were 
  ignored by gnm. Both now evaluate the training fit on `newdata` through 
  `predict()` and the model family, and AIC is penalised by the parameters 
  of the training fit. Held-out AIC, deviance and pseudo R-squared from 
  `crossvalidation()` for gnm models change.
* `pseudoR2()` of a Plackett-Luce tree on `newdata` takes the null 
  log-likelihood of the rankings in `newdata`. It took the null 
  log-likelihood of the training data from the root node, so held-out 
  McFadden, MaxLik and Cragg-Uhler compared two different samples.
* `btpermute()` indexes items by the factor levels of the players. It 
  used `unique()` of the first player, which missed items that never play 
  first and followed the order of first appearance, so most contests got 
  the wrong item and those with the missing item were dropped. In 
  `kenyachoice` item J never plays first and 208 of 936 contests were 
  dropped. Selected variables can change.
* `btpermute()` returns the Bradley-Terry model without covariates when no 
  real variable is selected. It stopped with a parsing error, and 
  `x[-which(...)]` returned no variable when none was permuted.
* `regret(tree, bootstrap = FALSE)` runs. It dropped the covariance matrix 
  and then asked qvcalc for quasi-variances, which need it. Only the 
  point estimates are used now.
* Fixes from issue #50, found in the same port.
  * `btpermute()` runs with a single predictor. Subsetting `predictors` 
    dropped the data frame to a vector and setting its row names failed.
  * `kendallTau_permute()` counts permutations whose difference in tau 
    equals the observed one. Tau takes discrete values, so such ties are 
    common, and those that rounded just below the observed value were 
    dropped from the `>=` count. P-values can rise.
  * `AIC()` and `deviance()` of a gnm model on `newdata` keep the 
    dispersion of the training fit for gaussian, Gamma and inverse 
    gaussian families. It was estimated from the residuals of `newdata`, 
    which refits part of the model on the test fold. Held-out AIC with 
    `Temp ~ Wind` on `airquality` changes by 1 to 2.5 per fold. Poisson 
    and binomial models are unchanged.

### INTERNAL

* Sam Dumble (Stats4SD) is credited as contributor. He wrote the original
  code of the internal `multcompPL()` and of `anova()` for Plackett-Luce
  models in 2019, for the first automated ClimMob reports.

gosset 2.0.1 (2026-12-02)
=========================

### BUG FIXES

* `kendallTau_permute()` runs in a single process. It used 
  `parallel::mclapply()` with all but one core, which fails on Windows 
  and on single-core machines. Results are unchanged.

### INTERNAL

* `citation("gosset")` lists the authors of the SoftwareX paper in the 
  published order (de Sousa, Brown, Steinke, van Etten) and adds the 
  volume and article number. Adds `.zenodo.json` for the Zenodo archive.
* Removes parallel from Imports and methods from Depends. Drops unused 
  imports from methods, `PlackettLuce::freq()` and `partykit::partynode()`.

### VIGNETTES

* The cassava vignette is rewritten around a breeding decision, which 
  clones to advance for the gari-eba market. The two countries tested 
  different genotypes, so each market is now analysed on its own, and 
  the genotypes tested in both are used to compare the markets. The 
  vignette adds reliability against the check with uncertainty, the 
  traits that drive acceptance, consumer segments with a Plackett-Luce 
  tree, and a selection against the IITA target product profiles for 
  processing cassava in GloMIP (TPP00599 and TPP00600). Essential traits 
  act as a gate against the check, and the clones that pass are ranked 
  with weights from the profile requirement levels, compared with 
  weights from the consumer data.
* The common bean vignette downloads CHIRPS from the CHC server, adds a 
  section on regret across environments, and computes the results 
  quoted in the text.
* ClimMobTools is no longer used and is removed from Suggests.

### DATA

* `cassava` gains four survey variables, `latitude`, `longitude`, 
  `marital_status` and `occupation`. They come after the 27 existing 
  columns, so code that selects columns by name or by position runs 
  without edits. Suggested by Lily Clements (IDEMS International).
* `id` now holds the site id of the tricot data publication, the trial 
  id followed by the package number. For example "Benue-pkg1" becomes 
  "1a0d475458cv-1" and Cameroon "1" becomes "8689c5ca397v-1". Code that 
  splits the data by the old `id` prefix needs the trial id instead.
* The old Nigerian prefixes were swapped at data collection. Records 
  starting with "Benue" were tested in Osun State (trial 1a0d475458cv) 
  and those starting with "Osun" in Benue State (trial 5bb32037a69v).
* `cassava` now comes from the tricot data publication 
  (doi:10.5281/zenodo.17112491) and is dedicated to the public domain 
  under CC0 1.0. Coordinates are rounded to two decimals, as published 
  there, to protect participants.
* `occupation` groups the answers into six classes. Nigeria recorded 
  free text and Cameroon closed classes, so both follow the classes of 
  the Cameroon survey plus "Student". `marital_status` was recorded in 
  Nigeria only. Both come from the replication data of Olaosebikan et 
  al. (2023). The steps are in `dev/cassava-add-survey-columns.R`.

gosset 2.0.0 (2026-11-23)
=========================

This is the first CRAN release since 1.5.1. It includes every change in 
1.6.0, which was released on GitHub only, so read both sections when 
upgrading from CRAN. The major version reflects three things. Several 
functions return different results after a statistical review, the 
package drops five dependencies, and tree plots are drawn without 
ggparty. Function names and arguments are unchanged, and code written 
for 1.5.1 runs without edits.

### CHANGES IN RESULTS

* `kendallW()` now uses only the items each participant ranked. Observed
  rankings mark unranked items with 0, and earlier versions kept those 
  zeros as tied ranks against the predicted ranks of all items. With 
  tricot data, where each participant ranks three of many items, this 
  distorted W. Expect different values for trees fitted on tricot data.
  Rows with fewer than two ranked items are skipped. Results on complete
  rankings are unchanged.
* `likelihood_ratio()` computes the degrees of freedom as the sum of the
  ranks of the group models minus the rank of the global model. Earlier
  versions used the difference in residual degrees of freedom. 
  PlackettLuce counts residual df from the possible selections in each 
  choice set, which depend on the largest tie order in the data. When 
  groups differed in tie structure, the residual df were not additive and
  the test could get thousands of spurious degrees of freedom and a 
  p-value near 1. Results are unchanged when all groups share the same 
  tie structure. Reported by Sergio Castro Pacheco (CIRAD).

### BUG FIXES

* `plot()` on a `pltree` object failed with "`mapping` must be created by 
  `aes()`" under current ggplot2 releases, which caused the CRAN check 
  errors for 1.5.1. The error came from ggparty, which rebuilds `aes()` 
  objects in a way ggplot2 now rejects and which fails its own CRAN 
  checks for the same reason. The tree branches are now drawn with 
  ggplot2 and partykit. The internal `build_tree_branches()` keeps its 
  signature and still returns a ggplot object, so ClimMob-analysis is 
  unaffected. Edge and node labels look slightly different.
* `plot()` on `PlackettLuce` and `pltree` objects no longer gives 
  ggplot2 deprecation warnings. `geom_errorbarh()` is replaced by 
  `geom_errorbar(orientation = "y")` and `size` by `linewidth` for lines.
* `btpermute()` failed with "subscript out of bounds" when 
  `n.iterations` was smaller than the number of predictors, because the
  model formulas were built per iteration instead of per predictor.
* `grid::unit()` was used without grid being declared, and is now 
  `ggplot2::unit()`.

### DEPENDENCIES

* gosset imports 9 packages instead of 14.
* ggparty is no longer used (see BUG FIXES).
* DescTools, tidyr and lifecycle are no longer used. `kendallW()` 
  computes W in base R, `rank_numeric()` reshapes data in base R, and the
  soft deprecation of `rank_numeric()` is a base R warning given once per
  session.
* BradleyTerry2 and ggrepel move to Suggests. `btpermute()` asks for 
  BradleyTerry2 when it is missing. `compare()` uses ggrepel for the 
  labels when it is installed and `geom_text()` otherwise.
* ggplot2 (>= 3.4.0) is required, for `linewidth`.

### TESTS AND DOCUMENTATION

* New unit tests for tree plots, `kendallW()`, `rank_numeric()`, 
  `compare()` and `btpermute()`. The suite has 120 tests and runs 
  without warnings.
* `kendallW()` has an example and documents how unranked items are 
  handled.
* README rewritten with a quick start, a guide to the main functions and
  a summary of this release.

gosset 1.6.0 (2026-10-31, GitHub only)
=========================

This release corrects statistical errors found in a review of the package.
Some results change. Check the items under CHANGES IN RESULTS before
comparing with analyses run on earlier versions.

### CHANGES IN RESULTS

* `kendallTau()` on matrices tests the average tau with each row
  (participant) as an independent ranking, and weights rows by their
  number of pairs. Earlier versions pooled all pairs into one ranking of
  `N_effective` items, which understated precision. With 2,000 random
  triads the z-values had a standard deviation of about 0.2 instead of 1,
  so real associations were often reported as not significant. Expect
  larger z-values and smaller p-values in trials with many participants.
  Average tau is unchanged for complete triads. `N_effective` is still
  reported, for reference only.
* `kendallTau()` gains `alternative = c("two.sided", "greater", "less")`.
  The default is now two-sided. Earlier versions reported a one-sided
  p-value for a positive association. The column name `Pr(>|z|)` is
  unchanged. `null.rm` is now passed from the matrix method to each row.
* `crossvalidation()` reports Kendall's tau for Plackett-Luce trees on the
  held-out test set. Earlier versions compared predictions with the
  training rankings, an in-sample measure. Values will be lower and
  honest.
* `preference_index()` counts each item once per set. Earlier versions
  inflated `n` by the number of other items in each set and gave larger
  sets more weight in the averages. Sets with a single ranked item are
  skipped. The bottom probability is computed exactly by recursion over
  subsets.
* `regret()` assigns each regret to the right item when nodes are not in
  sorted order (for example terminal node 10 before node 3). This affected
  trees with node ids of 10 or more, including `worthSE` and `regretSE`.
* `regret()` weights nodes by their share of observations for `pltree`
  objects, and models by their number of rankings for lists of
  `PlackettLuce` models, so a small node no longer counts as much as a
  large one. Worst regret, a worst case, is not weighted. The new
  `node.weights` argument sets weights; equal weights reproduce the
  previous results.
* `anova()` for Plackett-Luce models no longer rounds the log-likelihood
  difference before computing the statistic, and computes the p-value
  with `lower.tail = FALSE`.
* `likelihood_ratio()` computes the p-value with `lower.tail = FALSE`.

* `kendallTau_bootstrap()` resamples participants with replacement and
  returns the pair-weighted average tau of each resample. Earlier versions
  computed tau on only four subsets of the data and bootstrapped those four
  values, which gave a poor estimate of the variability of tau. The
  function also reset the random number stream; with `seed` it now leaves
  the caller's stream unchanged, and without `seed` it uses the current
  stream. Arguments and output format are unchanged.

### BUG FIXES

* `crossvalidation()` keeps folds aligned with the data when rows are
  dropped for missing values, accepts folds given as a list of training
  rows, stops with an error when a model or a score cannot be computed
  (instead of returning zeros), and no longer changes the caller's random
  number stream when `seed` is given. The package of the model (for
  example 'PlackettLuce' or 'gnm') must be attached, and the function
  says so when it is not.
* `likelihood_ratio()` checks the `split` vector, accepts grouped rankings
  as in its documented example and passes `...` to `PlackettLuce()`.
* `rank_tricot2()` reads factor ranks by their values and gains
  `strict = FALSE`, an opt-in check for missing, duplicated, tied and
  non-consecutive ranks.
* `rank_tricot()` warns when the same item appears twice in a row.

### TESTS AND DOCUMENTATION

* Corrected typos and unclear wording in the help pages (for example
  `btpermute()` named a non-existent argument `n.iteractions`, and the
  arguments of the default method of `kendallW()` were described as
  `pltree` objects).

* Unit tests in `tests/testthat` cover these functions and run under
  `R CMD check`, including a simulation of the null distribution of
  `kendallTau()`.
* Added an R CMD check workflow for Linux, macOS and Windows, and
  `AGENTS.md`, a guide for AI agents working on the package.

gosset 1.5.1 (2025-11-19)
=========================

### NEW FEATURES

* Added `preference_index()` to compute a model-based preference index  
  from Plackett–Luce worth parameters.  
  The function reports, for each item:
  - expected top probability (%),
  - expected bottom probability (%),
  - net winning probability (%), and
  - normalized worth.

* Added `rank_tricot2()` — a redesigned ranking parser for *tricot* data.  
  The function:
  - handles ties and missing values more robustly,  
  - enforces stricter validation of A–B–C syntax,  
  - provides clearer error messages, and  
  - returns rankings in a format consistent with Plackett–Luce models.

### IMPROVEMENTS

* Updated internal utilities in `rank_numeric()` to interface with `rank_tricot2()` for improved performance and error handling.
* Minor internal cleanup (no user-visible behavioural changes).

### BUG FIXES

* None reported for this release.


gosset 1.4 (2024-12-04)
=========================

### IMPROVEMENTS

* manage factor levels in `plot.pltree()`
* introduces the functions `kendallTau_permute()` and `kendallTau_bootstrap()`
* adds S3 method to plot PlackettLuce objects using `plot.PlackettLuce()`
* adds `cassava` to the datasets
* adds `cassava` consumer testing data and new vignette
* improves readability of common bean vignette
* coefficients from `worth_map()` are extracted using `stats::coefficients()` instead of `psychotools::itempar()`
* update the bean vignette


gosset 1.3 (2024-05-26)
=========================

### IMPROVEMENTS

* Implements the function `resample()` to re-sample Plackett-Luce coefficients
* Adds standard errors in `regret()`  
* Adds `pairwise_probs()` to compare worth parameters following the Luce's Axiom

###  BUG FIXES
* Fix the computation of maximized regret in `regret()`. Using `sum(x^2)` instead of `sum(x)^2`


gosset 1.2 (2023-07-03)
=========================

### IMPROVEMENTS

* Implement `anova()` method for PlackettLuce models
* Implement likelihood-ratio test for PlackettLuce models. Function `likelihood_ratio()` 


gosset 1.0 (2023-04-18)
=========================

### IMPROVEMENTS

* `kendallTau()` returns Z-value and p-values

### Changes in behaviour

* Functions `rank_binomial()` and `rank_paircomp()` are renamed as `set_binomialfreq()` and `set_paircomp()`, respectively


gosset 0.7 (2023-02-26)
=========================

### IMPROVEMENTS

* Adds argument `validate.rankings` to `rank_tricot()` to help in identifying possible issues in input tricot ranking like `NA`, ties or letters different than A, B or C
* Adds argument `average` to `kendallTau()` to allow returning the kendall correlation for each entry in a matrix and PlackettLuce ranking
* Adds argument `na.omit` to `kendallTau()` to remove entries with `NA`
* Code is written using ` = ` instead of ` <- ` to avoid typing stress 

###  BUG FIXES

* Fixes an issue in `plot.pltree()` when multi-comparison is required but multicompView is not loaded.

gosset 0.5 (2022-09-23)
=========================

### IMPROVEMENTS

* Fix issues in CRAN cmd checks

gosset 0.4 (2022-06-30)
=========================

### IMPROVEMENTS

* Add new functions `reliability()`, `btpermute()`, `pseudo_rank()`, `kendallW()`
* Split `plot.pltree()` to build branches and panels independently


gosset 0.3 (2022-03-08)
=========================

First version on CRAN 


gosset 0.2.5.9000 (2020-09-16)
=========================

### IMPROVEMENTS

* add argument qve to skip quasi-variance to plot coefficients in `plot_tree()`
* `rank_numeric()` deals with ids of class characters
* argument `ref` can be used in `multicompPL()` to select the reference item
* adjust scale in the `plot()` method for `summarise_agreement()` using the argument scales, where `scales = 100` is to set the scale from 0-100 and `scales = 1` for a scale from 0-1
* plot method for `multcompPL()`

###  BUG FIXES
* Fix an issue in `rank_binomial()` in assigning the ids when argument `disaggregate = TRUE`
* Fix an issue in setting up the permuted formulas in `btpermute()`, with the fix n.formula = n.vars + 1 


gosset 0.2.2 (2020-03-17)
=========================
### NEW FEATURES
* forward selection is added with `forward()`
* `btpermute()` is added for model selection with BTm() 
* abbreviation method in plot methods of summarise_* functions

### IMPROVEMENTS
* No user visible improvements

gosset 0.1.9 (2020-02-08)
=========================

### CHANGES IN BEHAVIOUR

* Functions `rainfall()`, `temperature()`, `ETo()` and `GDD()` migrates to **climatrends**
* Change license to MIT
* Change logo

gosset 0.1.8 (2020-01-16)
=========================

### IMPROVEMENTS

* Write documentation in good practice. Avoid calling the entire package but specific functions.

### CHANGES IN BEHAVIOUR

* argument "ascending" in `rank_numeric()` in restricted to floating point numbers. Integer values are ranked as provided by input.



gosset 0.1.7 (2020-01-06)
=========================

### NEW FEATURES

* Classify main functions into families
* `rainfall()` and `temperature()` now allows for time series indices 

### CHANGES IN BEHAVIOUR

* Rename functions `agreement()`, `dominance()`, `favourite()`, and `victories()` with the tag `summarise` and add it into summarise functions. No warking message provided. New functions are `summarise_agreement()`, `summarise_dominance()`, `summarise_favourite()`, and `summarise_victories()`

* Argument 'index' is removed from `rainfall()` and `temperature()`, 
all indices are given by default



gosset 0.1.6 (2019-01-10)
=========================

### NEW FEATURES

* `.get_timeseries()` now implements the Euclidean method to search for its nearest neighbour in the nasapower output. This optmises the function and reduce dependencies
* ranking functions now implements internal processess to decode ranks and reduce dependencies
* `pseudoR2()` as a S3 method for objects of class "glm", "gnm", "bttree" and "pltree"
* `kendallTau()` as S3 method for objects of class "numeric", "matrix", "data.frame", "rankings", "grouped_rankings"


gosset 0.1.4 (2019-12-01)
=========================

### NEW FEATURES

* Function to summarise results from pairwise comparisons, `agreement()`, `dominance()`, `favourite()` and `victories()`
* Increased test coverage

gosset 0.1.3 (2019-11-15)
=========================

* Successfull migration from **ClimMobTools** to **gosset**

gosset 0.1.2 (2019-10-21)
=========================

### NEW FEATURES

* Migrating functions from **ClimMobTools** to **gosset**

### CHANGES IN BEHAVIOUR

* `predict()` method for crossvalidation and `rank_decimal()` deprecated
* `rank_numeric()` and `rank_tricot()` replaces `rank_PL()`. NO warning message added

gosset 0.1.1 (2019-08-21)
=========================

### NEW FEATURES

* `predict()` method for crossvalidation objects
* `pseudoR2()` for object of class "pltree" extracts null loglik from PlackettLuce
* replace `to_rankings()` by `rank_PL()`. Warning message added
* replace `num2rank()` by `rank_decimal()`. No warning message added
* replace `to_paircomp()` by `rank_paircomp()`. No warning message added


gosset 0.1.0 (2019-03-05)
=========================

* GitHub-only release of prototype package.

