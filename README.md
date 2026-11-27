
# flexplot <img src='flexplot.svg' align="right" height="139" /></a>



## Flexplot in jamovi

The 0.27.0 release candidate provides **Flexplot**, **Linear Model**,
**Generalized Linear Model**, and **Mixed Models**. It is newer than the version
currently in the official library. Until the update is accepted, use the locally
built 0.27.0 module for these instructions; installing from the library may give
an older interface. A side-loaded `.jmo` must match your operating system,
processor architecture and jamovi series.

After installing the module, open **File → Open → Data Library → Flexplot**.
Choose **Income training** or **School mathematics**. These are existing public
example data, not internal test fixtures. Their sources, redistribution terms,
measurement levels and missingness are documented in [data/EXAMPLES.md](data/EXAMPLES.md).
The simulated income data illustrate model interpretation, not real training
benefits or causal effects.

### Flexplot: compare patterns across panels

1. Open **Income training**, then choose **Analyses → Flexplot → Flexplot**.
2. Put `income_after` in **Outcome variable**, `income_before` in **Predictor
   variable**, and `group` followed by `graduate` in **Paneled variable**.
3. Under **Fit options**, choose **Regression** for **Fitted line (for
   scatterplots)** and keep **Confidence bands (for scatterplots)** on. Under
   **Paneling options**, enable **Ghost line** if it is not already checked.
4. Compare the before–after income relationships across training/education panels.
   Dashed reference curves help compare panels against a common panel; they do
   not represent extra observations. Toggle **Suppress fitted line** under
   **Fit options** to inspect raw observations, then restore it.

Expect panelled scatterplots, fitted lines and bands where estimable. This
illustrates how paneling and reference curves expose differences that a pooled
scatterplot can conceal, without first specifying a statistical model.

### Linear Model: compare an interaction with an additive model

1. Open **Income training**, then choose **Flexplot → Linear Model**.
2. Assign `income_after` to **Outcome Variable** and `income_before`, `group`
   to **Predictor Variable(s)**. Enable **Include Interactions** and add
   `income_before × group` to **Primary model terms**, keeping both main effects.
3. Under **Model Visualization**, put `income_before` on **Plot x variable
   (automatic if empty)** and `group` in **Panel variables**. Keep **95%
   confidence intervals** and **Show ghost lines** enabled.
4. Expand **Model Comparison**, enable **Compare two models**, and keep Model 2's
   main effects `income_before` and `group` without their interaction. Keep its
   visualization and comparison statistics enabled. In **Model Comparison
   Visualization**, set x to `income_before` and panels to `group`.

Expect coefficient and factor summaries, an interaction visualization and a
separate two-model comparison on the same 207 observations. The comparison asks
whether allowing different before–after slopes changes the fitted relationship.
**Include p-values** governs eligible test columns. Main and comparison
visualizations have independent output and labeling controls. Factor pairwise
bounds are individual, unadjusted 95% residual-t intervals; this is not a
familywise multiplicity adjustment. If a plot reports predictions outside the
observed outcome range, read its range warning; the displayed y-axis can be
clipped to that range without changing fitted estimates.

### Generalized Linear Model: visualize a binary outcome

1. Open **Income training**, then choose **Flexplot → Generalized Linear Model**.
2. Set **Outcome Variable** to `graduate` and **Predictor Variable(s)** to
   `stats_skills` and `group`. Confirm **Distribution and link** is
   **Binomial / Logistic (logit)**.
3. Under **Model Visualization**, assign x = `stats_skills`, panels = `group`.
   Use **Probability** for **Visualization scale** and **Automatic (logistic
   overlay for continuous x)** for **Binomial visualization**, keeping **95%
   confidence intervals** enabled. The success level is `college graduate`;
   `hs graduate` is the first/reference level.
4. Compare this view with **Raw observations and model predictions** and, for
   the overlay, **Logit** scale. Restore Probability afterward. Main/comparison
   plot settings remain independent if you enable a model comparison.

Expect binomial coefficient/effect summaries and fitted probabilities of
`college graduate`, with binned observed proportions in the logistic overlay.
Raw binary observations and binned proportions answer different visual questions;
logit scale changes the display, not the model. Custom labels are retained
separately for different outcome/family/scale/display meanings: returning to a
previous context restores its labels. These simulated data do not establish
actual education probabilities or causal effects.

### Mixed Models: separate within-school and between-school patterns

1. Open **School mathematics**, then choose **Flexplot → Mixed Models**.
2. Assign `MathAch` to **Outcome Variable**, `School` to **Cluster Variable**, and
   `SES`, `MEANSES`, `Sex` to **Fixed-effect Predictors**. Keep **Random intercept**
   enabled and **Estimation** at **REML**; do not add random slopes for this example.
3. Under **Model Visualization**, use **Cluster-adjusted scatterplot**, x = `SES`
   and panels = `Sex`. The adjustment explanation describes what is removed from
   the plotted outcome. This is the new-analysis default.
4. Switch **Predictions** to **Cluster-specific**, replace the panels with `School`,
   and set **Number of displayed clusters** to 3. Expect three sampled school
   curves, rather than interpreting the cluster-adjusted observations as three
   school predictions. Use **Population-level** for fixed-effect
   predictions instead.
5. Return to the cluster-adjusted view. Enable **Modify Plot Labels** and edit
   **Plot title**. For a two-model illustration, enable **Compare two models**, assign
   Model 2 the predictors `SES` and `Sex` with the same cluster/random-intercept
   structure, and use x = `SES` in **Model Comparison Visualization**. Set its own
   title using **Modify Plot Labels** in the comparison section. These title settings are separate.

Expect fixed-effect estimates and random-effect summaries for 7,185 students in
160 schools. `SES` describes student-level socioeconomic status; `MEANSES` describes
its school mean. Comparing a model with and without `MEANSES` illustrates the
additional school-level predictor. Comparison statistics use ML refits while the
requested REML fits remain the visualization/estimate source. Cluster-adjusted
comparison panels can use different model-specific adjustments; read their notes
rather than treating those adjusted outcomes as identical raw measurements.

Blurring a custom-label cell or pressing Enter commits an edit. Wait for plots to
finish updating before saving. Save an `.omv`, close it, and reopen it to retain
variable types, model options and custom labels. **Modify Plot Labels** controls
editor visibility; turning it off does not erase committed labels. Missing values
are handled using the variables required for the analysis; model comparisons use
common complete observations. A common-sample note appears only when this excludes
additional observations from an independently fitted model.


## Overview

flexplot is a set of tools designed to pair with statistical modeling
and simplify the process of visualizing data analysis. Some of the
primary functions include:

  - `flexplot()` flexible and intelligent multivariate graphics
  - `added.plot()` added variable plots
  - `visualize()` shows a visual representation of a fitted object
  - `compare_fits()` visually compares the fit of two different models

`compare_fits()` defaults to `prediction_method="marginal"`, using
observation-weighted marginal standardization. At each plotted
coordinate, it sets all displayed predictors and moderators to their
displayed values, leaves undisplayed covariates at their observed
values, and averages predictions over all common eligible estimation
observations. Both models use the same reference population at every
coordinate; the averaging does not sample reference rows. For GLMs,
`pred.type="response"` (the default) averages response-scale
predictions; use `pred.type="link"` to average predictions on the link
scale.

Use `prediction_method="observed"` to predict at actual eligible
covariate combinations and summarize those predictions within displayed
groups or numeric x bins. This is useful for evaluating model fit and
differs from marginal standardization. Use
`prediction_method="reference"` for profiles that hold omitted numeric
predictors at their means and categorical predictors at their modes.
`compare.fits()` remains a supported alias. None of these summaries is
automatically a causal effect.

  - `estimates()` reports of effect sizes for statistical models
  - `model.comparison()` statistically compares the fits of two
    different models

A more complete manual for flexplot can be found at the [Psych
Arxiv](https://psyarxiv.com/kh9c3)

## Installation of flexplot

``` r
# install.packages("devtools")
# install the default-branch R package (separate from the jamovi module)
devtools::install_github("dustinfife/flexplot")
# install this release candidate from the development branch
devtools::install_github("dustinfife/flexplot", ref="ggplot-objects")
```

## Usage

``` r
library(flexplot)
data(relationship_satisfaction)

### multivariate relationship
flexplot(satisfaction~communication + separated | gender + interests, data=relationship_satisfaction)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-1.png" width="100%" />

``` r

### show a straight line, remove standard errors, and specify 3 bins
flexplot(satisfaction~communication + separated | gender + interests, data=relationship_satisfaction, method="lm", se=F, bins=3)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-2.png" width="100%" />

``` r

### show a ghost line to simplify comparisons
flexplot(satisfaction~communication + separated | gender + interests, data=relationship_satisfaction, method="lm", se=F, bins=3, ghost.line="black")
```

<img src="README_files/figure-gfm/unnamed-chunk-3-3.png" width="100%" />

``` r

### categorical variable
flexplot(satisfaction~gender, data=relationship_satisfaction, spread="quartiles", jitter=c(.1, 0))
```

<img src="README_files/figure-gfm/unnamed-chunk-3-4.png" width="100%" />

``` r

### histogram/barchart
flexplot(satisfaction~1, data=relationship_satisfaction)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-5.png" width="100%" />

``` r
flexplot(gender~1, data=relationship_satisfaction)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-6.png" width="100%" />

``` r

### added variable plot
added.plot(satisfaction~communication + separated | gender + interests, data=relationship_satisfaction, method="polynomial", se=F)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-7.png" width="100%" />

``` r

### modeling + graphics
full.mod = lm(satisfaction~communication * separated , data=relationship_satisfaction)
reduced.mod = lm(satisfaction~communication + separated , data=relationship_satisfaction)
visualize(full.mod)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-8.png" width="100%" />

``` r
estimates(full.mod)
#> Model R squared:
#> 0.567 (0.49, 0.64)
#> 
#> Semi-Partial R squared:
#> communication:separated 
#>                    0.01 
#> 
#> Estimates for Factors:
#>   variables        levels estimate lower upper
#> 1 separated Not Separated    44.72  43.1 46.35
#> 2               Separated    65.78 63.56    68
#> 
#> 
#> Mean Differences:
#>   variables              comparison difference lower upper cohens.d
#> 1 separated Separated-Not Separated      21.06  17.2 24.91     1.84
#> 
#> 
#> Estimates for Numeric Variables = 
#>       variables estimate lower upper std.estimate std.lower std.upper
#> 1   (Intercept)     2.66 -5.28 10.59         0.00      0.00      0.00
#> 2 communication     0.76  0.62  0.91         0.49     -0.47      1.45
compare_fits(satisfaction~communication|separated, data=relationship_satisfaction, full.mod, reduced.mod)
```

<img src="README_files/figure-gfm/unnamed-chunk-3-9.png" width="100%" />

``` r
model.comparison(full.mod, reduced.mod)
#> $statistics
#>                  aic      bic bayes.factor p.value r.squared
#> full.mod    2312.712 2331.214        1.566  0.0108     0.567
#> reduced.mod 2317.309 2332.111        0.639             0.557
#> 
#> $pred.difference
#>    0%   25%   50%   75%  100% 
#> 0.033 0.460 0.962 1.814 6.736
```

## Getting help

If something breaks, please post a minimal reproducible example on
[github](https://github.com/dustinfife/flexplot/issues). For questions
and other discussion, contact me on
[twitter](http://www.twitter.com/dustinfife) or by
[email](fife.dustin@gmail.com).
