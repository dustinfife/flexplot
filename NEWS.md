# flexplot (development version)

## JASP localization

- Make JASP table/plot labels and complete diagnostic messages translatable,
  with a Swedish catalogue for the JASP integration and standard R installation
  resources. Other R/Jamovi messages retain English fallback where untranslated.
- Translate baseline labels after model-comparison masking, preserving internal
  keys, family/link codes, user variable names, formulae and numerical results.
- Correct Q–Q axis descriptions and logit/absolute binned-residual labels; remove
  the legacy `hello` placeholder footnote. These changes do not alter calculations.
- Keep opaque error messages and variable names out of implicit gettext lookup.

# flexplot 0.27.0

## Dependency and fitting-method cleanup

* Replace the documentation tidyverse attachment with the packages actually used.
  Render the article with bookdown HTML, retaining figures, equations, citations
  and linked navigation; papaja and the former classic-engine markdown dependency
  are no longer required. Legacy APA front matter remains as an archival source.
* Narrow unused namespace imports through their roxygen declarations. Runtime
  dependencies and public signatures remain intact.
* Resolve supported smoothers explicitly, including MASS::rlm without attaching
  MASS. Preserve function-valued and caller-local fitting functions. The documented
  glm method now fits a Gaussian GLM instead of falling back to loess; unknown
  fitter names produce an explicit error. Existing family and polynomial aliases
  retain their formulas and statistical defaults.

## Plot composition

* Replace the cowplot dependency with the already imported patchwork for model,
  diagnostic and JASP plot composition. Preserve panel order, declared relative
  sizes, spacers and child labels; panel alignment and spacing follow patchwork.
* Composed results now inherit from `patchwork` as well as ggplot (and retain the
  existing `flexplot` class where applicable). Printing and `ggsave()` render the
  composition. Use `patchwork::plot_annotation()` for composition titles, `&` for
  shared themes and `[[i]]` for child edits; use `patchworkGrob()` for the complete
  layout rather than treating `ggplot_build()` as a composite inspection API.
* Keep the jamovi LM diagnostic background styling on the composition so child
  titles and axis labels remain visible. JASP univariate plot-list initialization
  also handles ggplot2 4 objects without attempting to replicate an S7 object.

## jamovi module

* All four analyses now pair their output with clearer controls and descriptions:
  Flexplot, Linear Model, Generalized Linear Model and Mixed Models. Two registered
  Data Library examples and README walkthroughs demonstrate conditioning, reference
  curves, model comparisons, logistic displays and clustered data.
* Linear and generalized linear models support explicit interactions and squared
  terms, independent model specifications and common-sample comparisons. Main and
  comparison visualizations have independent output choices and label editors.
* Generalized Linear Model provides Gaussian, binomial/logit, Poisson/log,
  Gamma/log, Gamma/inverse and negative-binomial/log fits. The interface displays
  the selected concrete family/link and retains existing automatic outcome
  resolution for compatible saved analyses. Probability/logit and raw/overlay
  choices describe the effective display without changing the fitted model.
* Mixed Models supports random intercepts and selected random slopes, REML/ML,
  and cluster-adjusted, population-level and cluster-specific visualizations.
  New analyses default to cluster-adjusted plots; saved prediction choices remain
  independent. Model comparisons use ML refits while estimates/visualizations
  retain the requested fitting method. Both native label editors now include
  title and subtitle rows alongside existing axis, legend and panel labels.
* Ordinary Flexplot improves fit/ghost suppression and measurement-aware bin
  controls. Plot-local diagnostics, concise statistical notes and bibliography
  handling improve output readability while preserving unaffected results.
* Saved custom labels and display preferences survive supported option changes;
  GLM labels remain scoped to their plot meaning. Recalculation refreshes cached
  output after installing the update.

## Linear-model pairwise confidence intervals

* Individual, **unadjusted 95% residual-t confidence intervals** replace the prior
  Tukey–Kramer/Bonferroni paths for pairwise factor contrasts. These are individual
  intervals, not simultaneous familywise intervals.
* The change affects both jamovi **Linear Model** and public
  `estimates(lm(...))`. Contrast estimates, full covariance-based standard errors
  and Cohen's d are unchanged. GLM and Mixed Models inference is unchanged.
* Previously cached results require recalculation to obtain the new bounds.

## Model comparisons

* `compare_fits()` is now the canonical API. `compare.fits()` remains an exported,
  supported alias with the same signature and behavior.
* The default `prediction_method="marginal"` uses observation-weighted marginal
  standardization. Displayed variables are fixed at each plotted coordinate;
  predictions are averaged over all eligible observations in the shared reference
  population, without random subsampling.
* Explicit `prediction_method="observed"` averages predictions for actual,
  common eligible estimation observations within displayed categories or bins,
  retaining correlations between displayed and omitted predictors.
* Use `prediction_method="reference"` to request historical reference profiles:
  omitted numeric predictors are held at their mean and omitted categorical
  predictors at their mode, for either model.
* Observation identities and estimation samples are checked before prediction;
  incompatible or unidentifiable common samples now produce an informative error
  instead of recycling fitted values or attaching them to different observations.
* Native plots and `return.preds=TRUE` consume the same statistical results.
  Existing magnet grouping and model-column/conditioning-row facets are retained.
* `report.se=TRUE` provides coefficient-covariance/delta-method standard errors
  for lm/glm predictions, including averages. Other model classes report that
  this uncertainty calculation is unsupported. Numeric-label ordinal scores and
  binary tree/forest probabilities are supported; multicategory probability
  matrices and neural-network adapters are not implemented.
* None of the prediction methods automatically estimates a causal effect.
  Observed conditional averaging differs from marginal standardization, partial
  dependence, and accumulated local effects (ALE).
