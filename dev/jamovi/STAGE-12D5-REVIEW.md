# Stage 12D.5 — cleanup acceptance and visual review checkpoint

**Subsequent status (2026-11-29):** the maintainer approved the 12 visual
comparisons and accepted the cleanup/fitting clarifications. See the final
[Stage 12D.6 validation record](STAGE-12D6-VALIDATION.md). Pending-review language
below describes the historical checkpoint, not the final technical status.

2026-11-29. Stage 12D.4 is provisionally accepted; further general dependency
optimization is out of scope. Version remains 0.27.0; branch ggplot-objects,
HEAD 69d29c24. No production R, model definition, dependency, license or visual
reference changed during this stage. Nothing was committed or submitted.

## Fitting-method contracts

“Before” means the validated 882d1c90 pre-cowplot release candidate; the same
smoothing/selection code survived the cowplot migration. Fresh installed baseline
probes use the preserved post-cowplot/pre-cleanup source, whose bivariate smoother
file matches 882d1c90 exactly. Current probes use the Stage 12D.4 installed ordinary-R
candidate, while focused tests load the current working source. These are distinct
from changing any running application installation.

| Input | Before Stage 12D.4 | Current | Classification |
| --- | --- | --- | --- |
| method="glm" on a numeric smoothing path | Unrecognized by the fallback's lm/rlm whitelist, so silently uses loess; not stats::glm. | Passes stats::glm with its default Gaussian family/identity link. It does not infer a family from numeric values. | Correction to the documented glm method, with a real user-visible change in explicit fitted curves. |
| method="rlm" | Passed as a string for ggplot2's delayed lookup. Fresh installed session without attached MASS fails to find rlm; attaching MASS makes it work. Importing rlm into Flexplot's namespace did not fix that lookup. | Passes MASS::rlm directly; works with MASS installed but not attached. | Lookup bug correction; independent robust-fit predictions agree. |
| Unknown, unresolvable name | Silently uses loess on the smoothing path. | Immediate “Unknown fitting method” error at entry, even if later dispatch might not use a smoother. | Intentional public input-validation change, not merely numerical equivalence or a lookup bug fix. Explicit review item. |
| Name of caller-local fitting function | Previously also silently uses loess; never resolves/calls that function. | Resolves the caller's name while its lexical environment is available, retains the closure and calls it through ggplot2. Built-in aliases remain reserved. | Newly working custom-fitter support / compatibility improvement; do not describe the old implementation as already supporting it correctly. |
| Function-valued method | Closure/string comparisons in preprocessing fail before plotting (probe reports comparison (!=) only possible for atomic/list types). | Closure-safe guards and direct function forwarding work; both closure identity and independent OLS predictions are tested. | Bug correction/newly working support without a signature change. Fitter must follow ggplot2's fitter protocol; no arbitrary callback convention is promised. |
| method=NULL (automatic) | Selection described below. | Identical selection code and tested behavior. | No default/API/statistical policy change. |

The selection order in identify_method is unchanged: univariate axis “1” returns
loess (there is no bivariate smoother); an active magnet display selects logistic;
otherwise an explicit method wins; otherwise recognized binary outcomes select
logistic; all remaining outcomes select loess. Binary recognition is unchanged:
factor/character with two observed values or numeric values consisting of 0/1.
Logical handling differs between legacy plotting and the native family resolver;
no attempt to harmonize those independent policies was made.

**Consequences for model families:**

- Automatic binary/logistic selection is unchanged, including numeric 0/1 and
  two-level factor outcomes. Automatic categorical binary/magnet dispatch is
  unchanged and can select logistic even when another method was supplied.
- There is no automatic Poisson selection for multi-valued count outcomes in
  Flexplot's plotting selector. Such counts still default to loess. Explicit
  method="poisson" still fits a Poisson GLM with log link; Gamma retains inverse
  link, logistic retains binomial/logit, and polynomial aliases retain their degrees.
- Explicit method="glm" now changes the numeric smoothing fit for continuous,
  numeric 0/1 and multi-valued count data from loess to Gaussian/identity. It does
  **not** mean binomial for binary numeric data or Poisson for counts; use logistic
  or poisson explicitly for those families. The same explicit-fitter distinction
  applies if other dispatch recodes/reorients a factor plot; it is not a new family
  inference rule. A default binary/magnet plot is not this explicit request.
- The native Generalized Linear Model analysis has a separate family resolver and
  fitted-model path. Legacy family="auto" resolves recognized binary responses to
  binomial and others to Gaussian, not Poisson; named families are retained. New
  analyses/saved provenance follow the already approved visible-family rules.
  Explicit gaussian, binomial, poisson, Gamma/inverse, gammaLog/log and negative-
  binomial choices still construct their own families directly. The plotting
  method="glm" correction does not override these model fits, family controls,
  predictions or saved-analysis family provenance.

## Focused evidence

No complete suite or new visual rendering campaign ran. The existing runner and
test files were reused with narrow filters:

| Check | Pass | Fail | Error | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| flexplot-bivariate-object + jamovi-generalized | 325 | 0 | 0 | 0 | 0 | 16 |
| Native jamovi-glm-automatic-family | 214 | 0 | 0 | 0 | 0 | 2 |

The bivariate tests retain independent predictions for ten supported aliases and
caller-local/function-valued methods. Generalized tests independently check fitted
coefficients, SEs, intervals, family links and supplied-model prediction displays.
Native tests exercise saved named families and Automatic provenance through actual
R6/protocol paths. Existing Stage 12D.4 fresh installed tests additionally prove
that MASS never needs attachment and a function still works after its local
creating call returns.

method-before.json and method-current.json record 17 scenarios per fresh installed
session (16 selection/dispatch cases plus attached-MASS comparison). The former
records the actual rlm/function errors; the latter has only the intended unknown-
name error. Automatic continuous/binary/factor/count choices, explicit logistic/
Poisson/Gamma families and forced magnet dispatch agree. Diagnostic warnings are
captured in full; all recorded warning lists are empty. Numeric expectations in
the existing tests were not altered. The only raw test-log advisory is the familiar
testthat package-build version startup notice, outside structured test warnings.

Evidence: ../../.jamovi-dev/stage12d5/{focused,native}-summary.json, session/result
files, method-contract.R, method-before.json, method-current.json and contract-
verification.json. No production correction was added during this clarification.

## README logo restored

The intended flexplot.svg was added in 5fcf9919 and removed in 819d47a0
(“decaching git”) while both README.md and README.Rmd continued to reference it.
The SVG was recoverable from 819d47a0^; it is restored byte-for-byte at the original
root path. Git blob: 868042b8ad5c56bee6dcfab9470e6d59a7410006, 11,509 bytes.
A single !/flexplot.svg exception to the broad SVG ignore rule makes this source
asset reviewable; snapshot ignore/protection rules remain intact. README layout,
prose, code and image paths were not redesigned. Existing .Rbuildignore excludes
the logo from package builds, so the validated production/build identity is unchanged.

The restored SVG was rasterized only for inspection; it is the historical logo,
not a replacement design. Rendering the existing README.md with Pandoc's embedded-
resource HTML path succeeds with no missing-resource warning; the embedded original
SVG is present. Existing example results were reused, not rerun for an asset fix.
Preview: ../../.jamovi-dev/stage12d5/README-preview.html.

## Twelve pending visual comparisons

Open [the local review page](../../.jamovi-dev/stage12d5/VISUAL-REVIEW.html).
It reuses all 12 original 1800px side-by-side images and links separately to each
original reference SVG and patchwork replacement SVG. Original is left; replacement
is right. Every card identifies its function, actual test case, snapshot, differences,
content check and recommendation. No plots or reference images were regenerated.

Common to all pairs: the outer snapshot-name tag injected by vdiffr on the old
cowplot canvas is absent. This is real text removal, but it is a test-harness tag,
not an analysis title supplied by a user. Child Analysis Plot/diagnostic titles,
axes, facet labels and applicable legends remain. Different panel extents change
aspect/spacing and sometimes tick density. Image inspection is supported by the
retained D2 child-geometry/order/legend and installed-rendering evidence; it is not
a substitute for numerical tests. No statistical content loss was identified.

| ID | Plot / function | Specific difference | Recommendation |
| --- | --- | --- | --- |
| 1 | T-test; `visualize(lm(weight.loss ~ rewards))` | The model panel is slightly smaller and lower; diagnostic spacing changes. The same observations, group means and residual/error-bar displays remain. | **Accept**, pending explicit approval. |
| 2 | Regression; `visualize(lm(weight.loss ~ motivation))` | The four panels align differently and have slightly smaller plotting regions. Points, regression line, loess curves and confidence ribbons remain. | **Accept**, pending explicit approval. |
| 3 | Regression — residuals only; `visualize(model, plot="residuals")` | Top diagnostic panels shrink slightly; the centred lower S-L panel and its blank side spaces remain. Curves/ribbons and axes remain. | **Accept**, pending explicit approval. |
| 4 | ANCOVA; `visualize(lm(weight.loss ~ motivation + rewards))` | The two-facet model row is slightly shorter; diagnostic titles and axes consume different margins. Both rewards facets, fits and all three diagnostics remain. | **Accept**, pending explicit approval. |
| 5 | ANCOVA — residuals only; `visualize(model, plot="residuals")` | The same two-over-one diagnostic layout has different padding and panel dimensions. All residual points, smoothers and uncertainty ribbons remain. | **Accept**, pending explicit approval. |
| 6 | Factorial ANOVA; `visualize(lm(weight.loss ~ gender + rewards))` | The faceted model row and two diagnostics are resized/repositioned. Both gender categories, rewards facets, means and S-L error bars remain. | **Accept**, pending explicit approval. |
| 7 | Multiple regression; `visualize(lm(weight.loss ~ gender + rewards + motivation))` | The 2×2 faceted model row is shorter and diagnostic margins change. Rewards/gender strip order and all fit lines remain. | **Accept**, pending explicit approval. |
| 8 | Supplied display formula; `visualize(model, formula=weight.loss ~ motivation + rewards | gender)` | The model and three diagnostics now share the left plot area while the full rewards legend occupies the right margin. Diagnostic panels are narrower. Both colour/shape/linetype keys and every panel remain. | **Accept**, pending explicit approval. |
| 9 | Four variables; `visualize(lm(y ~ a + b + x + z))` | The nine-facet model grid and diagnostics are resized around the right-hand a legend. Some tick density changes with available space. All facet strips, both legend entries, fits and diagnostics remain. | **Accept**, pending explicit approval. |
| 10 | Paired/related t-test; `visualize(lm(difference ~ 1))` | The top histogram is slightly shorter; the lower histogram and S-L panel are spaced differently. The same bins, residuals and single fitted-value error bar remain. | **Accept**, pending explicit approval. |
| 11 | Mixed model — school lines; `visualize(lmer(MathAch ~ SES + Sex + (SES | School)), formula=MathAch ~ SES + School | Sex)` | The two Sex facets and three diagnostics are resized around the School legend. All three school keys/lines and the thick population/reference lines remain; diagnostic width changes. | **Accept**, pending explicit approval. |
| 12 | Scaled binomial mixed model — residuals; `visualize(glmer(hi_weight_loss_category ~ health + gender + (1 | therapy.type), family=binomial), plot="residuals")` | The two-over-one diagnostic panels have new margins/widths; the rightmost fitted-value tick is less cramped. Both residual branches, histogram clusters, smoothers and ribbons remain. | **Accept**, pending explicit approval. |

The two legend-bearing multifacet LM displays and mixed school-line display have
narrower diagnostics aligned to the plot region rather than spanning the model's
legend area. Their legends and diagnostic panels are retained; this is an intentional
patchwork layout difference, recommended for acceptance rather than a missing-panel
fix. No pending visual is an exact match to its approved reference. Stage 12D.4's
140/140 candidates match the Stage 12D.2 candidates byte-for-byte, so none of these
differences originated in dependency cleanup. All 12 remain awaiting the maintainer's
explicit approval, irrespective of this recommendation. No baseline was updated.

## Deferred issue and remaining corrections

The Hulk matrix-dimension issue is **deferred**. Repository search finds no call or
instruction executing this scratch source in R/, README.md/.Rmd, active vignette,
man/, package tests or the public Data Library instructions. It is still a distributed,
discoverable inst/datasets source file, but is not a supported function or a publicly
documented executable walkthrough. Supported module analyses, public datasets and
active documentation do not execute it. Its incomplete exploratory model requires
an intended-coefficient decision before repair; no coefficients were guessed and
no code was hidden. Revisit if it becomes a documented executable example.

The README logo is now resolved. No other Stage 12D.4-introduced functional defect
requiring implementation was identified in this bounded review. This is not a
claim that a deferred full regression, all platforms or JASP have been certified.
The deliberate unknown-name validation change and newly honored explicit glm/custom
fitters are recorded above for API acceptance. Existing LM clipping warnings,
licensing gates and the original 12 patchwork acceptance decisions remain as
previously recorded; no unrelated correction or dependency optimization was added.

## Licensing inventory refresh — facts, not new legal conclusions

[LICENSING-INVENTORY.csv](LICENSING-INVENTORY.csv) lists all 117 resolved builder
nodes including Flexplot (116 dependencies); 14 are actually bundled. Strict/hard
runtime classifications distinguish header-only installation needs and documentation
nodes. It combines the accepted D4 closure, exact D4 archive DESCRIPTION records and
accepted D3 selected host/system metadata. It does not claim every host/system
package is redistributed in this module or that a DESCRIPTION string proves the
actual grant. Optional unavailable jaspBase/jaspGraphs remain outside resolved
counts and their legitimate declarations remain unchanged.

The 14 bundled packages and exact versions are:

| Bundled package | Version | Declared license (metadata only) |
| --- | --- | --- |
| Rttf2pt1 | 1.3.12 | file LICENSE |
| bookdown | 0.43 | GPL-3 |
| coin | 1.4-3 | GPL-2 |
| extrafont | 0.19 | GPL-2 |
| extrafontdb | 1.0 | GPL-2 |
| flexplot | 0.27.0 | GPL-2 |
| ggsci | 3.2.0 | GPL (>= 3) |
| libcoin | 1.0-10 | GPL-2 |
| modeltools | 0.2-24 | GPL-2 |
| party | 1.3-18 | GPL-2 |
| pscl | 1.5.9 | GPL-2 |
| randomForest | 4.7-1.2 | GPL (>= 2) |
| strucchange | 1.5-4 | GPL-2 | GPL-3 |
| vdiffr | 1.0.8 | MIT + file LICENSE |

assertthat and clipr are absent from both the resolved builder closure and the
actual archive; so are papaja, tidyverse and markdown. Cowplot is absent from
Flexplot's closure, though hosts can retain independent copies. The bookdown
0.43 documentation/bundling clarification remains. Party 1.3-18, ggsci 3.2.0 and
host reformulas 0.4.1 questions remain unchanged, as do own/contributor grants
and incorporated-code provenance/permissions. No new broad licensing investigation,
external correspondence, dependency substitution or license change took place.
The action sheet's current inventory is updated; historical unsent draft text is
preserved with a status warning, not presented as newly sent correspondence.

## Checkpoint

Working production/build fingerprint remains the accepted D4
5ba454555299daacb661bfc85537da0a76db04fdba291b9481cc95b68728281b.
All 153 protected visual/numerical files and indexed D2/D3/D4 evidence remain
unchanged. git diff --check passes. D5 changes only .gitignore, the restored SVG,
licensing inventory/action sheet and release/handoff records. Evidence and the
review page are ignored local artifacts, with a separate D5 index. Nothing was
committed, pushed, merged, tagged, submitted or installed into a running host.
The next complete regression campaign remains deferred until visual/API review.
