# jamovi modeling development handoff

**Latest checkpoint:** [Stage 12E.4 publication preparation](STAGE-12E4-PUBLICATION.md).
The accepted technical candidate 12da7e66 is integrated into local master.
Stage 12E.4 authorizes committing/publishing documentation and scoped third-party
notices while retaining the existing package-wide GPL-2 declaration. The proposed
GPL (>= 2) DESCRIPTION change is saved separately and excluded from publication;
Dustin Fife's own-code authorization remains recorded. Existing unresolved rights
and distribution questions are preserved without claiming clearance. Technical
regression evidence remains applicable; final packaging/metadata checks and remote
publication status are recorded in the linked checkpoint. Earlier records are
historical and do not override the Stage 12E.4 publication authorization.

Current local integration branch: `master`; retained development branch:
`ggplot-objects`, both at 12da7e66 in <https://github.com/dustinfife/flexplot>.
Stage 12E.2 expressly authorized this local integration; it does not authorize
remote publication or further branch integration. Ordinary Flexplot passed the user's recent manual
inspection. Keep stages small and preserve statistical behavior.

## Roadmap and completed work

| Stage | Work | Status / commit |
| --- | --- | --- |
| 1 | Model formulas and result ordering | Complete: `6d728b06` |
| 2 | Comparison visualization restrictions | Complete: `b14032b9` |
| 3 | Consistent Output Options | Complete: `c36f4b06` |
| 4 | Independent GLM visualization settings | Complete: `9bab9cc0` |
| 5 | Plot-control organization, Modify Plot Labels checkboxes, taller editors, readable dynamic legend descriptions | Complete: `a306b18f` |
| 5B | Shared ordinary reference-panel ghost lines | Complete: `07a2ed5d` |
| 6 | Mixed Models estimates, confidence-interval controls, removal of permanently empty fixed-effect p-value columns | Complete: `dedf2a57` |
| 7 | Compact table notes, targeted native footnotes, conditional comparison-test explanations | Complete: `f4cae51a` |
| 8 | Ghost-line reference explanations and reduced plot-to-note spacing | Complete: `843a1269` |
| 9 | Independent Mixed Models main/comparison visualizations and label editors | Complete: `9481f993` |
| 10 | Automatic Binomial/logit selection for eligible binary outcomes, preserving explicit family choices | Complete; implementation commit resolved below |
| 11A | Release-readiness audit | Complete; findings below |
| 11B.1 | GLM/LM plot-error isolation | Complete: `ba5d76e1` |
| 11B.2 | Stale tests and artifact retirement | Complete: `55363abd` |
| 11C | E2E coverage and validation metadata | Complete; validation below |
| 11D | Current-build live GUI campaign | Paused for manual usability review; see latest entry |
| 11D.2 | Resolve live pilot findings | Complete; [correction report](e2e/STAGE-11D2-CORRECTIONS.md) |
| Release | Isolated package checks and actual-host JASP compatibility | Remaining |

Resolve the Stage 10 implementation commit:

```sh
git log -1 --format='%H %s' --grep='Select GLM distributions automatically for binary outcomes'
```

## Architecture and compatibility

- Analysis/UI/results definitions live in `jamovi/*.a.yaml`, `*.u.yaml`, and
  `*.r.yaml`. R6 adapters live in `R/*.b.R`; corresponding option/result classes
  are in `R/*.h.R`. Keep generated option classes aligned with their definitions.
- `jamovi/js/model-terms.js` and the R comparison-layout helpers enforce fitted
  predictor roles. Ordinary overlays reserve aesthetics for models; LM magnets
  and Mixed CAS retain supported grouping. Do not add comparison grouping to GLM.
- GLM retains ordinary `se`, `plotStyle`, `plotScale`; comparison uses
  `comparisonSe`, `comparisonPlotStyle`, `comparisonPlotScale`. Preview, callbacks,
  explanatory text and label contexts route through the matching output's options.
  Core fitting, prediction, interval and comparison functions are unchanged.
- `jamovi/js/glm-plot-controls.js` shares eligibility logic, with separate keys and
  request identities for the two outputs. Stale replies, including replies from
  an earlier restored workspace, cannot replace current state. Unavailable choices
  remain stored; R uses the established effective probability fallback.
- `output-options.js` and `R/jamovi_output_options.R` use the existing versioned
  option-migration pattern. Revision 1 preserves Stage 3 visibility; GLM revision
  2 copies legacy shared display settings once, even with comparison disabled.
  Mixed revision 2 copies legacy layout/prediction/cluster settings and both label
  arrays once. Current revision 2 choices are independent. Plain R constructors
  use new defaults.
- `jamovi_plot_*` helpers maintain independent GLM label stores. Keep all existing
  result names, schemas and Stage 1 ordering. Stage 9 separates Mixed main and
  comparison visualization settings and label arrays, retaining its legacy keys.
- Keep conditional Supplier wrappers. A single-cell TargetLayoutBox inside a
  Supplier loses the named `aux` grid column and caused the Stage 2 loading
  placeholder. Stage 3 fixed this; never modify installed jamovi code or CSS.

## Stage 5 architecture

- LM/GLM have separate Model Visualization and Model Comparison Visualization
  sections, independent default-off Modify Plot Labels preferences, and native
  `height: large` editors. Model specifications stay in Model Comparison.
- At Stage 5, Mixed retained one active visualization and a shared label store.
  Stage 9 supersedes that combined section with independent controls and stores,
  preserving the saved main keys through the versioned migration described below.
- `plot-label-editors.js` and `jamovi_plot_editor_migrate` use revision 1 of
  `plotLabelEditorVersion` to reveal legacy nonblank saved edits once, including
  temporarily unavailable retained rows. Current explicit hidden preferences
  survive. Result visibility never depends on editor visibility or collapse.
- Shared legend catalogs use displayed scale labels; committed custom text updates
  descriptions without changing keys or break values. Multiple guides include
  titles for disambiguation. Native TextBox change/blur/Enter drives recalculation;
  no per-keystroke rebuilding is introduced. Legacy Mixed legend discovery
  preserves RNG state. See `docs/jamovi-plot-labels.md`.

## Stage 5B architecture and verification

- `R/jamovi_model_ghosts.R` shares prepared-layout validation, supplied-coordinate
  copying, and styling. LM and standalone Mixed population/cluster plots reuse
  core reference selection and ghost construction without refitting at destination
  panels. Mixed wraps cached streams without changing the selected clusters or RNG.
- GLM keeps its renderer and probability/logit transform path; its old R/JS entry
  points forward to shared mechanics. `jamovi/js/model-ghosts.js` shares metadata
  eligibility and stale-request rejection. Server prepared-data validation remains
  authoritative. Unsupported grouping, categorical x, one prepared panel, absent
  reference combinations and unavailable finite curves retain an ordinary plot.
- All three ordinary controls use Show ghost lines, default unchecked, immediately
  after selectors. Automatic continuous x is supported; Mixed retains its existing
  first-predictor convention. Disabled contexts retain the preference. LM/Mixed
  legacy documents default off; GLM option identifiers/values are unchanged.
- Styling is #707070, width 1.2, opacity 0.85, dashed, above confidence bands. Core
  exploratory styling and directional Model 2 CAS ghosts remain unchanged.
- Ordinary CAS reference ghosts are deferred to Stage 9: adjusted observations
  and the separate fixed-effects curve lack the supplied prediction stream needed
  by this path. Equivalent reference coordinates require deliberate CAS geometry
  work. Mixed comparison modes continue their existing overlays with ordinary
  reference ghosts unavailable. Stage 8 reference explanations/spacing remain open.
- See `docs/jamovi-model-ghosts.md`. No result identifiers, table schemas, label
  stores, comparison display controls, dependencies or fitting/inference changed.

Stage 5B passed 359 existing GLM ghost assertions and 270 focused model-ghost,
independent-GLM-display and Mixed-note assertions. The native-handler/protobuf run
passed 308 assertions. After the final comparison-label routing review, the
affected native subset passed 243 assertions and installed-package real protobuf
restoration/rendering passed 105. Mixed/CAS/label regressions passed 674 assertions
(with the known jmvcore theme deprecation silenced in that test process).
Six standalone/comparison numerical table comparisons matched
Stage 5 exactly, as did tested GLM prediction/interval/ghost coordinates and Mixed
population/cluster/CAS geometry. Full package testing was not run.

Desktop jamovi 2.7.41 showed the LM checkbox after selectors with automatic x
left blank, working on/off ghosts and unchanged confidence bands. GLM probability
output retained its dashed gray reference curve. Mixed population and cluster
plots rendered reference ghosts, while CAS disabled the checkbox, retained the
preference and showed the unsupported-path diagnostic. The disposable review
was closed without saving; existing documents were preserved. Secondary-monitor
placement could not be confirmed. Live GUI checks did not cover every family,
layout or saved-document transition; focused renderer/native/protobuf tests cover
those paths. A stale Mixed-label test expectation was reproduced on Stage 5 and
updated to allow committed description refresh while checking stable saved fields.

## Stage 6 architecture and verification

- Mixed fixed/fixed2 retain the `p` column identifiers and types for compatibility,
  but declarations and R reporting/reset always hide them. The current adapter
  does not calculate fixed-effect p-values; this is not a general inference claim.
  No new denominator-df or p-value method is introduced.
- Include p-values remains in its established Output Options position and appears
  only with Model Comparison enabled. It controls the existing comparison column;
  toggling comparison retains its preference. All LRT/nesting/random-structure,
  convergence/singularity and boundary safeguards remain unchanged.
- The CI checkbox is removed. `includeCI` is hidden, still defaults TRUE, and
  continues to honor explicit FALSE in old saved documents. Both models use the
  unchanged normal-Wald limits. The fixed-effect note is now exactly
  "95% normal-Wald confidence intervals." and absent when intervals are hidden.
  Model 2 retains the existing omission of duplicate method notes. Obsolete fixed
  p-value notes are cleared without altering necessary diagnostics.
- Fresh native standalone/comparison output has no notes attached to random or
  random2. AX output shows jamovi's empty editable Annotation region after each
  table; screenshots show ordinary trailing space and the next model heading or
  reference block. No unnecessary adapter HTML was visible. The user's historical
  note could not be reproduced. Remaining native annotation/heading spacing is
  preserved; no CSS or fragile renderer workaround was added. Existing reset also
  removes legacy empty table notes on recalculation, covered by restoration tests.

Stage 6 focused checks passed 620 R6 assertions and 240 native assertions,
including installed handler/render-to-grid visibility, Model 1/2 table schemas,
real protobuf option restoration, legacy cached-column/note cleanup, default and
explicit CI preferences, comparison p-values, fit caching and diagnostics.
Six standalone/comparison numerical table comparisons matched Stage 5B exactly
apart from the intentionally hidden empty fixed-effect p columns. Comparison
p-values were included in that check. Tested prediction/interval/ghost coordinates
and Mixed population/cluster/CAS geometry also matched. Full package testing was
not run for this presentation-only change. Mixed/model-ghost regressions passed
542 assertions. The final installed-package protobuf options/results restoration
subset passed 108 assertions, including reuse of restored result objects.

The module was built and installed in jamovi 2.7.41. Live standalone Output Options
contained neither inference checkbox; fixed estimates showed normal-Wald limits,
the shortened note and no p column. Comparison Output Options showed Include
p-values and no CI checkbox. Both fixed-effect tables lacked p columns; toggling
the comparison checkbox hid/restored its actual p-value column and an unchecked
preference survived comparison off/on. Random tables had no explanatory notes.
The disposable review was closed without saving and existing documents preserved.
Secondary-monitor placement was unconfirmed. Legacy CI-off restoration was checked
through protobuf/R6 rather than a separate live saved-file scenario. Broader GUI,
stale E2E inventory and JASP verification remain outstanding as described below.

## Stage 7 architecture and verification

- Comparison p headings are `p` in declarations, checked-in headers and reporting
  setters (including restored cached headings). Available tests keep concise
  method identification: LM nested-model F-test; GLM likelihood-ratio/asymptotic
  chi-square; Mixed existing safeguarded fixed-effect LRT. Unavailable LM/GLM
  cases distinguish equivalent designs, nonnested designs and invalid comparisons
  (including identified invalid likelihood df or negative/nonfinite LR statistics).
  Mixed reasons, random-boundary/singularity/convergence safeguards and negative
  binomial separately estimated size qualifications remain intact.
- `R/jamovi_table_notes.R` provides native cell-note attachment, hidden-cell note
  clearing, comparison-reason presentation and one concise Bayes-factor definition:
  "Approximate BIC Bayes factor favoring the row model over the other model."
  LM/GLM directions retain existing rounded values; Mixed remains based on the ML
  comparison BIC values, not the original requested REML fits used for plots.
- GLM retains family/link/success context first on the first visible summary table.
  Supported `Table$addFootnote` cell markers cover raw SE/CI, standardized ratios,
  prediction differences, fitted contrasts, interacting coefficients, Gamma
  inverse reciprocals, negative-binomial uncertainty, IRT conditioning/slopes/
  thresholds, undefined blanks and marginal averaging. Effect-summary markers
  skip intercept predictions. No column-heading footnote API is assumed.
- Writers clear old rows/notes before repopulation, retain column/result IDs and
  replace stale cached headings. Hidden GLM tables clear cell notes; invalid/empty
  tables serialize no explanatory cells. Native cell/renderer de-duplication
  shares one explanation across repeated relevant markers. Generic definitions
  already conveyed by OR/1/OR and link labels are omitted. LM pairwise notes retain
  multiplicity methods/conditioning while dropping a repeated 95% prefix; the
  conditional-means note drops the redundant non-coefficient sentence.
- Stage 6's hidden fixed-effect p columns and saved CI preferences are preserved.
  No options, fitting, inference, estimates, result order, geometry or dependencies
  changed. See `docs/jamovi-generalized-models.md`.

Focused Stage 7 checks passed 1,048 R6 assertions and 495 native assertions,
covering all supported GLM families, available/unavailable tests, BIC direction,
repeated and invalid/valid transitions, hidden/empty sections, protobuf restoration,
restored result-object reuse, native cell serialization, superscripts, escaped
text, context ordering and one footer entry per repeated note. Six before/after
numerical table comparisons against Stage 6 matched exactly. Tested prediction,
interval, ghost and Mixed population/cluster/CAS coordinates also matched.
No full package suite was run. Final installed-package checks passed 425
assertions; the final focused LM wording/conditional-reason comparison check passed 386 assertions.

The module was built/installed in jamovi 2.7.41. Live checks showed LM's `p`
heading with short F-test and BIC footnotes; GLM had readable cell markers,
family/link/success context before specialized notes, distinct IRT and marginal
averaging footnotes; Mixed retained Stage 6 fixed-effect output and its ML/LRT
qualifications with the shortened BIC wording. Live coverage was representative,
not every family/invalid/restored configuration; native/R6 checks cover those
paths. Secondary-monitor placement was unconfirmed. At the user's request all
review windows were closed, saving pending Stage 1, Stage 2 and scale-check edits.
The broader GUI, stale E2E inventory and JASP requirements remain outstanding.

## Stage 8 architecture and verification

- Core ghost construction captures `ghost_reference` display metadata from the
  resolved **source** before replication into destination facets. It records
  original variable names, prepared display columns, categorical/bin labels,
  drawable-path status and styling. LM/Mixed supplied-prediction ghosts use the
  same source metadata helper. Neither pathway infers the source from destination
  ghost-layer facets. Reference selection and manual overrides are unchanged.
- Shared notes call the displayed plot's actual facet labeller after saved label
  edits, then escape its output for HTML. One/two panels, numeric bin labels and
  customized panel titles/levels therefore agree with the strips. A success note
  requires two finite distinct x coordinates in the same ghost path; unsupported,
  missing-reference and empty paths retain the existing failure explanation.
- Ordinary LM, GLM probability/logit and Mixed population/cluster plots share
  the concise dashed-gray reference explanation and existing #707070/dashed/
  1.2/.85 styling. Mixed conditional curves still include their original random
  effects. Directional CAS retains its separate Model 2 fixed-effects-on-Model 1
  explanation, gated by the actual directional overlay; ordinary CAS remains
  deferred to Stage 9.
- LM adds only `plotExplanation`, immediately after `plot`, and moves its ordinary
  ghost failure message there without duplication. Existing result/option IDs,
  table schemas and specifications are retained. GLM/Mixed reuse their existing
  adjacent explanation results. Hidden plots hide their notes. Named native
  restoration reuses result objects even when old cached LM output lacks the new
  Html result; annotation addresses and the Stage 1 order remain stable.
- Explanation paragraphs use module-owned inline `margin:0 0 4px 0`. Ordinary
  GLM/Mixed guides and the CAS success note use the same compact paragraphs.
  Installed native CSS still supplies 12px HTML bottom padding, and host editable
  annotation/result spacing remains. Image dimensions (LM 600x400; GLM/Mixed
  existing dimensions), aspect ratios, coordinates, plot margins and global CSS
  are unchanged. This reduces paragraph whitespace; it does not eliminate all
  host or image whitespace.

Focused verification passed the existing 446-assertion ordinary model/GLM ghost
checks and 2,373 core ghost, presentation/restoration and Mixed CAS assertions.
Additional checks cover source metadata versus actual fitted source curves,
explicit categorical/prepared-bin references, custom categorical/numeric facet
labels, same-path finite coordinates, hidden/off/unavailable ghosts, repeated
valid/invalid/valid changes, and conditional CAS notes (143 assertions in the
final focused note run; 111 in the updated shared ordinary-ghost checks). The final installed module
passed 278 native/protobuf/renderer assertions; all three UI definitions compiled
and passed their installed native automatic-handler/restoration checks. Native
HTML rendering retains the compact inline margins and literal escaped text.
Six complete numerical table comparisons against `f4cae51a` matched exactly;
comparison predictions/intervals, ordinary ghost coordinates, and Mixed
population/cluster/CAS plot data also matched. Existing source-curve tests compare
all base-layer data, supplied intervals, ghost coordinates and facet assignments.
No full package suite was run and no statistical behavior changed.

The final module was built/installed with source fingerprint
`9666cbc0c749e8596478a6cfdf0b064995b64337df4e3b7fa6a8be335dae9452`.
Live jamovi 2.7.41 review used one temporary saved workspace at normal results-pane
size: LM/GLM/Mixed two-panel notes displayed their actual prepared reference bins,
notes followed images above estimates, and LM ghost off/on and a custom reference
facet label updated correctly. GLM's probability explanation and Mixed population
semantics remained readable. Paragraph gaps were reduced; native padding and
annotation gaps remain visible. The temporary workspace was saved and closed.
Secondary-monitor placement could not be confirmed. Live coverage did not include
every family, cluster/logit/CAS mode or restoration transition; focused native/R6
checks cover those paths. Stages 9–11, broader GUI coverage, the stale E2E inventory
and JASP host verification remain outstanding.

## Stage 9 architecture and verification

- Mixed main and comparison visualization sections now have independent x/panels,
  grouping where supported, prediction type, cluster count, editor checkbox,
  visible label catalog and retained label store. Main retains `plotX`,
  `plotPanels`, `plotGroup`, `predictionType`, `clusters`, `plotLabels` and
  `plotLabelStore`. Comparison uses `comparisonX`, `comparisonPanels`,
  `comparisonGroup`, `comparisonPredictionType`, `comparisonClusters`,
  `comparisonPlotLabels` and `comparisonPlotLabelStore`. `casGhost` remains the
  directional CAS comparison preference; `ghostLines` remains main-only.
- Both existing image results can be visible simultaneously. Neither output's
  visibility affects comparison statistics or common-sample fitting. Existing
  result IDs/schemas/order/dimensions are retained. Each explanation stays adjacent
  to its image. Main failures hide stale explanatory content; comparison errors
  retain the established diagnostic. Collapsing UI sections is presentation only.
- With comparison enabled, main uses `comparison$first`, the requested-method
  Model 1 fit on the common sample. Comparison plots use requested-method
  `model1`/`model2`; only statistics use their existing ML copies. Fixed/random
  calculations, intervals, inference safeguards and common-sample policy are
  unchanged. Population, conditional and model-specific CAS adjustments retain
  their existing prediction functions and geometry.
- Separate main/comparison fit and plot state reuse keeps label-only changes from
  refitting or resampling. Common-sample main plot reuse checks the primary fit
  options and actual estimation data rather than serialized model environment
  identity. Restored native image states initialize both private caches. A change
  to one layout rebuilds only that plot; model/sample changes invalidate affected
  fits. Existing sampled clusters survive label edits and cached restoration.
- Output-options revision 2 initializes comparison layout, prediction type,
  cluster count and both label arrays from legacy effective shared values exactly
  once, in R and native JS handlers. Revision 1 independent visibility choices,
  model options, ordinary/directional ghosts and all retained label rows survive.
  Existing main keys stay unchanged. Current revision 2 settings are independent;
  direct new R constructors keep explicit comparison settings. Native migration is
  guarded against synchronous re-entry so Model 2-only legacy x/panel selections
  copy before the main controls normalize their narrower predictor roles. The shared label
  engine publishes each array through its own native options response.
- Main roles use only Model 1 predictors/random slopes and its cluster variable;
  comparison roles use the model union. Ordinary comparison grouping stays reserved
  for model identity; unsupported saved grouping is retained with the existing
  explanation/fallback. CAS comparison grouping remains legitimate. Native
  restoration does not append a cluster panel to an explicit saved layout;
  cluster-specific defaults add the cluster only where no saved panel/group
  selection supplies a layout.
- Ordinary CAS ghosts now reuse its existing single fitted-coordinate stream via
  the shared reference copier. No core CAS adjustment/prediction changes were
  needed. Continuous x, one/two prepared panels, dark-gray dashed styling and Stage
  8 source metadata/custom-label notes are supported. Second-axis grouping,
  categorical x, singleton/missing reference curves and other shared unsupported
  layouts retain failure notes. Directional CAS still uses the separate Model 2
  fixed curve and explanation, only when actually drawn.

Stage 9 focused checks passed 537 R6 assertions for independent fits/plots, role
restrictions and visibility; the final independent-output/cluster-selection run
passed 109 assertions (including its additional simultaneous conditional check). The installed module passed 698 native-handler,
protobuf, renderer, cache-restoration and migration assertions, including real
serialized fitted/plot states. Existing Mixed regression fixtures now specify the
intended comparison output explicitly; no visual baselines were changed. Six
numerical-table comparisons against `843a1269` matched exactly. Tested population,
cluster and CAS prediction/adjustment coordinates, comparison intervals and ghost
coordinates also matched; new common-sample ML/REML checks matched independently
fitted `lmer` models. Main CAS ghost checks preserve every base layer and adjusted
observation while copying the actual source curve without a source-panel duplicate.

The full package suite ran to completion: 23,030 assertions passed, with 24
failures in that run. Eight were old shared-layout assertions in comparison-role
fixtures; these were updated for the intended comparison output and passed the
final focused run. The remaining 16 failures were reproduced unchanged using the
Stage 8 source (`843a1269`) in an isolated baseline copy: 12 GLM comparison-note /
visibility expectations, one LM mocked-label render exception, two reset-image
path expectations, and one GLM table-note expectation. They remain documented
rather than changing unrelated LM/GLM behavior or approving new visual baselines.
A broader native Mixed integration run also exposed two pre-existing assertions
expecting visible fixed-effect p columns in `test-jamovi-mixed-tables.R:18`; the
same two failures reproduce against Stage 8. Stage 6's hidden columns remain
correct and unchanged. The final Stage 9 installed native selection excludes
that separately documented stale test. No E2E inventory snapshots were repaired.

The module is built/installed with source fingerprint
`964bbaf93cfdb0fe4144e2f740dae2707f4d86d1ebf85439c02ddeddb2aa44ec`.
A 240-observation/16-cluster random-slope/interaction/quadratic example prepared
both conditional-main/CAS-comparison plots in 6.65s; a label-only update took 0.48s
and state serialization 1.27s in this session. Its cached image states serialized
about 24.8MB and still produced the known size advisory. This alone was not treated
as a defect or used to justify a caching redesign.

Live jamovi 2.7.41 used one disposable 120-observation random-slope comparison
workspace at normal results-pane size. Both plots appeared; each visibility toggle
left the other output available. Separate sections and label editors retained
"Main time" versus "Comparison time". Population, ordinary CAS with reference
notes, cluster-specific main curves with selected cluster panels, and a directional
CAS comparison were observed. Main mode/panel edits left comparison CAS/labels
unchanged. An actual .omv save/close/application-relaunch/reopen restored both plots,
labels, settings and notes; a further main cluster-mode edit still left comparison
CAS unchanged. Saving remained responsive (compressed review file under 1MB).
The review was saved and closed. Secondary-monitor placement was unconfirmed.
Full GUI coverage of every mode/layout/family, the stale E2E inventory, JASP host
verification and remaining release work stay open for Stage 11. Automatic
distribution selection was subsequently added at Stage 10 below.

## Stage 10 architecture and verification

- `family` now includes explicit `auto` (Automatic), the default for new analyses.
  Every named family is a durable manual choice, including Gaussian; selecting
  Automatic again resumes detection. There is no timing-based manual-change flag
  and no automatic setter that rewrites `family` to Binomial. Thus backend updates
  cannot accidentally convert an automatic choice into a manual one. Existing
  family identifiers, links and mathematical implementations are unchanged.
- `R/jamovi_glm_family.R` resolves from actual nonmissing outcome observations,
  before predictor/common-sample omissions. It accepts exactly two observed
  categorical/ordered/character levels, logical TRUE/FALSE, or plain integer/double
  0/1. Numeric 3/7, singleton/all-missing, unsupported types, and unavailable data
  do not select Binomial. Unused declared factor levels do not count. Detection
  does not recode or reorder the response; existing Binomial encoding and fitted
  sample validation remain authoritative.
- A comparison resolves once from the full outcome and passes that family to both
  existing fit paths after common-sample selection. Losing one response level in
  the fitted sample still raises the existing Binomial error, rather than falling
  back to Gaussian. Reporting, event orientation, IRT, odds ratios, marginal
  probabilities, intervals, likelihood inference and plot geometry are unchanged.
- R publishes derived `automaticFamily` and `automaticFamilyOutcome` through the
  existing native options response, even before predictors are selected. These
  fields enable the established Binomial-only controls; they do not control user
  provenance. Plot metadata request keys include the current selector, effective
  family and outcome. Automatic display eligibility requires the derived outcome
  to match the current outcome, so stale replies cannot enable a newer layout.
  Manual selection bypasses derived metadata. The family resolver itself performs
  no asynchronous metadata requests; no delayed callback can overwrite `family`.
- Legacy named-family protobufs/.omv files retain their exact selection, including
  Gaussian on binary data. A legacy protobuf omitting the selector is conservatively
  assigned its historical Gaussian default once; the existing option publisher
  writes it back. No provenance migration framework or new revision is necessary:
  the new `auto` selector value is explicit, idempotent and persisted as-is. Native
  lifecycle guards preserve partially restored options. All plot preferences,
  ordinary/comparison settings, label editors and ghost options remain independent.

Focused R6 regression checks passed 1,122 assertions; the final expanded
Automatic/manual equivalence check passed 207 assertions, including missing
responses, predictor omissions, reversed/ordered event levels and common samples.
All coefficients, SE/CI, OR/IRT/marginal tables, fitted probabilities, comparisons,
probability/logit plot coordinates and ghost layers matched manual Binomial exactly
(tolerance zero). Existing named-family numerical/reference tests passed. Source
native-handler/protobuf/renderer/restoration checks passed 1,388 assertions;
installed handlers/restoration passed 1,316 and installed automatic numerical tests
passed 207. Native installed Option setters, real lifecycle restoration and delayed
plot metadata checks cover manual families, return to Automatic, rapid outcome/
family edits, stale replies, partial restoration and repeated save/reopen cycles.

The full package suite completed with 23,244 passing assertions and the same 16
pre-existing failures documented at Stage 9. Failure locations and counts match
that baseline exactly: 12 GLM comparison-note/visibility expectations, one LM
mocked-label render exception, two reset-image path expectations, and one GLM
table-note expectation. No new failures were introduced, no baseline failures were
repaired in this stage, and no approved visual baselines were changed. The separate
stale Mixed native table assertions and E2E inventory remain Stage 11 work.

The module was built/installed with source fingerprint
`c2c163c61c318af7371cf4d95d048524c96b44661e8312b00df1fec35af05f5f`.
Live jamovi 2.7.41 used one disposable workspace. A pre-Stage-10 Gaussian analysis
on numeric binary data retained Gaussian. A newly created GLM defaulted to
Automatic; a categorical binary outcome fitted Binomial/logit with success event
Yes, and enabled IRT/marginal and logistic probability/logit controls. Explicit
Gaussian persisted through changing the outcome to numeric 0/1; returning to
Automatic fitted Binomial with event 1. An actual .omv save/close/application-
relaunch/reopen preserved Automatic versus legacy Gaussian separately. A further
outcome change from numeric 0/1 to continuous data retained Automatic and resolved
Gaussian. The workspace was saved and closed. Live coverage was representative;
headless/native tests cover the remaining edge cases. No unrelated review windows
were opened. Stage 11's comprehensive GUI/JASP/release work and stale E2E inventory
remain outstanding; no approved visual baselines were changed.

## Verification and outstanding issues

Stage 5 passed 628 focused R6 assertions and 286 native assertions before the
final heading adjustment; the final compiled-UI/protobuf subset passed 107
assertions afterward; installed-package protobuf restoration passed another 72.
All six standalone/comparison numerical table comparisons
matched Stage 4 (`9bab9cc0`) exactly. Comparison predictions/intervals, reference
panel ghost coordinates, and Mixed population/cluster/CAS geometry also matched.
No full package suite was run for this presentation-only stage.

The final module was built and installed in jamovi 2.7.41. Desktop checks verified
LM/GLM section separation, default-off checkboxes, large editors, the LM title's
ordinary-output routing, retained title after hiding the editor, stable cell focus
while typing, Model 1/Model 2 legend descriptions, and description refresh after
a committed custom entry. GLM main/comparison editors opened independently and
comparison logit descriptions remained correct. Mixed retained a shared axis edit
when comparison was enabled, revealed its comparison checkbox independently, and
preserved its checkbox through collapse/reopen. The final combined Mixed heading
was verified after reinstalling. Disposable review windows were closed without
saving; existing documents were preserved. Secondary-monitor placement could not
be confirmed. Full GUI coverage of every scale/layout/restoration path remains open;
focused native/R6/renderer checks cover those paths without claiming live coverage.

Stage 4 focused checks cover R6 callbacks, rendered band/style/scale properties,
independent eligibility, rapid/out-of-order metadata, protobuf restoration, labels,
family changes, visibility and numerical/graphical invariance against Stage 3.
Exact matched-setting prediction/interval layers and reference-panel ghost
coordinates remain unchanged. Full package testing is not required for a
presentation-only stage unless shared statistical behavior changes.

Stage 4 validation passed 1,158 focused R6 assertions and 540 native assertions.
Live desktop jamovi 2.7.41 showed independent style/scale/band preferences and
rendered raw probability output without ordinary bands alongside comparison logit
output with bands. Both GLM title editors updated their intended plots; collapsing
the ordinary or comparison section left both result images visible. The Stage 3
supplier-wrapper fix continued to load correctly. Only the disposable review
window was closed, discarding its edits; other windows were preserved. Placement
on the secondary monitor could not be confirmed.

The broader
comprehensive GUI campaign remains incomplete. The user's reported
plot-label routing and collapse behavior received explicit positive live checks
for this GLM configuration; keep broader coverage across modules/layouts open. The stale E2E inventory
snapshot remains outstanding. JASP host compatibility testing remains outstanding.
Do not treat compiled handlers or headless checks as proof of comprehensive GUI
coverage. Secondary-monitor placement may not be observable through automation.

## Continue on another computer

From an existing checkout, preserve local work first, then run:

```sh
git status --short
git fetch origin
git switch ggplot-objects
git pull --ff-only origin ggplot-objects
git log -1 --oneline
```

For a fresh checkout:

```sh
git clone --branch ggplot-objects https://github.com/dustinfife/flexplot.git
cd flexplot
```

Install the existing R, Node, jmvtools and jamovi development prerequisites described
in `docs/jamovi-development.md`. Dependencies and native module caches are local
and are not transported by Git. On a computer without the dependency cache, run:

```sh
Rscript --vanilla dev/jamovi.R install --deps
```

With a cache, use `Rscript --vanilla dev/jamovi.R install`. `JAMOVI_HOME` can select
the local jamovi installation. The installer builds an isolated copy, preserves
working-tree headers and records a source fingerprint; verify it before GUI tests.
Do not commit build artifacts, credentials, private fixtures or `.DS_Store` files.

Focused R6 checks (with jamovi's host R libraries available):

```sh
Rscript --vanilla -e 'devtools::test(filter="jamovi-(label-editors$|plot-labels$|glm-independent-display$|mixed-notes$|model-presentation$|comparison-roles$)", stop_on_failure=TRUE)'
```

Native source-integration tests are under `dev/jamovi/tests`; initialize jmvcore's
protobuf types before a filtered run. The Stage 5 native subset adds `glm-initialization`, `mixed`, and `label-editors`;
the Stage 4 native subset is
`generalized`, `glm-independent-display`, `glm-restoration`, `glm-scale`,
`glm-panel-ghosts`, and `output-visibility`. The broader `Rscript dev/jamovi.R ui`
command compiles all UI definitions and runs source integrations; the known stale
E2E inventory snapshot can fail that aggregate command and is not a Stage 4 fix.
Review diffs, run `git diff --check`, commit only the focused stage, and push the
current branch only when authorized. Verify the remote commit after pushing.

## Stage 11A readiness audit

Stage 11A is complete as of 2026-11-24. See
[RELEASE-READINESS-AUDIT.md](RELEASE-READINESS-AUDIT.md) for the Intel laptop
findings and completed ARM64 desktop baseline against `9e14c032`.

The clean desktop full suite completed with **23,253 passed, 15 failed assertions,
2 errors, zero testthat warnings and zero skips**. All 16 historical unsuccessful
checks recur; the one additional failure is the strict inventory check for the
26 unapproved SVG artifacts tracked by the laptop commit. All **140 active SVG
comparisons pass** on the approved ARM64/R 4.5.0/vdiffr 1.0.8/ggplot2 4.0.3
environment. The laptop's forest rounding failure does not recur on this host.
All four UIs compile, a focused desktop native/protobuf smoke passes 533
assertions, and the existing installed Stage 10 module's source fingerprint and
archive/payload hashes match. Existing dependencies and caches were reused.

This completes the audit, not release validation. Stage 11B should first isolate
GLM comparison-layout errors from valid estimates/statistics and guard LM label
preview exceptions locally. Then correct verified stale assertions and portable
oracles, resolve the unapproved SVG inventory, update E2E transitions before
regenerating derived coverage, and rerun the package/native gates. The laptop's
complete native baseline remains 4,494 passed and 42 classified failures.
Comprehensive live jamovi coverage, isolated built-package checks and actual-host
JASP compatibility remain release requirements. No new desktop GUI or JASP
campaign was performed, and no production source, test expectations or approved
visual baselines were changed in this continuation.

## Stage 11B.1 error isolation

Completed on 2026-11-24 from `21e57176` on `ggplot-objects`.

GLM comparison layout failures now remain in the comparison image's `plotError`
state, preserving both fits, their common sample, coefficient tables and
comparison statistics. Guide/catalog preparation and rendering use plot-local
error handling and replace stale explanatory content. Hidden comparison output
remains independent. LM's preview guard now includes label/context/catalog and
ghost-note preparation; preview and renderer errors produce terminal diagnostic
images while numerical and supplementary results continue. The next valid run
clears the diagnostic and recovers in the same analysis. Existing option/result
identifiers, saved label keys/stores and migration versions are unchanged.

The focused package run passes 684 assertions; native-handler/protobuf/restoration
checks pass 606, including 25 new saved-option assertions. Regressions cover
visible/hidden GLM recovery, explicit and Automatic families, common samples,
renderer-only errors, LM preview and comparison label preparation, label
persistence and protocol reopen. Actual PNG files, result status, cleared image
state and retained numerical tables are checked. Fitting/inference failures are
not converted into layout errors.

Four representative LM/Gaussian/Binomial/Automatic captures are identical to
Stage 11A for tables, coefficients/covariance, fitted values and rows, built plot
coordinates and ghost metadata, including interactions, quadratics and panels.
The module was built and installed using existing caches with source fingerprint
`68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`;
archive and installed-payload hashes were independently verified. No dependency,
JASP, E2E manifest, unrelated stale test, `.DS_Store` or visual-reference changes
were made. See the audit's Stage 11B.1 section for detailed evidence.

Live jamovi 2.7.41 verified the stale GLM comparison role and a controlled LM
layout error, with valid estimates and comparison statistics retained. A test-data
edit forced native recalculation before opening the options panes; changed
coefficient values confirmed the results were not merely cached fixture output.
Correcting the roles recovered both plots and removed their diagnostics. GLM
main/comparison visibility remained independent. The user's help was needed only
to open the disposable file through the macOS picker; the review was subsequently
closed and test edits discarded. Injected label-helper/renderer exceptions and
hidden stale-layout cases are R6/native evidence, not additional live GUI claims.
The comprehensive GUI campaign and JASP compatibility remain outstanding.

The final full package suite completes from a fresh source export with **23,767
passed, 15 failed assertions, 1 error, zero testthat warnings and zero skips**
across 796 test cases. All **140 approved visual comparisons pass** and their
files are byte-identical. The repository's 26 unapproved SVG artifacts and all
`.DS_Store` files remain untouched. Compared with Stage 11A's 23,253/15/2 baseline,
the LM preview error is resolved; the extra passes come from new coverage and
assertions now reached. The existing direct-helper stale-axis assertion was
updated to require retained fits/statistics and a plot-local error. No unrelated
stale expectations were repaired.

The remaining failures are twelve GLM note/visibility assertions, two Mixed
image-path assertions, one SVG inventory assertion and one obsolete GLM
table-note error. The complete laptop native audit's 42 classified failures
remain separate from this stage's passing 606-assertion selection. Next stages
should address the verified stale tests, portable oracles and repository/E2E
hygiene before rerunning release gates and the broader GUI/JASP campaigns.

## Stage 11B.2 test contracts and repository hygiene

Completed 2026-11-24 from `ba5d76e1` on `ggplot-objects`. Production source,
calculations, option/result identifiers and the installed module's build-input
fingerprint remain unchanged (`68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`).

GLM tests now assert concise likelihood-ratio notes, independent plot visibility
and exact numerical preservation through toggles. Reporting tests inspect actual
SE/CI, residual-df, IRT, marginal-averaging and negative-binomial cell footnotes,
including removal on hidden/empty output and recovery. Mixed lifecycle tests
require cleared paths/state and render real PNGs after invalidation across all
four visibility combinations. Native checks retain hidden fixed-effect p column
identifiers, independently test comparison likelihood p-values, and preserve
revision-2 divergent settings and label stores across repeated protobuf reopen.
The forest oracle alone uses `1e-14` for floating-point boundary probabilities;
its independent public prediction comparisons keep the existing `1e-10` tolerance.

Exactly 26 unapproved SVG artifacts were untracked and moved out of the active
snapshot directory after hash-verified copies were preserved in ignored
`.jamovi-dev/unapproved-svg-artifacts/`. Exact-path ignore rules prevent these
legacy outputs from becoming untracked release candidates. Root `.DS_Store` was
untracked but remains locally present; unrelated development Finder files are
also preserved and ignored. The audit lists every retired path. All 140 approved
reference hashes remain unchanged, and the strict inventory sees exactly 140.

The corrected focused package selection passes 1,817 assertions and the relevant
native/restoration selection passes 648, with no failures, errors, skips or
testthat warnings. No checked-in E2E inventory/scenario metadata was regenerated. Full-suite
and remaining Stage 11C results are recorded in the audit's Stage 11B.2 section.

The complete native desktop suite has **4,609 passed and 29 failed assertions**,
with no errors, skips or testthat warnings. All 29 are deferred Stage 11C E2E
checks: one inventory snapshot, 27 uncovered-option checks (5 LM / 9 GLM / 13
Mixed) and one derived coverage CSV mismatch. The other nine CSV files and all
numerical fixture/reference checks pass; the laptop's three numerical CSV
spelling failures do not recur on this host. The audit lists all uncovered
options, including Automatic's two derived fields. Keep those coverage gates
intact and update actual E2E transitions before regenerating derived metadata.

The full package suite is now **24,504 passed, 0 failures, 0 errors, 0 testthat
warnings and 0 skips** across 797 cases, versus Stage 11B.1's 23,767/15/1.
All 140 approved visual comparisons pass and their hashes are unchanged in the
working tree and clean export. Strict SVG inventory validation passes. Deletion
review confirms exactly the listed 26 unapproved SVGs plus root `.DS_Store` were
untracked; no approved reference was removed, regenerated or approved.

No new modeling defect was uncovered. An existing desktop jmvcore 2.6.3 `asDF`
limitation for empty IRT/probability tables after a family transition reproduces
on unchanged Stage 11B.1 source; native empty-state counts/visibility/notes remain
correct. It is documented as a separate development-harness compatibility
follow-up. No production workaround was added. Complete the deferred E2E work in
Stage 11C, then the comprehensive GUI, isolated built-package release checks and
actual-host JASP validation before claiming release readiness.


## Stage 11C — E2E reconciliation complete

Completed 2026-11-24 from `55363abd`. The final native suite is green:
**4,837 passed, 0 failures/errors/testthat warnings/skips**, across
92 cases. Focused E2E/native replay checks pass **882**
assertions across 32 cases. The clean full package retains the
**24,504 / 0** baseline across 797 cases, with **140/140** approved exact visual
comparisons passing. The audit contains methods, classifications and local evidence
paths; [structured counts](e2e/stage11c-validation.json) accompany it.

All 150 current options have meaningful planned actions or explicit indirect
contracts; the 29 Stage 11C failures are resolved without blanket exclusions.
The matrix is **77 scenarios** (16 Flexplot / 17 LM / 24 GLM / 20 Mixed),
**267 transitions**, **156 preserved reference checkpoints**, and 77 final host
reopen checks. New LM-17, GLM-24, MM-19 and MM-20 cover legacy provenance,
Automatic/manual families and independent Mixed controls/stores. Existing label,
visibility, CAS/ordinary ghosts and recovery definitions were reconciled with
current native controls. Removed controls and inferred fields are not submitted
as user edits. Actual protobuf decoding/migration and intended main REML-fit
invariance are independently tested. Required reviews, current UI/derived values,
actual restoration inputs and comparison-only image resources fail closed when
missing or wrong. See [every prior option gap and its checkpoints](e2e/STAGE-11C-COVERAGE.md).

Regeneration changes only source inventory, coverage CSV and scenario index.
All 13 numerical/schema/provenance files, original formulas/reference keys and
140 approved SVG bytes are preserved. Production source/result identities,
dependencies, model calculations and installed build remain unchanged at
`68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`. No rebuild or new GUI campaign was performed; no additional
modeling defect was found. Keep the earlier jmvcore empty-table exporter caveat
separate from production correctness.

Next use [Stage 11D's prioritized plan](e2e/STAGE-11D-PLAN.md): **39 P0 / 38 P1**,
with humans for monitor/window ownership, inaccessible controls, host file pickers,
dynamic labels and controlled delayed replies. Record actual native save/close/
reopen, stale-image recovery, plot coordinates, fitted-family/event coding and
independent numerical comparisons. These 77 scenarios are **defined, not complete
current-build live GUI passes**; component-native tests and historical pilot
observations do not change that status. Release still requires the complete live
campaign, isolated built-package checks and actual-host JASP compatibility.


## Stage 11D.1 — live GUI pilot executed, acceptance incomplete

Completed the seven-scenario execution on 2026-11-24 from `d97541e8` without
production, manifest, harness, dependency, numerical-fixture or SVG changes.
See the [pilot report](e2e/STAGE-11D1-PILOT.md),
[campaign ledger](e2e/stage11d1-ledger.json) and
[evidence hashes](e2e/stage11d1-evidence.json). Large actual native captures and
host-saved OMVs remain ignored under `.jamovi-dev/e2e-runs/stage11d1-20261124/`.
Installed/running 0.27.0 source fingerprint remains
`68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`;
post-restart descriptors and final installed receipt pass. All 156 protected
artifact/reference hashes are unchanged. The 24,504 package / 4,837 native /
140 approved visual baseline is inherited, not rerun for documentation work.

FP-03, LM-03, GLM-08, MM-10, LM-15, GLM-20 and MM-15 were attempted in order.
All 27 checkpoint states were inspected, with seven final actual host reopens
and seven subsequent native edits. LM-15's hidden comparison-group clear action is
unavailable, so its partial action is not claimed complete. Strict results are
**26 passed / 7 failed / 8 blocked** across 41 checks: transitions 18/5/4,
reopens 4/1/2, subsequent edits 4/1/2. LM-03, GLM-08 and MM-10 pass their declared
checks; all other scenario failures/blockers remain. The other 70 scenarios were
not launched. All restored typed values and factor levels/order are preserved.
Primary's unused literal backtick name is host-normalized, so FP-03's exact schema
review fails; no fixture change or waiver is made.

Two scenario contracts need review: LM-15 requires clearing an unavailable,
retained ordinary comparison-group preference; GLM-20 expects stale x/group roles
retained when native empty-term cleanup clears them. MM-15 exposes a real blank
main-error presentation symptom with correct saved error/resource clearing and
intact estimates; module/host-renderer responsibility is unassigned. Its comparison
error is visibly isolated with an explanatory companion note and correct tables,
but the verifier cannot represent HTML companion rendering-error diagnostics.
All independently checked estimates, SE/CI and comparison N/AIC/BIC/Bayes factors
match; nested LR/df checks pass where exposed. Population recovery succeeds.

Human input opened early documents on the secondary monitor. After the operator
requested autonomous opening and left, native `getApp` plus Open Recent reliably
reopened the owned document. Fresh monitor coordinates are unavailable in the
bridge; thirteen later observations explicitly leave placement unconfirmed,
blocking eight otherwise passing checks. Do not call this unattended acceptance.
Only owned analyses/documents were removed/closed, and the final review document
was saved and closed. Next resolve the main diagnostic integration, review the
two scenario contracts and companion-note verifier, establish monitor evidence
and decide the literal-name host contract; rerun affected pilot gates before
remaining P0 batches. Full campaign, isolated built-package release checks and
actual-host JASP compatibility remain outstanding.


## Stage 11D.2 — pilot corrections complete, remaining campaign ready

Completed 2026-11-25 from `9e0e39a9`. See the
[correction report](e2e/STAGE-11D2-CORRECTIONS.md),
[current-build ledger](e2e/stage11d2-ledger.json) and
[evidence index](e2e/stage11d2-evidence.json). The Mixed main plot now uses its
existing adjacent explanation for actionable rendering errors; late main and
comparison callbacks clear stale image paths. Fits, inference, geometry, result
identifiers/schemas and saved options are unchanged. LM-15 now tests intentional
retention of unsupported comparison grouping and its supported panel fallback;
GLM-20 tests clearing stale roles/results when fitted terms become empty. The
verifier recognizes only matching, current declared image/companion diagnostics,
with stale resources absent and other results intact.

The four affected scenarios FP-03, LM-15, GLM-20 and MM-15 pass all 13 transitions,
four actual native host reopens and four subsequent edits. Three current-build
smoke checks (LM-03, GLM-08, MM-10) and a supplementary main-error/valid-comparison
check also pass: **25 passed / 0 failed / 0 blocked**. Smokes are not comprehensive
scenario reruns. Numerical results agree with original independent references;
FP-03's native regression line agrees at five coordinates within 0.70 pixels.
The other 70 scenarios were not launched.

The production/installed/running fingerprint is
`54081947f58fe59e1543ca1c1e21f3828ee34464c719ee23ba84ac7808c42d63`.
Both complete suites passed on the approved desktop environment: **24,546 package
assertions / 799 cases**, **4,925 native assertions / 98 cases**, zero failures,
errors, testthat warnings or skips; **140/140 exact SVG expectations passed**.
All four UI definitions compile and package-test source boundaries pass. All
156 independent numerical keys, 16 fixture/metadata artifacts, 140 SVGs and
416 indexed historical local files retain their hashes. No visual baseline was
approved or regenerated.

Native rename/save can store a literal backtick, but jamovi 2.7.41 normalizes it
again on reopening. GUI verification permits only explicit primary-fixture
``tick`name`` → `tick_name` mapping for that host; all typed values and factor
metadata remain exact. Development OMV preparation also now preserves whole-valued
doubles with matching binary and Decimal metadata. This corrects the earlier
pilot summary's overly broad typed-storage claim for unused `nb_y`/`constant`;
original evidence/verdicts remain unchanged. Rejected preliminary metadata-width
experiments are retained and excluded from passes.

Monitor placement is unconfirmed for these new checks and is operational only;
exact owned disposable-document/analysis identity remains mandatory. One initial
post-install native-binding outage required a human-assisted file open. Native
getApp/Recent then completed the required reopens autonomously, with fresh identity
checks and no repeated Finder/picker attempts. The review document was saved and
closed; no unrelated windows/settings were changed. Historical monitor-only
reassessment is separate (34/7/0), with original build/evidence provenance, and is
not a corrected-build rerun or replacement for the original 26/7/8 ledger.

The process is ready to resume prioritized P0 batches with the new policies and
strict current-build evidence. Do not begin them automatically. Comprehensive
P0/P1 GUI acceptance, isolated built-package release checks and actual-host JASP
compatibility still block release. The earlier Stage 11D.1 next-step paragraph is
historical; its pilot correction gates are now resolved as described here.


## Stage 11D.3 — independent-output GUI batch, acceptance incomplete

Executed 2026-11-25 from `1fe5c7b2`; see the
[batch report](e2e/STAGE-11D3-INDEPENDENT-PLOTS.md),
[ledger](e2e/stage11d3-ledger.json) and [evidence index](e2e/stage11d3-evidence.json).
Only LM-11, LM-16, GLM-23 and MM-19 were launched. Strict disposition across
40 planned checks is **23 passed / 3 failed / 1 blocked / 13 unexecuted**.
LM-16 passes its five transitions, actual native close/Recent reopen and subsequent
independent main-title edit. LM-11 completes eight transitions plus reopen/edit,
but its required ordinary comparison explanation is absent at step 6. GLM-23
attempts all eight transitions; its raw comparison selects a new label context
with a blank title despite the earlier title remaining in its retained store.
Its final host reopen/edit are unexecuted after the finding. MM-19's initial
population/conditional plots and independent numerical checks pass; step 2 exposes
missing generated Plot title rows. That scenario stops immediately, leaving
steps 3–11 and final reopen/edit unexecuted. No backend title injection or contract
waiver substitutes for those actions.

GLM step 5 is separately blocked: its native screenshot has the main title, but
the copied completed saved PNG lacks it. Step 6's saved PNG has the title again.
An asynchronous save/copy race versus cached-resource serialization remains
unresolved; do not call this a confirmed comparison-edit rendering defect.
The initial optimistic result/review is retained separately and superseded by the
ledger's blocked disposition. Future evidence must establish settled disk saves,
not infer image behavior from options or hash differences alone.

Saved LM/GLM estimates and applicable comparison statistics agree with independent
fits. LM ghost coordinates identify low as the source, without a duplicate source
curve; nine GLM comparison coordinates pass within 1.663 pixels. Mixed REML
coefficients/SE/limits match within `5e-16`, ML comparison references agree, and
24 population/conditional image coordinates pass within 2.453 pixels. REML/ML
curve differences are below pixel resolution; coefficient checks provide that
fit distinction. No later Mixed CAS/ghost coverage is claimed.

Production, tests, harness, manifest and dependencies are unchanged. Installed/
running 0.27.0 retains fingerprint `54081947f58fe59e1543ca1c1e21f3828ee34464c719ee23ba84ac7808c42d63`.
The **24,546 package / 4,925 native / 140 visual** baseline is inherited, not rerun.
All 162 protected files, 156 original reference keys, and both earlier local
indexes (416 + 316 files) are unchanged. One owned document was saved and closed;
all monitor placements remain operationally unconfirmed. No human assistance or
unrelated window/settings changes were needed.

Four P0 now have full current-build acceptance (LM-15, GLM-20, MM-15, LM-16);
FP-03 is accepted P1. **35 P0 still require full acceptance**, including three
smoke-only and these three unsuccessful scenarios; 29 P0 have not been attempted
on this build. The other 66 scenarios remain unlaunched. First resolve the Mixed
title gap, decide LM explanation/GLM title-context requirements, and investigate
settled-save evidence before rerunning affected scenarios. Then resume authorized
P0/P1 batches, isolated built-package validation and actual-host JASP/.jasp checks.
This batch supplies evidence and blockers; it neither repairs them nor approves
release. Earlier statements about 70 unlaunched scenarios are historical.


## Manual usability review — ordinary Flexplot corrections

Completed 2026-11-25 from `c57f1af5` on `ggplot-objects`. The comprehensive E2E
campaign is **paused for the user's manual review**; no new campaign scenario,
LM/GLM/Mixed feature work, JASP work or release-package campaign was started.
Earlier Stage 11D ledgers retain their original build identities and verdicts.

- Removed the related-t checkbox from ordinary Flexplot. Its existing `diff`
  Bool option/default and R adapter behavior remain for saved analyses. The option
  is explicitly hidden in the analysis declaration because the jamovi compiler
  otherwise adds an omitted control back into the compiled interface. Core paired
  differences remain available in R; actual protobuf restoration is tested.
- Ordinary suppression now bypasses the reference-ghost route while retaining the
  saved `ghost` preference. Curves, categorical fitted means/uncertainty and their
  ghosts disappear together; raw observations remain. Restoring fits restores
  supported ghosts. Binary categorical probability markers also honor suppression:
  the shared magnet renderer now gates `show_fitted` with `!suppress_smooth`.
  Explicit comparison predictions retain their existing separate path, checked by
  the directly affected magnet-comparison regressions. No fit calculations changed.
- The suppression checkbox remains enabled for continuous, categorical and empty
  predictor layouts; measurement type no longer traps a retained true value.
- Bins are enabled only for a continuous numeric second predictor or continuous
  numeric conditioning variable. A numeric first predictor alone, integer-stored
  nominal/ordinal roles, or categorical panels do not qualify. Native metadata
  requests refresh on predictor/panel changes and remote data changes; request
  identity rejects obsolete replies. Eligibility changes do not reset `bins`.
  Other ordinary fit controls retain their existing enablement rules.

Citation review: commit `6a57fc36` moved GLM citations from individual tables to
analysis-level refs. Ordinary `jamovi/flexplota.r.yaml` **already uses that solution**:
root `refs: [flexplot, graphicalAnalysis]`, with no plot/item citation declarations.
They identify Fife (2022) and Fife et al. (2021) in `jamovi/00refs.yaml`. Read-only
inspection of jamovi 2.7.41's `resultsview-CmqlfJYb.js` confirms its
`jmv-reference-numbers` component maps reference IDs to numbered spans and the
result element appends that component. Actual native screenshots show [3] [4] at
the analysis footer, with their full bibliography and jamovi/R software attribution
preserved. Analysis-level placement avoids table-attached markers but does not
remove the host-generated footer numbers. That remaining placement is a host
limitation; no citation was deleted, CSS hidden, or installed renderer modified.

Focused validation passed **3,389 package assertions / 53 cases** and **32 native
R assertions / two cases**, zero failures/errors/test warnings/skips. The native
subset compiles/bundles ordinary Flexplot against the installed automatic-handler
runtime and exercises reorder/reassignment, metadata-type changes, stale replies,
unavailable columns, preference retention and citation declarations. New package
regressions cover continuous/categorical suppression/restoration, probability
markers, raw points, ghosts, callback transitions, univariate validity and real
legacy protobuf options. The older conditioning test now requests fits explicitly
when asserting that ghosts are drawn. Directly affected magnet/ghost/related-plot
regressions and the four existing ordinary adapter SVG comparisons pass. No full
package/native suite was run. All 140 approved SVGs and 16 deterministic artifact
files retain their hashes; no visual baseline was regenerated or approved.

Built and installed 0.27.0 using the existing dependency cache. Final installed/
running preflight passed with source fingerprint
`2cdaca06b435693667527848f5e60c361777f1ec15375459ac0b1c85bc88df32`, archive
`48366487b5145d0fa7d52f03a580c44b69efd081d1ed667b9fda8ed320a3f012`, payload
`86d2cd6c9e261bdf8f949a21f323f9199b8b2e4ec1db099387342e4ff9154c49`.
The latest module is left installed. No LM, GLM or Mixed definition/handler was
changed; this focused validation does not promote historical GUI passes to the
new build or claim a new complete-suite baseline.

Brief actual jamovi 2.7.41 smoke checks confirmed related-t control absence,
continuous fitted/band/ghost suppression, categorical transition with the checkbox
still enabled, restored categorical summaries/ghosts, numeric second-axis and
numeric-panel bin eligibility, retained value 5 while disabled, and native citation
placement. A settled native save is complete with categorical predictor `binary`,
panels `group,z`, bins 5 and retained ghost preference. Probability-marker and
measurement-type/reorder edge cases are additionally covered by the focused
renderer/compiled-handler tests; they are not claimed as extra live campaign
transitions. Monitor placement was unconfirmed. Automation stopped safely when
the foreground became the user's `testing` document; after the user requested
continuation, native Recent reopened the owned review file. One bounded bridge
operation timed out and was rebound; an initial incomplete transfer capture is
retained as a probe, not a categorical-first pass. The completed owned review
was saved/closed, returning to `testing`; no user document was edited or closed.
Local screenshots, AX captures, saved OMV/inspection, receipt/preflight and test
logs are under `.jamovi-dev/manual-flexplot-20261125/`.

Stop here and await the next manual-feedback batch. Comprehensive GUI acceptance,
previous Stage 11D.3 findings, isolated package checks and actual-host JASP remain
separate outstanding release work.


## Manual usability review — Linear Model corrections

Completed 2026-11-25 from `06cdc10c` on `ggplot-objects`. Keep the comprehensive
E2E campaign paused and await the user's GLM feedback. The immediate target is
jamovi manual-review/release preparation; comprehensive JASP compatibility is
**deferred**, as requested. Historical campaign ledgers remain unchanged and do
not establish acceptance of this newly built module.

1. **Conditional common-sample explanation:** LM now compares each formula's
   independent complete-case mask against the existing common estimation mask.
   The note appears only if at least one independent sample loses observations,
   and gives the additional exclusion count for each affected model. Complete data
   and identical independent complete cases have no note. The same common rows
   still go to the same two `lm()` fits; coefficients, likelihoods, comparison
   statistics, nested F-test calculation and eligibility rules are unchanged.
2. **Consistent plot names:** the main section, Output Options checkbox, image
   result heading and default plot title use `Model Visualization`; corresponding
   comparison names use `Model Comparison Visualization`. The default is applied
   before the existing custom-label renderer. Saved custom titles and all label
   keys/option identifiers are preserved. The main CI label is now simply
   `95% confidence intervals`. There is no redundant comparison CI caption to
   remove; existing independent comparison/main uncertainty behavior is unchanged.
3. **Include p-values:** LM passes its existing preference to the comparison table.
   Unchecked hides that column and its F-test/unavailability explanation; checked
   restores them. The numeric cell value and comparison statistics are retained.
   Disabling/re-enabling comparison retains the preference. Nonnested/equivalent
   cases still cannot acquire a newly invented F-test.
4. **Comparison supplier:** its `persistentItems` is now false, matching the main
   visualization supplier. The existing model-union synchronization and native
   used-item filtering remove assigned x/panel variables from available choices,
   return eligible removed roles, and update after replacement/reorder/model edits.
   No parallel supplier implementation was added. The separate magnet grouping
   supplier and temporarily unavailable stored grouping preferences are preserved.
5. **Statistical header markers:** only LM's comparison notes changed. There is no
   installed `Column` API for statistical header footnotes: native cell
   `addFootnote()` would place markers on values. The reliable supported alternative
   is literal Unicode superscripts in `Column$setTitle()` plus keyed `Table$setNote()`
   explanations. For all three notes this produces `N¹`, `BIC Bayes factor²`, `p³`;
   when N/p notes are absent the remaining markers renumber consecutively. Titles
   and notes reset on every table refresh. Comparison cells carry no duplicate
   footnotes. Column identifiers/types, row keys and numeric values remain intact.
   The installed renderer escapes header titles as text (HTML `<sup>` is not a
   formatting API), preserves Unicode superscripts, and renders the matching notes
   below the table. Native serialization/restoration and R text export preserve
   these headings. No CSS, host changes or unofficial heading-footnote mechanism.
6. **Bibliographic placement:** `6a57fc36` moved GLM references from a table to
   the analysis root, which still places a native reference component at the
   analysis footer. Jamovi supports `refs` on individual results. LM now registers
   its two article references only on an additive native HTML result,
   `methodReferences`, following the existing outputs. Its visible **Method
   References** text identifies Fife (2022) and Fife et al. (2021) and directs readers
   to the full bibliography. The native numbered markers thus belong to that
   labeled context, rather than appearing alone at the analysis footer. Full
   bibliography and automatic jamovi/R software attribution remain. The host
   `jmv-reference-numbers` component still appends markers after its owning result;
   the module cannot select arbitrary pixel coordinates or an inline sentence
   insertion point through supported result metadata. Root refs are empty, so no
   duplicate analysis marker is created. Old caches with root refs and no new
   block restore into the existing named results and recalculate correctly. This
   is LM-only; ordinary Flexplot, GLM and Mixed citation placement is unchanged.

Validation: **579 package assertions / 17 cases**, **248 native assertions / six
cases**, and **99 assertions / three cases against the actually installed module**
all passed, with zero failures/errors/test warnings/skips. Focused coverage includes
independent/common sample masks and unchanged fits/F-test, hidden/restored p-values,
conditional header numbering, cell-marker absence, default/custom titles and stable
keys, interval independence, supplier filtering with the installed native method,
model union/group retention, real protobuf options/results restoration, compiled
UI/headers and named annotation ordering. Installed renderer methods execute against
real serialized table fixtures and exercise Unicode headings/notes and citation
ownership. The new Unicode header approach also passes native text export checks.
The existing comparison-role/style, targeted statistical-note and label suites were
used for directly affected consumers; no full package/native suite, comprehensive
E2E campaign, JASP work or visual-baseline regeneration was run. All 140 SVGs and
16 deterministic artifact files remain unchanged; package-test source boundaries
pass. Initial development-test fixture/DOM-stub errors were corrected before the
final passing native run; production behavior was not loosened to satisfy them.

Built/installed 0.27.0 using the existing cache, with source fingerprint
`5b079fa85aad012281e832b0734803316f3f51d96e500c98bbe69460792f7f6d`, archive
`856670ea98c0ba1c947fb978c4620039dc03b9ddcc8685338804990f95e9710f`, payload
`a63e870308d3084934e0487e18e0217301fef9ad5be1dc664fe4c41d81006aaa`.
Installed source/archive/payload receipt verification passed. The latest module is
left installed for the user's inspection. **No live GUI testing and no opening,
closing or manipulation of jamovi review windows occurred.** Header and citation
placement are renderer-level verified; the user's live visual review remains the
next check. No claim of new live GUI or full-suite acceptance is made. Local logs,
result summaries and installation preflight are in
`.jamovi-dev/manual-lm-20261125/`.


## Ordinary Flexplot — remove repeated bibliographic callouts

Completed 2026-11-25 from `8f0c6c5a`, following the user's screenshot of [3] [4]
under both a plot and an empty Flexplot analysis. The full final References list
was already in the correct location. This supersedes the earlier ordinary-module
conclusion that those footer callouts necessarily had to remain.

The installed public API separates two paths: `ResultsElement$asProtoBuf()` calls
`getRefs()` to serialize on-result marker references, while
`Analysis$asProtoBuf()` calls `getRefs(recurse=TRUE)` to collect full bibliography
entries. Ordinary `flexplotaResults` now overrides that public method through
R6's public class-extension API: the nonrecursive call returns no marker IDs;
the recursive call delegates to the original Group collector. The original YAML
reference declarations remain intact. The constructor installs the method before
creating results, so normal header compilation preserves it. There is no change
to jmvcore, the host renderer, CSS, protobuf fields after serialization, plots,
statistics, option/result identifiers or other submodules' citation policies.
No extra reference block or repeated bibliography text is added to Flexplot.

The actual AnalysisResponse retains both complete article references while every
serialized ordinary result has an empty marker-reference vector. Empty analyses,
populated plots, multiple instances and cached results with old root refs are
covered. Existing result objects survive restoration. The installed native
References panel's `update()` collects entries from each analysis's `references`
metadata, independently of result-marker IDs, and automatically includes jamovi/R
attribution. Executing that method with real response fixtures retains all four
entries; executing the native marker component yields no [3] [4] beneath ordinary
output. This fixes repetition rather than moving it to another ordinary result.
Previously serialized output must be recalculated to receive the new marker-free
response; no existing user file or review window was modified to force that.

Focused validation passed 349 package assertions/nine cases (citation, conditioning
and suppression regressions), three native renderer assertions/one case, and 45
assertions/one case against the actually installed module. All have zero failures,
errors, test warnings or skips. Source boundaries pass; all 140 SVGs and 16
fixture/metadata artifacts remain unchanged. No full suite, E2E campaign or live
GUI testing was run, and no jamovi review windows were opened, closed or manipulated.
The campaign remains paused; user manual inspection is the next step.

Built/installed 0.27.0 using the existing cache. Installed source fingerprint:
`8348f977af3672d2eca9cb3e91b0a72e8d1456f1a609fea68b1581b8f2ceb35a`; archive `810dd01fbad6ff9c4e07108f028a1d00a6f52cf6c3e2fd2d4c980ee65405c953`; payload `975b19cabce2c94eccd1a8e0c7036f2c12ed01b9406431f2b68eea68009751c4`.
Receipt/payload/source verification passed; the latest module is left installed.
Local test logs/results and preflight: `.jamovi-dev/manual-flexplot-citations-20261125/`.


## Ordinary Flexplot — suppression control refinements and Beeswarm label

Completed 2026-11-25 from `76d0eb81`, retaining the citation fix on top of the
requested `8f0c6c5a` starting point. Only ordinary Flexplot UI definitions/handlers
and their focused control regression test changed; plotting and R algorithms,
saved options, other modules and citation behavior remain intact.

- Suppression now disables Center/Spread immediately. Re-enabling fits restores
  its existing first-predictor text/categorical eligibility; continuous or absent
  first predictors leave it disabled. Its selected summary preference is retained.
- Ghost line now requires both an existing panel role and suppression off. The
  checked/unchecked value is never reset. Re-enabling fits makes the checkbox
  available under its existing panel eligibility and lets the unchanged plotting
  path restore previously enabled ghosts.
- The first Plot method choice is displayed as **Beeswarm plot** using the native
  option name/title mapping. Internal `plmethod`, the value/default
  `Jittered-density plot`, Boxplot/Violin choices and all R dispatch comparisons
  stay unchanged. Existing saved selections therefore retain their meaning.

A native suppression-change binding updates both controls directly. Existing
request-identity checks prevent a late metadata reply from re-enabling a suppressed
Center/Spread control. The focused compiled UI/installed-handler-runtime test
passes (one case, four R wrapper assertions plus expanded JavaScript assertions),
with zero failures/errors/test warnings/skips. It covers both suppression
transitions, all three summary preferences, checked/unchecked ghost preferences,
continuous/categorical transitions, panel removal, stale replies, and the new
label with the unchanged internal value/default. No package suite, full native
suite, E2E campaign or visual tests/baseline regeneration was run. All 140 SVGs
and 16 fixture/metadata artifacts remain unchanged.

Built and installed 0.27.0 using the existing cache. Verified source fingerprint
`f11021949fb9a312cee92d3633ca90314626536e0f256bd81201268dec0520ca`; archive `e08a9f072c9e257331f0cb2cc3c8737f4b361b9fb6209fe99248be9d0b11a3d0`; payload `738a5ceb9777b540a0c11737b0d2d68a9cbcafca0062d16ce7753ad2c4b3ece0`.
Source/archive/payload preflight passed. The installed ordinary UI bundle contains
the Beeswarm label, legacy option value and suppression-change handler. Latest
module left installed for manual inspection. No live GUI testing or manipulation
of jamovi windows occurred. Local log/preflight:
`.jamovi-dev/manual-flexplot-controls-20261125/`. Comprehensive E2E remains paused;
stop here and wait for the user's next feedback.


## Linear Model — remove Method References block and callouts

Completed 2026-11-25 from `fc418eb4`, following the user's explicit request to
delete the generated Method References heading, explanatory paragraph and [3] [4]
beneath LM output. The `methodReferences` result declaration, generated binding
and content publisher are removed. All other result/option identifiers, tables,
fits, titles, statistical footnotes and plot controls are unchanged.

LM now uses the same verified bibliography-only collection policy as ordinary
Flexplot: the public `getRefs()` returns no on-result marker IDs, while
`getRefs(recurse=TRUE)` delegates to the original Group collector. The existing
helper accepts a result-class argument, preserving its ordinary default; LM
installs it before constructing results. The root retains the two legitimate
article declarations for full AnalysisResponse bibliography metadata. No duplicate
reference block is added, and the final native References list plus software
attribution remain intact. GLM and Mixed citation behavior is unchanged. This
supersedes the earlier LM decision to introduce a labeled Method References block.

Focused checks pass: 203 package assertions/five cases, 154 native assertions/four
cases, and 203 assertions/five cases against the installed module; zero failures,
errors, test warnings or skips. They cover marker-free LM responses with full
bibliography metadata for populated and empty analyses, retained ordinary behavior,
native bibliography/marker rendering, and real cached-results restoration with the
removed HTML block injected. Unknown legacy blocks are discarded without replacing
existing results or changing comparison numbers. Native named result ordering,
column notes, custom titles and supplier checks remain passing. All 140 SVGs and
16 deterministic artifact files are unchanged; no full suite/E2E or baseline
regeneration. No live GUI testing or jamovi window manipulation occurred.

Built and installed 0.27.0 using the existing cache. Source fingerprint `dbde65de53c06660df1cc79a24b3135154fee17fbcc01355fb1c65f7a48f8c34`,
archive `d9e27e23d2fcdb8700158c5ffcd4ca5f4ea619d67cca5fa1b6803341d579a575`, payload `c11ae9af1a3d1a9f03998ef1072e58666c1d9dd2b916c3beb94c3983edb148cc`; receipt/source/payload verification passed.
Latest module left installed. Cached output needs recalculation to receive the
new result tree and marker-free response. Local logs/preflight:
`.jamovi-dev/manual-lm-citations-20261125/`. Comprehensive E2E remains paused.

## Linear Model — unadjusted individual pairwise confidence intervals

Completed 2026-11-25 from `5c82db16`, at the user's request. History tracing
found Tukey-based widths already in `21662581` (2019-05-01), later extracted
into shared estimates helpers by `e44c7443` (2021-12-06). Those legacy widths
used raw group counts and were not the correctly scaled Tukey–Kramer formula.
Recent commit `da860b5c` (2026-11-18) introduced the current full fitted-design
contrast covariance and estimability calculations, plus Bonferroni for general
conditional comparisons and correctly scaled Tukey–Kramer for classical one-way
models. Two-level factors already used pointwise t intervals.

Simplified that shared helper to use `qt(.975, df.residual(object))` for every
estimable pair. Contrast point estimates, full covariance SEs, residual df,
nonestimability handling and signed Cohen's d are preserved. No conditional
adjustment mode or option was added. Existing `adjustment`/`adjustments` metadata
fields remain, reporting `Pointwise t` for compatibility. The LM table now states
that these are individual 95% t intervals, retaining the explanation that other
numeric predictors are held at their means and categorical predictors at their
modes; the multiplicity/family coverage explanation is removed.

This intentionally changes both jamovi LM and the shared public
`estimates(lm(...))` pairwise interval default. Neither exposes an explicit
multiplicity-adjustment argument; no requested public adjustment facility was
removed. Public documentation was updated. GLM and Mixed Models use separate
methods and do not call this LM contrast helper: no changes to their statistical
behavior, notes or controls were made. No fitting, common-sample, model-comparison,
coefficient CI, visualization or saved-option/result-schema changes. Existing
cached pairwise bounds need recalculation to receive the new intervals.

Focused source tests: **869 assertions passed**, zero failures/test warnings/skips,
covering independent `L beta`, `sqrt(L V L')` and residual t critical values;
balanced/unbalanced/sparse groups, binary ANCOVA, interaction/custom coding,
weighted fits, rank deficiency, literal names, table notes and saved-option
reconstruction. Installed-package contrast tests: **88 assertions passed**, zero
failures/test warnings/skips. R emits its existing startup warning that testthat
was built under R 4.5.2. A separate old/new implementation comparison confirmed
identical point estimates, covariance SEs, effect sizes and all other LM summaries
for one-way, ANCOVA and interaction models; representative binomial GLM and lmer
outputs were exactly identical. Source-boundary check and `git diff --check`
passed. All 140 SVGs and 16 protected fixture/metadata artifacts are unchanged.
No full package/native suite, visual-baseline regeneration, E2E campaign or live
GUI testing/window manipulation was performed.

Compiled, built and installed module 0.27.0 using the existing cache.
Source fingerprint `86e9541d416381c29c843994c074583c609b9f5c11780d396c3e4bcc80f56aee`,
archive `3185bea7fd08b5c150ab25472bd2f8ab7b66a008f820347f0524f5f613efbeb1`,
payload `a80ccaa1f4a5a8299c92a2c8e388f7a0fcfbee318a65cc281416d5d2cd3bf106`.
Installed source/archive/payload preflight passed. Logs:
`.jamovi-dev/manual-lm-pointwise-20261125/`. Latest module left installed for
manual inspection; comprehensive E2E remains paused.

## Linear Model — alphabetic statistical footnote markers

Completed 2026-11-25 from `bae14e8f` as a small follow-up. LM comparison
column headers and their matching table notes now use superscript ᵃ, ᵇ, ᶜ
instead of numeric superscripts. Extracted the existing presentation loop into
`jamovi_table_column_notes(table, titles, notes)` for later reuse by GLM/Mixed
Models. LM is currently its only caller and requires at most three markers.
The existing note conditions and sequence remain: absent common-sample or hidden
p-value notes consume no letter; returning notes receive the current sequential
letter. No note text, calculations, option/result identifiers, or numbered
bibliographic citations changed. GLM and Mixed footnote conventions are unchanged.

Only directly relevant footnote cases were executed: conditional LM header/note
transitions, cross-module comparison footnote checks, and native protobuf,
restoration and renderer matching. **177 assertions passed against source and
177 against the installed module**, zero failures/test warnings/skips. Native
rendering verifies one matching marker per heading/note, no duplicated cell
markers, and unchanged [3]/[4] bibliography-number rendering. Restored headers,
notes and numeric tables match their originals. Existing testthat/R-build startup
warning remains. All 156 protected visual/fixture/metadata artifacts are unchanged.
No full suite, comprehensive E2E, visual-baseline regeneration, live GUI testing
or jamovi window manipulation occurred. `git diff --check` passed.

Recompiled, built and installed 0.27.0, including the preceding unadjusted LM
pairwise interval correction, using the existing cache. Installed preflight
verified source fingerprint
`ccc47befd0dbbb93bebe2cb9aace253cd2c9d946a0443d8f66d0cf6ba7afaadd`,
archive `ec654585efecf5a255f5f3ea1ca1ef6f720a7f083fdb3cab7e041212ac23e71a`,
and payload `75b1076de03883f1336c5797bad8ae46401eb9e74922e988ce45522b56e3396e`.
Logs: `.jamovi-dev/manual-lm-letter-notes-20261125/`. Cached headers/notes
receive the new lettering when the analysis recalculates. Module left installed
for manual inspection; comprehensive E2E remains paused.

## GLM — manual review corrections

Completed 2026-11-25 from synchronized `277a2d79`, preserving the ordinary
Flexplot and LM corrections. Comprehensive E2E remains paused.

- **Family selection:** the visible `familySelection` dropdown contains only
  concrete distributions/links. Backend outcome inspection publishes the actual
  choice, including before predictors are assigned. The existing hidden `family`
  selector retains `auto` versus a deliberate named choice, preserving Stage 10
  eligibility/event coding and old saved analyses without a new migration system.
  Old Auto selections resolve to a concrete visible choice on recalculation;
  explicit old families and the historical missing-selector Gaussian default are
  preserved. New manual choices update the retained selector in the same native
  option transaction. Unrelated edits never replace that choice. Automatic
  analyses reconsider the outcome using full observed values, as before. Removed
  the visible Automatic choice and policy paragraph. Removed the redundant
  pre-data family publication; outcome resolution introduces no extra model fit.
- **Plot guides:** the routine probability-overlay text is exactly “Logistic
  overlay plot: dots represent observed proportions within bins of the x-axis
  variable.” It appears only for the continuous-x binned logistic overlay.
  Logit bounds/scale qualifications, raw-versus-adjusted marginal-prediction
  qualifications, fallback messages and shared ghost explanations remain.
  Main/comparison result and default plot titles now consistently use Model
  Visualization / Model Comparison Visualization. Both CI checkboxes say 95%
  confidence intervals. Saved label keys/custom labels and geometry are unchanged.
- **Spacing:** the existing compact note wrapper and adjacent image/HTML result
  declarations are already in use. Remaining native image/HTML spacing is left
  unchanged: no CSS, image-dimension, host-renderer or layout workaround.
- **Table notes:** extended LM's existing `jamovi_table_column_notes` to allow
  one note to mark multiple relevant visible headers and to reset base titles
  and sequential alphabetic lettering on each pass. GLM Estimates, IRT and
  comparison tables now reuse it; no separate GLM note framework. Family/link/
  success context remains once on the first visible summary. Retained raw-scale
  SE/CI clarification, residual-df/theta qualifications, prediction-difference
  endpoints, conditional interaction explanation, and Gamma-inverse reciprocal
  qualification. Removed routine factor-contrast and multiplier definitions.
  Standardized OR is `exp(beta * SD(fitted model-matrix column))`: conventional
  for an ordinary numeric main effect, whose routine note is removed. Factors,
  interactions and transformed terms are not simply a one-SD change in the
  original predictor; a concise header note describing the actual column scaling
  remains for those specifications. No standardized OR values were changed.
- **IRT/marginal tables:** removed routine slope/AME/threshold-unit explanations
  and the routine marginal-averaging footnote. IRT has at most one concise
  reference-settings note when other predictors exist (numeric means, fitted
  categorical reference levels). Undefined/nonunique thresholds retain a marker
  on the specific blank cell and matching warning; † distinguishes this warning
  from the alphabetic column note. Supplementary-summary/fitting warnings remain.
- **Comparison/output conventions:** reused LM's conditional common-sample note:
  N is marked only when common-sample enforcement additionally excludes rows from
  either model. Include p-values now governs the comparison p column and its
  test explanation as well as coefficient p columns. Test results and common
  estimation rows are unchanged. Assigned visualization roles already disappear
  from the persistentItems=false suppliers and return when removed; verified the
  existing shared native handlers rather than changing them.
- **References:** reused LM/ordinary bibliography-only collection. This follows
  the latest manual correction that superseded the older Method References
  block: no redundant heading or unexplained on-result [3]/[4], while full
  AnalysisResponse bibliography metadata and final host References are retained.

No statistical behavior changes: GLM coefficient uncertainty already used
pointwise residual-df t or normal-Wald intervals, and visualization intervals use
the existing fitted-model machinery; no multiplicity adjustment was found to
remove. Coefficients, covariance, IRT, marginal predictions, standardized effects,
comparison statistics, event orientation, common samples and prediction geometry
are preserved. An independent installed-package calculation reproduced standardized
ORs and reciprocals for numeric, factor, interaction and quadratic models at the
existing three-decimal reporting precision. No LM/Mixed statistical behavior was changed. Existing option and
result identifiers/table column schemas remain; the actual-family display option
is additive. Cached output receives presentation changes on recalculation.

Focused verification (no full package/native suite or E2E campaign): source group
964 assertions passed, with one existing jmvcore `element_line(size)` ggplot2
deprecation warning; the final review/undefined-warning cases passed 99 assertions.
Additional directly selected GLM interval/presentation and shared LM header cases
passed 581 + 41 assertions. Native saved-family/restoration/table-renderer checks
passed 537 assertions; compiled/native-handler and numerical model-space checks
passed 852 assertions. The final direct compiled UI check also passed with visible
family projections/manual overrides and delayed-response coverage. No failures or
skips. Native note rendering checks matched sequential header/note markers,
escaped literal labels, conditional visibility, no duplicate column-wide cell
markers and restoration. Numerical tests independently verify fitted-model
intervals, standardized effects, IRT and marginal predictions. All 140 SVGs and
16 protected fixture/metadata artifacts are unchanged. Source-boundary checks and
`git diff --check` passed. Existing testthat/R-build startup warning remains.

Compiled, built and installed 0.27.0 using the existing desktop cache. Installed
source/archive/payload preflight passed: source fingerprint
`b7f4c6d9b87406e009f0b24bfbbd728b0c756c55e5c1264d83b65fd4bd9b17f0`,
archive `374c439400076dd506d0593126a1afeb2fc4e911317cd46001b55db0fa9c5da2`,
payload `c678c76fa15944c15ee9feb9d0a99e494ca5650c23ee196cb2f7c6ee8202701a`.
Installed-package family/note/numerical checks passed 632 assertions with zero
failures, test warnings or skips. Results are recorded in
`.jamovi-dev/manual-glm-20261125/focused-installed.log`; other focused logs and
preflight are in that same directory. No live GUI testing or jamovi window
manipulation was performed. Module left installed for the user's manual review.

## Plot/table notes — reference-panel wording and one marker per explanation

Completed 2026-11-25 from `dac61cff`, following the user's GLM screenshots.
The shared ghost-reference renderer now says “Dashed gray lines show the fitted
curve from the panel where z = … and binary = No.” It derives the actual reference
values and edited labels from the existing facet labeller, preserving interval
labels and HTML escaping. This grammar applies consistently to LM, GLM and
supported Mixed plots; no ghost selection, fitted curve or geometry changed.

Updated the existing shared `jamovi_table_column_notes` rather than adding
module/table exceptions. It anchors each explanation once to its first relevant
visible column, sorts notes by those actual header positions, and assigns
sequential alphabetic superscripts in that order. It resets base headers and old
column-note entries each time, so conditional or restored output cannot retain
stale order/letters. This applies to all tables using the shared header-note
infrastructure, including LM and every GLM summary/comparison table. In the
reported interaction example the sequence is Coefficientᵃ, Std. ORᵇ, Prediction
differenceᶜ, SEᵈ; 1/Std. OR, Lower and Upper do not repeat those markers. Comparison
test notes similarly mark Likelihood ratio once rather than repeating at df/p.
Specific undefined-threshold warning symbols and bibliographic numbers are
unchanged. Note content and all statistical calculations remain unchanged.

Focused source and installed-package tests each passed **481 assertions**; native LM/GLM serialization,
restoration and installed renderer tests passed **257 assertions**, with zero
failures, test warnings or skips. They verify left-to-right order, exactly one
header marker for each explanation, disappearance/reappearance of conditional
notes, numerical table invariance, custom facet labels, HTML escaping and the
actual ghost reference. Hidden native tables retain no displayed explanatory
rows; marker-order checks apply to rendered visible tables. The existing
testthat/R-build startup warning remains. Source-boundary and `git diff --check`
checks passed. All 140 SVGs and 16 protected fixture/metadata artifacts remain
unchanged. No full package/native suite, E2E campaign, visual-baseline regeneration,
live GUI testing or jamovi window manipulation occurred.

Built and installed 0.27.0 with the existing cache. Installed preflight verified
source fingerprint `89fea1088c7c4d71ae38fbd790dec86cbf6494c98e61ae12029b1bda76680a54`,
archive `d060d859ad5dfd837a83bdbb337301901ec900b58fd0e8ceb239ae1cc7cbaae7`,
and payload `ac95693bb4ec1d407b45a93cfb0dbbaf4ac9fe279c6dd325191835f960c2a1b2`.
Logs and installed-package verification:
`.jamovi-dev/manual-note-order-20261125/`. Recalculation updates cached headings
and notes. Module left installed for manual review; comprehensive E2E remains paused.


## GLM — remove routine interaction interpretation note

Completed 2026-11-25 from `a28d08f1`. Removed “Interaction effects depend on the
other interacting predictors.” and its Coefficient header marker. Editorial rule:
notes should explain software-specific estimands, settings and limitations, not
routine statistical interpretation. Retained the software-specific standardized
column scaling and prediction-difference notes. Shared lettering automatically
closes the gap: Std. ORᵃ, Prediction differenceᵇ and SEᶜ in the prior example;
Coefficient is unmarked. No calculations, table schemas, bibliography citations,
ghost wording or plot behavior changed. Cached notes clear on recalculation.

Focused source and installed checks each passed 576 assertions; native GLM
renderer/serialization checks passed 169, with zero failures, test warnings or skips. Logs are
recorded in `.jamovi-dev/manual-glm-no-interaction-note-20261125/`. All 156 protected
visual/fixture/metadata artifacts remain unchanged. No full suite, comprehensive
E2E, visual-baseline regeneration, live GUI testing or window manipulation.
Existing testthat/R-build startup warning remains. `git diff --check` passed.

Rebuilt and installed 0.27.0 using the existing cache. Installed preflight passed:
source fingerprint `94b7645ac0b4b74228760fb143308895eca84ec7c5a21bda87aba54b0ba78e1b`,
archive `fe41b6a7872dce9a548bb2447f14c2184677529b8e1cb751a8e32a599b45a581`,
payload `cf2c760adf3dcf99e8ec091903102f24d983005e4438f7bf49f14a4478f7cdc9`.
Module left installed for manual review; comprehensive E2E remains paused.


## GLM — explicitly label the negative-binomial size estimate

Completed 2026-11-25 from `b0949ff2`. The Estimates family/context note now reads
“Family: Negative Binomial; Link: log; Estimated size (θ): 1.438” for a model with
that estimated size, using `model$theta` formatted to three decimal places. It no
longer embeds an unexplained number in the family name. Each fit supplies its own
value; no shared/fixed theta is introduced. Other families, event coding, notes,
fitting, estimates, intervals and predictions are unchanged. Existing context
transfer to the first visible summary remains in use.

Focused note/numerical checks passed 187 source and 187 installed assertions;
native serialization/renderer checks passed 169 assertions, with zero failures, test
warnings or skips. Tests cover actual theta values under different specifications,
the exact requested 1.438 wording and stable numeric tables on rerun. Installed
checks/logs are in `.jamovi-dev/manual-nb-size-label-20261125/`. Existing testthat/
R-build startup warning remains. All 156 protected visual/fixture/metadata files
are unchanged. `git diff --check` passed. No full suite, comprehensive E2E,
visual-baseline regeneration, live GUI testing or window manipulation occurred.

Rebuilt and installed 0.27.0 using the existing cache. Installed preflight passed:
source fingerprint `9611b8c03bb4cb533ec37669fa03f93cd7eee106fa8b0d13441564e4f17e45d9`,
archive `3d1eb368cdd9eb9215f3c15060159186ae7c5324a3cb659057bd17955d1d8c24`,
payload `b3feb9f9bec52bd4c33c2e3957ac9c5f4a846bd8410d57fdc9d386c831fae225`.
Module left installed for manual review; recalculation refreshes cached context notes.


## Mixed Models — remove hanging [3]/[4] bibliography callouts

Completed 2026-11-25 from `3c35c8a4`. Mixed Models now installs the same public
bibliography-only R6 policy as ordinary Flexplot, LM and GLM before constructing
its results. `getRefs()` returns no on-result callout IDs;
`getRefs(recurse=TRUE)` still returns the declared article IDs for the final
AnalysisResponse bibliography. The final native References list and software
attribution remain intact, with no replacement Method References block. No
result/option identifiers, schemas, calculations, output choices or plots changed.

Focused source and installed checks each passed 234 assertions covering the reported empty waiting
message, fitted models with comparison on/off, repeated construction and restored
legacy root marker IDs. Restoration retains existing result objects and identical
numeric tables. Native bibliography/result-marker renderer checks passed six R
wrapper assertions plus JavaScript assertions over all four modules, populated
and empty, confirming marker-free results with full bibliography entries. Zero
failures, test warnings or skips; existing testthat/R-build startup warning
remains. Logs: `.jamovi-dev/manual-mixed-citations-20261125/`. Source-boundary and
`git diff --check` checks passed. All 156 protected visual/fixture/metadata files
are unchanged. No full suite, comprehensive E2E, visual-baseline regeneration,
live GUI testing or jamovi window manipulation occurred.

Rebuilt and installed 0.27.0 with the existing cache. Installed preflight passed:
source fingerprint `e79291840a175c48e786376839a4652d1bd59c8d50f659988d5c62a84e944797`,
archive `8eec02f38d476f0369875e1cad7d87d2ba396f6804f9e8b2a7e2f2c5bf74509f`,
payload `124ad4f13323793a4b32b59c024df334e118aa4e922dd1aa13df8b4edbf3ca6d`.
Existing cached responses need recalculation to remove their old root markers.
Module left installed for manual review; comprehensive E2E remains paused.

## Mixed Models — manual review corrections

Completed 2026-11-25 from synchronized `ddbfde17`. Ordinary Flexplot, LM and GLM
corrections are preserved; comprehensive E2E remains paused.

### Defaults, titles and legends

The original Mixed module (`950dc1e5`, 2026-11-16) defaulted to cluster-specific
predictions when only population/cluster modes existed. Adding CAS did not change
that default; independent visualization commit `9481f993` (2026-11-24) copied
`cluster` to the comparison selector. Both selectors now default to `cas` for new
analyses. Explicit saved main/comparison modes remain independent. Real protobuf
restoration tests cover all nine mode combinations over two reopen cycles.
Historical missing selector values retain the old cluster default, followed by
the existing one-time shared-to-independent migration where applicable. No new
migration framework. Native jamovi saves the complete option values (including
mode defaults), so newly saved CAS analyses retain their modes.

Default subtitles are now Cluster-specific predictions, Population-level
predictions and Cluster-adjusted scatterplot, with no redundant parentheses.
Result headings/default main title use Model Visualization and the comparison
heading/default ordinary-comparison title use Model Comparison Visualization.
Existing CAS comparison child titles remain Model 1/Model 2. Saved label keys and
independent stores are unchanged. Existing title/subtitle label rows are honored
by the Mixed wrapper after default styling, in addition to its existing label
edits. Styling is idempotent for cached layouts, preserving independent plot
objects and sampled clusters. Single-model legend suppression follows the
existing compare_fits convention but is conditional on one prediction stream and
no aesthetic grouping; meaningful predictor legends, genuine multiple prediction
streams and comparison legends remain.

### Guides, estimation and inference presentation

Cluster-specific guides now report the actual distinct displayed count (“3
clusters were randomly selected.”), with singular grammar for one; when every
available cluster is shown they say “All N clusters are displayed.” No selection
note appears for population/CAS modes. Removed the routine random-effects,
marginal-method, eligible-population and missing-confidence-band paragraphs.
CAS retains only the nonobvious software-specific adjustment statement; two-model
CAS identifies each panel's model-specific adjustment. Actual reference-panel
ghost notes, CAS comparison ghosts, plot failure messages and fitting diagnostics
remain. Hidden/unneeded guide results are invisible rather than reserving space.

Both estimation dropdowns show REML/ML; identifiers and fitting behavior are
unchanged. Comparisons still use the same ML copies and requested-method common-
sample fits remain the plot/estimate source. The estimation note appears only
when at least one visualization fit uses REML, naming the affected model if their
methods differ; both ML fits need no redundant note. LM's common-sample renderer
is reused with additional exclusions counted separately for each formula; the
existing common estimation mask is unchanged.

Added a hidden, backend-derived `comparisonPAvailable` capability. Include p-values
is disabled unless comparison statistics are enabled and the existing inference
path supplies a finite applicable p-value. It remains visible when comparison is
off, retaining the checked preference. Native model-edit invalidation and response
updates avoid stale capability and do not request a fit on capability replies.
The p column and test note follow the preference/availability. Fixed-effect p
columns remain hidden: no significance test was introduced. Existing singular,
convergence and random-effects-LRT calibration warnings are preserved. Column-wide
comparison explanations reuse LM/GLM's shared alphabetic header-note renderer,
once per note in left-to-right order; the heading is BIC Bayes factor, retaining
the approximate/row-model explanation. Removed the routine fixed-effect CI note
because the 95% Wald CI heading already identifies it. Fixed intervals are still
pointwise normal-Wald (`qnorm(.975)`), with no multiplicity adjustment found.
There are no statistical changes to fits, estimates, SEs, effect sizes, sampling,
prediction calculations, inference or comparison methods. The intended display
changes are the new CAS default, concise notes/titles and conditional visibility.

### Unified suppliers and complete terminology inventory

`c36f4b06` (2026-11-23) introduced the separate Predictors for grouping supplier to
conditionally hide the color/symbol destination in ordinary comparisons; Stage 9
copied the arrangement for independent outputs. It was a conditional-wrapper
choice, not a statistical requirement. The new UI uses one native supplier and
three direct TargetLayoutBox destinations per output. The color/symbol destination
is disabled outside CAS in ordinary comparisons, preserving its stored preference.
This avoids both a duplicate supplier and the earlier fragile single-cell target
wrapping. Existing shared term/role synchronization, native persistentItems=false
used-item filtering and native property APIs are reused. Destination guards block
cluster IDs on x and in incompatible CAS roles. Cluster mode restores an eligible
cluster panel on mode entry when space is available; deliberately restored layouts
and fixed/random model terms are not rewritten. Main/comparison modes, roles,
counts, grouping preferences and labels remain independent.

All user-facing grouping/predictor references in the Mixed adapter and UI were
inventoried before editing. Repeated main/comparison occurrences are grouped here;
internal `group`, `plotGroup`, `plotGroupingLayout` etc. and public R APIs retain
their names.

| Context | Before | After |
| --- | --- | --- |
| Main and comparison visualization supplier | Model predictors and grouping variable | Available variables |
| Separate main/comparison aesthetic supplier | Predictors for grouping | Removed; destination is in the unified supplier |
| Both aesthetic destinations/options | Color / symbol variable | Unchanged |
| Both random-effect table headers | Grouping factor | Cluster variable |
| Cluster input/option | Cluster Variable / Cluster variable | Unchanged |
| Fixed-model selection, including Model 2 | Fixed-effect Predictors / Fixed-effect predictors; Model 2 — Fixed Effects / Model 2 fixed-effect predictors | Unchanged: ordinary fixed-model predictors |
| Model 2 predictor supplier and random-slope suppliers | Available predictors; Selected predictors | Unchanged: eligible model predictors, not cluster IDs |
| Cluster-count validation | The cluster variable needs at least two observed groups. | The cluster variable needs at least two observed clusters. |
| Model-specification count | N groups | N clusters |
| Main visualization-name diagnostic | The existing mixed-model plot path cannot handle this grouping-variable name. Use a simple grouping name for visualization. | The existing mixed-model plot path cannot handle this cluster-variable name. Use a simple cluster name for visualization. |
| Comparison-name diagnostic | The existing mixed-model visualization requires a simple shared grouping-variable name. | The existing mixed-model visualization requires a simple shared cluster-variable name. |
| Main cluster-specific layout diagnostic | For cluster-specific predictions, place the grouping variable in panels or color / symbol. | For cluster-specific predictions, place the cluster variable in panels or color / symbol. |
| Main/CAS x-layout diagnostic | Use a model predictor on x; place the grouping variable in panels or color / symbol. | Use a model predictor on x; place the cluster variable in panels or color / symbol. |
| Ordinary comparison x-layout diagnostic | Use a predictor on x; place the grouping variable in panels. | Use a predictor on x; place the cluster variable in panels. |
| Cluster-specific comparison diagnostic | For cluster-specific comparisons, place the shared grouping variable in panels. | For cluster-specific comparisons, place the shared cluster variable in panels. |
| Redundant single-model legend | model → random effects | Suppressed for a single prediction stream; meaningful aesthetic/comparison legends retained |

### Verification and installation

Focused source group: 648 passing assertions. Native compilation/handler,
protobuf/restoration and header-renderer group: 476 passing assertions (plus the
JavaScript assertions executed by those tests). Installed checks against the
actual bundled jmvcore 2.7.35: 447 passing assertions. Zero failures, test warnings
or skips in these final groups; the development R environment emits its existing
testthat/R-build startup warning. Coverage includes CAS defaults, actual cluster
counts, mode/role transitions, native supplier assignment/removal, p eligibility
and preference retention, independent controls/caches, preserved requested-method
REML/ML fits, common samples, invalid/nonnested/singular/random-effects comparisons,
pointwise CI verification and one-per-note sequential native header rendering.
Additional directly selected plot callback/CAS/custom-label checks passed 182
assertions across four cases, verifying identical adjusted outcomes, prediction
curves, rendering coordinates, saved label keys and inactive label preferences.
Final source-header parity/review checks passed 60 source and 60 installed
assertions after aligning source metadata with the already-correct compiled
labels and visibility. The rebuild installer returned before the final copy had
settled, producing a transient DESCRIPTION checksum mismatch. After all files
matched the new archive byte-for-byte, the existing receipt writer revalidated
the full payload and recorded the final archive; source/archive/payload preflight
then passed. No checksum bypass or installer/source framework change was made.
All 140 SVGs and 16 protected fixture/metadata artifacts remain unchanged.
Source-boundary checks and `git diff --check` passed. No full package/native suite,
comprehensive E2E campaign, baseline regeneration, live GUI testing or window
manipulation occurred.

Compiled, built and installed module 0.27.0 with the existing cache. Installed
source/archive/payload preflight passed: source fingerprint
`219949d839c01b75e28d76537351c86910e17a3708e4fafb62554f495b104dab`,
archive `7a83127a3d966854f8b0d04647ad7ffc5b2310f173dcfa65ba5b15192bb7dcdb`,
payload `0c08a3d7748160a58d38e3b2dc49cb2e54b65b47db7c65490c608567a174725a`.
Logs/preflight: `.jamovi-dev/manual-mixed-review-20261125/`.

Native limitations remain: the comparison color/symbol destination stays visible
but disabled outside CAS; its unsupported stored choice is retained. Existing
invalid restored layouts keep explicit diagnostics. Plot/HTML spacing is native.
Bibliography-only behavior from `ddbfde17` is preserved, with no new Method
References block. The already-confirmed native reference component can retain
old [3]/[4] in an existing view even after empty refs arrive; fully reopening the
view/jamovi clears that stale display. No host renderer/CSS workaround was added.
Latest module is left installed for manual review; comprehensive E2E stays paused.


## Stage 12C checkpoint — 2026-11-27

Bounded submission corrections completed on `ggplot-objects`, unchanged HEAD
`e2554ace`; **all changes remain uncommitted and unpushed**. The Stage 12B audit
is preserved. Full details, current requirement dispositions and limitations are
in the [Stage 12C audit](RELEASE-READINESS-AUDIT.md#stage-12c--submission-corrections-checkpoint-2026-11-27).
This is an implementation review checkpoint, not release/submission approval.

- Registered two existing public, data-only examples: Income training (207 x 6)
  for Flexplot/LM/GLM; School mathematics (7,185 x 6, 160 schools) for Mixed.
  Native library cards/imports verified. Values, labels, types, category order and
  missingness roundtrip verified; original R datasets unchanged. Sources/permissions
  and reproducible validation are in `data/EXAMPLES.md` and
  `dev/jamovi/prepare-library-examples.R`. The exact nlme 3.1-168 source note grants
  GPL-2-or-later; retained in ignored diagnostic evidence.
- README.md/Rmd now explain jamovi installation and four distinctive, reproducible
  workflows. Module/analysis descriptions completed, stale badges/ref corrected;
  useful R documentation retained. All four documented fits/renderers checked
  against the actual installed module and native option labels, not all GUI clicks.
- NEWS records major jamovi changes and the established individual, unadjusted
  residual-t LM pairwise 95% CI policy, both affected APIs and cache recalculation.
- Mixed now opts into native title/subtitle rows through existing catalog/binding
  machinery. Existing keys, independent settings, rendering/statistics retained.
  Focused source/real-protobuf/installed tests plus actual native edits, output/editor
  disable/restore and save/reopen verify the bounded fix.
- GLM image discrepancy did not reproduce with settled results: saved images match
  HTML-export bytes; reopened titles persist and remain editable. Historical cause
  remains unknown; no GLM production fix. LM-11/6 and GLM-23/8 observation prose
  reconciled with intended conditional notes/scoped titles; numeric references and
  option sequences unchanged. Original ledgers retained; no entire scenario rerun.
- Removed 17 tracked `.DS_Store` files; existing ignore rule applies. Retained
  `R/00jmv.R` and four `.h.R` sources. Ordinary R source build/install/load passed.
- Licensing clearance sheet has precise questions, routes/fallbacks and unsent
  drafts. No license/dependency changes or external correspondence. Relevant own-code,
  cowplot/party and incorporated-code permissions remain unresolved gates.

Focused source: **356 assertions / 19 cases**. Native: **188 / 5**. Installed new
regressions: **46 / 2**. Each final group has zero failures, errors, test warnings
or skips. Installed four-example checks and independent LM/GLM/lme4 fits passed.
UI compile and established cached isolated module build/install passed, with source/
archive/payload and running-GUI identity verified. Existing startup warning and
2 LM prediction-range clipping warnings outside test assertions are recorded in
the audit. No baseline regeneration; all 153 protected inventory files unchanged,
including the 140 SVGs. `git diff --check` passed.

Latest installed version stays 0.27.0. Source fingerprint
`a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d`;
archive `9ff49677e410b86730a416b4137ebb8a57c7c68892c35ff053097ace1f00661c`;
payload `9a48591a4aaac727e8e5f15f7940c55d726ad310fcb443561c73f39d0e20b195`.
Ignored `.jamovi-dev/stage12c/` preserves logs/counts/receipt, probe script,
source identity, GUI screenshots/AX states, final owned OMVs and export checks;
`e2e/stage12c-evidence.json` indexes hashes. Owned temporary GUI windows closed;
user manual-review/testing files unchanged. Module remains installed for review.

**Next: Stage 12D only after checkpoint approval and necessary clearance decisions.**
Run one consolidated package/native/140-reference validation on final approved
source and approved graphics environment; reconcile frozen source/fixture metadata
without changing numerical baselines; finish only necessary remaining acceptance;
resolve/record clean official dependency availability and isolated build/install,
including cross-platform limits. The cached 12C build does not establish this.
Last full regression is still 11D.2 (24,546 package / 4,925 native / 140 visual),
**before manual corrections**. No final consolidated run has occurred since.
Obtain authority/permissions before license harmonization; clarify jamovi bundling,
optional JASP packages and submission refs. Keep JASP compatibility campaign deferred.
Version, dependencies, licenses and branch/default stay unchanged. No commit, push,
merge, tag, release or submission without explicit approval.


### Stage 12C checkpoint acceptance and commit review (2026-11-27)

The user accepted Stage 12C and authorized committing the preserved Stage 12B/12C
work on `ggplot-objects`, without push, merge, tag or submission. The complete
working-tree review passed: only authorized source/documentation/tests/data and
17 `.DS_Store` deletions; no credentials, personal machine configuration,
temporary files or compiled distribution artifacts. The two native data archives
are intentional public examples, not build outputs. All 153 protected inventory
hashes (including 140 SVGs) match; the five generated R installation sources,
original R datasets, DESCRIPTION and NAMESPACE are unchanged. Both release
versions remain 0.27.0. The evidence index matches all 50 ignored evidence files.
`git diff --check` passed. This note is included in the checkpoint commit; earlier
statements that the work was uncommitted describe the pre-acceptance checkpoint.
No new regression campaign, production correction, license/dependency change or
external correspondence was performed. Stage 12D remains proposed, not executed;
licensing and clean dependency/platform validation gates remain outstanding.


## Stage 12D validation checkpoint — 2026-11-27

Validated accepted commit `882d1c90d30981f20052ee2004205120d73eccfd` on
`ggplot-objects`, 0.27.0. **Full package/native validation is now complete after
manual corrections, but is not green.** Do not repeat the old statement that no
consolidated run has occurred; that was true at the 12C checkpoint.

| Run | Pass | Failed assertions | Errors | Test warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Full package | 25,193 | 59 | 2 | 0 | 0 | 823 |
| Full native | 5,011 | 15 | 5 | 1 | 0 | 106 |
| Installed new title tests | 46 | 0 | 0 | 0 | 0 | 2 |

All **140/140 approved visual comparisons pass exactly** in the approved ARM64 /
R 4.5.0 / ggplot2 4.0.3 / vdiffr 1.0.8 environment. No reference was regenerated.
All 153 protected inventory files remain unchanged. Package elapsed 1,885.0013 s;
native elapsed 377.4603 s. Full per-case/results/failure files are retained.

**Technical gate:** 82 unsuccessful expectation records were reviewed/classified.
Old tests expect visible p columns with IncludeP off, old note keys/plain titles,
on-result bibliography refs, groups/grouping terminology and ghost-only notes;
one catalog assertion omits the authorized new title rows. Four native cases fail
stale hidden-option initialization. Current inventory is 152 options / 192 test
files versus frozen 150 / 181; four option coverage mappings are missing. A
current-wording probe passed the unchanged installed diagnostic HTML renderer,
confirming the old wording causes its failures and one subprocess warning. No
new numerical/model-fitting defect was established. Do not mark the suites green
or modify production behavior to satisfy old assertions. Bounded test/metadata
reconciliation requires authorization; original numerical reference keys and
fixtures must remain protected.

**Build/integration:** empty-cache isolated dependency-enabled jmvtools 28.17 build
resolved 45 packages from its default 2025-05-25 mirrors, warned and omitted
unavailable optional jaspBase/jaspGraphs, then built successfully. Installation,
1,101-file archive/payload verification and running-GUI preflight passed. All
four documented installed fits/renderers and independent coefficients passed;
actual installed party 1.3-18 forest fit/estimates/prediction/render smoke passed.
Both native Data Library examples opened with correct rows/columns and zero edited
cells; owned windows closed and user documents unchanged. Source-identical accepted
12C title/save/export evidence is retained, not an invented full GUI rerun.
Ordinary R source build, fresh-library install/load and all four option constructors
passed; five generated R installation sources retained. Two accepted LM clipping
warnings recur outside tests, plus the existing testthat startup advisory. No
other warning was suppressed to obtain a pass.

Source remains
`a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d`;
final archive `316f140eae5b499700fccca38f725591fe38b152a82c720d028e6ffef84b1ec3`;
payload `875985415f8ace8a0110f587958ccd0d6dc12bbb004307757d6955b6ddaf45ed`.
All dependency payload bytes match 12C; six Flexplot build/time/metadata files
changed on rebuild. Exact source, selected installed, bundled and runtime-closure
versions are in ignored `.jamovi-dev/stage12d/` CSVs. No current cross-platform CI
results were available: GitHub Actions has zero runs, no current checkpoint
statuses were observed, and legacy Travis configuration is not execution evidence.
ARM64 macOS validation does not establish Windows/Linux/Intel macOS compatibility.

**Licensing remains a separate unresolved distribution gate.** The new audit
contains complete use/provenance inventories and prioritized options: cowplot has
21 production plot_grid calls, 5 test legend inspections and 6 vignette calls;
existing patchwork is a practical but visually nonidentical alternative. party use
is confined to conditional-inference forests; optional installation is plausible
with guards/validation, but Suggests is still bundled by this compiler and runtime
combination questions remain. Several copied ggplot2 portions match explicit MIT
source; residual historical orientation/constructor portions remain open. The
orientation function exactly matches two 2019 upstream bodies. Three Stack Overflow
helpers have bounded independent-replacement options; none was rewritten. Retained
substantial TimKDJ JASP work is the primary contributor-rights question; start with
one focused JASP-team clarification, without assuming team ownership or consent.
No correspondence, license/dependency/code changes or JASP campaign occurred.

See the [Stage 12D audit](RELEASE-READINESS-AUDIT.md#stage-12d--technical-validation-and-licensing-options-2026-11-27)
and ignored `.jamovi-dev/stage12d/STAGE-12D-REPORT.md`, summaries, raw failures,
classification, visual results, build/install logs, receipts, dependency CSVs,
provenance comparisons and evidence index. Only this handoff and the audit are
changed in the working tree. No 12D commit/push/merge/tag/submission. Stop here for
technical-contract and licensing decisions; do not implement proposed corrections.

## Stage 12D.1 — reconciled technical checkpoint (2026-11-27)

This supersedes Stage 12D's stale-test/metadata gate. HEAD remains `882d1c90` on
`ggplot-objects`, version 0.27.0, with uncommitted test/metadata/documentation changes.
No production/dependency/license/reference changes, commits or external actions.

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D package | 25,193 | 59 | 2 | 0 | 0 | 823 |
| Stage 12D native | 5,011 | 15 | 5 | 1 | 0 | 106 |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |

All **140/140 approved SVG comparisons pass exactly**. Package elapsed 1094.1422 s; native 310.1296 s. **Technical regression checkpoint: green.** Licensing readiness: unresolved.

All 82 original unsuccessful records (including the native subprocess warning) map
to now-passing exact test cases. The [traceability record](e2e/STAGE-12D1-RECONCILIATION.md)
lists original contracts, prior approved commits, revisions and preserved protection;
the [Stage 12D.1 audit](RELEASE-READINESS-AUDIT.md#stage-12d1--regression-contract-reconciliation-2026-11-27)
contains targeted/iteration counts and full limits. Independent numerical fits,
original tolerances, 156 reference specifications and all 140 SVGs remain intact.
No new genuine production defect or unresolved statistical decision was established.

Metadata now matches 152 options: two additions and eighteen prior-approved changes
are individually documented. All 23 hidden native initializations use public GLM
concrete-choice paths/fresh Auto or explicit legacy paired restoration. Four missing
mappings have focused coverage. Public/hidden-derived/saved-state interactions stay
separate; native manual family choices must settle/publish individually. MM-08
restores its retained preference rather than clicking a disabled checkbox. All 77
scenarios/267 checkpoints/original expected values remain; GUI verdicts stay planned.
Only the three metadata artifacts regenerate, exactly; numerical evidence is frozen.

Affected source tests passed 2,421 assertions/57 cases, native 1,135/23, linked native
526/28, each with zero failures/errors/warnings/skips before the full runs. Initial
reconciliation iterations (42 source and eight native assertion failures) and their
evidence-based corrections remain documented; neither frozen numbers nor production
were adjusted to obtain green results.

Reuse Stage 12D's clean build/install, installed fits/renderers, Data Library, forest
smoke and accepted title/save/export GUI evidence: all 300 production/build inputs
retain source SHA256 a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d,
all 76 runtime package versions/library selections match, installed archive/payload
preflight passes (1,101 files), and all 153 protected/85 original evidence hashes
match. No installation or GUI/JASP campaign was repeated. Windows/Linux/Intel macOS
validation remains unavailable; accepted existing LM clipping warnings are unchanged.

Licensing remains an independent unresolved distribution gate. Preserve the clearance
action sheet and provenance; do not implement alternatives without approval. The
checkpoint does not authorize a commit, push, merge, version change, tag or submission.
Evidence is retained in ignored `.jamovi-dev/stage12d1/` with full summaries, cases,
RDS/logs/sessions, 140 visual results, all-82 disposition, exact inventory delta,
manifest review, identity/preflight/runtime checks and evidence index. Stop here.

## Stage 12D.2 — patchwork migration awaiting review (2026-11-27)

Stage 12D/12D.1 checkpoint is committed as `69d29c24`; nothing pushed. Production
and all 153 protected files were verified before checkpointing. The subsequent
cowplot migration is uncommitted on `ggplot-objects`, version 0.27.0.

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.2 package | 25,827 | 12 | 0 | 0 | 0 | 829 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |
| Stage 12D.2 native | 5,321 | 0 | 0 | 0 | 0 | 110 |

Visuals: **128/140 exact matches; 12 changed references**, all observed. Every package failure is an unchanged visual-reference comparison. No nonvisual regression failure, error or unexpected test warning remains. Package elapsed 1120.5584 s; native 567.5682 s. References remain protected, with no waiver or automatic update.

All 21 production compositions, six vignette calls and five legend-inspection
calls migrated. No production helper/compatibility layer was introduced; the
shared guide-box inspector is test-only. The actual LM diagnostics adapter styles
the outer patchwork annotation, preserving child labels. Three JASP univariate
adapters initialize list(a) instead of rep(S7 ggplot). No statistical calculation,
option/default, public signature or unrelated dependency changed. Direct import
removed; NAMESPACE already contained no cowplot directive.

Runtime closure 76 → 75 (cowplot only; other versions unchanged), bundled packages
45 → 45 (cowplot was host-supplied and is absent from both archives). Fresh isolated
dependency build and installation succeeded, as did 1,101-file payload verification,
four documented installed render/independent-fit checks and 46 installed title
assertions. Installed LM diagnostics has a side-by-side PNG. Final archive includes
updated NEWS and the targeted wide-legend vignette width correction. Only that
vignette changed after the full suites; production R/dependency/test inputs are
identical, and affected chunks were rerendered without repeating the campaign. Source regressions use ggplot2 4.0.3/patchwork 1.3.2; installed render
uses 3.5.2/1.3.0. Existing GUI/Data Library evidence is retained, with no broad GUI,
JASP or cross-platform campaign. Optional JASP packages remain unavailable in the
build repositories. Focused real adapter composition tests substitute only host
allocation/name boundaries; legacy JASP host behavior remains unverified.

See [all call sites, class implications, iterations and visual pairs](STAGE-12D2-MIGRATION.md)
and the [audit](RELEASE-READINESS-AUDIT.md#stage-12d2--cowplot-replacement-review-checkpoint-2026-11-27).
Composites use patchwork annotation/child/shared-theme semantics; printing, saving,
nesting and exact RDS render roundtrips are verified. Every changed reference is
still a failing exact comparison, awaiting explicit user review. Do not update
baselines or commit the migration without authorization.

The licensing sheet retires the direct cowplot request for the tested path; the
host copy is independent and optional/legacy closures need their actual context.
Overall licensing remains open (party, own/contributor and incorporated-code rights).
All original protected references, numerical fixtures and licensing provenance
remain intact. No dependency alternative for party or other unrelated work occurred.
No push, merge, tag, version increment, license change or submission.


## Stage 12D.4 — bounded dependency cleanup review checkpoint (2026-11-28)

See [STAGE-12D4-CLEANUP.md](STAGE-12D4-CLEANUP.md) for the implemented dependency
ledger, exact closures/package lists, source/archive identities, incremental diff,
rendering capabilities/limitations, diagnostic iterations and verification.
Version 0.27.0 and HEAD 69d29c24 remain unchanged; all work remains uncommitted.

Tidyverse, papaja and the now-unused classic-engine markdown Suggests are removed;
bookdown/rmarkdown become explicit documentation Suggests, with no newly resolved
or bundled package. The active article renders with preserved substantive content,
figures, equations, citations and linked navigation. Legacy APA front matter is
preserved, but automatic APA6 tooling is no longer provisioned. Low-risk namespace
imports are narrowed via roxygen. Explicit fitter lookup fixes fresh-session rlm;
caller-local/functions work, documented glm no longer silently means loess, and
unknown fitter names now error clearly. Runtime dependencies/statistical oracles
are preserved; the exact behavior changes are explicit review items.

Actual isolated empty-cache module build succeeds: 45 → 14 bundled R trees,
51 fewer resolved builder nodes, no new bundled package and unchanged retained
versions. Final archive is 10,359,140 bytes versus 20,360,084 post-cowplot, a
10,000,944-byte (49.12%) reduction. Runtime hard closure remains 75 including
Flexplot. JASP Suggests remain; their known unavailable CRAN warning is recorded.
No app/module installation or root receipt was changed. The extracted built
library runs all four documented analyses with independent-fit checks and LM
assumptions; its focused installed-title tests pass 46 assertions across 2 cases.

Focused package: 3,144 pass / 59 cases; native: 64 pass / 4 cases; zero failures,
errors, structured warnings or skips in either. Existing visual selection:
830 pass, 12 reference failures / 106 cases; zero errors/warnings/skips. All 140
candidates are byte-identical to Stage 12D.2: 128 approved matches, the same
12 patchwork comparisons pending review. Protected 153-file inventory and all
269 D2 + 69 D3 indexed evidence files remain unchanged. No full regression
campaign was run. git diff --check and test-boundary checks pass.

Documentation limitations are explicit: the unchanged README logo is missing;
the ancillary Hulk scratch script has a reproduced pre-existing four-coefficient/
six-column matrix error, retained pending an intended-model decision. The active
article/README and four module walkthroughs pass. Do not claim every ancillary
script is executable or a complete GUI/cross-platform/JASP campaign is green.

Licensing remains a separate unresolved distribution gate: bundled assertthat/clipr
are absent in the new archive, but bookdown/ggsci/reformulas/party clearance is not
resolved. Licensing action sheet and correspondence remain unchanged. Await review
of the patchwork differences and cleanup before the next consolidated package/
native/visual campaign; then perform final installation/acceptance as authorized.
No commit, push, merge, tag, license change or submission occurred.


## Stage 12D.5 — provisional cleanup acceptance and visual review (2026-11-29)

The maintainer provisionally accepted Stage 12D.4; no further general dependency
optimization is requested. [STAGE-12D5-REVIEW.md](STAGE-12D5-REVIEW.md) records exact
before/current fitting contracts, narrow tests, logo provenance, all 12 per-case
visual recommendations, deferred Hulk status and current licensing inventory.

Automatic plotting and native family selection remain unchanged. Explicit
method="glm" now honors Gaussian/identity on the numeric smoothing path (including
numeric binary/count requests), instead of its former silent loess fallback;
this does not alter automatic logistic or named Poisson/binomial/Gamma model fits.
Rlm works without attaching MASS; local/function-valued fitters now work. Unknown
names now error deliberately: that input-validation API change is distinguished
from the bug fixes. Fresh before/current installed probes and focused package
325/16 + native 214/2 pass with zero failed/error/warning/skipped expectations.
No production code was changed during D5.

The original README SVG is restored byte-for-byte from 819d47a0^ and a narrow
root-logo ignore exception is added. Both READMEs already use that path; no
redesign. Pandoc's existing README preview now embeds it without a missing-resource
warning. The production/build fingerprint is unchanged from D4.

[Local visual review page](../../.jamovi-dev/stage12d5/VISUAL-REVIEW.html) reuses all
12 saved pairs with individual SVG links, test/function details and specific
layout/content assessments. Engineering recommendation: accept all 12; the absent
outer vdiffr test-name tags are disclosed, while child/user labels, legends and
statistical content remain. This is not maintainer approval and no reference has
been changed. All 153 protected files and prior D2/D3/D4 indexed evidence remain
unchanged. The Hulk scratch script is deferred: it is not called by supported
APIs or public executable walkthroughs; its model coefficients were not guessed.
No other cleanup-introduced defect requiring implementation was identified in
this bounded review; broad regression/cross-platform/JASP certification is not
claimed. LICENSING-INVENTORY.csv/action inventory now reflect 117 resolved builder
nodes including Flexplot, only 14 bundled. Assertthat/clipr are absent; bookdown
and the prior package-wide licensing/rights questions remain. Historical unsent
drafts remain preserved and explicitly superseded where distribution facts changed.

Version 0.27.0, ggplot-objects and HEAD 69d29c24 remain. git diff --check passes.
No full suite, new visual generation, further optimization, license change, host
installation, commit, push, merge, tag, correspondence or submission. Stop for
explicit visual/API acceptance before the next consolidated validation campaign.


## Stage 12D.6 — frozen technical release candidate (2026-11-29)

The maintainer approved all 12 patchwork comparisons and accepted D4/D5. Exactly
12 references now match those reviewed candidates; the other 128 SVGs and 13
protected numerical/provenance files remain unchanged. See
[STAGE-12D6-VALIDATION.md](STAGE-12D6-VALIDATION.md) and the tracked
[approval/hash ledger](stage12d6-visual-approval.json) for exact provenance.

Final package: **25,855 pass / 831 cases**; native:
**5,324 pass / 111 cases**; installed titles: **46 pass / 2 cases**.
All have zero failures, errors, test warnings and skips. **140/140 approved visuals
pass** in the complete package run. Frozen metadata/coverage (152 options), native
validators, compilation/UI citations and source boundaries pass. One stale
representation assertion now requires stats::glm rather than its former string;
two test setup calls explicitly name MASS::rlm and withr::local_options;
independent binomial numerical expectations and tolerances remain unchanged. The
initial incomplete diagnostic is distinguished from the final complete rerun.
No production change was needed.

Ordinary R source build includes the rendered vignette and installs into fresh
libraries. Clean dependency-enabled module build and running-app installation pass:
**14 bundled packages**, unchanged versions; **10,359,141 bytes**, saving
**10,000,943 bytes** versus the 45-package post-cowplot archive.
Selected runtime/build closures are 75/117 including Flexplot. Both installed Data
Library files and all four documented analyses pass independent-fit/render checks;
LM diagnostics and fresh-session fitting methods pass. All 334 installed files
match the archive, with no extras. Source/archive/payload and the descriptor from
the observed running GUI server agree. Source fingerprint remains
`5ba454555299daacb661bfc85537da0a76db04fdba291b9481cc95b68728281b`. Known two LM clipping warnings and platform/JASP/Hulk
limitations remain documented, not reopened.

**Technical readiness passes for the tested platform. Licensing/distribution
readiness remains uncleared and submission is blocked.** Final inventory/action
status is updated without a new licensing investigation or correspondence.
Version 0.27.0 is retained. The commit containing this validation record is the
frozen technical candidate, normally pushed to origin/ggplot-objects; its resulting
ID/local-remote match and clean-tree check are recorded in the final execution
report/local freeze receipt. No master merge, force push, release tag or submission.
