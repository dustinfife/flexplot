# Stage 12D.1 — regression contract reconciliation

Candidate production source is the accepted `882d1c90` tree. This document is the
reviewable rationale for test and metadata changes, not a record of newly changed
product behavior. Stage 12D's original 82 unsuccessful expectation records remain
unchanged in ignored evidence. A per-record disposition links every record to the
groups below and, after the final run, to its passing test case. Original ledgers,
156 independent numerical reference keys, fixtures and all 140 visual references
are retained. Licensing and its provenance evidence remain untouched.

## Expectation traceability

The cited commits are prior implementation records accepted before this stage;
the [development handoff](../DEVELOPMENT-HANDOFF.md) contains the corresponding
manual-review decisions and verification. No expected numerical model result is
replaced with an observed result. No original tolerance is increased.

| Group / affected tests | Original expectation | Authoritative approved behavior | Revised protection and why it remains meaningful |
| --- | --- | --- | --- |
| T1 — `test-jamovi-generalized-comparison.R`, `test-jamovi-glm-comparison.R`, native `test-jamovi-mixed-comparison.R` | Read p from a visible data-frame column with Include p-values at its false default; keep Mixed p visible whenever the preference is true | LM `8f0c6c5a`, GLM `dac61cff`, Mixed `e2554ace`; handoff's three model manual reviews. IncludeP governs eligible columns; Mixed excludes random-boundary/nonnested/singular inference, retaining preferences and eligible LR/df | Explicitly enable p for the original independent F/chi-square comparisons and public wrapper; assert default-off column omission while checking underlying serialized values. Add length checks to prevent vacuous NULL/NA passes. Toggle off and check independent stored p plus exact coefficient/covariance invariance. Mixed real protobuf must serialize NO when ineligible, retain IncludeP across toggles, retain LR/df and show the appropriate unavailable note. Numerical expectations/formulas/tolerances are unchanged. |
| T2 — `test-jamovi-comparison-style.R`, both comparison files above, native `test-jamovi-table-footnotes.R` | Legacy `$notes$bayes` / `$notes$test`, cell footnotes or an always-plain p heading | `277a2d79`, `dac61cff`, latest `a28d08f1`, `e2554ace`: keyed column notes, alphabetic order, **one marker at the first applicable visible header** | Shared test assertion checks exact independent text, valid alphabetic marker, specified header association, absence of retired key and cell footnotes. LM Bayes key is column_bayes.factor and p key column_p; GLM/Mixed use column_bayes/column_test. GLM LRT marks LR once, leaving df/p plain. Cached verbose headings/notes are injected and must be replaced idempotently through actual protobuf restoration. This strengthens content/placement protection rather than accepting arbitrary observed text. |
| T3 — `test-jamovi-flexplot-citations.R`, `test-jamovi-generalized.R` | Direct getRefs() returns bibliography IDs | LM `5c82db16` and the handoff's “remove Method References” section; GLM `dac61cff`, Mixed `ddbfde17`; accepted 12C bibliography-only policy. The collection API uses recurse=TRUE for bibliography and direct refs for callouts | Use actual analysis instances to avoid dependence on class-hook execution order. Require zero direct refs AND both declared references recursively. Existing full protobuf bibliography metadata, zero result-level markers, restoration and cross-instance independence checks remain. |
| T4 — comparison-role, Mixed sample/table/note tests; native E2E reconciliation and diagnostic renderer | “groups/grouping variable” text | `e2554ace`, Mixed manual review terminology table: cluster role uses cluster/cluster variable; plot grouping names are not renamed | Replace only superseded terminology while retaining exact counts, omission counts, diagnostic location, recovery, formulas and numbers. The real installed HTML renderer still must render the diagnostic and reject the old empty-HTML implementation; its warning disappears because the subprocess passes, not because warnings are suppressed. |
| T5 — `test-jamovi-mixed-notes.R`, native Mixed comparison restoration | Ghosts off means every comparison explanation disappears; ghost text starts with redundant Note | `e2554ace` and `a28d08f1`; handoff Mixed review requires model-specific CAS adjustment explanation independently of whether directional ghosts are drawn | Require exact CAS adjustment text with optional exact directional ghost text. Hide only when comparison/output is off or the selected mode has no applicable guide. Preserve positive 1/0 child-line counts, singleton ghost exclusion, saved ghost flag, serialized note ordering and error replacement. A valid adjustment guide must survive ghost suppression; a false dashed-line claim must not. |
| T6 — `test-jamovi-mixed.R` requested-method estimates | Routine normal-Wald note must exist | `e2554ace`, Mixed review's concise table-note decision | Require absence of the routine note while preserving independent stats::confint(method="Wald") lower/upper checks for every original structure and REML/ML case. The previously error-truncated loop now runs completely. No interval calculation changes. |
| T7 — same file's categorical-axis catalog test | Rows are exactly x/y and row 1 must be the x editor | `882d1c90`, accepted 12C title-row correction | Require title/subtitle/x/y; find the x/y rows by role and edit the actual x row. Preserve automatic labels, exact pre/post built geometry, rendered axis text and clearing back to defaults. Existing independent title/subtitle/legacy-key and save/restoration tests remain. |
| M1–M4 — E2E design/reconciliation, metadata generator, prepared-pilot helper | 150 definitions and native setters for fields that are now hidden | Production declarations at `882d1c90`; ordinary `06cdc10c`/`fc418eb4`, LM `8f0c6c5a`, GLM `dac61cff`, Mixed `e2554ace`; detailed mapping below | Strictly separate public native interactions, expected hidden projections and explicit saved-state restoration. Maintain independent frozen model specifications and negative validator cases. Prepared headless documents/R6 numerical oracles initialize the declared internal family result explicitly; the visible dropdown is not treated as a backend setter. |

## Metadata reconciliation

Exactly **two definitions were added and eighteen changed** between the frozen
150-option inventory and the already committed 152-option production declarations.
No option is added, removed or exposed by this stage. The exact old/new JSON delta
is retained in ignored `stage12d1/option-definition-delta.json`.

| Definition | Exact prior-to-current change | Prior approval / reason |
| --- | --- | --- |
| `flexplota.diff` | hidden absent → true | 06cdc10c: remove native checkbox, preserve operational legacy paired option |
| `flexplota.plmethod` | stored Jittered-density plot unchanged; its displayed title becomes Beeswarm plot | fc418eb4: terminology only, no saved-value migration |
| `glmbasic.graphic` | Model visualization → Model Visualization | 8f0c6c5a: approved visualization section wording |
| `glmbasic.includeP` | description now includes eligible comparison p-values; false default unchanged | 8f0c6c5a: common p-display preference |
| `glmbasic.se` | title becomes 95% confidence intervals; description names Model Visualization and unchanged independent outputs | 8f0c6c5a: display wording, same true default |
| `glmbasic.comparisonGraphic` | Model comparison plot → Model Comparison Visualization | 8f0c6c5a: approved section wording |
| `glmgeneralized.family` | hidden absent → true; same auto default and historical named choices | dac61cff: retain internal automatic/manual provenance |
| `glmgeneralized.familySelection` | added visible List: gaussian/binomial/poisson/gammaLog/Gamma/negativebinomial; default gaussian | dac61cff: concrete distribution/link projection; no visible Auto sentinel |
| `glmgeneralized.graphic` | Model visualization → Model Visualization | dac61cff: approved result wording |
| `glmgeneralized.se` | Confidence intervals → 95% confidence intervals | dac61cff: explicit level, same true default |
| `glmgeneralized.comparisonSe` | Confidence intervals → 95% confidence intervals | dac61cff: same independent comparison setting |
| `mixedmodel.estimation` | ML display title Maximum likelihood (ML) → ML; stored value/default unchanged | e2554ace: concise estimation labels |
| `mixedmodel.comparisonEstimation` | same ML display-title simplification; stored value/default unchanged | e2554ace: concise independent estimation labels |
| `mixedmodel.includeP` | Include p-values (where available) → Include p-values; false default unchanged | e2554ace: actual eligibility governs enabled state |
| `mixedmodel.comparisonPAvailable` | added hidden Bool default false | e2554ace: backend-derived eligible inference capability |
| `mixedmodel.graphic` | Model visualization → Model Visualization | e2554ace: approved visualization wording |
| `mixedmodel.predictionType` | new-analysis default cluster → cas; same population/cas/cluster values with shorter labels | e2554ace: approved CAS default; explicit saved modes and omitted legacy-mode restoration remain protected |
| `mixedmodel.comparisonPredictionType` | same cluster → cas new-analysis default and label simplification | e2554ace: independent comparison default; legacy restoration preserved |
| `mixedmodel.includeCI` | Confidence intervals → 95% confidence intervals; still hidden, default true | e2554ace: compatibility option remains internal |
| `mixedmodel.comparisonGraphic` | Model comparison plot → Model Comparison Visualization | e2554ace: approved visualization wording |

### M1: public family choices versus internal provenance

The 22 GLM initializations formerly naming hidden family now use concrete
familySelection, except fresh GLM-24 Automatic initialization, which relies on the
existing fresh-analysis internal default and actual outcome inspection. Manual
initialization records a validated concrete choice path: choose a different
concrete value before the intended value while predictors are unassigned. This
establishes manual intent even when the final concrete choice equals the first
automatic projection. Wait for each concrete choice to settle and publish its
state before selecting the next choice; do not issue a rapid unsynchronized pair.
Native change steps carry the same structured path.
The existing bridge already carries the initialization/step payload; no GUI setter,
backend shortcut or production interface change was introduced.

Expected hidden family moved to expected_derived_options, checked against real
saved state. The validator still rejects hidden native initialization/changes and
now also rejects hidden values pretending to be visible expected controls. New
negative tests reject hidden setters, an Auto dropdown choice, singleton manual
paths and missing/invalid mappings. Existing compiled family-handler tests verify
concrete selection, silent backend projections and retained provenance.

GLM-24 retains all six checkpoints and reference specifications. Step 3 establishes
manual Gaussian before changing the prior binary outcome to y. Step 4 restores an
explicit saved Auto/factor fixture instead of claiming an unavailable native Auto
choice. Steps 5/6 still test explicit and omitted legacy Gaussian, with omission
remaining genuinely absent from the source protobuf. Real protobuf rounds and
independent coefficients/covariance/event coding remain tested. Headless oracle
setup explicitly consumes declared internal family state; no independent numeric
expectation is replaced to accommodate selector changes.

### M2: operational paired legacy state

FP-13 now starts with an owned legacy protobuf/OMV restore containing diff=true,
not a nonexistent checkbox. The flag **is operational**, not inert, for eligible
paired data. The new test roundtrips it twice and requires the actual plotted
Difference vector to equal an independent row-pair calculation; the fixture's
+0.5 identity is checked at 1e-12 solely for floating-point addition/subtraction
in this new check. Plot-versus-calculated differences use exact equality. Existing
R pairing semantics and source tests are unchanged. No subject IDs are inferred.

### M3: derived comparison capability and disabled preferences

MM-07 maps comparisonPAvailable=true for eligible nested fixed effects; MM-08 and
MM-09 map false for random-boundary/nonnested comparisons. Actual R6 results are
checked against independent ML fits, LR/df/p calculations and singularity checks.
IncludeP enabled state is observed, never changed through the hidden capability.
MM-08's second checkpoint restores the retained false preference because a disabled
checkbox cannot be clicked. The original models, explicit cluster comparison mode,
LR/df coverage and two reference keys remain unchanged; the p column stays hidden
while the preference-dependent unavailability explanation clears. This is an
explicit saved-state path, not invented native interaction.

### M4: regenerated metadata, preserved numerical contracts

Only inventory.json, coverage.csv and scenario-index.csv were regenerated using
the supported metadata-only mode. Inventory now has 152 options, no uncovered
mapping, and 192 test-file paths. New mappings are: diff → FP-13 restoration;
family → GLM-24 derived state; familySelection → real concrete native choices;
comparisonPAvailable → MM-07/08/09 derived capability. All 77 IDs, checkpoint
counts and 156 reference specifications are unchanged. All 13 protected numerical
fixture/reference/provenance files and 140 SVGs retain their original hashes.
Current metadata regenerates byte-for-byte and the full independent reference
regeneration test still compares its temporary results with the original frozen
numbers at the original tolerances. GUI status stays planned/not-run; historical
ledgers are not retrospectively passed.

## Verification and limits

The audit/handoff record targeted and final consolidated counts, failures and
warnings, including reconciliation iterations. Production identity and relevant
installed dependency bytes are checked against Stage 12D's verified receipt;
build, installation and GUI campaigns are reused, not repeated. No statistical,
production, dependency, license, version or visual-reference change is authorized
or made. Licensing remains an independent unresolved distribution gate.

## Complete original-failure disposition

Every original record is retained in ignored `stage12d1/failure-disposition.json`,
including its exact expression/message and final passing case. Related assertions
are grouped below; counts include failures, errors and the one native warning.
All listed final cases have zero failures, errors, warnings and skips.

| Suite / file | Original test case | Original unsuccessful records | Rationale groups | Final passing assertions |
| --- | --- | ---: | --- | ---: |
| package / `test-jamovi-comparison-roles.R` | Mixed overlays reserve model identity but standalone and CAS grouping remain legitimate | 1 | T4 | 48 |
| package / `test-jamovi-comparison-style.R` | jamovi comparison legends distinguish models without changing predictions | 1 | T2 | 48 |
| package / `test-jamovi-flexplot-citations.R` | ordinary Flexplot retains full bibliography without plot or empty-analysis callouts | 1 | T3 | 46 |
| package / `test-jamovi-generalized-comparison.R` | GLM comparisons fit common observations and use family likelihoods, not LM F-tests | 24 | T1, T2 | 416 |
| package / `test-jamovi-generalized.R` | jamovi generalized models reproduce glm coefficients, uncertainty and likelihood statistics | 3 | T3 | 39 |
| package / `test-jamovi-generalized.R` | analysis-specific published references are attached to both existing analyses | 2 | T3 | 8 |
| package / `test-jamovi-glm-comparison.R` | jamovi comparison p-value cells are numeric or genuinely blank and Bayes factors are explained | 4 | T1, T2 | 46 |
| package / `test-jamovi-glm-comparison.R` | jamovi reports the existing nested F-test and fits numeric and categorical interactions | 6 | T1, T2 | 18 |
| package / `test-jamovi-glm-comparison.R` | jamovi model-term options support formula input without interpreting column names | 1 | T1, T2 | 18 |
| package / `test-jamovi-mixed-notes.R` | CAS ghost notes follow actual directional lines and clear on option changes | 3 | T5 | 29 |
| package / `test-jamovi-mixed-notes.R` | an enabled ghost option does not advertise a singleton prediction as a dashed line | 1 | T5 | 6 |
| package / `test-jamovi-mixed-notes.R` | sample information shares the model specification without a separate output block | 4 | T4 | 28 |
| package / `test-jamovi-mixed-sample.R` | common-sample tables preserve all four requested estimation combinations | 4 | T4 | 88 |
| package / `test-jamovi-mixed-tables.R` | both model tables use requested-method common-sample fits without extra fitting | 4 | T4 | 148 |
| package / `test-jamovi-mixed.R` | Mixed Model estimates preserve the requested random structure and estimation method | 1 | T6 | 160 |
| package / `test-jamovi-mixed.R` | Mixed Model categorical-axis labels keep automatic defaults and only applicable controls | 1 | T7 | 9 |
| native / `test-e2e-design.R` | E2E manifest covers every actual option and has valid resource references | 1 | M1, M4 | 160 |
| native / `test-e2e-design.R` | E2E reference results regenerate and are independent of flexplot computations | 1 | M1, M4 | 14 |
| native / `test-e2e-reconciliation.R` | coverage contracts reject invented edits and unsupported indirect mappings | 1 | M1, M2, M3, M4 | 10 |
| native / `test-e2e-reconciliation.R` | metadata-only generation preserves numerical and visual artifacts | 1 | M1, M2, M3, M4 | 4 |
| native / `test-e2e-reconciliation.R` | MM-15 actual current protobuf layouts fail locally and recover without stale images | 2 | T4 | 18 |
| native / `test-jamovi-diagnostic-renderer.R` | actual R6 diagnostics render through the installed jamovi HTML method | 3 | T4 | 23 |
| native / `test-jamovi-mixed-comparison.R` | Mixed comparisons restore independent second-model specifications and switch modes without stale output | 1 | T1, T2 | 29 |
| native / `test-jamovi-mixed-comparison.R` | Mixed comparison p columns and random-test notes follow options in serialized results | 5 | T1, T2 | 37 |
| native / `test-jamovi-mixed-comparison.R` | saved CAS ghost settings restore the same note and serialized result order | 5 | T4, T5 | 16 |
| native / `test-jamovi-table-footnotes.R` | native options and result protobuf restoration replace stale comparison and coefficient notes | 1 | T2 | 67 |

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D package | 25,193 | 59 | 2 | 0 | 0 | 823 |
| Stage 12D native | 5,011 | 15 | 5 | 1 | 0 | 106 |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |

All **140/140 approved SVG comparisons pass exactly**. Package elapsed 1094.1422 s; native 310.1296 s. **Technical regression checkpoint: green.** Licensing readiness: unresolved.

Targeted/iteration counts, source identity, build reuse and remaining limits are
recorded in the Stage 12D.1 audit and handoff. No original numeric oracle, tolerance
or visual reference changed.
