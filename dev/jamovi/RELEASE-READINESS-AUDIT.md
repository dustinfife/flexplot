# Stage 11A release-readiness audit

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

Audited Stage 10 (`96a2152bdd2be40dbd36e74dd0d2cbe3a4579445`) on `ggplot-objects`, 2026-11-24, with desktop completion against the laptop handoff commit `9e14c0326d258085635cdd7b4dd6c2344187b68e`. The [development handoff](DEVELOPMENT-HANDOFF.md) records the historical test and live-GUI evidence.

**Stage 11A complete.** The desktop completed the interrupted full-package investigation from a clean source export, verified the existing development environment and installed payload, and classified the remaining failures. The full suite was not green and this was not release approval. The two confirmed implementation defects were assigned to Stage 11B; see the Stage 11B.1 continuation below for their corrections. At audit completion, stale validation gates, repository artifacts, comprehensive GUI coverage and JASP compatibility remained open. Stage 11A changed no production source, tests or visual baselines. Stage 11B.2 records artifact retirement; the latest green package/native baseline and reconciled E2E definitions are recorded in Stage 11C below. Live host-level release gates remain open.

## Laptop environment and test method

The audit host is Intel macOS with R 4.6.2, Node 24.22.3, Python 3.9.6, jamovi 2.7.41 and JASP 0.18. All flexplot Imports were loadable. Development dependencies were isolated under the ignored `.jamovi-dev/` directory. The official jamovi source repository supplied jmvtools 28.17. Installation needed the system R 4.6 libraries ahead of jamovi's bundled library. Putting the host library first selected an older `fs` and an `rlang` binary with an unresolved `_SETLENGTH` symbol. CRAN macOS binaries installed vdiffr 1.0.9, randomForest 4.7-1.2 and pscl 1.5.9. The vdiffr source build hit a missing C++ standard header on the compiler's default include path. Neither workaround upgraded system tools. `extrafont` 0.20 and `papaja` 0.1.5 also installed from CRAN source by the end of setup. The initial full-test process started before those optional packages finished installing. The jamovi app library supplied jmvcore 2.7.35, RProtoBuf and jmvReadWrite. [Official jmvtools installation instructions](https://dev.jamovi.org/tutorial/tuts0101-getting-started).

Package and native tests use a `git archive` export of Stage 10 at `.jamovi-dev/audit-source`. Use the audit R library paths before the ordinary R installation, then append the jamovi app library for protocol tests. The ignored local logs are `audit-module.log`, `audit-native.log`, `audit-native-all.log` and `audit-full.log` under `.jamovi-dev/`. The completed native run and focused package run wrote structured counts next to their logs. The interrupted full run has only a partial log. The approved graphics reference environment was ARM64 macOS with R 4.5.0, vdiffr 1.0.8 and ggplot2 4.0.3. This Intel host uses ggplot2 4.0.4. Reproduce changed plots on a matched reference environment before assigning a renderer defect or approving any new SVG.

The repository's `install --deps` command built and installed flexplot 0.27.0, populated `.jamovi-dev/cache` for jamovi's R 4.5 Intel runtime, and recorded archive and installed-payload verification in `.jamovi-dev/build-receipt.json`. The installed metadata and independently computed source fingerprint both match Stage 10's `c2c163c61c318af7371cf4d95d048524c96b44661e8312b00df1fec35af05f5f`. The development UI command compiled all four definitions, validated citations, and checked generated headers and bundled scripts. The command stopped during test execution at testthat's default failure limit. A separate native run used the summary reporter to collect the entire suite.

From the repository root, use these paths for subsequent checks on this machine. The audit used the exported checkout for the suite runs to keep the local SVGs outside test discovery.

```sh
export R_LIBS="$PWD/.jamovi-dev/audit-binlib:$PWD/.jamovi-dev/audit-lib"
Rscript --vanilla dev/jamovi.R ui
```

For package tests in the clean export, append `/Applications/jamovi.app/Contents/Resources/modules/base/R` to the end of `.libPaths()` inside R and run `devtools::test(reporter="summary", stop_on_failure=FALSE)`. For complete native triage, initialize `jmvcore:::initProtoBuf()`, load the exported package with `devtools::load_all(".", quiet=TRUE, helpers=FALSE)`, then use `testthat::test_dir("dev/jamovi/tests", package="flexplot", reporter="summary", stop_on_failure=FALSE)`. Count failures and errors from the returned result. The normal repository UI command remains the pass/fail gate.

## Unapproved SVG artifacts

All 26 are valid SVGs outside the active reference inventory. Eighteen are in `testcompare_fits/`, five in `testpartial_residual_plots/`, two are association plots in `testflexplot_unconventional/`, and one is `testvisualize_mixed/mixed-old-error.svg`. Twenty-two have same-name approved counterparts under `fits/` or `partial/`. None of the 26 matches an approved SVG byte for byte. The four without same-name references are the commented-out categorical rpart case, the two association plots, and the legacy Mixed error plot. Historical test titles, directory conventions and the explicit reference migration in `ca43ae71` point to generated output from older visual tests. The exact generation run is unknown.

These were local, unapproved artifacts during the laptop investigation, but commit `9e14c0326d258085635cdd7b4dd6c2344187b68e` tracked and pushed all 26. The desktop therefore tests them as part of the exact clean checkout: 166 SVG files against 140 active references. They are not replacements for active references. Preserve them during this documentation-only audit; remove or relocate them in a separately reviewed repository-hygiene change before release. No baseline approval or regeneration is justified by their presence. The laptop commit also contains a root `.DS_Store` change; the desktop's two untracked development `.DS_Store` files remain untouched.

## Laptop reproduced baseline

| Check | Outcome |
| --- | --- |
| UI compilation | All four analyses compiled. Generated headers, UI scripts and citations passed validation. |
| Installed module | flexplot 0.27.0 installed. Verified source fingerprint, source commit and archive-to-installed payload. |
| Full package suite | Interrupted during `jamovi-mixed-sample`. Historical Stage 10 baseline was 23,244 passing assertions and 16 unsuccessful checks. The focused run reproduced all 16, and a separate targeted rerun confirmed the additional forest rounding assertion seen in the partial full run. The desktop continuation below supplies the completed package and visual baseline. |
| Native integration | 4,494 passed and 42 failed, with zero errors, skips or testthat warnings. Failures comprise 28 inventory/coverage checks, four CSV checks, two stale Mixed p-column checks and eight stale Mixed revision checks. Mixed state serialization emitted its known size advisory outside testthat. |

## Desktop continuation (2026-11-24)

The desktop fast-forwarded `ggplot-objects` from `96a2152b` to the expected remote commit `9e14c0326d258085635cdd7b4dd6c2344187b68e`. Two untracked development `.DS_Store` files were preserved, with their hashes unchanged. The incoming changes contain the audit documents, 26 SVG artifacts and the tracked root `.DS_Store`; production code and test definitions are unchanged from Stage 10.

The desktop is ARM64 macOS (Darwin 25.6.0), R 4.5.0 (`aarch64-apple-darwin20`), Node 26.13.1 and Python 3.14.7. All package Imports load without installing dependencies. Existing packages include devtools 2.4.5, testthat 3.3.2, jmvtools 28.17, randomForest 4.7-1.2, party 1.3-23, pscl 1.5.9, extrafont 0.19 and papaja 0.1.5. Ordinary system R libraries precede the appended jamovi app library: jmvcore 2.6.3 comes from system R, while RProtoBuf 0.4.24 and jmvReadWrite 0.4.12 come from the app. The laptop used jmvcore 2.7.35; the desktop checks retain its existing working dependencies.

The desktop matches the approved primary visual environment: ARM64 macOS, R 4.5.0, vdiffr 1.0.8 and ggplot2 4.0.3. Supporting graphics packages are svglite 2.2.2, systemfonts 1.3.1 and textshaping 1.0.1. Some installed packages report that they were built under R 4.5.2; their namespaces load under this R 4.5.0 installation. Matching versions alone is not evidence that every SVG matches; the full run enables the actual byte-exact comparisons.

Existing development dependencies and the supported `build/R4.5.0-arm64-macos` and `build/js` caches remain usable; `.jamovi-dev/cache` is absent on this host. All four UI definitions compile with the installed compiler, including citation, generated-header and bundle validation. The current production-input fingerprint, installed jamovi metadata and existing build receipt agree on Stage 10 fingerprint `c2c163c61c318af7371cf4d95d048524c96b44661e8312b00df1fec35af05f5f`. An independent payload check confirms both archive and installed-tree hashes. The retained archive is `.jamovi-dev/artifacts/flexplot_0.27.0-46f56f809ab1.jmo`. Its receipt's commit label is `9481f993`, the pre-commit build provenance, and must not be represented as the audit commit; source identity is established by the matching fingerprint. No rebuild or reinstall was needed.

A focused real-protobuf/native desktop smoke passed **533 assertions, zero failures, errors, testthat warnings or skips**, covering `jamovi-glm-automatic-family`, `jamovi-mixed-independent` and `jamovi-mixed`. Mixed emitted the existing large-state advisories for the two plots. This supplements the laptop's complete native run; it does not replace or erase its 42 classified failures.

The full package run uses an exact `git archive` export of `9e14c032` at `.jamovi-dev/audit-desktop-source`, ordinary system libraries followed by the app library, `NOT_CRAN=true`, a null PDF device, `testthat::set_max_fails(Inf)` and `devtools::test(reporter="summary", stop_on_failure=FALSE)`. Snapshot candidates are disabled. Logs and structured results are retained locally as `.jamovi-dev/audit-desktop-full*`; native smoke results use `audit-desktop-native*` and compilation uses `audit-desktop-ui.log`. The export includes the 26 tracked artifacts, so it measures the current remote tree rather than silently cleaning its inventory. No production source, test expectations or approved references were edited.

| Desktop check | Completed outcome |
| --- | --- |
| Full package suite | **23,253 passed, 15 failed assertions, 2 errors, 0 testthat warnings, 0 skips**, across 792 test cases in about 14 minutes 22 seconds. The errors are the known LM preview exception and obsolete GLM table-note assertion. |
| Comparison with Stage 10 | All 16 historical unsuccessful checks recur at their original sites (14 failed assertions and 2 errors). The only additional failure is the strict SVG inventory check caused by the 26 artifacts added in `9e14c032`. The final Stage 10 Automatic fixture has 207 assertions, ten more than the earlier full run's 197; ten extra passes minus the inventory assertion's change from pass to fail accounts for the net nine-pass difference from 23,244. |
| Exact visual regression | **140 of 140 active references have recorded successful comparisons** in the full result object. No SVG comparison failed or skipped. All approved references are unchanged from Stage 10 and remain byte-identical after testing. The working repository retains all 166 SVGs unchanged. The inventory failure concerns extra files, not a changed plot. |
| Forest oracle portability | The desktop's boundary-probability oracle and all three flexplot prediction comparisons pass. The laptop-only rounding failure remains a classified environment-dependent test expectation, not a new desktop failure or a flexplot prediction regression. |
| UI / native / installed payload | All four UIs compile; focused desktop native smoke passes 533 assertions; existing source fingerprint, archive and installed payload agree. The complete laptop native baseline remains 4,494 passed and 42 classified failures. |

The desktop adds no newly observed model-calculation defect or unexplained failure. The GLM layout defect remains established by the laptop's targeted R6 probe even though it is not a failing assertion in the full package suite. The two Stage 11B defects therefore cannot be counted solely from the suite total. Large-state advisories and ordinary plotting messages are not testthat warnings.

An additional harness finding is that testthat 3.3.2's end-of-run `snapshot_cleanup()` deletes the 26 unused SVG artifacts from the disposable export after the inventory failure. The full log records “Deleting unused snapshots”; a post-run comparison confirms exactly those 26 files are absent, with no missing or changed approved reference. The working repository is untouched. Re-export the exact commit before reproducing this baseline: a second run in the already-cleaned export would omit the inventory failure and misrepresent the committed tree. This is snapshot-cleanup behavior plus repository-hygiene debt, not a model or rendering defect, and does not authorize approving or deleting references. The summary reporter displays only ten failure details, but the complete returned result object records all 17 unsuccessful checks and all 792 cases; totals above come from that object.

No new GUI campaign or JASP host verification was performed on the desktop. Existing Stage 9/10 live evidence remains historical and the GUI and JASP requirements below remain release work.

## Outstanding failures and release implications

Focused runs reproduced all 16 historical package failures at their original assertion sites. The other assertions in those files passed. The comparison terms, coefficient and likelihood checks pass despite the two stale expectations per GLM family.

This table records Stage 11A triage. Stage 11B.1 below resolves the LM preview error and the separately probed GLM layout defect; Stage 11B.2 corrects the stale package/native expectations and retires the unapproved repository artifacts. E2E coverage and host-validation requirements remain open.

| Location | Expected and actual | Root cause and disposition | Correction and risk |
| --- | --- | --- | --- |
| `tests/testthat/test-jamovi-generalized-comparison.R:68,70` | Expects a named likelihood-ratio table note and a hidden comparison image when the main image is disabled. The current table-level note says “Likelihood-ratio test; asymptotic chi-square reference.” The comparison image has its own default-on preference. | Stages 3 and 7 changed the contract. The 12 historical failures are six families times two stale expectations. | Assert the current table-level method note and independently toggle `comparisonGraphic`. Low implementation risk. Check saved legacy visibility independently so the revised test also protects migration. |
| `tests/testthat/test-jamovi-lm-layout-recovery.R:40–45` | A deliberately failing label helper should exercise terminal image errors. The exception escapes during `analysis$run()`, before the test can call `.createImage()`. | Stage 8 also calls the helper in the run-time ghost-note preview. The mock now covers both paths. The fixture must scope the injected render error, and the uncovered preview path is a real error-isolation gap. | Test terminal callback handling and the preview failure separately. Guard the preview so a label/display error leaves coefficient and comparison tables intact and produces a plot-local diagnostic. Moderate risk to note timing and stale state. |
| `tests/testthat/test-jamovi-result-lifecycle.R:76` | Expects `previous-plot.png` after Mixed reset for both images. Reset clears both state and image path. | Stale expectations. The reset deliberately prevents stale images when a later run is invalid or hidden. | Require cleared paths and preserve invalid-to-valid renderer checks. Low risk. |
| `tests/testthat/test-jamovi-results-presentation.R:92` | Expects “Residual df:” in the `intervals` table note. It receives NULL. The SE and CI cells carry “t reference with … residual df.” and the interval headers identify the method. | Stage 7 moved method details to native cell footnotes. The assertion error stops the test before related legacy note checks at lines 103–107. | Assert native CI/SE cell footnotes and update the downstream IRT, averaging and NB checks to inspect their actual cells. Preserve numerical interval checks. Low risk if exact scope, content and hidden-table behavior remain covered. |
| `tests/testthat/test-helper_compare_fits.R:37` | The independent forest fixture expects exactly 0 and 1. With party 1.3.23 the Intel laptop produces 0 and 0.99999999999999978. All three flexplot prediction comparisons against that independent output passed. The ARM64 desktop passes the exact oracle too. | Environment-dependent numerical portability issue in the test oracle. The failing assertion runs before flexplot's predictions are evaluated. | Use a tight tolerance for the independent boundary probabilities and keep the per-model numerical and probability-range checks. Low risk. |
| `dev/jamovi/tests/test-jamovi-mixed-tables.R:18` | Requires `p=YES` for both fixed-effect tables. Stage 6 keeps the column identity and explicitly serializes `p=NO`. | Two stale assertions. The comparison table's actual likelihood-test p-value is separate. | Assert the hidden fixed-effect columns with legacy CI off and retain the comparison p toggle coverage. Low risk. |
| `dev/jamovi/tests/test-jamovi-output-visibility.R:27,31` | Eight checks expect revision 1 on Mixed options before and after protobuf reopen. The adapter publishes revision 2. The asserted visibility preferences still pass. | Newly cataloged stale assertions across four Mixed fixtures. Stage 9 introduced Mixed revision 2 to migrate shared plot settings. | Expect the module's applicable revision and keep an explicit revision-2 reopen case that checks plot settings, labels and visibility survive without recopying. Low risk. |
| `dev/jamovi/tests/test-e2e-design.R:61–62,66` | Generated schema, controls, result metadata, test paths and scenario mapping are expected to match the checked-in JSON and have scenario coverage. The regenerated inventory adds 8 LM, 11 GLM and 15 Mixed options, with multiple uncovered transitions. | Stale artifact plus GUI coverage debt. Two automatic-family fields are derived and need an indirect coverage mapping. | Add manifest transitions and derived-state observations first, then regenerate the inventory and coverage index in a reviewable diff. Medium risk of hiding coverage gaps with a snapshot-only refresh. |

The initial native run found one inventory mismatch, 27 uncovered-option assertions, and four byte-exact CSV mismatches. `coverage.csv` grew from 116 to 150 option rows, an expected consequence of stale coverage metadata. The other three CSVs contain numerical spelling differences on 2 common-sample, 1 invalid-fixture and 61 primary cells. The maximum absolute delta is about 1.03e-14 and the stored fixture RDS and numerical reference tolerance checks passed. Treat those CSV assertions as a reproducibility issue in the development harness. Pin the export environment or compare decoded data with explicit precision and exact nonnumeric fields. Keep the shipped CSVs stable for GUI fixtures until any deliberate regeneration is reviewed.

### Confirmed GLM recovery defect (Stage 11A evidence; corrected in 11B.1)

A Stage 10 R6 probe used valid Gaussian fits and a selected variable outside both fitted formulas as `comparisonX`. With valid x it produced three coefficient rows and two comparison rows. With the stale x it produced zero rows for both and reported “Model comparison is unavailable,” even with `comparisonGraphic=FALSE`. A valid x produced the expected rows again. The same valid → stale → valid sequence reproduced in one analysis with the comparison image shown and hidden. The Stage 2 layout call in `R/jamovi_generalized_comparison.R:20` throws inside the fit-level guard in `R/glmgeneralized.b.R:148–161`. LM already records a plot layout error separately. An invalid comparison plot should leave valid model estimates and comparison statistics available. Isolate the GLM layout error in its comparison image and adjacent explanation while retaining both fits. This is a user-visible recovery defect for restored or transient stale roles. The native trigger frequency remains unmeasured. The correction carries moderate risk for label catalog updates, diagnostic placement and rendering with a missing layout. Cover the stale-role case with the comparison plot shown and hidden, then restore a valid role in the same analysis.

## Shared infrastructure

| Area | Finding and recommendation |
| --- | --- |
| Model terms and plot roles | `jamovi/js/model-terms.js`, `R/jamovi_model_terms.R` and `R/jamovi_model_layout.R` already centralize most translation and validation. Add parity cases for saved predictor roles and unsupported choices across native controls and the R validators. Keep LM magnets, Mixed CAS/cluster requirements and GLM fitted-family eligibility explicit. |
| Visibility and saved migration | `R/jamovi_output_options.R` and native `output-options.js` own restoration. Keep explicit revision boundaries and add parity fixtures for omitted, legacy, and current options. Stage 10's explicit Automatic selector and derived fields have separate semantics. A single generic migration engine would enlarge the saved-file risk. |
| Plot labels and ghosts | The shared label catalog/store and `jamovi_model_ghosts.R` are established reuse points. Main/comparison contexts and Mixed cached cluster streams need to remain isolated. Limit follow-up to shared tests for publication, retained keys and note/curve agreement. Keep GLM probability/logit and directional Mixed CAS geometry separate. |
| Table notes | `jamovi_table_notes.R` already owns cell annotations and comparison reason formatting. Keep family-specific interpretation in GLM and Mixed inference qualifications in their adapters. Test note removal on hidden and invalid outputs, including native serialization. |
| Comparison sample | LM, GLM and Mixed comparison code each filters complete cases across the union of fitted variables and tracks omissions. A small prepared-sample helper could standardize row identity and omission provenance once exact equivalence tests exist. Keep GLM Automatic resolution on the original outcome, and Mixed requested-method prediction versus ML comparison statistics, at their current boundaries. |
| Clearing and recovery | LM, GLM and Mixed reset loops separately combine generic result clearing, image path/state lifecycle and presentation defaults. Consolidate the image clearing contract after tests verify restore, hide, invalidation and successful rerender. Leave waiting text, table schema visibility and diagnostic routing with each adapter. |
| Asynchronous metadata | `glm-plot-controls.js` and `model-ghosts.js` already reject stale replies. Exercise delayed replies across outcome changes, independent output edits and workspace restoration. A shared request guard is worthwhile only if those cases expose divergent invalidation behavior. |

## GUI evidence and campaign

The deterministic framework now has 73 scenarios (16 Flexplot, 16 LM, 23 GLM and 18 Mixed), with 156 independent fitted checkpoints. The Phase 1 README's opening counts still say 70, although its later addendum records 73. The framework supplies seeded datasets, independent model references, source inventory and a single-scenario request/observation harness. The inspector reads an actual host-saved archive and the harness distinguishes failed, blocked and unexecuted checkpoints. Headless fixtures, native handlers, R6 fits and renderer tests cannot establish visible placement, focus, engine completion or a file reopening.

The [Phase 2A record](e2e/PHASE-2A.md) shows four passed historical checkpoints across FP-03 and LM-03, partial interaction/term edits for GLM-08 and CAS observations for MM-11. The later native reopen verified targeted GLM and Mixed controls and live edits, including directional CAS, with gaps in GLM image observation and nonempty Mixed term restoration. Stage 9 separately verified independent Mixed labels, plots and modes through a real save/relaunch/reopen. Stage 10 separately verified legacy Gaussian alongside Automatic, manual override, eligible categorical/0/1 outcomes and continuation to a continuous response. Earlier stage reviews observed representative output toggles, plot editors, ghosts and notes. No full scenario matrix has passed on the audited build.

1. Update action targets and expected results after Stages 1–10. Keep LM-16 and GLM-23 as the independent editor starting points, GLM-22 for ordinary GLM ghosts, GLM-08 for saved term synchronization and MM-10/MM-11 for common-sample and directional CAS behavior. Update LM-11/15, GLM-07/09/20 and MM-04/05/12 for the current visibility, family, role and plot contracts. Retain the exploratory Flexplot cases, numerical reference fits, supported term builders, common-sample checks, invalid datasets and model-specific plot geometries. Update comparisons that expect shared visibility or grouping, GLM's historical default, and Mixed's former single active plot. Add explicit cases for both plot-label editors, ordinary CAS ghosts and derived Automatic eligibility.
2. Start with identity verification and the eight-analysis smoke file. Confirm terms survive editing an open options pane after module refresh, given the existing term-loss observation. Exercise ordinary Flexplot early.
3. Run the 31 P0 scenarios first, then the 42 P1 scenarios, in batches organized by behavior. Cover all named GLM families, Automatic/manual/legacy Gaussian and outcome changes, common-sample level loss and rapid reassignment. Check independently styled and labeled comparison output, grouped LM magnets, Mixed population/cluster/CAS modes, ordinary versus directional ghosts, custom reference labels and all independent visibility toggles.
4. Run valid → invalid → valid cases for formula terms, unsupported axes/panels, missing reference curves, ineligible binary samples, separation and singular/random-boundary fits. Verify cleared stale images and notes, appropriate diagnostics, and recovery without rebuilding the analysis.
5. Save with divergent plot options, labels and hidden preferences, reopen through the host, verify visible controls/results and edit again. Include prior revisions and explicit/omitted historical family options. Wait for rendered completion before saving, capture an exact window and build receipt, and record evidence per checkpoint. Use a human operator for ambiguous supplier selection, native dialogs or window placement. Resume an unattended path only where targeting and completion can be observed.

## JASP compatibility

The Intel JASP installation includes its own R 4.3.2, jaspBase and jaspGraphs 0.18.3, and a historical flexplot 0.20.3 in the jaspVisualModeling module. Both host-specific library namespaces loaded under JASP's embedded R 4.3.2. The host module library has ggplot2 3.4.4 and lme4 1.1-35.1 and lacks the required `reformulas` and `tidyr` packages. Use 0.18 as a legacy target after resolving those dependencies and checking Stage 10 against the older plotting and modeling packages. Compatibility with Stage 10 and newer hosts remains unverified. The packages are absent from the ordinary R 4.6 library. An embedded-R probe initially selected a user-library `purrr` built against an absent standalone R 4.3 framework. Excluding that user library let the bundled flexplot 0.20.3 load. Use the host-matched R and an isolated development module library for Stage 10. For source reproduction, use the official GitHub packages in a host-matched renv library. Pin jaspBase to `8b03c9b6239649f1c05a1420977cf35cabdc0454` and jaspGraphs to `73e2e77b0acb80dba6edccdf105b3d216eba8345` for this installed host. Verify native linkage and dependency versions before loading Stage 10. [JASP module workflow](https://github.com/jasp-stats/jasp-desktop/blob/development/Docs/development/jasp-modules-tutorial.md), [jaspBase source](https://github.com/jasp-stats/jaspBase), [jaspGraphs installation](https://github.com/jasp-stats/jaspGraphs).

`inst/DESCRIPTION.qml` registers Flexplot, LM, GLM and Mixed QML interfaces. Their adapters are `flexplot_jasp2.R`, `linmod_jasp.R`, `glinmod_jasp.R`, `mixedmod_jasp.R` and `jasp_common.R`. The R-side checks in `test-jasp-themes.R`, `test-jasp-glm-families.R`, `testjasp_modelcomp_table.R` and `test-jasp-errorbar-linewidth.R` cover QML values, logistic and negative-binomial fitting, predicted values, comparison statistics and the plotted interval data. The old private fixture script and commented-out jaspTools commands give no active host coverage. Jamovi's Automatic option, protobuf migrations and native handlers are host-specific. Shared model predictions, plot geometry, ghost metadata, comparisons and ggplot rendering still need JASP regression checks. Register this exact build in developer mode, then test all four menu entries, option transfer, plots and tables, invalid-input recovery and a real `.jasp` save/reopen/edit. Confirm the intended supported JASP host versions before making a compatibility claim. No JASP installation or GUI settings were changed in this audit.

## Documentation and implementation sequence

- Correct the Phase 1 README’s scenario counts and distinguish historical pilot evidence from the current build. Update the development guide's Modeling result specifications, Comparison visualization roles and Output visibility sections to describe Stage 9's independent Mixed outputs, labels and comparison grouping and the revision 2 migration. Link the development guide to the existing GLM Automatic and legacy-restoration section. Revise the GLM guide’s Visualization compatibility section, which says the UI resets incompatible Logit settings. The saved choice survives and R uses the effective Probability fallback. Update `docs/jamovi-model-ghosts.md` to describe Stage 8 reference notes and Stage 9 ordinary CAS support. Its deferral paragraph predates those implementations. Clarify which commands need the compiler, the dependency cache and the app libraries, and distinguish installed fingerprints from GUI acceptance. Thirteen native test files refer directly to the default macOS app path. Route those through the existing host resolution before promising that `JAMOVI_HOME` alone supports a nondefault install for the entire suite.
- Use the completed desktop baseline in this audit when validating corrections. Retain the graphics inventory and review any SVG differences on the reference renderer.
- Stage 11B.1 isolates the confirmed GLM comparison-layout error and LM label-preview exception from valid model results. Next repair verified stale assertions with positive checks on current reporting, isolate environment-dependent failures and rerun both suites.
- Update the E2E manifest before regenerating derived artifacts. Run an isolated built-package check and the native jamovi suite. Retain exact SVG review and classify differences against a matched renderer environment.
- Review shared sample provenance and image lifecycle as separate changes if tests show a maintainability or recovery benefit. Run the revised GUI campaign and validate JASP in the actual host before publishing any claim of cross-host support.
- The missing comprehensive live campaign and failing validation gates block release readiness. Secondary-monitor placement, native annotation spacing and the historical cache-size advisory are limitations to document. The 26 tracked, unapproved SVG artifacts do not belong in the release inventory.

## Stage 11B.1 — GLM and LM error isolation

Completed 2026-11-24, starting from Stage 11A commit `21e57176` on `ggplot-objects`. Both confirmed defects are corrected; the remaining release gates below are not approved by this stage.

The GLM comparison helper now catches only visualization-layout failures and returns a `plotError` alongside the two successful fits, common sample and unchanged comparison statistics. This follows the existing LM comparison-state convention. The comparison plot consumes that diagnostic; its guide and label-catalog preparation are guarded separately from table publication. Visible failures replace the adjacent comparison explanation with an escaped diagnostic. Hidden comparison plots retain their independent visibility preference without suppressing coefficients or likelihood statistics. Renderer errors clear the failed image state and replace obsolete explanatory content. Fitting and inference exceptions retain their existing error paths rather than being converted into plot errors.

LM's preview guard now includes display construction, label context/catalog preparation, label application and ghost-note preparation. A failure is stored in the affected image state and shown as a plot-local diagnostic while coefficient, supplementary and comparison statistics continue. The renderer handles that saved preview failure through the existing terminal diagnostic-image path; renderer-only exceptions are also contained. Failed main and comparison explanations are replaced, and the next valid run clears the diagnostic and regenerates the image. Existing label keys, catalogs, retained stores and option/result identifiers are unchanged.

Focused package tests passed **684 assertions**, including the original LM recovery test. New regressions exercise repeated valid → stale → valid GLM layouts with comparison visible/hidden, independent main visibility, Gaussian/explicit Binomial/Automatic families, common-sample omissions, exact preservation of numerical tables and predictions, actual diagnostic PNGs and state clearing. LM tests separately inject preview, renderer-only and comparison label-preparation errors, assert retained coefficients/comparisons/labels, and recover in the same analysis. Separate probes confirm genuine fitting and inference exceptions are not swallowed by the layout guard.

Native-handler/protobuf/restoration tests passed **606 assertions**, including 25 new assertions for a real stale-layout saved-options message and LM saved-label persistence through preview failure and reopen. Existing family, independent-display, label-editor and restored-controls checks pass. Tests use the current saved-option protocol and existing migration versions; no new migration is introduced.

Four independent representative captures (LM, Gaussian GLM, explicit Binomial and Automatic) are `identical()` to Stage 11A for coefficient/comparison tables, fitted coefficients and covariance matrices, fitted values and row identities, both plots' built coordinate data, and reference-panel ghost metadata. Fixtures include interactions, quadratics, panels and common-sample omissions. No prediction, inference, event-encoding or valid-plot geometry code changed, and no visual baseline was approved or regenerated.

The module was built and installed from the existing desktop caches without refreshing dependencies. The current source fingerprint, build receipt and installed metadata match `68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`; independent checks confirm archive and installed-payload hashes. Local evidence uses `.jamovi-dev/stage11b-focused-final*`, `stage11b-native*`, `stage11b-invariance-*`, `stage11b-baseline.rds`, `stage11b-current.rds` and `stage11b-install.log`.

Live jamovi **2.7.41** used one disposable 120-row review document. The user opened it after automation failed to enter a path reliably in the macOS file picker. Its saved GLM comparison x (`group`) was outside both fitted predictor sets; its LM main plot duplicated `x` as the x and grouping roles. To distinguish cached fixture output from native execution, the review was reopened from the original settings and the first x value was changed from -2 to -1.95 before opening either options pane. Both analyses recalculated: the displayed intercepts changed from 0.486 to 0.485 (GLM) and 0.152 to 0.151 (LM), while the respective plot diagnostics and valid comparison tables remained visible. Opening the GLM controls normalized the stale comparison axis to `x`; its comparison curves and normal guide returned. Removing the LM grouping conflict restored the main panelled plot and removed its diagnostic, with the updated coefficients and comparison results retained. Both recovered plots were visually inspected. GLM comparison visibility was toggled independently, including comparison-only output with its main image hidden; the estimates and likelihood statistics stayed available. The disposable edits were discarded and the review window closed; unrelated windows were untouched.

The live LM case is a controlled display-layout failure. Deliberately injected label-preview and renderer exceptions, stale-layout recovery with comparison hidden, and protocol label persistence are R6/native test evidence, not claimed live GUI observations. No installed error-injection hook was added. The comprehensive GUI campaign and actual-host JASP compatibility requirements remain outstanding as documented above.

### Final package and visual baseline

The final full run used a fresh source export with the task changes over `21e57176`, including all 166 committed SVG files at startup. Its log and structured results are `.jamovi-dev/stage11b-final*`, with source at `stage11b-final-source`. An earlier full run was superseded when the existing assertion requiring the comparison helper to throw for a stale axis was updated for the corrected contract: retain fits/statistics and raise the layout error from the plot helper. Only that related assertion was revised; the unrelated historical stale assertions were left intact.

| Check | Final result |
| --- | --- |
| Full package suite | **23,767 passed, 15 failed assertions, 1 error, 0 testthat warnings, 0 skips**, across 796 test cases in about 14 minutes 44 seconds. |
| Stage 11A comparison | Baseline: 23,253 passed, 15 failed assertions and 2 errors. The LM preview error is resolved and its test now completes. The 514 additional passes comprise 505 new package assertions, five assertions reached after the LM correction, and four net additional assertions in the revised GLM layout-contract test. The GLM defect was originally established by an R6 probe, rather than a failing baseline assertion. |
| Remaining failed assertions | Twelve stale GLM method-note/independent-visibility assertions at `test-jamovi-generalized-comparison.R:68,70`; two stale Mixed image-path assertions at `test-jamovi-result-lifecycle.R:76`; one strict inventory assertion for the 26 tracked SVG artifacts. |
| Remaining error | The stale GLM table-note assertion at `test-jamovi-results-presentation.R:92` still expects a removed table-level note instead of the native cell footnotes. No additional failures or errors were found. |
| Visual regression | **140/140 approved comparisons pass**, with no skipped or failed SVG comparison. All 140 approved files remain byte-identical in the export. All 166 repository SVG files are unchanged. As in Stage 11A, testthat removed exactly the 26 unused artifacts from the disposable export during final cleanup; the repository copies remain preserved. |

The original LM recovery file now passes all 179 assertions; the four new package cases pass 505. The final full run also passes the revised GLM layout-contract case and the existing family-specific predictions, intervals, common-sample and numerical checks; its unrelated reporting assertions still fail as listed. `git diff --check` passes. The complete laptop native audit's 42 classified failures remain historical release work; this stage ran the relevant 606-assertion desktop selection rather than repeating that full audit or repairing its unrelated expectations. Next address verified stale reporting/lifecycle and portability expectations, repository SVG hygiene and E2E transitions/derived coverage in their own stages, then rerun the release gates and complete the comprehensive GUI and JASP campaigns.


## Stage 11B.2 — Test contracts, portability and repository hygiene

Completed 2026-11-24, starting from `ba5d76e1` on `ggplot-objects`. Production R/JS/YAML, model calculations, saved option/result identifiers and the approved visual references are unchanged.

- GLM comparison tests now require the concise likelihood-ratio table note, including the negative-binomial size qualification, and verify independent main/comparison image visibility. Explicit comparison hiding leaves the main output and statistics available; numerical tables remain exactly equal through toggles. Existing independent likelihood, coefficient, common-sample and prediction checks remain. Native legacy saved-visibility tests continue to exercise omitted revisions and explicit current preferences.
- Both Mixed image reset paths now require cleared state and paths. A new real-PNG lifecycle case renders both valid plots, invalidates the outcome, verifies that invalid/hidden outputs cannot create stale images, and recovers all four independent visibility combinations while preserving fixed-effect and comparison tables.
- GLM reporting tests inspect native SE/lower/upper cell footnotes for raw-coefficient uncertainty, t-reference residual df and negative-binomial estimated-size qualifications. They also check IRT predictor conditioning, slope interpretation, threshold units and marginal-averaging cells. Previously unreachable generic-note assertions were replaced with these positive cell checks. Existing full-precision confidence-limit tests remain, and SE checks retain the established Gaussian three-decimal presentation. Hidden and empty tables must clear notes/footnotes; populated numerical tables survive hide/show exactly. The desktop jmvcore dataframe exporter cannot export some empty tables, so empty-state assertions use native row counts and notes rather than requesting an empty `asDF`.
- Native Mixed fixed-effect p columns retain identifier `p` but serialize as hidden. A separate nested-model fixture independently calculates the ordinary ML likelihood-ratio p-value and verifies the comparison p column's independent toggle. Current Mixed output revision is 2. A revision-1 migration fixture copies legacy shared settings once, then preserves divergent axes/panels, prediction types, cluster counts, label arrays/stores and retained preferences through two further real-protobuf reopen/migration cycles. Numeric revision value is checked across protobuf integer/double storage.
- Only the independent forest boundary oracle receives a floating-point tolerance: sorted numeric probabilities must equal 0 and 1 within `1e-14`, covering the laptop's `1 - 2.22e-16` result. The tapply array is compared by its numeric values, retaining the former set assertion's intent. Oracle probabilities also have a tight range check. All three public prediction comparisons keep their existing independent predictions and `1e-10` tolerance; no unrelated tolerance or production calculation changes.

### Exact artifact retirement

The 26 tracked SVG paths listed below were verified to be outside the 140-reference inventory. Their original bytes were copied and hash-verified under ignored `.jamovi-dev/unapproved-svg-artifacts/`, preserving the relative paths below. `git rm --cached` untracked them; the copies in the active `_snaps` directory were then removed so strict inventory checks see only approved references. Exact-path ignore rules follow the existing approved-SVG exception, preventing these legacy outputs from returning as untracked release candidates without broadly ignoring legitimate reference SVGs. The root `.DS_Store` was also untracked, retained in place and ignored. Both unrelated development `.DS_Store` files retain their original hashes.

```text
tests/testthat/_snaps/testcompare_fits/compare-fits-where-listwise-deletion-causes-change-in-levels.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-glm.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-labels-breaks.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-loglink.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-many-vars-and-polynomial-v2.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-many-vars-and-polynomial.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-mixed-models-and-re-t.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-mixed-models.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-one-model.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-polr.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-rf.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-rlm.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-rpart-categorical.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-rpart-numeric.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-strong-interaction.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-tibbles.svg
tests/testthat/_snaps/testcompare_fits/compare-fits-with-two-glms.svg
tests/testthat/_snaps/testcompare_fits/compare-interaction-vs-me.svg
tests/testthat/_snaps/testflexplot_unconventional/association-plot.svg
tests/testthat/_snaps/testflexplot_unconventional/paneled-association-plot.svg
tests/testthat/_snaps/testpartial_residual_plots/partial-residual-plot-with-formula-term.svg
tests/testthat/_snaps/testpartial_residual_plots/partial-residual-plot-with-one-variable.svg
tests/testthat/_snaps/testpartial_residual_plots/partial-residual-plot-with-two-variables.svg
tests/testthat/_snaps/testpartial_residual_plots/partial-residual-with-interaction-specified-backward.svg
tests/testthat/_snaps/testpartial_residual_plots/prp-with-no-added-term-argument-specified.svg
tests/testthat/_snaps/testvisualize_mixed/mixed-old-error.svg
.DS_Store
```

The preservation manifest and approved-reference hashes are recorded locally in `.jamovi-dev/stage11b2-artifacts.json`. Ignore-rule validation confirms that precisely the 26 retired SVG paths and Finder metadata are ignored, while all 140 approved SVG paths remain eligible for tracking. This is repository hygiene; no reference SVG was regenerated or approved, and no E2E inventory or scenario manifest was updated.

### Native validation and remaining Stage 11C gates

The corrected focused package selection passes **1,817 assertions**, and the relevant native/protobuf/restoration selection passes **648**, with zero failures, errors, skips or testthat warnings. The complete desktop native suite finishes at **4,609 passed, 29 failed assertions, 0 errors, 0 testthat warnings and 0 skips**. Every failure is in `dev/jamovi/tests/test-e2e-design.R`; none is in the corrected p-column, revision, restoration or visibility tests. The existing large Mixed image-state advisories remain outside testthat warning counts.

| Deferred E2E gate | Failures | Disposition |
| --- | ---: | --- |
| Checked-in source inventory differs from current definitions/results/test metadata | 1 | Stage 11C: update the scenario transitions and derived-state mapping before reviewing regenerated inventory. |
| Options lack scenario coverage | 27 | Stage 11C: 5 LM, 9 GLM and 13 Mixed options listed below; preserve the existing coverage requirement. |
| Derived `coverage.csv` differs | 1 | Stage 11C: stale option/scenario metadata, not a model calculation change. Do not replace it without completing the coverage mapping. |

Uncovered option identifiers are:

- LM: `comparisonGraphic`, `comparisonStatistics`, `modifyPlotLabels`, `modifyComparisonPlotLabels`, `ghostLines`.
- GLM: `automaticFamily`, `automaticFamilyOutcome`, `comparisonGraphic`, `comparisonStatistics`, `comparisonSe`, `comparisonPlotStyle`, `comparisonPlotScale`, `modifyPlotLabels`, `modifyComparisonPlotLabels`. The two Automatic fields require observations of derived state rather than direct user edits.
- Mixed: `comparisonX`, `comparisonPanels`, `comparisonGroup`, `comparisonPredictionType`, `comparisonClusters`, `comparisonPlotLabels`, `comparisonPlotLabelStore`, `estimates`, `comparisonGraphic`, `comparisonStatistics`, `modifyPlotLabels`, `modifyComparisonPlotLabels`, `ghostLines`.

All nine other fixture CSVs match byte for byte on the desktop, including `primary.csv`, `common_sample.csv` and `invalid.csv`, which had numerical spelling differences on the laptop. Fixture RDS and numerical reference checks also pass. Thus the laptop's three numerical CSV reproducibility failures do not recur here; no CSV, fixture, tolerance or E2E source was changed to obtain that result. The remaining 29 assertions are the already classified E2E inventory/coverage debt, not newly discovered implementation defects. No checked-in inventory or scenario matrix was regenerated or weakened. Local native evidence is `.jamovi-dev/stage11b2-native-focused-final*` and `stage11b2-native-all*`.

Additional investigation reproduced an existing desktop development-harness limitation against the unchanged Stage 11B.1 source: after Binomial → Poisson, `jmvcore` 2.6.3's `asDF` export of now-empty IRT/probability tables raises `invalid 'row.names' length`. Both native tables have zero rows, are hidden and have no table notes. A fresh empty table exports successfully; the issue concerns exporting a table after its populated state is cleared. This is why the corrected tests inspect native empty-state counts/notes and reserve dataframe equality for populated tables. No model, inference or displayed-result defect was found, and no dependency or production workaround was introduced. The baseline probe is retained locally as `.jamovi-dev/stage11b2-empty-export-probe-final.log`; any dataframe-export follow-up belongs with the development harness/dependency compatibility work.

### Final package baseline and scope review

The final clean source export (`.jamovi-dev/stage11b2-final-source`) contains exactly the 140 approved SVG references and excludes the untracked Finder metadata. The full package suite finishes with **24,504 passed, 0 failed assertions, 0 errors, 0 testthat warnings and 0 skips**, across 797 test cases in about 16 minutes 14 seconds. Stage 11B.1 was 23,767 passed / 15 failed assertions / 1 error. All 16 unsuccessful checks are now resolved; the 737 additional passes include their corrected assertions and new or previously unreachable checks. The focused corrected files account for the entire count difference; unchanged package tests retain their prior results. Logs and structured results are `.jamovi-dev/stage11b2-focused-final*` and `stage11b2-full*`.

All **140/140 approved visual comparisons have recorded successful expectations**, with no skipped or failed comparison. Strict inventory validation passes. Post-run hashes confirm all approved files are byte-identical in both the working tree and clean export; the 26 retired local copies and all three local Finder files also retain their original hashes. Review of the Git index confirms exactly 27 intended removals (the listed 26 SVGs plus root `.DS_Store`) and all 140 approved references still tracked. `git diff --check` passes.

No production source, numerical calculations, dependency versions, checked-in E2E artifacts or scenario files were changed. The build-input fingerprint remains Stage 11B.1's `68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`; no module rebuild or new GUI campaign was needed for this test/hygiene stage. No new modeling implementation defect was found. The empty-after-populated dataframe-export limitation above is recorded separately, not hidden by a numerical tolerance change. Stage 11C must address the 29 E2E gates by updating actual transitions and derived-state observations before regenerating inventory/coverage. The comprehensive live GUI campaign, isolated built-package release checks and actual-host JASP compatibility still remain release requirements.


## Stage 11C — Reconciled E2E definitions and validation metadata

Completed 2026-11-24 from `55363abd` on `ggplot-objects`. The 29 deferred native
assertions are resolved by real scenario contracts before metadata regeneration,
not exclusions. See [all 27 option mappings](e2e/STAGE-11C-COVERAGE.md),
[the Stage 11D plan](e2e/STAGE-11D-PLAN.md) and
[structured validation results](e2e/stage11c-validation.json).

The final inventory represents all four current definitions and all **150 options**
(17 Flexplot / 40 LM / 45 GLM / 48 Mixed). Every option retains a planned action
or explicit indirect contract. Blanket coverage of data, migration markers,
comparison capability and stores was replaced with named import, derived-state,
actual saved-protobuf restoration or committed-row/store checkpoints. Hidden
options cannot be submitted as native edits. Public changes must match expected
option state, and result names must exist in the current schemas. Removing the
real transition removes its coverage; negative tests enforce this requirement.

The matrix grows from **73 scenarios / 236 transitions to 77 / 267**, with
**156 unchanged independent fitted-reference keys**. Additions are LM-17 legacy
saved state and fitted magnet capability, GLM-24 Automatic/manual/rapid metadata
and legacy Gaussian, MM-19 independent main/comparison settings/modes/labels and
MM-20 saved shared-to-independent migration. Existing IDs, datasets and independent
formula specifications are preserved. Native interaction/polynomial gates are
explicit rather than relying on inaccessible term destinations. LM-11, LM-16,
GLM-23 and MM-19 cover independent outputs/editors and retained text. MM-11
explicitly selects comparison CAS and requires directional ghost evidence.
MM-15 retains plot-local failure/recovery with intact fits and other output.
LM-15 restores a retained ordinary grouping preference instead of pretending its
unavailable control is editable. MM-04 legacy includeCI transitions restore
protobuf input, without reintroducing a removed checkbox or fixed-effect p output.

Automatic's inferred family/outcome are saved read-only observations tied to real
outcome selection, Automatic control state, fitted family/link/event coding and
independent base-R fits. Delayed stale-reply rejection requires request identities
and controlled live reply evidence; without them it remains blocked. Legacy
source messages are decoded using installed actual protobuf types; native tests
verify one-time output/label migration, retained unavailable label rows,
integer/double numeric representations and repeated serialization. Independent
Mixed transitions compare the intended REML Model 1 coefficients/covariance with
unchanged MM-07/1 references through mode, cluster, ghost and visibility changes.

The harness requires explicit native UI state and evidence-backed observations.
Missing reviews are blocked; incorrect observations fail; reconstructed R6
provenance cannot establish GUI coverage. Restoration needs the original saved
input options, file/hash and actual host open. Comparison-only visible images
are now inspected even with the main graphic hidden. Hidden estimates are
explicitly recorded as not numerically inspected, then re-enabled for independent
checks. GLM live-table validation recognizes existing SE identifiers/rounding;
full-precision confidence-limit checks and stored numerical tolerances remain.
These correct validation semantics without changing production output.

Only `inventory.json`, `coverage.csv` and `scenario-index.csv` were regenerated in
place, using the deterministic generator's metadata-only route. Tests regenerate
numerical references exclusively in temporary directories for comparison. All
**13 protected non-metadata fixture/reference/schema/provenance files and 140
approved SVGs remain byte-identical** to the starting commit. Existing result
identities/schemas and build inputs are unchanged; fingerprint remains
`68964d65afd6f88cbf4697301d09edc4d32412ad773ddcb1298cd965fb317550`. No module rebuild, dependency change, production/statistical
change, JASP modification or snapshot approval occurred.

### Final desktop validation

| Check | Passed | Failures / errors / testthat warnings / skips |
| --- | ---: | --- |
| Focused E2E design, numerical references, evidence validator and native scenario replay | 882 (32 cases) | 0 / 0 / 0 / 0 |
| Full native integration, frozen clean source export | 4,837 (92 cases) | 0 / 0 / 0 / 0 |
| Full package, clean source export | 24,504 (797 cases) | 0 / 0 / 0 / 0 |
| Approved exact SVG expectations in the full package run | 140 / 140 | None missing, failed, skipped or regenerated |
| Strict metadata/coverage and original reference-key checks | 150 options / 77 scenarios / 156 reference keys | No unmapped current option |

Full native elapsed 224.2 seconds; full package elapsed
1038.0 seconds. Runs use the existing desktop libraries,
NOT_CRAN=true, no snapshot candidates, null PDF device and unlimited test-failure
collection, with jamovi app libraries appended after system R. The approved
visual environment remains ARM64 macOS / R 4.5.0 / ggplot2 4.0.3 / vdiffr 1.0.8.
The full package assertion total is unchanged from Stage 11B.2. Native changes
resolve all 29 earlier failures and add positive/negative evidence-contract,
restoration and independent-fit checks. Actual successful expectations are matched
to each of the 140 approved references, with post-run hashes checked in the
working tree and clean source. `git diff --check` passes. Local detailed logs,
RDS results, summaries and protected hashes are ignored `.jamovi-dev/stage11c-*`.
The installed-testthat R-build startup advisory and pre-existing large Mixed-state
messages are separate from testthat warning counts.

### Findings and remaining release gates

- **Genuine implementation defects:** no additional modeling defect found. The
  GLM layout isolation and LM label-preview exceptions remain corrected by
  Stage 11B.1; no production repair was added here.
- **Stale validation:** the prior 1 inventory / 27 option / 1 coverage-CSV failures
  are resolved. Current planned-option coverage has zero gaps; no former scenario
  or numerical reference was removed to achieve this.
- **Environment-dependent limitations:** the desktop matches the approved renderer.
  Historical laptop spelling/rendering results are not new failures here. Keep
  the previously documented empty-after-populated jmvcore asDF exporter limitation
  separate; it was neither changed nor reclassified as a modeling defect.
- **Outstanding GUI:** zero new live GUI executions or passes. The 77 defined
  scenarios require 267 transitions and 77 final host reopen captures. Native
  component/replay tests do not establish full live scenario execution. The plan
  has **39 P0 / 38 P1** scenarios; historical pilot results remain historical.
  Secondary-monitor/focus targeting, actual files/reopens, restored independent
  labels and plots, source/destination ghost coordinates and controlled stale
  replies need fresh evidence. A blocked P0 remains a release blocker.
- **Outstanding release/JASP:** run isolated built-package checks and test this
  exact build in the intended JASP host(s), including dependencies/native linkage,
  four menu entries, option transfer, tables/plots, invalid-input recovery and
  real .jasp save/reopen/edit. Existing source-level JASP tests are not host proof.

Recommended sequence: run the Stage 11D P0 preflight/recovery and independent-output
batches, then migrations/family/ghosts and remaining P0; execute/disposition P1.
File any new product defect separately with captured reproduction before repair.
Complete isolated built-package and actual-host JASP gates before release approval.
Stage 11C completes validation-framework reconciliation, not release sign-off.


## Stage 11D.2 — desktop pilot corrections and current baseline

Completed on 2026-11-25 from `9e0e39a9`; full detail and local evidence provenance
are in the [correction report](e2e/STAGE-11D2-CORRECTIONS.md),
[ledger](e2e/stage11d2-ledger.json) and
[evidence index](e2e/stage11d2-evidence.json).

- **Genuine implementation defect corrected:** Mixed Models' main rendering error
  now appears in the existing adjacent explanation in actual jamovi 2.7.41.
  Late main/comparison exceptions explicitly clear retained resource paths.
  Both fit tables, valid other visualizations and ML comparison statistics survive;
  population/layout recovery and saved-analysis reopening pass. No fitting or
  inference calculations, schemas, identifiers, host CSS/code or dependencies changed.
- **Stale expectations corrected:** LM-15 retains its intentionally unsupported
  comparison group while verifying the warning, supported panels, unaffected
  comparison geometry and numerics. GLM-20 clears stale x/color roles and old
  output on empty fitted terms, then automatically recovers x when z returns.
  Companion-note verification now requires the matching errored image, no stale
  resource, current visible note and other intact results; negative tests remain strict.
- **Host/environment distinctions:** native rename saves a literal backtick but
  real reopening normalizes it to underscore. Only explicit primary-fixture/
  jamovi-2.7.41 mapping is allowed; typed data/factor checks remain exact.
  The development fixture writer now uses matching double binary and Decimal
  metadata for whole-valued doubles; malformed preliminary inputs were rejected,
  not waived. Original deterministic artifacts are untouched. The approved ARM64
  R 4.5.0 / ggplot2 4.0.3 / vdiffr 1.0.8 environment still matches. Monitor placement
  is separately unconfirmed, with safe disposable ownership mandatory. An initial
  bridge outage needed one human open; subsequent native getApp/Recent reopens worked.
- **Current GUI evidence:** four affected scenarios pass 13 declared transitions,
  four actual host reopens and four subsequent edits; three proportionate smoke
  checks and one supplementary main-error isolation pass bring the total to
  **25 passed / 0 failed / 0 blocked**. Actual saved numerical output agrees with
  independent references; the FP regression line agrees at five native image
  coordinates within 0.70 pixels. Smoke checks do not complete the other three
  scenarios' entire current-build matrices. All remaining 70 scenarios are unexecuted.
- **Outstanding release/JASP:** comprehensive P0/P1 GUI acceptance, isolated
  built-package checks and intended actual-host JASP dependency/linkage, menu,
  option-transfer, tables/plots, invalid-input recovery and .jasp save/reopen/edit
  checks remain release blockers. No JASP-host acceptance is claimed.

The final installed and running 0.27.0 build is
`54081947f58fe59e1543ca1c1e21f3828ee34464c719ee23ba84ac7808c42d63`, verified
against the archive/payload receipt and the observed native server descriptor.
The complete package run passed **24,546 assertions / 799 cases**; the complete
native run with final fixture correction passed **4,925 / 98**. Both have zero
failures, errors, testthat warnings or skips. All **140 exact approved SVG checks**
passed; all four UI definitions and source boundaries pass. The package increase
of 42 assertions/two cases and native increase of 88/six cases are regression
coverage over Stage 11C, without changed statistical baselines. The full native
suite was repeated after the development-only fixture correction; package source
and packaged tests were unchanged by that last correction.

All 156 reference keys, all 16 fixture/metadata files, 140 SVGs and 416 indexed
historical local evidence files are preserved. Stage 11D.1's original ledger is
unchanged at 26/7/8; a separate provenance-linked monitor-only reassessment is
34/7/0 and does not substitute for current-build validation.

Recommended sequence: resume the established P0 batches with strict ownership,
verified build, narrow import policy and real reopen/edit evidence; execute and
disposition the rest of P0/P1, then isolated package checks and actual-host JASP.
Stage 11D.2 resolves the pilot's correction gates and makes that process ready;
it does not authorize starting the remaining 70 here or approve release.


## Stage 11D.3 — independent outputs and labels, strict GUI findings

Executed 2026-11-25 from `1fe5c7b2`, actual jamovi 2.7.41, unchanged installed
0.27.0 fingerprint `54081947f58fe59e1543ca1c1e21f3828ee34464c719ee23ba84ac7808c42d63`.
The [report](e2e/STAGE-11D3-INDEPENDENT-PLOTS.md),
[ledger](e2e/stage11d3-ledger.json) and [index](e2e/stage11d3-evidence.json)
record **23 passed / 3 failed / 1 blocked / 13 unexecuted** of 40 planned checks.
LM-16 alone completes full acceptance in this batch. LM-11 completes its native
round trip but fails one contract; GLM-23 and MM-19 stop with findings and have no
final reopen/edit passes. Original ledgers and all approved artifacts are unchanged.

- **Implementation capability gap:** MM-19's enabled generated editors lack Plot
  title rows. Required comparison-title editing cannot be performed; step 2 fails
  and later transitions are unexecuted. Read-only inspection confirms the legacy
  unscoped catalog lacks those roles. No production repair was attempted.
- **Contract decisions outstanding:** LM-11/6 requires an explanation absent in
  the valid ordinary comparison state. GLM-23/8 requires titles to persist across
  a raw/overlay context change; the earlier title remains stored under its old
  meaning key while the current row/image is untitled. Neither was waived or
  repaired. Distinguish context-specific retained storage from lost labels.
- **Evidence/operational blocker:** GLM-23/5's native screenshot and copied saved
  image disagree on the main title despite completed saved status. Save/capture
  synchronization versus cached-resource serialization needs investigation. Direct
  inspection disproves the initial suspicion that step 6 removed the title: its
  actual saved PNG contains it. Do not classify this as a confirmed product defect.
  Initial in-flight/optimistic probes remain excluded or superseded, not deleted.
- **Numerical/graphical observations:** checked LM/GLM estimates, uncertainty and
  comparison statistics match independent fits. LM reference ghosts originate in
  low without duplicating its source curve; GLM's nine probability comparison
  coordinates pass within 1.663 pixels. Mixed's initial requested REML fixed tables
  match within `5e-16`, independent ML comparison statistics agree, and 24 native
  population/conditional coordinates pass within 2.453 pixels. No remaining MM-19
  CAS/ghost or final restoration behavior is inferred from step 1.
- **Environment and baseline:** ownership verified, monitor placement unconfirmed
  operationally; no human assistance needed. Owned document saved/closed. No
  production/test/harness/manifest changes or complete-suite reruns; inherited
  **24,546 package / 4,925 native / 140 approved visuals** remain the baseline.
  All 162 protected files and both previous indexed evidence collections remain
  unchanged, as do 156 original numerical keys. No visual approval/regeneration.
- **Outstanding GUI/release/JASP:** four of 39 P0 have full current-build acceptance;
  35 require acceptance, including three smoke-only and this batch's three
  unsuccessful scenarios. The other 66 scenarios remain unlaunched. Comprehensive
  P0/P1 completion, isolated built-package validation and actual-host JASP menu,
  dependency/linkage, option-transfer, output, error recovery and .jasp save/reopen/
  edit remain release blockers. No JASP or release-package work began here.

Recommended sequence: resolve the Mixed title gap and explicit explanation/title
contracts, investigate settled-save evidence, rerun the affected native scenarios
through host reopen/edit, then resume prioritized P0/P1 and the separate package/
JASP release gates. This is an evidence batch with unresolved acceptance findings.

## Stage 12B — licensing and distribution investigation (2026-11-27)

Investigation of `e2554acea8c8e692dd44c2d1c18886178eedbc6a` on `ggplot-objects`.
This section supersedes the initial submission-audit classifications where stated;
all Stage 11 reports/ledgers remain historical evidence for their original builds.
No production code, dependency declaration, license, option, statistical decision,
fixture, baseline, branch, tag or version was changed. No install, live GUI session,
JASP compatibility campaign, broad regression run, commit or push was performed.

### Executive disposition

- **Confirmed submission corrections:** register demonstrative jamovi datasets;
  document all four analyses; complete/correct module and analysis descriptions.
  NEWS also needs the jamovi changes and the intentional LM pairwise-CI change,
  although NEWS is our release-documentation safeguard, not an explicit form rule.
- **Confirmed functional gap:** Mixed Models still does not generate native Plot
  title/subtitle editor rows (MM-19). Later work honors supplied title entries but
  does not generate the missing controls. This requires a small implementation
  correction if the existing title-editing contract is retained.
- **Licensing remains an unresolved distribution gate, not an established legal
  violation.** GPL-2-only/GPL-3 terms conflict for a combined work; actual source
  inspection found no broader grant for cowplot/party. But Flexplot already has a
  GPL-2-or-later JASP declaration, third-party rights need reconciliation, and
  shipping independent tools is not automatically the same as linking them.
  A one-line DESCRIPTION change cannot be declared sufficient.
- **Downgraded/closed:** tracked generated R headers and `00jmv.R` should remain;
  unavailable JASP Suggests are not proven hard build failures; old pilot defects
  fixed and actually verified in Stage 11D.2 stay closed. Unknown monitor placement,
  native spacing and historical cached bibliography callouts are not new defects.
- **Verification still needed:** settled-save GLM title evidence and targeted host
  acceptance for the affected independent-output paths. A final consolidated
  regression run after the manual-review changes has not occurred. Neither the
  77-scenario campaign nor eight local platform builds is an explicit jamovi
  submission requirement; those are additional release safeguards.

### Evidence basis and exact dependency versions

The installed module receipt identifies production fingerprint
`219949d839c01b75e28d76537351c86910e17a3708e4fafb62554f495b104dab`, archive SHA-256
`7a83127a3d966854f8b0d04647ad7ffc5b2310f173dcfa65ba5b15192bb7dcdb` and payload
`0c08a3d7748160a58d38e3b2dc49cb2e54b65b47db7c65490c608567a174725a`.
The module's R library and jamovi 2.7.41's `modules/jmv/R` were inspected, rather
than substituting the ordinary system R library. In particular, system cowplot
1.2.0 and reformulas 0.4.4 are **not** the versions supplied to this module by
that jamovi installation.

The installed/compiler-cache DESCRIPTION records match the following exact CRAN
source releases. All seven source archives were downloaded and extracted only
under `/tmp/flexplot-stage12b-sources/`. Their R/C/header source notices, package
metadata, root license/COPYING files if present, and upstream information were
examined. None of these seven CRAN source archives contains a package LICENSE or
COPYING file. This absence is not itself a defect: R standard licenses can be
referenced by name. Upstream ggsci has a GPLv3 `LICENSE.md`, and bookdown a GPLv3
`LICENSE.txt`; boilerplate instructions at the end of a standard license are not
an independently applied “or later” grant. No hidden GPL-2-or-later grant was
located in cowplot/party source comments or upstream pages.

| Package and exact runtime release | Effective role and why included | License evidence and conclusion |
| --- | --- | --- |
| **ggsci 3.2.0**, module-bundled | Direct declared Import and namespace import. Its journal palettes are used by `R/flexplot_jasp2.R` (NPG/AAAS/Lancet/JCO/Tron); this is existing JASP functionality, not a demonstrated need of the four jamovi adapters. The compiler nevertheless installs every direct Import not supplied by jamovi. | DESCRIPTION: `GPL (>= 3)`. `R/utils.R` specifically attributes incorporated Shiny 1.8.0 helpers and identifies GPLv3. Upstream LICENSE is GPLv3. **GPL-3-or-later package declaration; no GPL-2 permission found.** |
| **reformulas 0.4.1**, supplied by jamovi's jmv library, not copied into this .jmo | Direct runtime Import, also on the lme4 dependency path. Flexplot calls `nobars()`/`findbars()` in shared mixed-model estimates and CAS (`R/helper_estimates.R`, `R/plot_cas.R`). The compiler's snapshot marks it included in jamovi. | DESCRIPTION: `GPL-3`; no separate source grant found. Upstream retains GPL-3. Treat as **GPL-3-only on available evidence**, not GPL-2-or-later. Being host-supplied does not automatically exempt an actual dependency from licensing analysis. |
| **cowplot 1.1.3**, supplied by jamovi's jmv library | Direct runtime Import. `plot_grid()` assembles public R model visualizations/diagnostics and several JASP analysis plots (`R/visualize.R`, `R/visualize.glm.R`, `R/jasp_common.R`, JASP adapters). Existing compiler snapshot supplies it from jamovi. | DESCRIPTION and [upstream website](https://wilkelab.org/cowplot/) identify GPL-2. No LICENSE/COPYING or “or later” source notice found in the exact archive; upstream tree likewise has no separate grant. **GPL-2-only is the defensible working reading, pending rights-holder clarification.** |
| **party 1.3-18**, module-bundled | Direct runtime Import for public `RandomForest`/conditional-inference forest support, including `estimates.RandomForest()`/`party::varimp()` and prediction adapters. Not required to fit the four jamovi lm/glm/lmer analyses, but preserving R functionality requires preserving this support. Not in the host-included snapshot list, so compiler installs it. | DESCRIPTION and [project website](https://party.R-forge.R-project.org/) identify GPL-2. R/C/header inspection found no broader applied grant or separate license file. **GPL-2-only on available evidence**, not proven GPL-2-or-later. |
| **assertthat 0.2.1**, module-bundled | Transitive documentation dependency: Flexplot Suggests `papaja` → `rmdfiltr 0.1.5` → assertthat. No direct Flexplot analysis call found. | DESCRIPTION GPL-3; no source override/separate notice located. Upstream metadata agrees. **GPL-3-only working reading.** It is not evidence of runtime linking merely because it is present in the archive. |
| **bookdown 0.43**, module-bundled | Transitive documentation dependency: Flexplot Suggests `papaja 0.1.3` → bookdown. Vignette bibliography references it. The compiler treats the direct Suggest as an install target and resolves its hard dependencies. | DESCRIPTION, README and package documentation identify GPL-3; upstream LICENSE is standard GPLv3. Bundled CSS/JS/font resources also have their own notices (including MIT/Apache/OFL); preserve those when distributed. **GPL-3-only package declaration**, no package-specific later-version grant found. |
| **clipr 0.8.0**, module-bundled | Transitive development/documentation dependency: Flexplot Suggests `tidyverse 2.0.0` → `reprex 2.1.1` and `readr 2.1.5` → clipr (also via haven/readr). No Flexplot analysis call found. | DESCRIPTION/upstream identify GPL-3; no broader source notice found. **GPL-3-only working reading.** Clipboard/reprex functionality is not used by the four jamovi analyses. |

Source archives and SHA-256 (sufficient to distinguish the investigated releases):

| Source | SHA-256 |
| --- | --- |
| [ggsci 3.2.0](https://cran.r-project.org/src/contrib/Archive/ggsci/ggsci_3.2.0.tar.gz) | `41d8ed4c01c3740028bdf2ba9c5550f1142061e4a40c93b1d2160719c59c3c4a` |
| [reformulas 0.4.1](https://cran.r-project.org/src/contrib/Archive/reformulas/reformulas_0.4.1.tar.gz) | `60c585ef8791d3f3f8d0c6eeac83fabcf1f21960a6ad1abd2b756603c603f0de` |
| [cowplot 1.1.3](https://cran.r-project.org/src/contrib/Archive/cowplot/cowplot_1.1.3.tar.gz) | `8756971af5c50381cf00ec7ed622fd5cf3d70f534bdfa3ebadd157b5aef5b273` |
| [party 1.3-18](https://cran.r-project.org/src/contrib/Archive/party/party_1.3-18.tar.gz) | `1ef77413a27897f8f884ea5d87cb87a0ce8f3169c2baaabde03aace0409956a7` |
| [assertthat 0.2.1](https://cran.r-project.org/src/contrib/assertthat_0.2.1.tar.gz) | `85cf7fcc4753a8c86da9a6f454e46c2a58ffc70c4f47cac4d3e3bcefda2a9e9f` |
| [bookdown 0.43](https://cran.r-project.org/src/contrib/Archive/bookdown/bookdown_0.43.tar.gz) | `911a207c7ab0ccd29245e245f45142b2f01bc5a70d1516425138b6643fff0be0` |
| [clipr 0.8.0](https://cran.r-project.org/src/contrib/Archive/clipr/clipr_0.8.0.tar.gz) | `32c2931992fbec9c31b71de3e27059f1cbb45b4b1f45fd42e0e8dbcec6de3be9` |

Upstream trees inspected on 2026-11-27: cowplot `b18d820d`, ggsci `37b74f85`,
reformulas `fb5338d6`, CRAN party mirror `9a3bb139`, assertthat `50dc4b0a`,
bookdown `0a38f2ca`, clipr `021c32e6`. These current trees corroborate upstream
information; they do not replace the exact-release archives above. This is an
investigation of the seven identified packages, not certification of every asset
or every transitive dependency's complete chain of title.

### Flexplot rights, compatibility and least disruptive resolution

**Existing grants conflict.** Root DESCRIPTION says GPL-2. There is no tracked
root LICENSE/COPYING, copyright inventory or contributor agreement. However,
`inst/DESCRIPTION.qml:14` already declares `GPL (>= 2)` for Visual Modeling, authored
by Dustin Fife in `8d650981` (2022-11-08). This is material evidence of a broader
licensing intention and cannot be ignored. It is not enough to conclude that all
R sources, later changes and third-party contributions were authorized under that
broader grant. Reconcile the notices and their intended scope with the maintainer.

Git history includes third-party changes by Joris Goosen, TimKDJ, Don van den Bergh,
Shun Wang and Tim Van Rillaer. In particular, `d969ae17` changes hundreds of lines
across R/QML adapters and shared helpers while DESCRIPTION remained GPL-2.
Other contributions include `1c7235fd`, `6cff7b45`, `5cfcd220`, `7fce8efa`.
Some are tiny fixes, but substantial contributions cannot be assumed owned by the
maintainer or freely relicensable. Git author identity alone is not legal ownership;
no CLA/assignment or universal later-version permission was located.

Incorporated-code concerns are also narrower and more concrete than a blanket
claim that all code is original:

- `R/geom_jitterd.R` explicitly says it adapts ggplot2's geom_jitter, and contains
  other ggplot2-derived position/stat structures. At its 2019 introduction
  (`c89fcef3`), [ggplot2 v3.2.1 DESCRIPTION](https://github.com/tidyverse/ggplot2/blob/v3.2.1/DESCRIPTION)
  said `GPL-2 | file LICENSE`; that LICENSE is the standard GPLv2 text. Current
  ggplot2 is MIT, but that alone does not retroactively establish the license of
  historical copied revisions. Identify the matching source revision and valid
  later grant for the retained portions before relying on MIT or GPLv3 permission.
- Stack Overflow-derived/credited helpers remain in `R/marginal_plot.R`
  (`extract_plot_method`), `R/partial_residual.R` (`keep_singles`) and
  `R/hidden_functions.R` (`fif`). Links identify 2016/2017 posts; at least `fif`
  closely follows the posted implementation. No separate permission is recorded.
  [Stack Overflow's policy](https://stackoverflow.com/help/licensing) assigns
  pre-2018-05-02 contributions CC BY-SA 3.0; later revisions can differ. Assess
  the actually copied revision, attribution, originality and any independent grant.
  A link alone is not proof of GPL relicensing permission. These are **potential
  rights/notice concerns**, not an adjudicated infringement finding. No helper
  was deleted, rewritten or reclassified as unneeded during this stage.

The [FSF compatibility explanation](https://www.gnu.org/licenses/gpl-faq.html#AllCompatibility)
distinguishes combining/linking code from merely placing independent programs
on the same medium. GPLv2-only and GPLv3 have no common license for a combined
work; GPLv2-or-later can select GPLv3. Thus:

1. **Confirmed:** conflicting declarations/rights questions need resolution, and
   the current evidence does not support an unconditional compliance sign-off.
2. **Conditional incompatibility:** if the directly imported packages and Flexplot
   form the combined work described in jamovi's distribution guidance, the current
   GPL-2-only versus GPL-3 terms cannot all be met. No exception was found.
3. **Not established:** the incidental inclusion of unused assertthat/bookdown/
   clipr by itself proves that Flexplot derives from or links those tools. Removing
   documentation baggage would reduce distribution obligations but cannot solve
   the direct ggsci/reformulas versus cowplot/party issue.
4. **Not established:** a change of Flexplot alone to GPL-3 or GPL (>= 2) cures
   external GPL-2-only rights. It cannot grant permissions for cowplot, party,
   historical ggplot2 copies or third-party Flexplot contributions.

**Recommended least disruptive path:** preserve the APIs, statistical decisions,
JASP adapters and dependency functionality; first obtain/document clarification of
Flexplot's existing GPL (>= 2) intention and authority over third-party portions,
and ask cowplot/party rights holders whether GPLv3-compatible use is authorized
for the exact distributed sources (or obtain an explicit compatible grant).
Once those points are resolved, harmonizing Flexplot's own notices to
**GPL (>= 2)** is the preferred conditional option: it follows its existing JASP
metadata, jamovi's recommendation and allows the GPLv3 choice where required.
This is a recommended path to a viable resolution, **not a claim that the needed
permissions already exist**. Public correspondence or a suitable licensing review
may be needed to resolve the exact combination boundary. No one was contacted.

Alternatives: (a) GPL-3 for Flexplot after the same contributor/external-rights
clearance; it sacrifices the GPLv2 option and does not avoid cowplot/party issues;
(b) retain GPL-2 and obtain GPLv2-compatible grants/exceptions for the relevant
GPLv3 dependencies and any incorporated material; this needs more external
permissions and is less likely to be a simple metadata correction; (c) narrowly
replace/reimplement a dependency only if permission routes fail, as a separately
approved change with behavior protection. No package split or architectural
separation is recommended for Stage 12C.

**JASP implication, licensing only:** the current [JASP desktop COPYING](https://github.com/jasp-stats/jasp-desktop/blob/development/COPYING.txt)
is AGPLv3, its engine has separate GPL notices, [jaspBase](https://github.com/jasp-stats/jaspBase/blob/master/DESCRIPTION)
declares GPL2+, and [jaspGraphs](https://github.com/jasp-stats/jaspGraphs/blob/master/DESCRIPTION)
declares unversioned GPL. GPLv3 has explicit AGPLv3 combination permission; GPL
(>= 2) permits selecting GPLv3. Therefore a valid broader Flexplot grant does not
in itself create an identified new JASP licensing barrier. Do not relabel Flexplot
AGPL merely because the host uses it: jamovi excludes AGPL modules. The exact
host/module combination and all contributor grants still govern; this inspection
makes no claim of JASP functional, binary or saved-file compatibility.

**Comparable modules, precedent only:** [GAMLj3](https://github.com/gamlj/gamlj/blob/master/DESCRIPTION)
and [jmv](https://github.com/jamovi/jmv/blob/main/DESCRIPTION) declare GPL (>= 2)
and use comparable mixed/model/graphics dependencies; jmv's current DESCRIPTION
is 2.8.0, GAMLj3's 3.7.2. [jjstatsplot](https://github.com/sbalci/jjstatsplot/blob/master/DESCRIPTION)
1.0.82.03 declares GPL (>= 2) and imports cowplot and extensive graphics packages.
[jAMM](https://github.com/jamovi-amm/jamm/blob/master/DESCRIPTION) 2.0.1 uses GPL-2+.
These demonstrate accepted project conventions and comparable declarations, not
that any particular combination is legally compliant. None supplies missing
permission for Flexplot or licenses another author's package.

### Dependency distribution and clean-build resolution

The official [Additional Notes](https://dev.jamovi.org/tutorial/tuts0112-additional-notes)
explains automatic bundling and fixed CRAN snapshots. Installed jmvtools **28.17**
and its [upstream compiler](https://github.com/jamovi/jmvtools/blob/main/inst/node_modules/jamovi-compiler/compilerr.js)
were inspected. The relevant code concatenates Depends, Imports, **Suggests**, and
LinkingTo, removes host-included and already cached packages, calls
`utils::install.packages()` for the remainder, then copies **the whole build R
library** into the module (excluding help/html/doc trees, not package namespaces).
Thus a stale or overpopulated cache can also retain extras. Ordinary R installation
of dependency targets defaults to their hard dependencies; this is not evidence
that every transitive Suggests is recursively installed.

For jamovi R4.5.0, the compiler chooses
`https://repo.jamovi.org/cran/2025-05-25` plus
`https://packagemanager.posit.co/cran/2025-05-25`.
The accessible Posit source index contains all seven exact versions above,
papaja 0.1.3 and tidyverse 2.0.0, confirming the observed distribution paths.
Source index SHA-256 (compressed bytes):
`3341b76746f9323c7bf3075846fb9195112b41c3bc47f0e3615cca938af872b4`.
This is a source-index diagnostic, not an installation or proof of platform binary
availability. The jamovi mirror returned HTTP 403 to this diagnostic client;
its contents cannot be asserted absent.

**Supported controls found:** CLI `--skip-deps` and `--skip-remotes`, plus mirror
selection and Remotes. `--skip-deps` skips all automatic installation; it does
**not** remove unwanted packages already in a cache or implement runtime-only
resolution. The exported R `jmvtools::install(pkg, home, debug)` has no dependency
allowlist/omit-Suggests argument. No supported per-Suggest exclusion field or
`--no-suggests` option was found in the inspected compiler/R wrapper. `.Rbuildignore`
controls package files, not this DESCRIPTION dependency list. R check environment
variables do not change the compiler's explicit install targets.

**jaspBase/jaspGraphs:** neither is in the compiler's R4.5.0 host-included list,
the downloaded Posit snapshot index, or live CRAN's source index. Root Flexplot
has no Remotes field. A clean build therefore requests them from its mirrors;
there is no discovered automatic GitHub fallback. Their authoritative public
sources are the JASP repositories linked above. The inaccessible jamovi mirror
or private library-builder rules could still supply them, so that remains an
external clarification, not a proven universal absence.

Unavailable Suggests do **not necessarily cause a failed build**. A non-destructive
R probe used a temporary empty local package index and a deliberately nonexistent
package: `install.packages()` emitted an unavailable-package warning, returned
without error and installed nothing. The compiler checks process failure, and
R CMD INSTALL does not require Suggests. Flexplot has no namespace imports from
jaspBase/jaspGraphs; its qualified calls are in JASP function bodies/defaults,
not mandatory package initialization. The likely clean-CRAN result is warnings
and omission of those optional packages, not an inherent jamovi load failure.
A real fresh library build remains unperformed, and mirror/builder-specific
behavior is unverified. This finding downgrades the earlier **assumed hard
blocker** to a reproducibility/distribution clarification.

**Solutions preserving R/JASP functionality, in preference order:**

1. Ask jamovi maintainers which builder-supported way, if any, permits excluding
   documentation/JASP-only Suggests from this .jmo while leaving root DESCRIPTION
   and the R/JASP installation contract intact. Retain real optional R runtime
   support (e.g. forest/zero-inflated/font helpers) unless specifically reviewed.
2. If jamovi supports an explicit staging/build recipe, use a clean staging
   DESCRIPTION with an agreed runtime Suggests subset; preserve the root package
   declarations, source files and ordinary R/JASP distribution. Record provenance
   and verify the staged package. This is conditional on **library-builder
   support**, not a claimed existing configuration switch. Do not rely on a local
   script the library builder never executes, or silently patch the compiler.
3. If no such route exists, accept the standard bundling where its licenses and
   availability are cleared. Package-size reduction is optional; do not reorganize
   the package to solve it. Do not add JASP Remotes merely to silence warnings:
   jaspBase has compiled code and additional dependencies, and current Remotes
   would enlarge/change the runtime without improving the four jamovi analyses.

### Generated sources — retain all five files

**Close the initial warning about tracked `R/00jmv.R` and the four `.h.R` files.**
The official [first-analysis tutorial](https://dev.jamovi.org/tutorial/tuts0102-building-your-first-analysis)
expressly places generated `.h.R` in the R source structure. It says the compiler
generates it and developers should not edit it manually. The compiler creates
these classes before R CMD INSTALL and generates `00jmv.R` from reference metadata.
They are plain R source: options/results/base classes, wrapper definitions and
citation data, rather than compiled platform distributions.

The official [jmv repository](https://github.com/jamovi/jmv/tree/main/R) tracks
`00jmv.R` and many headers; [GAMLj](https://github.com/gamlj/gamlj/tree/master/R)
tracks both, including `gamljmixed.h.R`. The jmvtools scaffold gitignore excludes
`.jmo`/build outputs and generated UI options JS, not R headers.

Flexplot's ordinary GitHub install is an R package install, not a jamovi compiler
invocation. No configure/install hook regenerates missing headers. A small probe
sourced `flexplota.b.R` into an isolated environment without its header: merely
defining the R6 generator succeeds, but instantiating it fails with
`object 'flexplotaBase' not found`. The header supplies that class. No actual
package was installed or file removed. `00jmv.R` supplies `.jmvrefs` for reference
collection. Keep YAML authoritative, regenerate/verify parity when definitions
change, and keep the source files for ordinary R installs. Continue excluding
`build/`, `dist/`, .jmo archives, compiled libraries and temporary exports. Existing
tracked .DS_Store files are optional hygiene cleanup, not a reason to remove
required source or restart validation.

### Consolidated GUI findings and acceptance disposition

Evidence: [11D.1 pilot](e2e/STAGE-11D1-PILOT.md),
[11D.2 corrections](e2e/STAGE-11D2-CORRECTIONS.md),
[11D.3 independent outputs](e2e/STAGE-11D3-INDEPENDENT-PLOTS.md), and the
[manual-review handoff](DEVELOPMENT-HANDOFF.md), particularly the sections beginning
at ordinary Flexplot, Linear Model, pairwise intervals, GLM and Mixed review.
“Resolved” below closes the original defect; it does not promote an old whole
scenario to a pass on a different build. Severity here is submission impact,
not an attempt to change the historical P0/P1 scenario labels.

| Analysis / functionality | Original finding | Subsequent correction and existing evidence | Disposition / severity / submission impact | Recommended acceptance test |
| --- | --- | --- | --- | --- |
| All / typed fixture names and import (HOST-01) | Host normalizes a literal backtick; two unused whole-valued doubles exposed conflicting fixture metadata. | Narrow jamovi-2.7.41 name mapping and development writer correction; exact values/types/factor checks and 25 native saved datasets pass in 11D.2. | **Resolved**, host/fixture contract; no production defect or remaining blocker. | Reuse the established typed import policy in later checks; do not reopen or rewrite original fixtures. |
| All / file opening, monitor, AX/helper issues (AUTO-01/02/03, HARNESS-01) | Relaunch/reopen interruptions, offscreen targeting, temporary AX parser error and unknown monitor placement. | Native getApp/Recent reopens worked; targeting/parser corrected; monitor separated from functionality in 11D.2. | **Resolved/operational**, no submission feature correction. | Verify disposable document ownership and settled actions during authorized tests; unknown monitor alone does not fail them. |
| LM / retained unavailable grouping (LM-15) | Manifest demanded clearing a preference with no available clearing control. | Intentional retention contract corrected; native transitions/reopen/edit, unchanged geometry/statistics and handler checks passed in 11D.2. | **Resolved**, stale test contract; no new implementation. | Preserve accepted retention behavior; routine later smoke only if affected. |
| GLM / empty terms and recovery (GLM-20) | Manifest expected stale predictor roles to remain. | Contract now requires empty roles/stale-output clearing and z-only recovery; actual host round trip and independent numbers passed. | **Resolved**, stale test contract. | Reuse current contract, not the obsolete expectation. |
| Mixed / error visibility and isolation (MM-15, UI-01/HARNESS-02) | Main error blank; verifier rejected valid adjacent comparison diagnostic. | Adjacent main message and late-resource clearing implemented; companion verifier corrected with negative cases; actual transitions/reopen/edit and intact other outputs passed 11D.2. | **Resolved**, original functional and verifier defects closed. | No dedicated reopening of this defect; preserve errors/valid-output recovery in affected-path smoke. |
| Ordinary Flexplot / suppression, bins, related-t, Beeswarm | Manual controls could trap suppression or expose inappropriate bins; fit/ghost suppression incomplete. | Manual source 3,389 assertions, native controls/renderer/restoration checks and actual host smoke; later focused suppression/control refinements and four adapter SVGs passed. | **Resolved**, meaningful corrections already verified. | Do not repeat the original campaign solely to re-prove these fixes. |
| LM / common-sample notes and generic comparison explanation (LM-11/6) | Valid comparison-only state lacked the generic explanation demanded by the ledger. | Manual policy makes notes conditional/software-specific. Additional exclusions are counted per model; complete/identical samples intentionally have no note. 579 package / 248 native / 99 installed manual assertions cover masks, fits and notes, with subsequent note-order checks. | **Implementation concern can close** as superseded expectation; **targeted contract/host verification** remains. Low severity; no justification for adding routine prose. | Align LM-11 with conditional notes: complete samples/no generic note; asymmetric missingness/correct counts; hidden statistics/no orphan note; comparison remains visible; save/reopen/edit. |
| LM / p columns, suppliers, note markers and pairwise CIs | Manual requests to hide/show p values, filter assigned roles and simplify notes/intervals. | Focused source/native/installed evidence verifies p preference, native supplier filtering, alphabetic one-per-note headers. Pairwise change independently checked: 869 source / 88 installed assertions, unchanged estimates/SE/d and GLM/Mixed output. | **Resolved**, preserve adopted statistical decision. NEWS gap remains; not a new inference defect. | One final consolidated regression after corrections; no new adjustment mode or baseline regeneration. |
| GLM / title scope across overlay/logit/raw (GLM-23/8) | Earlier comparison title absent after meaning changes. | Actual saved store retained it under original context; current `jamovi_glm_label_info()` still scopes output/outcome/family/link/scale/overlay. Manual title wording changed but explicitly preserved saved keys/scoping. Existing independent-display/label tests support separation. | **Contract decision + targeted verification**, not proven lost data. Moderate; blocks this scenario's sign-off, not evidence of numerical failure. | Keep scoped policy unless explicitly changed: set separate titles per effective context, return and verify each, ensure main/comparison independence, save/reopen/edit. Amend the stale cross-context expectation only with recorded disposition. |
| GLM / saved image differs from screenshot (GLM-23/5) | Screenshot showed custom main title while extracted saved PNG did not; step 6 had it again. | No subsequent settled-save/reopen evidence resolves race versus cached-resource serialization. Manual rendering/default-title tests do not establish saved-resource integrity. | **Requires targeted verification**, potential functional persistence issue; high if reproducible, currently an evidence blocker. | On the latest verified build, commit title, wait for calculations/resources and save completion, verify stable saved file, inspect extracted PNG, close/reopen in the host and edit. Implement only if a settled reproducible defect survives. |
| GLM / family display, notes and theta wording | Manual Automatic/family projection, routine/repeated notes, marker order and unexplained negative-binomial parameter. | 964 source, 537 native restoration/rendering, 852 compiled/model-space and 632 installed assertions plus later focused note/theta checks passed; family choices/estimands preserved. | **Resolved at component/installed level**; no confirmed new functional defect. | Include affected control/restoration smoke in final targeted acceptance, not another feature review. |
| Mixed / generated title/subtitle controls (MM-19/2, UI-D3-01) | Neither label catalog had the required Plot title row. | `e2554ace` adds application of supplied title/subtitle entries and default titles; existing 648 source / 476 native / 447 installed review assertions and selected plots verify those changes. But `R/mixedmodel-labels.R` still delegates to the unscoped catalog; a Stage 12B simple-plot probe returns roles `x,y`, no title. Directly supplied-row tests do not test native creation of the row. | **Requires implementation**, confirmed medium-severity capability gap, blocks accepted title-editing contract. | Add title/subtitle rows with existing keys preserved; native edit both outputs independently; switch population/cluster/CAS; render, save/reopen/edit; verify old labels and unaffected model statistics. No wholesale label-store migration. |
| Mixed / CAS defaults, suppliers, p eligibility, guides, estimates | Manual requests on defaults, terminology, duplicated suppliers, comparison p controls and concise notes. | Final review source/native/installed checks, all nine mode restorations over two cycles, numerical REML/ML/CI checks and selected plot callbacks passed; no full GUI campaign claimed. | **Resolved at component/installed level**; targeted acceptance evidence only, no new implementation beyond title rows. | Fold a concise affected-control smoke into MM-19 after its fix; retain independent modes and legacy cluster defaults. |
| All / bibliography markers and native spacing | Repeated [3]/[4], routine citation blocks and image/HTML spacing. | Bibliography-only R6 collection implemented across four modules; focused serialization/native renderer checks retain full bibliography without on-result IDs. A previously open host view can retain old markers; a full view/app reopen clears them. Native spacing deliberately retained. | **Resolved module behavior / cosmetic host limitation**, no CSS workaround or submission blocker. | Inspect a fresh view during targeted acceptance; do not reopen as a module defect based solely on an old cached view. |
| All / overall GUI matrix | Only four P0 scenarios plus FP-03 P1 had full accepted coverage on the 11D build; other scenarios were smoke-only/unrun. | Later focused manual evidence adds real coverage but is not a newly executed full matrix. No new finding is implied by an unrun scenario. | **Release-evidence safeguard**, not 35 newly discovered bugs or an explicit jamovi 77-scenario rule. | Prioritize the three open independent-output scenarios and targeted changed-control smoke. Disposition remaining campaign risk explicitly before release; do not automatically resume 66 unlaunched scenarios. |

No targeted live GUI test was launched in Stage 12B. The small current-source
catalog probe is diagnostic evidence of the missing controls, not a substitute
for host acceptance or a claim of a new successful scenario.

### Explicit submission requirements versus project safeguards

Rechecked [distribution documentation](https://dev.jamovi.org/tutorial/tuts0111-distributing-modules)
and [submission form](https://dev.jamovi.org/submit) on 2026-11-27.

| Classification | What the official process actually asks for | Current disposition |
| --- | --- | --- |
| Explicit preparation requirements | Distinctive valid name; English; clear analysis titles/descriptions; accurate DESCRIPTION summary/authors; bundled demonstrative module data and instructions in README **or submission comments**; stability across missing/special-name/empty data; successful error-free build; clean repository; accepted OSI license (AGPL excluded) and dependency obligations. | Name/language/authors and local build already supported. Data registration/instructions and descriptions need correction; licensing requires clearance. Instructions need demonstrate the analyses but need not literally live in README if comments supply them. |
| Explicit update process | Increase the version relative to the published module in both files, push intended source, resubmit and obtain maintainer confirmation. | Published 0.7.2 versus proposed 0.27.0 already meets the higher-version condition; both files match. No further bump is intrinsically needed. No push/submission/confirmation performed. |
| Recommendations | GPL2+ for maximum compatibility; native .omv examples are recommended over supported CSV; comments can introduce the module. | GPL (>= 2) is a conditional preferred resolution, not mandatory or automatic permission. |
| Platform responsibility | jamovi builds library modules for supported platforms and series; local .jmo files are platform/architecture/series-specific. | Local macOS success is useful evidence; independently building all eight combinations is **not** a stated pre-submission prerequisite. Fresh dependency/platform concerns should be surfaced to reviewers. |
| Our additional safeguards | NEWS, CI-change disclosure, consolidated post-correction regression, isolated built-package checks, source/archive/payload fingerprints, exact SVGs, full 77-scenario matrix, branch-provenance recording and tracked .DS_Store cleanup. | Retain proportionate safeguards; do not present them as wording in jamovi's submission requirements. NEWS/final validation remain release work; .DS_Store cleanup is optional. JASP host audit stays deferred. |

**Branch/tag support remains unestablished, with stronger evidence than before.**
The [public form implementation](https://github.com/jamovi/dev.jamovi.org/blob/main/src/pages/submit.astro)
accepts only `repo_url`, `subdir`, `comments` and CAPTCHA. It has no branch/tag/ref
field and posts to a separate `cf-jamovi-dev-worker`; that backend is not included
in the inspected documentation tree. No documented guarantee was found that a
`/tree/ggplot-objects`, release-tag URL, URL fragment or comment selects the build
ref. No request was submitted to probe the backend. A comment is not a proven
builder selector; this investigation does not claim that alternate refs are
categorically unsupported.

GitHub metadata still identifies default **master**. Local refs show master is
an ancestor 172 commits behind ggplot-objects; master declares DESCRIPTION
0.26.5.3 and module 0.12.3, so merely submitting the repository URL risks reviewing
old, inconsistent source. **Safest strategy, after explicit approval:** finish
and validate the release candidate on ggplot-objects; integrate that exact reviewed
source into existing master, verify the submitted default-branch tree and push,
then submit the repository-root URL. This avoids changing the default branch.
If keeping master unchanged is preferred, first obtain explicit jamovi confirmation
of an accepted branch/tag/ref workflow. No merge, default-branch change, tag or
push is authorized by this recommendation.

### Remaining decisions and proposed Stage 12C scope

**Explicit user decisions/authorizations needed:**

1. Clarify whether the existing JASP GPL (>= 2) notice expresses the intended grant
   for Flexplot generally, and establish authority/permissions for contributed and
   incorporated material. Authorize a specific license harmonization only after
   cowplot/party and the relevant code rights are cleared. No correspondence has
   been sent; contacting rights holders/jamovi is a separate explicit authorization.
2. Accept retained GLM meaning-scoped titles and conditional LM explanations as
   the intended acceptance policy, or request a deliberate behavior change. The
   least disruptive recommendation is to retain the established behavior and
   correct stale scenario expectations, not expand title propagation or prose.
3. Approve a bounded Stage 12C implementation/verification batch: documentation,
   examples, the Mixed title-row gap and targeted acceptance. Stage 12B alone does
   not authorize production/dependency/license changes.
4. Later, separately approve integration to master and push (or obtain supported
   alternate-ref instructions), any version/tag/release action and submission.
   Those actions remain excluded from Stage 12C unless explicitly included.

**Proposed bounded implementation:**

- Register small, redistribution-cleared/synthetic examples sufficient for all four
  analyses and add concrete GUI variable assignments/expected outputs; correct
  module/analysis summaries and README guidance without redesigning the module.
- Update NEWS for the jamovi changes and individual unadjusted 95% residual-t LM
  pairwise intervals, applying to jamovi LM and `estimates(lm(...))`; preserve
  contrast estimates/full-covariance SEs/signed Cohen's d, separate GLM/Mixed
  behavior and cached-results recalculation requirement.
- Add only the missing Mixed title/subtitle rows through existing labeling paths,
  preserving old keys and all independent controls. Reconcile LM-11/GLM-23 test
  contracts with the chosen policy; do not add generic explanatory notes by default.
- Recheck GLM settled-save/title restoration and affected independent-output paths
  through actual host save/reopen/edit. Fix serialization only if this reproduces
  a real defect. Do not reopen closed pilot findings or launch the whole matrix.
- Implement license/notice harmonization only after explicit rights clearance and
  approval. Investigate a runtime-only build staging route with jamovi only if
  supported; no root Suggests deletion, package split or compiler patch is proposed.
- After the final approved corrections, perform **one** consolidated package/native
  regression on the approved visual environment and a clean/isolated build and
  installation check with dependency resolution recorded. Prior complete evidence
  is 24,546 package / 4,925 native / 140 visual passes from 11D.2, preceding the
  manual corrections; subsequent focused passes do not replace the missing final
  run. Do not repeat old complete runs before implementing the approved corrections.

Stage 12B diagnostics were limited to source/notice/index inspection, an isolated
Mixed catalog call, missing-header R6 instantiation, and an unavailable-package
probe against a temporary empty local repository. No package was installed by the
probe; the latter returned a warning and zero installed entries. Source archives
and index results remain outside the repository under the temporary path above.
Network limitations: jamovi mirror/form raw downloads returned HTTP 403, while
rendered official docs, their public source, CRAN/Posit indexes and upstream sources
were readable. The private submission worker and library-build infrastructure
were not inspected. These limits are why alternate-ref support, jamovi-only JASP
package availability and the exact external licensing permissions remain explicit
clarifications rather than invented conclusions.


## Stage 12C — submission corrections checkpoint (2026-11-27)

Implemented on `ggplot-objects` at unchanged HEAD `e2554ace`, without a commit.
Stage 12B above is preserved as historical investigation. This checkpoint supersedes
its open implementation findings as described below; it is **not submission approval**.
Version remains **0.27.0** in both DESCRIPTION and `jamovi/0000.yaml`. Licenses,
dependencies, original R datasets, NAMESPACE, `R/00jmv.R` and all four generated
`.h.R` files are unchanged. No branch/default change, tag, push, submission,
external correspondence or JASP compatibility campaign occurred.

### Requirement disposition after corrections

| Area | Status | Result / remaining gate |
| --- | --- | --- |
| Data Library and all four examples | Satisfied for this checkpoint | Two existing public datasets, registered through `0000.yaml`, opened through the installed native Data Library; values/types/labels/missingness verified. |
| README / analysis descriptions | Satisfied | Prominent jamovi installation guidance and four detailed walkthroughs in README.md and README.Rmd; complete module and analysis summaries. Walkthrough analysis configurations run/render in installed module. |
| NEWS | Satisfied | Substantial user-facing jamovi changes and explicit unadjusted residual-t pairwise CI migration; original R release notes retained. |
| Mixed native title/subtitle rows | Satisfied | Bounded catalog opt-in and existing independent label-binding/rendering paths; source, compiled/native and actual save/reopen checks below. |
| GLM screenshot/save discrepancy | Targeted verification satisfied | Not reproduced after results settled. Display inspected; both saved PNGs exactly match HTML-export PNG bytes. Historical cause remains unproven; no production GLM fix justified. |
| LM explanation / GLM scoped-title expectations | Satisfied | Two acceptance observation strings corrected, without changing options or numeric references; native targeted checkpoints agree with intended behavior. |
| Generated files / repository hygiene | Satisfied in working tree | 17 tracked `.DS_Store` files removed; existing ignore rule retained; generated R installation sources retained. No generated module/build outputs added to tracked changes. |
| Version, authors and maintainer | Prior status retained | No version/identity policy change in 12C; final release/version and maintainer decisions remain those recorded in 12B. |
| Licensing / incorporated code rights | Requires user input and clearance | Action sheet and unsent drafts prepared. Metadata alone cannot establish a compatible grant. No license or dependency changes authorized or made. |
| Official clean dependency build / platforms | Requires clarification and final validation | Local cached isolated build/install passed; this does not establish clean library resolution of optional JASP packages or other OS/architectures. |
| Final consolidated regression | Outstanding release-quality gate | **No consolidated run since manual corrections.** 12C focused tests do not replace Stage 12D. |
| Default branch / submission ref | Requires user decision | Alternate-ref support remains unestablished. Safest strategy remains an explicitly approved promotion of the final validated candidate to the default branch, then submission. Not implemented. |

### Public datasets and documentation

`income-training.omv` exports existing `income`: 207 rows, six variables; used
for Flexplot, Linear Model and binomial Generalized Linear Model. `school-mathematics.omv`
exports existing `math`: 7,185 rows, six variables and 160 nominal schools; used
for Mixed Models. Both are data-only files, not internal fixtures. Original R data
are byte-for-byte unchanged. The reproducible exporter/validator is
`dev/jamovi/prepare-library-examples.R`; provenance, encoding and attribution are
in `data/EXAMPLES.md`. Numeric scores are Continuous/Decimal; original category
labels and explicit event ordering are retained. Neither source has missing values.
The preexisting negative income `hours` value is retained/documented and unused.

School data match every column and row of nlme 3.1-168 MathAchieve. The exact
CRAN archive SHA-256 is
`23b78468344cb6775dee5e0d9c8133032d64f08ebaba20776508a0443a897362`;
its LICENSE.note explicitly grants GPL version 2 **or any later version**, consistent
with DESCRIPTION. No separate dataset restriction was found. The note identifies
Pinheiro/Bates and R Core copyright, plus particular code contributors. Exact
source URL, hash and note are preserved in the diagnostic evidence. Income is
existing simulated teaching data distributed by Dustin Fife/Flexplot under the
existing package grant; no separate restriction or external data source was found.
These observations do not settle the package-wide rights questions.

The README demonstrations cover panelled regression/bands and ghosts; interaction
versus additive LM with independent comparison controls; binary event selection,
logistic overlay and probability/logit views; and within-school CAS, population
and cluster-specific mixed views with model comparison. All four documented
analysis configurations fitted/rendered through the installed package. Independent
LM/GLM/lme4 coefficients agree to 1e-8. Native labels and dataset cards were checked;
this is not a claim that all four tutorials were reentered end-to-end through GUI.
README distinguishes this RC from the currently published library interface and
retains useful R documentation. Obsolete badges/development installation refs
were corrected. Native `.omv` files/provenance markdown are excluded from ordinary
R source builds, while jamovi's direct data registration includes the examples.

NEWS explicitly records individual unadjusted 95% residual-t intervals replacing
Tukey–Kramer/Bonferroni paths in jamovi LM and `estimates(lm(...))`, unchanged
contrasts/covariance-based SEs/Cohen's d, and the need to recalculate cached results.
No statistical implementation changed in 12C.

### Targeted acceptance reconciliation

| Analysis / original finding | Correction and evidence | Disposition / submission impact |
| --- | --- | --- |
| Mixed missing native title/subtitle rows | Only Mixed opts into the shared catalog's added rows. Existing keys/default behavior retained. Tests cover actual callbacks, CAS child propagation, independent main/comparison labels, disabled/restored outputs and editors, numeric-table invariance and protobuf restoration. Actual native title/subtitle and comparison title edits rendered, survived close/reopen, and remained editable afterward. | Resolved functional defect. No additional implementation required. |
| GLM displayed versus persisted image | Waited for completed analysis/images, inspected actual plot, saved, exported HTML, closed/reopened and edited again. Both initial saved image SHA-256 values match export images exactly. Reopened titles persist; final images complete and numeric tables unchanged. | Targeted concern closed for this candidate; prior cause not proven. Asynchronous/stale rendering is a possible explanation, not an established diagnosis. |
| GLM-23 step 8 expected title across semantic contexts | Main probability title stays independent; raw-probability/logit comparison contexts start with their own label state; returning to auto probability restores its title. Native checks cover raw and logit transitions. Only expected-observation prose updated. | Incorrect acceptance expectation corrected; no GLM production change. |
| LM-11 step 6 expected generic explanation | Fresh native recalculation with comparison plot enabled and comparison statistics hidden has no generic/orphan comparison note. Valid common-sample comparison needs no generic explanation; conditional notes remain for applicable statistics/additional exclusions, already covered by earlier focused tests. Only expected-observation prose updated. | Incorrect acceptance expectation corrected; no new generic note or statistical decision. |
| Full scenario matrix / all tutorial clicks | Only the identified checkpoints and needed transitions were exercised. Full MM-19 eleven-step sequence and the comprehensive campaign were not rerun. | Missing broad evidence belongs to Stage 12D, not an established new defect. |

GUI work used owned copies of prior acceptance files under `/private/tmp`, now
preserved under ignored `.jamovi-dev/stage12c/gui/`. Original evidence and user
manual-review/testing documents were not modified. New public examples were opened
from the real module library. All owned windows were closed, leaving the user's
manual-review document active. Historical ledgers retain their original findings;
`STAGE-11D-PLAN.md` explains the clarified expectations rather than rewriting history.

### Verification and build evidence

| Check actually run | Result |
| --- | --- |
| Focused source tests: Mixed title controls, plot labels/editors and previous Mixed review/independent plots | 356 assertions, 19 cases; zero failures/errors/test warnings/skips. |
| Focused compiled/native plot-label and Mixed review tests | 188 assertions, 5 cases; zero failures/errors/test warnings/skips; real protobuf and installed native handler bindings. |
| Installed new title regression tests | 46 assertions, 2 cases; zero failures/errors/test warnings/skips. |
| All four definitions, headers, scripts and citations | Compilation/validation passed in isolated output. |
| Four installed README configurations | Fits and rendering passed; independent coefficient checks for LM/GLM/Mixed passed; all source rows retained. |
| Module build/install | Established isolated staging procedure with cached dependencies, skip-deps/skip-remotes; passed, payload/receipt and running-GUI source preflight matched. Not a clean dependency-resolution test. |
| Ordinary R distribution | `R CMD build --no-build-vignettes --no-manual`, then install into temporary library; build, install, load and four option generators passed. Generated installation headers retained. |
| Protected assets / source boundaries | All 153 files in the prior protected-hash inventory unchanged; 140 SVGs retained. Original datasets, DESCRIPTION/NAMESPACE, JASP sources and generated R installation sources unchanged. `git diff --check` passed. |

Runtime for installed probes: R 4.5.0, jmvcore 2.7.35, ggplot2 3.5.2, lme4 1.1-37
and vdiffr 1.0.8. This bundled-runtime check does not replace the approved visual
reference environment. Existing testthat build-version startup warning occurs
outside test assertions. Two preexisting LM prediction-range clipping warnings
occurred in the example-render probe; README explains that warning. No visual
baseline was generated or promoted. Initial diagnostic setup and native automation
retries were corrected; final pass counts above refer to completed runs.

Installed identity: source
`a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d`. Archive
`9ff49677e410b86730a416b4137ebb8a57c7c68892c35ff053097ace1f00661c`;
payload `9a48591a4aaac727e8e5f15f7940c55d726ad310fcb443561c73f39d0e20b195`.
Logs, structured counts, receipt, source identity, screenshots/AX states, final
owned documents and export comparisons are preserved in ignored `.jamovi-dev/stage12c/`.
The tracked `e2e/stage12c-evidence.json` indexes their hashes and records limits;
it does not add private acceptance documents as public datasets.

### Clearance decisions and Stage 12D boundary

`LICENSING-CLEARANCE.md` supplies per-issue questions, contact/rights-holder routes,
resolutions/fallbacks and unsent drafts. Prefer GPL (>= 2) harmonization **only after**
rights clearance, including relevant contributions/incorporated code and a compatible
path for cowplot/party. Changing Flexplot's metadata alone cannot solve that combination.
GPL-3 or specific exceptions are alternatives requiring the same underlying review.
Documentation-only tool aggregation is distinguished from actual runtime combination.
No correspondence was sent and no grant was changed.

User decisions are needed on the clearance/contact strategy, authority for retained
contributions, any eventual license/dependency implementation, the final validation
checkpoint, and later default-branch promotion/submission. Jamovi clarification is
still needed on runtime-only bundling, optional jaspBase/jaspGraphs resolution and
explicit submission refs. No root Suggests removal or package reorganization is proposed.

Stage 12D should validate the approved final source once: consolidated package/native
regression with all 140 visual references in the approved environment, source/fixture
metadata reconciliation without numerical-baseline promotion, remaining necessary GUI
acceptance, and an isolated clean dependency build/install with platform limits recorded.
The last full 24,546 package / 4,925 native / 140 SVG run remains Stage 11D.2, before
manual corrections; it has **not** been superseded by a later consolidated run.
Do not reopen verified findings or expand into JASP compatibility. Stop here for the
implementation checkpoint; no release operations are authorized.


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

## Stage 12D — technical validation and licensing options (2026-11-27)

Candidate: clean accepted checkpoint `882d1c90d30981f20052ee2004205120d73eccfd`
on `ggplot-objects`, version **0.27.0**. The complete package and native runs have
now occurred after the manual-review and 12C corrections. Their **recorded result
is not green**; earlier statements that this consolidated run was missing describe
the historical 12C checkpoint. No production/test/dependency/license changes,
reference updates, external correspondence, JASP campaign, commit, merge, push,
tag, version increment or submission was made during 12D.

### Separate readiness decisions

- **Technical readiness: not yet cleared.** Clean module/R-package builds and
  installation, all 140 approved visual comparisons, independent installed fits,
  examples and integrity checks pass. The complete suites expose obsolete test
  contracts and frozen E2E metadata that still require bounded reconciliation.
  All unsuccessful expectations were reviewed; no new numerical/model-fitting
  defect was established. A failed suite is not promoted to green on that basis.
- **Licensing/distribution readiness: unresolved gate.** Existing grants and
  substantive contribution rights are not yet reconciled. The investigation below
  narrows permission questions and offers alternatives without implementing them.
  Technical validation is not permission to distribute.

### Full execution evidence

Tests ran once each from a `git archive` source export, using the existing
`devtools::test`, `testthat::test_dir`, native compiler/renderer/protobuf and exact
SVG infrastructure. Failure collection was unlimited to report all results;
assertions were not weakened and no new warning suppression was introduced.
No candidate visual-output mode or automatic reference-update API was enabled.

| Executed check | Passing assertions | Failed assertions | Errors | Test warnings | Skips | Cases / result |
| --- | ---: | ---: | ---: | ---: | ---: | --- |
| Full package suite | 25,193 | 59 | 2 | 0 | 0 | 823 cases; 1,885.0013 seconds |
| Full native suite | 5,011 | 15 | 5 | 1 | 0 | 106 cases; 377.4603 seconds |
| Installed new Mixed title regressions | 46 | 0 | 0 | 0 | 0 | 2 cases |
| Approved visual comparisons (included in package run) | 140 | 0 | 0 | 0 | 0 | All 140 observed and exactly matched; no missing reference |
| All four definitions / citations / generated headers / UI bundles | — | — | — | — | — | Passed isolated compilation/validation |
| Four installed documented configurations | — | — | — | — | — | All fitted and rendered; LM/GLM/lme4 coefficients independently agree at 1e-8; all 207/7,185 observations retained |
| Installed party forest smoke | — | — | — | — | — | party 1.3-18 fit, estimates, standardized predictions and actual rendering passed |
| Dataset read-only validator | — | — | — | — | — | Both exports retain exact values/rows/levels/missingness and expected native metadata |
| Ordinary R source package | — | — | — | — | — | Build, fresh temporary-library install, load and four option constructors passed |

The source/native regression environment was macOS **26.7.1**, ARM64, R **4.5.0**,
ggplot2 **4.0.3**, vdiffr **1.0.8**, matching the approved visual environment.
Source-library selections include lme4 **2.1-0**, party **1.3-23**, cowplot **1.2.0**,
ggsci **5.2.0**, reformulas **0.4.4** and jmvcore **2.6.3**. The actual module
runtime uses jmvcore **2.7.35**, ggplot2 **3.5.2**, lme4 **1.1-37**, cowplot **1.1.3**,
reformulas **0.4.1**, party **1.3-18** and ggsci **3.2.0**. These environments are
reported separately, not treated as identical. Installed integration probes used
the actual module/app libraries before ordinary system libraries.

Exact source-library, selected installed-library, all **45 bundled packages** and
**76-package runtime declaration closure** versions/licenses/paths are preserved
in the three dependency CSVs plus `runtime-closure.csv` in ignored evidence. The
broader library lists include unused available packages; the closure CSV identifies
the runtime declaration scope. No system package was upgraded by this validation.

### Failure classification and proposed bounded corrections

All **82 unsuccessful expectation records** (74 failed assertions, 7 errors and
1 warning across the two suites) are retained, individually classified, in
`failure-classification.json/.csv`; raw per-suite failures and RDS results remain.
The following are proposed changes only, not implemented fixes:

| Failure class | Actual evidence and current intended policy | Required bounded action / impact |
| --- | --- | --- |
| LM/GLM p-column assertions | Old tests read `asDF$p` with Include p-values off by default; invisible columns are omitted from that data frame. Underlying cell/state numerical checks and current enabled-policy tests pass. Mixed legacy tests expect p visible for random/nonnested comparisons where current eligibility deliberately hides it. | Explicitly enable p for visible eligible-value assertions; retain separate off/ineligible assertions and independent numeric comparisons. Do not change defaults, p eligibility or statistical procedures. |
| Legacy note keys / marker titles | Old `$notes$bayes`, `$notes$test`, interval-note assumptions and plain `p` title conflict with current column-note keys, concise interval policy and alphabetic one-per-note header markers. Two package errors and one native error are NULL passed to old note expectations, not fitting exceptions. | Update tests to current note/marker contracts while preserving content, association, replacement and no-stale-marker checks. |
| Bibliography collection | Several old tests expect direct getRefs() to return analysis bibliography. Accepted policy has no on-result refs; recursive/public response bibliography remains. The new ordinary citation test passes its response checks but retains one old final GLM expectation. | Assert full response/recursive bibliography and zero on-result refs; preserve both requirements. |
| Mixed terminology and CAS notes | Tests demand “groups/grouping variable” instead of accepted “clusters/cluster variable”; ghost-only expectations omit the valid CAS adjustment explanation that remains when ghosts are disabled. | Reconcile wording/visibility assertions with actual applicable notes. Do not suppress the explanation to satisfy an old test. |
| Mixed label catalog | One legacy assertion still requires exactly x/y rows, conflicting with the authorized 12C title/subtitle addition. The new focused, installed and native roundtrip regressions pass. | Update the legacy catalog contract to include titles while retaining old axis/legend keys and independence assertions. |
| Native diagnostic renderer | Old fixture expected “place the grouping variable”; actual HTML contains current “cluster variable”. This causes two failed assertions and the suite's one subprocess warning. | A targeted probe using the same unchanged installed renderer/assertions and current expected wording passed, including its negative old-empty-HTML check. Correct the fixture wording; do not weaken renderer validation. |
| E2E initialization / frozen metadata | Four native test cases error because 23 scenarios initialize hidden `diff`/`family` as native edits. Current inventory has 152 options versus frozen 150 and 192 test files versus frozen 181. Four coverage mappings are absent: flexplota.diff, glmgeneralized.family, glmgeneralized.familySelection, mixedmodel.comparisonPAvailable. | Reconcile native initialization with visible controls and explicit derived/restored contracts; regenerate metadata only after validation. Preserve all 156 numerical reference keys and original fixtures/visuals. Existing early errors prevent later metadata assertions, so a new complete metadata sign-off is not claimed. |

These are confirmed validation-contract maintenance needs, not 82 discovered
product defects. The numerical NULL p-column cases are display-policy mismatches,
not evidence that the stored p-value calculation disappeared. No new statistical
choice, production correction or reference change is proposed from this run.
The suite gate remains open until authorized corrections are verified.

### Clean dependency resolution, build and installation

A second clean source export started with **no build directory/cache**. The same
installed jmvtools **28.17** compiler ran its dependency-enabled build using its
default 2025-05-25 jamovi/Posit snapshot configuration. It downloaded/installed
45 binary packages for this platform and compiled/installed the Flexplot R source
package. **jaspBase/jaspGraphs were unavailable at the configured repositories**;
the warning was retained. They were omitted, there was no automatic GitHub fallback,
and the module build nevertheless succeeded. This confirms the prior “optional
packages need not cause a hard build failure” finding for this actual build.
It is not a claim about an inaccessible private library worker or every platform.

The successfully clean-resolved staging tree was then installed through the same
compiler with skip-deps/skip-remotes, retaining its freshly resolved library;
it did not reuse the repository's old cache. Build/install succeeded, four native
definitions compiled, and archive-to-installed checks passed. The source fingerprint
matches the 12C candidate. All dependency payload bytes also match the previous
12C module: the only six changed payload files are the two module YAML build-time
fields and Flexplot's rebuilt DESCRIPTION/Built, package metadata and lazyload DB.
No dependency source/declaration/version was changed to achieve the result.

The ordinary R source build used `R CMD build --no-build-vignettes --no-manual`,
followed by fresh-library R CMD INSTALL. It retained `R/00jmv.R` and four `.h.R`
installation sources, excluded the intended native `.omv` exports, loaded, and
constructed all four analysis options. This is not a full R CMD check or vignette
render campaign. No additional framework was introduced.

### Warnings, GUI acceptance and cross-platform limits

- Full package: zero test warnings. Full native: the single warning comes from
  the failed stale-wording renderer subprocess above; its direct current-wording
  diagnostic passes. The existing testthat-built-under-R-4.5.2 startup advisory
  occurs outside the testthat counts and is retained in logs.
- Installed README rendering emits the same **two accepted LM prediction-range
  clipping warnings**, one main and one comparison; fits/numbers are unchanged.
  No plotting behavior was modified and no warning was suppressed for a pass.
- Native jamovi **2.7.41** opened both freshly installed Data Library examples:
  Income training 207 rows/six columns, School mathematics 7,185 rows/six columns;
  zero edited cells. All four analysis menu entries are present. Both owned windows
  were closed; the user's manual-review/testing documents were not edited or saved.
- The accepted 12C settled-save/export/reopen, scoped-label and Mixed title evidence
  is retained for unchanged source and byte-identical dependency payloads; the
  installed new title regressions and actual four-example renders were rerun.
  No full 77-scenario campaign, full MM-19 eleven-step sequence or four-tutorial
  click-by-click GUI reenactment is claimed. No verified defect was reopened.
- Available cross-platform evidence was reviewed: repository GitHub Actions reports
  zero runs, no current checkpoint statuses were observed, and no .github workflows
  exist. Legacy .travis.yml configures R versions but is not evidence of executions.
  This unpushed commit has no available current Windows/Linux/Intel-macOS build
  results. Local ARM64 success must not be presented as cross-platform certification;
  official library-builder evidence remains a limitation to record/resolve.

### Final integrity and next authorization boundary

Version remains **0.27.0** in DESCRIPTION, module and installed package. Source:
`a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d`.
Final clean-installed archive:
`316f140eae5b499700fccca38f725591fe38b152a82c720d028e6ffef84b1ec3`;
payload `875985415f8ace8a0110f587958ccd0d6dc12bbb004307757d6955b6ddaf45ed`.
The observed running GUI's read-only module endpoint matched version/source stamp;
all 1,101 archived payload files matched installation. All 153 protected inventory
files, including 140 approved SVGs, are unchanged. Original datasets, DESCRIPTION,
NAMESPACE, generated R sources and production code remain untouched. Evidence is
preserved under ignored `.jamovi-dev/stage12d/` and `.jamovi-dev/artifacts/`.

Next authorization is a bounded test/metadata reconciliation against already
accepted behavior, plus a choice among the licensing options below. Do not change
production/statistics to satisfy obsolete assertions. Any actual implementation,
license/dependency change or later validation of a different candidate requires
its own authorization. This checkpoint does not authorize correspondence or release
operations. Only the release audit and development handoff are changed in the
working tree; validation/provenance artifacts remain outside tracked production.

### Practical licensing options investigated in Stage 12D

These are source/provenance findings and conditional recommendations, not a
whole-distribution legal certification. No permission was requested, license or
dependency changed, code replaced, or JASP compatibility test performed. Exact
source copies/comparisons and executable-call inventories are preserved in the
ignored `stage12d/provenance/` evidence directory. This section narrows the older
clearance sheet's broad questions; it does not silently change any existing grant.

#### cowplot: complete active-use inventory

All 21 production calls are `cowplot::plot_grid()`. No direct cowplot call occurs
in the four jamovi adapters, but jamovi LM **does call it indirectly** through
`visualize(mod, plot="residuals")` in `R/glmbasic.b.R:247` (and shared LM visualization
paths). Replacement therefore affects actual jamovi output as well as R/JASP.
No additional unqualified cowplot imports or alias calls were found.

| Active production locations | Calls / purpose | Existing replacement capability | Scope and rendering risk |
| --- | --- | --- | --- |
| `R/visualize.R:143,154` (`visualize.lm`) | 2; combine partial/model plots with relative widths .6/.4 | patchwork `wrap_plots(..., widths=...)` | Straightforward assembly; geometry, panel alignment and return-class behavior need checks. |
| `R/visualize.glm.R:89` (`visualize.glm`) | 1; same model-view assembly | Same | Same; check GLM plot combinations. |
| `R/visualize.R:391,392,393,395,401,402,405,406,413,417,421` (`arrange.plot`) | 11; residual/all-output grids, nested rows, centered plots with NULL spacers and relative row heights | `wrap_plots`, `plot_spacer`, widths/heights and nested layouts | Moderate validation scope: shared R plots and jamovi LM diagnostics, flexplot class/printing and existing `+ theme` operations. Functional layout is available; pixel equivalence is not established. |
| `R/linmod_jasp.R:171`, `R/glinmod_jasp.R:116`, `R/mixedmod_jasp.R:233` | 3; variable-sized univariate plot lists with chosen columns | `wrap_plots(plot.list,ncol=nc)` | Call replacement is small; list length, dimensions and returned plot handling need component checks. No JASP host campaign was run. |
| `R/jasp_common.R:431,433,434,435` (`arrange_jasp_plots`) | 4; diagnostic list/grid assembly and a centered lower plot | `wrap_plots` plus explicit spacers | Straightforward layout implementation; moderate visual validation for nested spacing and existing themes. |

Five additional test-only calls to `get_plot_component(...,"guide-box",return_all=TRUE)`
occur in `test-flexplot-categorical-object.R:261,264`,
`test-flexplot-ghost-object.R:364`, `test-flexplot-magnet-grouping-object.R:424`, and
`test-flexplot-bivariate-object.R:74`. Their purpose is inspecting visible/hidden
legends; `ggplot2::ggplotGrob()` and its gtable layout can supply equivalent
inspection without using cowplot. The assertion must still check all relevant
legend boxes. Three commented-out plot_grid examples (one in visualize.glm and
two in third.eye) are not executable uses.

The actual jamovi-supplied **patchwork 1.3.0** is already an Import, declares
`MIT + file LICENSE`, exports `plot_spacer`, and its `wrap_plots` accepts the
necessary dimensions, widths and heights. Official references:
[wrap_plots](https://patchwork.data-imaginist.com/reference/wrap_plots.html),
[plot_spacer](https://patchwork.data-imaginist.com/reference/plot_spacer.html).
Six executable documentation calls also occur in
`vignettes/flexplot_psychmeth.Rmd:436–438,472–474`: the same nested grids,
spacers and relative dimensions. They have the same patchwork alternative and
need document-render checks if cowplot is removed entirely. JASP documentation
also lists cowplot as a dependency; those lists and the bibliography are metadata,
not additional production calls. Replacing production calls alone while retaining
cowplot in Suggests for these examples would leave it in this compiler's targets.

These capabilities establish a practical alternative, not a tested drop-in
replacement. No unique cowplot production API prevents replacement. Expect small
code work across the listed sites but moderate validation, especially return
classes and layout. Budget roughly 1–2 development days plus existing regression/
visual review; do not promise unchanged SVGs or approve replacements automatically.
One applicable compatible grant from the necessary rights holders could avoid
that work entirely. Present these as alternatives for authorization.

#### party: functionality, installation and distribution are different questions

The only explicit production `party::` call is `varimp()` in
`R/estimates.R:474`. It belongs to `estimates.RandomForest()`, alongside dispatched
out-of-bag predictions. The retained conditional-inference forest paths also
include `generate_predictions.RandomForest()` (response/probability predictions,
class/level preservation), `visualize.RandomForest()`, `get_terms.RandomForest()`,
`get_fitted.RandomForest`, `get_cforest_variables()`, model-frame/formula/sample
extraction and `sensitivity.table()`'s RandomForest branch. These inspect the
party S4 forest or dispatch its predict method. Capitalized `RandomForest`
is distinct from the separate randomForest package's lowercase class.

`inst/datasets/small_dataset.R:15` constructs a cforest teaching model; stored
`small_rf` and its documentation preserve that public example. Tests contain
15 `cforest()` and 9 `cforest_unbiased()` calls across seven files (full locations
in `dependency-call-sites.json`), covering prediction/classification, integer and
factor metadata, marginal standardization, estimates/sample helpers and
`testvisualize_othermods/cforest.svg`. No `ctree()` or non-forest party functionality,
namespace import, startup hook, or direct JASP/jamovi adapter/QML use was found.
The four documented lm/glm/lmer analyses do not fit party forests.

**Optional installation is technically plausible, not yet established by a changed
package:** the S3 methods can remain and their party-dependent entry points can
require the package only for a forest operation. Preserve all methods, data and
ordinary behavior when party is installed, add actionable missing-package messages,
and test namespace loading plus non-forest analyses without it. Serialized S4
example restoration and predict/varimp registration need explicit checks. Merely
moving Imports to Suggests cannot demonstrate any of this and was not done.

**Runtime optionality:** a user asking for forest functionality still needs party
and its current methods; that combination's licensing question remains. **Bundling:**
the current compiler installs direct Suggests too, so moving the declaration would
still bundle party on this builder. Omitting it needs a supported builder/staging
agreement. **Licensing:** absence from a particular binary and absence of an actual
combined runtime may narrow distribution scope, but an optional declaration alone
is not a legal cure. Preserve normal R/JASP declarations unless a specific future
change is authorized; do not move support into flexrf or remove it.

#### ggplot2-derived retained code: mapped grants and residual portions

The official ggplot2 license transition is commit
[`1edc33aa`](https://github.com/tidyverse/ggplot2/commit/1edc33aac743b27da2f1abc6fa112cc8d889fc18)
(2020-12-14). Its DESCRIPTION, LICENSE and full LICENSE.md identify MIT and
copyright ggplot2 authors. Exact source at that commit was compared with retained
Flexplot code by parsed function bodies, ignoring whitespace and explicit local
namespace/name changes where stated. Historical v3.3.0 utilities and three earlier orientation revisions were also inspected.
The original geom_jitterd introduction is Flexplot `c89fcef3` (2019); later jitter-
dodge/orientation/collision additions are retained, so the investigation is not
limited to that original 179-line file.

| Retained portion | Identified upstream source at MIT transition | Finding / permission disposition |
| --- | --- | --- |
| `geom_jitterd` wrapper; `position_jitterd` / `PositionJitterd` | `R/geom-jitter.r`, `R/position-jitter.r` | Substantial shared wrapper/setup/seed/transform structure is available under MIT; local density-specific functions/parameters differ. Preserve upstream notice and separate local modifications. No blanket extra permission needed for the demonstrably matching MIT portions. |
| `position_jitterdodged` / `PositionJitterdodged` | `R/position-jitterdodge.R` | Substantial constructor/dodge/setup structure remains available under MIT. Local names/density transforms differ; equivalent upstream behavior is not a reason to replace code during investigation. |
| `with_seed_null`, `collide_setup` | `R/utilities.r`, `R/position-collide.r` | Exact parsed function bodies match after whitespace normalization. Existing MIT grant supplies a concrete permission basis, subject to retaining its notices. |
| `collide` | `R/position-collide.r` | Substantial shared code; retained older sorting, plyr calls, warning and return behavior differ. MIT covers matching upstream portions; review the specific residual older expressions before declaring the entire local function cleared. |
| `has_flipped_aes` | historical `R/utilities.r` and MIT transition version | The complete parsed local body exactly matches upstream revisions `9b667b94` and `b122e2ae` (2019 GPL-2-era utilities). Initial orientation/group logic overlaps MIT source, but the retained numeric/integer/regular-spacing heuristic tail is absent from the MIT version. No applicable later grant was established for those residual historical portions. Narrow permission clarification or an independently specified replacement remains appropriate. |
| `flip_data` | `R/utilities.r`; current Flexplot delegates actual flip to `ggplot2::flip_data` | Local short wrapper and older first-element default differ from MIT's `any()`/renaming implementation. No large copied flipping engine remains locally; do not characterize the wrapper as an uncleared entire ggplot2 subsystem. |
| `create_layout_flex`, `scales_transform_df_flex` | `R/layout.R`, `R/scales-.r` | Exact bodies after the documented local-name/namespace normalization. Existing MIT source grant established for those matching portions. |
| `empty_flex` | `empty()` in `R/utilities.r` | Retains a small subset of MIT-covered checks, omitting is.waive. Low additional rights concern; retain attribution with the other helpers. |
| `new_data_frame_flex` | historical ggplot2 constructor introduced by `92d27779`; retained code in `R/marginal_plot.R` | Historical provenance located, but the constructor is absent from the inspected MIT transition tree and no identical later MIT grant was established. Keep this limited question open. A small base-R implementation from documented shape/recycling requirements is practical if authorized. |

`mp.density`/`jitterd` are Flexplot's density-specific additions; similarity to a
jitter wrapper does not establish that the density algorithm was copied from
ggplot2. This mapping establishes permissions for identified matching upstream
portions, not authority for every historical line or local contribution. The least
disruptive next step is preserve the precise provenance/notice record and ask only
about unresolved residual portions, or independently implement those small helpers
if preferred. No notices or sources were changed. The older clearance sheet's
blanket ggplot2 question can therefore be narrowed substantially.

#### Stack Overflow helpers: bounded replacement feasibility

| Helper | Current specification / size | Actual production caller and coverage | Independent implementation and risks |
| --- | --- | --- | --- |
| `extract_plot_method` | About 24 lines; builds second layer data/aesthetics/layout/scales, asks its stat for resolved smoothing parameters, converts mgcv gam function identity to the string `gam`, returns parameter list used for method/formula/se | Called only by public `marginal_plot()` at `R/marginal_plot.R:41`. Three approved marginal-plot SVG cases cover default, lm and quadratic paths; no comprehensive direct method-resolution unit matrix | Practical, medium scope (roughly half–one day plus tests): specify the observable method/formula/se contract and retrieve resolved parameters through an independently designed path. Risks: ggplot2 3.5/4 internals, automatic loess/gam resolution, layer order, facets/transforms, extra fitting/RNG/warnings. A cosmetic rewrite is insufficient. |
| `keep_singles` | Five-line helper; converts inputs to column lists, identifies values occurring exactly once (all members of repeated-value classes excluded), returns selected column names from first argument | Called only by `get_same_columns(...,return_unique=FALSE)` in `R/partial_residual.R:185`; one direct test compares original/reduced model matrices and expects `health`. Default get_same_columns behavior is separately tested | Small independent implementation, a few hours including edge cases. Preserve value equality, duplicate multiplicities, original order, types/attributes, matrix/data-frame/list/name and NULL quirks. Do not substitute ordinary unique() or silently repair behavior. |
| `fif` | About 40 lines including blanks (~22 nonblank executable lines); recursively selects filenames by regex, optionally filters text using system `file`, scans regex/case-insensitively, prints file/line/text matches or no-results message | No production caller found; unexported retained utility. Two tests check only negative/no-result searches | Small independent base-R implementation, a few hours plus fixtures. Preserve console format, regex/case/recursion defaults and behavior with binary files, unavailable file command, unreadable paths, encodings and paths containing spaces. Do not delete it just because callers were not found. |

Those sizes and common operations make bounded independent implementations viable,
not automatically noncopyrightable. Exact copied revisions, attribution and any
independent grant remain unresolved. A properly independent implementation after
approval may avoid three separate permission conversations; it must follow a
written behavior specification and meaningful tests, not merely rename variables.

#### Contributor rights: narrowed retained-source inventory

Whitespace/move-aware blame and original `-w` commit diffs were reviewed across
current R/JASP and four QML files. The retained-line inventory is a provenance aid,
not an ownership or copyrightability ruling.

- **TimKDJ / d969ae17** remains the principal substantial contribution to clear:
  concrete examples include `theme_it` and `addGgplotThemeLayer` in
  `R/jasp_common.R:440–464`, readiness/plot/table handling in JASP adapters, and
  retained QML control structures across all four forms. About 180 nonempty lines
  are still attributed to that commit in the reviewed files, including syntax;
  the original 695 additions are not all retained substantive new work.
- **Joris Goosen / 1c7235fd:** the current reviewed R files no longer attribute the
  earlier readiness checks to this commit; five retained QML lines are imports,
  Form/braces and a closing brace. This narrows the case substantially. Do not
  automatically require individual relicensing consent for those structural edits;
  ask JASP collectively whether a broader applicable grant/ownership record exists.
- **Don van den Bergh / 6cff7b45:** mechanical jaspGraphs qualifications; no retained
  lines attributed to that commit in the reviewed file after subsequent edits.
  **Shun Wang / 5cfcd220:** small Unicode-string changes; **Tim Van Rillaer /
  7fce8efa:** one missing argument. These are not established substantial retained
  contributions requiring separate assignment requests. Preserve provenance.

One focused conversation with the **JASP developers collectively** can reasonably
ask about the applicable contribution terms, institutional rights, TimKDJ's retained
work and the scope of the existing GPL >=2 JASP descriptor. A team answer must
identify authority/applicable grants; membership or Git authorship is not authority
to relicense everyone else's work. If they cannot establish authority for a
substantial retained portion, contact that holder separately. JASP developers
cannot supply missing cowplot/party, ggplot2 or Stack Overflow rights merely by
endorsing Flexplot. No CLA/assignment was invented and no one was contacted.

#### Prioritized choices (engineering estimates, excluding correspondence delays)

| Priority / issue | Least disruptive practical route | Alternative and estimated implementation / validation scope |
| --- | --- | --- |
| 1. Flexplot own/contributor grant | Confirm intended GPL >=2 scope and retained substantial contribution authority, preferably one JASP-team clarification | Then harmonize notices only with approval; small metadata/notice work, followed by identity/build validation. Unknown rights cannot be fixed by editing DESCRIPTION. |
| 1. cowplot combination | One precise request for an existing applicable compatible grant can avoid all rendering changes | If avoiding correspondence is preferred, authorize replacement using existing patchwork: roughly 1–2 days, 21 production + 5 test + 6 vignette call sites, affected diagnostics/JASP components and visual review. No automatic baseline changes. |
| 2. party combination | Obtain compatible permission while preserving all forest functionality and standard distribution | Optional installation + approved jamovi staging is roughly half–one day of package/guard work plus absent/present-party, S4 example and forest validation; builder support and combined-runtime licensing still need clarification. Moving to Suggests alone is ineffective. |
| 2. ggplot2 residual code | Use the identified existing MIT grants for matching portions and preserve their notices; clarify only residual historical helpers | Independently implement constructor/orientation residuals after approval: small-to-medium scope, potentially half–two days including density/dodge edge cases and visual validation. No broad ggplot2 relicensing request is justified for already matched MIT code. |
| 2. Stack Overflow helpers | Independently implement the three specified helpers after approval to avoid multiple author conversations | Roughly 1–2 days combined with direct behavior tests and three marginal SVGs; asking relevant holders for compatible permission can instead preserve exact current behavior. |
| 3. ggsci/reformulas | Use existing GPLv3 grants once Flexplot and GPL-2-only portions have a common permitted path | No blanket upstream permission request needed on that path. A retained GPL-2-only strategy would need additional relevant permissions and is more disruptive. |
| 3. documentation/development packages | Retain standard bundling with applicable source/notice obligations unless jamovi supports narrower staging | Builder clarification only; no root Suggests purge, package split or architecture change. Their archive presence alone is not proof of a combined-work conflict. |

Any production/dependency/license implementation changes the validated candidate
and requires authorization plus proportionate subsequent regression. GPL >=2 is
still the preferred conditional harmonization; it is not yet cleared. A valid
GPLv3-compatible path does not itself establish a new JASP barrier, but no JASP
functional or full-distribution compatibility certification is claimed.

## Stage 12D.1 — regression contract reconciliation (2026-11-27)

This checkpoint supersedes Stage 12D's stale-expectation/metadata technical gate;
it does not supersede its licensing gate or platform limitations. Candidate HEAD
remains `882d1c90` on `ggplot-objects`, version 0.27.0. Only tests, validation
metadata and these development records changed. No commit or external action was
performed.

### Disposition and traceability

The [complete reconciliation record](e2e/STAGE-12D1-RECONCILIATION.md) explains the
original expectation, accepted behavior/implementation commit, revised expectation
and retained regression protection for every related group. The original immutable
failure inventory contains 82 records: package 59 failures/2 errors; native 15
failures/5 errors/1 warning. The final per-record `failure-disposition.json` retains
each original message and source expression, maps it to that rationale and verifies
its exact file/test case now passes without failures, errors, warnings or skips.
No genuine production defect or unresolved statistical decision was established
by these records. Independent model fits, numerical expectations, reference
specifications and original tolerances are preserved.

Reconciled contracts are default-off/eligibility-dependent p display, column-note
keys and one superscript at the first applicable visible header, recursive
bibliography-only collection, cluster wording, CAS adjustment guidance independent
of optional ghosts, omission of routine Wald notes and title/subtitle editor rows.
The diagnostic subprocess warning resolves through the corrected cluster-text
expectation; no unexpected warning is suppressed. The eight-structure/method Wald
loop now completes beyond its formerly erroring note access.

### Validation metadata

The frozen/current inventory delta is exactly two added definitions and eighteen
changed definitions, all from prior approved production commits. New definitions
are visible `glmgeneralized.familySelection` and hidden
`mixedmodel.comparisonPAvailable`; the reconciliation record lists every old/new
change and authority, and ignored `option-definition-delta.json` retains exact JSON.
All 152 current options have mappings; no production control is exposed or added.

All 23 hidden-native initializations are corrected: 22 GLM cases use concrete
public family selection or the fresh automatic path, and FP-13 restores its
operational paired-differences saved option instead of clicking an absent control.
Manual family paths deliberately select an alternative then the intended concrete
value. Each choice must settle/publish before the next; predictors remain
unassigned during initialization. Headless R6/document construction explicitly
initializes the declared internal family and is not described as GUI interaction.
GLM-24 restores an explicit Auto saved fixture for that checkpoint; it does not
invent an Auto dropdown item. Hidden expected state is checked as derived saved
state. Negative tests still reject hidden setters and now reject hidden visible
expectations and invalid concrete paths.

Four missing mappings now have explicit coverage: diff via FP-13's actual protobuf
roundtrip and independent plotted pair differences; family via GLM-24 restoration/
derived state; familySelection via concrete choices; comparisonPAvailable via
MM-07/08/09 with independent ML/LR/df/p checks. MM-08 restores a retained preference
rather than attempting to click a disabled checkbox. All 77 IDs, 267 checkpoints,
156 reference specifications, original expected option values (visible or derived),
original diagnostics/statuses and GUI verdicts are preserved. Only inventory,
coverage and scenario-index artifacts regenerated, byte-for-byte reproducibly;
13 numerical artifacts and 140 SVGs remain unchanged. Planned GUI checkpoints have
not been retrospectively marked passed.

### Verification

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D package | 25,193 | 59 | 2 | 0 | 0 | 823 |
| Stage 12D native | 5,011 | 15 | 5 | 1 | 0 | 106 |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |

All **140/140 approved SVG comparisons pass exactly**. Package elapsed 1094.1422 s; native 310.1296 s. **Technical regression checkpoint: green.** Licensing readiness: unresolved.


Affected files and metadata validators passed before the complete runs: package
2,421 assertions/57 cases; native 1,135/23; linked native contracts 526/28, all with
zero failures/errors/warnings/skips. Initial reconciliation probes found 42 new
source assertion failures (overly broad superscript placement and R-object identity)
and eight native oracle-setup failures (omitted declared internal families). These
were corrected against the prior one-marker policy and independent numeric checks,
not by changing production or frozen numbers. Raw iteration evidence is retained.
The initial source/native runs had no errors, warnings or skips.

The full runs used an isolated candidate export overlaid with the reviewed test/
metadata changes and the existing Stage 12D runners, max-fails disabled, NOT_CRAN
true and snapshot-update mode empty. All approved SVG comparisons used the approved
ARM64 macOS / R 4.5.0 / ggplot2 4.0.3 / vdiffr 1.0.8 environment. No new framework,
warning suppression, tolerance relaxation or visual reference update was introduced.

### Build/integration reuse and limits

All 300 production/build inputs match `882d1c90` byte-for-byte and retain source
SHA256 `a700833d24f2e8c00f090351fa14d5a267c596193255e2a791a4522a6b57610d`.
The existing module preflight passed: version 0.27.0, verified 1,101-file installed
payload and archive SHA256
`316f140eae5b499700fccca38f725591fe38b152a82c720d028e6ffef84b1ec3`,
payload SHA256
`875985415f8ace8a0110f587958ccd0d6dc12bbb004307757d6955b6ddaf45ed`.
All 76 runtime package versions, selected libraries and license metadata match
Stage 12D. All 153 protected-file hashes and 85 indexed Stage 12D evidence hashes
match. Licensing-clearance/provenance files are untouched.

These checks support reuse of Stage 12D's clean dependency-enabled build,
installation, ordinary R install, installed four-analysis/independent-fit checks,
forest smoke, Data Library and accepted title/save/export GUI evidence. No expensive
installation, new GUI campaign or JASP campaign was repeated. Windows/Linux/Intel
macOS evidence remains unavailable; ARM64 success does not establish those builds.
The existing accepted LM clipping warnings outside these suites are unchanged.
Licensing remains a separate unresolved distribution gate. No dependency alternative,
license notice, production behavior, version, branch, tag or submission changed.

Evidence: ignored `.jamovi-dev/stage12d1/` contains full and targeted summaries,
per-case CSVs/results RDS, logs/sessions/runners, visual results, all-82 disposition,
option delta, manifest preservation review, source/installed identity checks,
runtime inventory and evidence index. Original `.jamovi-dev/stage12d/` evidence
remains immutable. Reviewable changes are the test helper/affected test files,
E2E manifest/generator/prepared-document helper and three generated metadata files,
this audit, handoff and reconciliation record. No binary artifact is staged or
tracked. Work stops here without committing.

## Stage 12D.2 — cowplot replacement review checkpoint (2026-11-27)

Accepted Stage 12D/12D.1 records and tests were reviewed and committed as
`69d29c24` on `ggplot-objects`, without pushing. Before that commit, all 300
production/build inputs matched `882d1c90`; all 153 protected files and original
85 indexed Stage 12D evidence files matched their hashes. The migration below is
uncommitted and version 0.27.0 remains synchronized.

The [complete migration record](STAGE-12D2-MIGRATION.md) lists all 21 original/current
production sites, six vignette calls, five test legend inspections, downstream
class/annotation handling, bounded JASP tests, full evidence and every changed
visual pair. No production compatibility wrapper was introduced. The shared helper
is test-only, replacing repeated all-guide-box inspection. NAMESPACE already had
no cowplot directive; DESCRIPTION removes only the cowplot Import. The LM diagnostic
canvas uses plot_annotation to retain child labels; JASP plot-list initialization
avoids the pre-existing ggplot2 4 rep(object) failure. No statistical logic, option
definition, public signature, unrelated dependency or license changed.

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.2 package | 25,827 | 12 | 0 | 0 | 0 | 829 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |
| Stage 12D.2 native | 5,321 | 0 | 0 | 0 | 0 | 110 |

Visuals: **128/140 exact matches; 12 changed references**, all observed. Every package failure is an unchanged visual-reference comparison. No nonvisual regression failure, error or unexpected test warning remains. Package elapsed 1120.5584 s; native 567.5682 s. References remain protected, with no waiver or automatic update.

The remaining failures are visual acceptance gates, not waived tests. Side-by-side
review finds layout/alignment/spacing changes with retained semantic content; the
maintainer must review them before any explicit baseline update or migration commit.
All 153 protected files, numerical oracles and original evidence remain unchanged.
The existing framework/runners and approved SVG environment were reused; full
visual candidates are outside _snaps. No new framework, increased tolerance or
unexpected-warning suppression was introduced. See the migration record for honest
focused-test iterations, raw state/startup advisories and existing vignette warnings.

Clean dependency-enabled build/install passes. The installed closure is 75 versus
76 before: only cowplot removed, all other versions unchanged. Bundled packages
remain the same 45 because cowplot was already supplied by jamovi; neither archive
contains it. All 1,101 final installed payload files verify, all four documented
installed fits/renderers pass, and 46 installed title assertions pass. The actual
LM assumptions renderer has a before/after PNG. Updated NEWS and the targeted wide-legend vignette correction are included in the
final archive. The vignette alone changed after the full suites; production R/
dependency/test inputs match, and actual affected chunks were rerendered. No full GUI/Data Library campaign was repeated: their source/data
are unchanged. No cross-platform certification is added.

The updated [licensing action sheet](LICENSING-CLEARANCE.md) closes the removed
direct cowplot path for the tested distribution. Independent host presence and
unavailable optional/legacy JASP closures are distinguished from active coupling.
Own/contributor grants, party, residual incorporated code and Stack Overflow rights
remain unresolved. No overall licensing clearance, external correspondence or JASP
campaign occurred. Current upstream patchwork decoding support is source evidence,
not certification of a legacy host.

Evidence is in ignored `.jamovi-dev/stage12d2/`: summaries/cases/RDS/logs/sessions,
source/build/installed identity and dependencies, visual candidates/review gallery,
focused probes, vignette warning comparison, roundtrip and immutable evidence index.
Only the earlier checkpoint was committed. Stop for migration/visual review.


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
