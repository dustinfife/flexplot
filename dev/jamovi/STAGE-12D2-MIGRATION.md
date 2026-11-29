# Stage 12D.2 — cowplot migration review

**Subsequent status (2026-11-29):** the maintainer approved the 12 visual
comparisons and accepted the cleanup/fitting clarifications. See the final
[Stage 12D.6 validation record](STAGE-12D6-VALIDATION.md). Pending-review language
below describes the historical checkpoint, not the final technical status.

Checkpoint `69d29c24` contains accepted Stage 12D/12D.1 tests and records.
The migration is uncommitted, version 0.27.0; no push/merge/tag/submission.

## All 21 migrated production call sites

Original locations refer to `69d29c24`. New calls preserve their original order,
row/column settings and relative weights, with explicit blank plot_spacer cells.
No general-purpose compatibility layer or production composition helper was added.

| Original location | Current location | Replacement expression |
| --- | --- | --- |
| `R/visualize.R:143` | `R/visualize.R:143` | `step3 = patchwork::wrap_plots(step3, step3b, ncol=2, widths=c(.6, .4))` |
| `R/visualize.R:154` | `R/visualize.R:154` | `step3 = patchwork::wrap_plots(step3, step3b, ncol=2, widths=c(.6, .4))` |
| `R/visualize.R:391` | `R/visualize.R:391` | `top.row =suppressMessages(patchwork::wrap_plots(histo, res.dep,ncol=2))` |
| `R/visualize.R:392` | `R/visualize.R:392` | `bottom.row =suppressMessages(patchwork::wrap_plots(patchwork::plot_spacer(), sl, patchwork::plot_spacer(), ncol=3, widths=c(.25, .5, .25)))` |
| `R/visualize.R:393` | `R/visualize.R:393` | `plot = suppressMessages(patchwork::wrap_plots(top.row, bottom.row, nrow=2))` |
| `R/visualize.R:395` | `R/visualize.R:395` | `plot = suppressMessages(patchwork::wrap_plots(histo, sl, ncol=1))` |
| `R/visualize.R:401` | `R/visualize.R:401` | `top.row = suppressMessages(patchwork::wrap_plots(step3, histo, ncol=2))` |
| `R/visualize.R:402` | `R/visualize.R:402` | `bottom.row = suppressMessages(patchwork::wrap_plots(res.dep, sl, ncol=2))` |
| `R/visualize.R:405` | `R/visualize.R:405` | `top.row = suppressMessages(patchwork::wrap_plots(patchwork::plot_spacer(), step3, patchwork::plot_spacer(), ncol=3, widths=c(.25, .5, .25)))` |
| `R/visualize.R:406` | `R/visualize.R:406` | `bottom.row = suppressMessages(patchwork::wrap_plots(histo, sl, ncol=2))` |
| `R/visualize.R:413` | `R/visualize.R:413` | `bottom.row = suppressMessages(patchwork::wrap_plots(histo, res.dep, sl, ncol=3))` |
| `R/visualize.R:417` | `R/visualize.R:417` | `bottom.row = suppressMessages(patchwork::wrap_plots(histo, sl, ncol=2))` |
| `R/visualize.R:421` | `R/visualize.R:421` | `plot = suppressMessages(patchwork::wrap_plots(top.row, bottom.row, nrow=2, heights=heights))` |
| `R/visualize.glm.R:89` | `R/visualize.glm.R:89` | `step3 = patchwork::wrap_plots(step3, step3b, ncol=2, widths=c(.6, .4))` |
| `R/jasp_common.R:431` | `R/jasp_common.R:431` | `plot = patchwork::wrap_plots(plot_list, ncol=ceiling(sqrt(length(plot_list))))` |
| `R/jasp_common.R:433` | `R/jasp_common.R:433` | `top.row =suppressMessages(patchwork::wrap_plots(plot_list$histo, plot_list$res.dep,ncol=2))` |
| `R/jasp_common.R:434` | `R/jasp_common.R:434` | `bottom.row =suppressMessages(patchwork::wrap_plots(patchwork::plot_spacer(), plot_list$sl, patchwork::plot_spacer(), ncol=3, widths=c(.25, .5, .25)))` |
| `R/jasp_common.R:435` | `R/jasp_common.R:435` | `plot = suppressMessages(patchwork::wrap_plots(top.row, bottom.row, nrow=2))` |
| `R/linmod_jasp.R:171` | `R/linmod_jasp.R:171` | `uniplot$plotObject <- patchwork::wrap_plots(plot.list, ncol=nc)` |
| `R/glinmod_jasp.R:116` | `R/glinmod_jasp.R:116` | `uniplot$plotObject <- patchwork::wrap_plots(plot.list, ncol=nc)` |
| `R/mixedmod_jasp.R:233` | `R/mixedmod_jasp.R:233` | `uniplot$plotObject <- patchwork::wrap_plots(plot.list, ncol=nc)` |

## Other affected paths

* jamovi LM calls visualize(..., plot="residuals") indirectly. Its outer white
  canvas styling now uses plot_annotation(theme=...), preserving all child titles
  and axis labels instead of blanking the last child with patchwork's + semantics.
* The three JASP univariate adapters initialize plot.list with list(a), then fill
  every original slot. The former rep(a,...) attempt fails with an S7 ggplot under
  ggplot2 4 before composition, even on the old candidate. No model/readiness/
  option behavior changed. Host allocation and encoded names alone are substituted
  in focused tests; real adapter plots/themes/layouts are exercised.
* Two retained LM side-by-side branches use a free terms symbol (and f in the
  supplied-formula branch). Controlled closure probes test their composition only;
  their pre-existing formula-selection conditions were not changed. Public LM/GLM
  and every diagnostic layout are separately tested through the real methods.
* Five get_plot_component legend inspections across four existing tests now use
  test-only flexplot_test_legend_boxes: ggplotGrob plus all guide-box positions.
  Visible/hidden legend assertions remain. No production helper was introduced.
* All six executable vignette composition calls migrated, including the existing
  pre-built gtable child. Both actual affected chunks and their prerequisites
  execute and render. The 12 loess numerical-neighborhood warnings are identical
  to the prior example after trimming a final newline; none was hidden.
* Four JASP dependency lists now name patchwork. Old inactive commented examples
  were updated/removed. The unused article bibliography entry and historical audits
  remain provenance, not active calls.
* DESCRIPTION removes only cowplot from Imports. NAMESPACE contained no cowplot
  directive before or after; all migrated production APIs are namespace-qualified.

## Return classes and downstream contract

Composed plots are patchwork objects, still inheriting ggplot and retaining flexplot
where previously attached. Individual uncomposed model plots retain their original
classes. Child geometry/data are unchanged. Printing, PNG/PDF saving, nesting,
annotation and real R6 LM assumptions rendering are tested. A composite should be
inspected with patchworkGrob, and edited with plot_annotation for the whole title,
& for shared themes or [[i]] for child edits. A direct + theme/labs on patchwork
uses patchwork's last-child semantics. No claim is made that ggplot_build returns
all children. The only affected production canvas edit was adapted accordingly.

Current upstream jaspBase [registers decodeplot.patchwork](https://github.com/jasp-stats/jaspBase/blob/master/NAMESPACE).
That is source evidence of support, not certification of the user's installed JASP
version. Optional JASP packages were unavailable at the jamovi build repositories;
no JASP installation or comprehensive host campaign occurred. Focused adapter
boundary tests and standard-theme rendering pass; the existing JASP-theme dispatch
probe remains. Actual JASP host/font/plot-editing behavior remains outside this stage.

## Dependency and licensing scope

Selected runtime closure: 76 → 75, only cowplot removed; all other versions
unchanged. Bundled packages: 45 → 45 with the same versions and no cowplot in either
archive; the prior module used the independent jamovi jmv library's cowplot 1.1.3.
The new source has no active edge to that host package. The builder's root Suggests
plus hard-transitive closure also excludes cowplot for the resolved packages.
Unavailable optional jaspBase/jaspGraphs prevent an installed optional-JASP closure
claim. Current upstream versions do not directly import cowplot, unlike the older
historical jaspGraphs investigated in Stage 12B; legacy host closures may differ.
No host package or unrelated dependency was changed. See the updated licensing
sheet; own/contributor grants, party and incorporated-code questions remain open.

Patchwork's native alignment/spacing can differ even with preserved order and
weights. [Official wrap_plots documentation](https://patchwork.data-imaginist.com/reference/wrap_plots.html)
and [layout guidance](https://patchwork.data-imaginist.com/articles/guides/layout.html)
explain panel-relative sizing, nesting and spacers. Such differences require visual
review; no reference has been updated and no visual failure is waived.

## Verification and review status

The complete results follow. Functional checks pass; exact visual acceptance remains
open until the maintainer reviews the changed references. This is not a green
overall release checkpoint or permission to commit.

| Suite | Passed | Failed | Errors | Warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 12D.1 package | 25,680 | 0 | 0 | 0 | 0 | 823 |
| Stage 12D.2 package | 25,827 | 12 | 0 | 0 | 0 | 829 |
| Stage 12D.1 native | 5,318 | 0 | 0 | 0 | 0 | 109 |
| Stage 12D.2 native | 5,321 | 0 | 0 | 0 | 0 | 110 |

Visuals: **128/140 exact matches; 12 changed references**, all observed. Every package failure is an unchanged visual-reference comparison. No nonvisual regression failure, error or unexpected test warning remains. Package elapsed 1120.5584 s; native 567.5682 s. References remain protected, with no waiver or automatic update.

Final focused composition run: 211 passing assertions, 10 expected reference
mismatches, zero errors/warnings/skips, 11 cases. Earlier affected legend-file
checks passed; the initial probe's two new fixture errors were corrected (use a
real two-layer grayscale diagnostic; replace the S7 rep initialization). An
explicit expected-warning assertion preserves the known GLM y-clipping warning.
Native focused renderer run: 61 passing assertions, zero unsuccessful expectations,
three cases. The initial new renderer fixture used the wrong result identifier;
that test setup was corrected to assumpplot. All raw iteration evidence is retained.

An extra RDS probe originally compared raw R/S7 object identities, which include
reference environments. It now compares exact rendered SVG, labels and independently
built child data at tolerance zero across reload; these pass, as do shared theme
edits with geometry unchanged and no cowplot namespace loaded. No existing test
was weakened or reference/tolerance changed to achieve this.

Native raw logs retain six jmvcore oversized-state advisories and one testthat
startup advisory, the same counts as Stage 12D.1. These are separate from zero
structured test warnings. Both affected vignette examples have the same 12 loess
warnings before and after, without suppression; fixed seeds are used for their
before/after review images. A full article/PDF render was not attempted.

## Installed module and dependency evidence

Fresh empty-cache compiler 28.17 dependency resolution/build succeeded. Its
unavailable optional jaspBase/jaspGraphs warning is retained. Installation from that
fresh staging succeeded. A dependency-free packaging refresh includes updated NEWS;
no dependency resolution or broad regression was repeated for that documentation
refresh. After the full suites, the second vignette alone was adjusted with
wrap_elements to preserve whole-plot widths around wide legends; its real chunks
were rerendered. Production R functions, dependency inputs, test files and all
option definitions are identical to the full-suite inputs. The suite source hash
is 08e18ca383cef407b5c785a93560f925d84eb93536af791fdf3db44f7b9cb318;
post-suite-documentation-delta.json proves the sole later build-input change.
The final fingerprint below includes that documentation correction. All 1,101 archive payload files verify against installation. The final
installed LM assumptions PNG renders under ggplot2 3.5.2 / patchwork 1.3.0; source
regressions use the approved ggplot2 4.0.3 / patchwork 1.3.2 environment. All four
documented installed analyses render and independently fitted coefficients agree;
46 installed title assertions pass across two cases. Those integration results
apply to the same production functions as the NEWS-only refresh. Source/dependency
versions and payload hashes are retained. No Windows/Linux/Intel macOS build result
or comprehensive JASP certification is claimed.

Production/build SHA256: `35f888c730685570a776ed2996f3a3360b8c7e848f1d64c0ee928d35a7349ee5`.
Final archive SHA256: `28c9a27f195b603e3c8152ddeeaee5a3506afe04d2f26f4e69225f5a397fc1de`.
Payload SHA256: `f93aa4a66ba0cd5d9ac80602a05856ceda5bcb5bee3470fba8e529f8e45cca5d`.

## Visual review requiring authorization

The changes are classified as layout/alignment/spacing differences in the affected
composites; no missing panel, title, label, legend or statistical result was found
in the reviewed pairs. Fixed-aspect/tick placement follows the resized panels.
The old SVGs also include test-name titles injected onto cowplot outer canvases by
vdiffr. Its print_plot.ggplot injects that title only when p$labels has no title;
patchwork exposes a child title, so that test-only outer title is absent. User
child titles remain, and explicit plot_annotation titles render correctly. No
helper or reference was changed to hide this difference.
This is an engineering assessment, not approval to replace references. The stored
SVG comparisons still fail. Inspect all pairs at full size before deciding.

| Approved reference | Side-by-side review image | Disposition |
| --- | --- | --- |
| `testvisualize_linearmodels/ttest.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--ttest.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/regression.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--regression.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/regression-residuals-only.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--regression-residuals-only.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/ancova.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--ancova.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/ancova-resids.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--ancova-resids.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/factorial-anova.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--factorial-anova.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/multiple-regression.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--multiple-regression.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/visualize-with-formula.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--visualize-with-formula.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/four-variables.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--four-variables.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_linearmodels/related-t-test.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_linearmodels--related-t-test.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_mixed/mixed-diff-lines.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_mixed--mixed-diff-lines.png) | Layout/spacing change; awaiting maintainer approval |
| `testvisualize_mixed/visualize-scaled-variable-with-mixed-model.svg` | [Before / after](../../.jamovi-dev/stage12d2/visual-review/testvisualize_mixed--visualize-scaled-variable-with-mixed-model.png) | Layout/spacing change; awaiting maintainer approval |

Additional comparisons: [actual installed LM diagnostics](../../.jamovi-dev/stage12d2/installed-lm-comparison.png),
[vignette first layout](../../.jamovi-dev/stage12d2/vignette-comparison-1.png),
[vignette second layout](../../.jamovi-dev/stage12d2/vignette-comparison-3.png).
The local visual gallery and original SVG candidates are in ignored stage12d2
evidence. No baseline update, migration commit, push, merge, tag or submission.
