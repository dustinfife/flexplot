# Stage 12D.4 — bounded dependency cleanup review checkpoint

**Subsequent status (2026-11-29):** the maintainer approved the 12 visual
comparisons and accepted the cleanup/fitting clarifications. See the final
[Stage 12D.6 validation record](STAGE-12D6-VALIDATION.md). Pending-review language
below describes the historical checkpoint, not the final technical status.

Date: 2026-11-28. Branch `ggplot-objects`; HEAD remains `69d29c24`.
Version remains **0.27.0** in DESCRIPTION and jamovi/0000.yaml. This work and
Stage 12D.2 remain uncommitted. No visual references were updated.

The accepted [Stage 12D.3 audit](DEPENDENCY-AUDIT.md) is the investigation baseline.
The [cowplot migration record](STAGE-12D2-MIGRATION.md) remains a separate pending
review. Its 12 changed references still fail exact comparison and need approval.
This cleanup introduces **zero additional visual differences**.

## Implemented scope and dependency decisions

| Package | Decision | Evidence/reason |
| --- | --- | --- |
| tidyverse | Remove root Suggests | Replace article attachment with ggplot2/dplyr/magrittr; packaged Hulk example additionally loads Flexplot explicitly and uses stats::setNames. Remove unnecessary test attachment. No active umbrella requirement remains. The old data/generate_data.R occurrence is a comment. The earlier audit missed the active inst/datasets and test attachments; both are addressed here. |
| papaja | Remove root Suggests after successful article render | Explicit bookdown HTML supports the active article and write_bib request. Legacy .R front matter remains byte-identical; see format limitation below. |
| markdown | Remove root Suggests after successful engine migration | Its actual previous requirement was knitr::knitr → knit2html. The registered engine is now knitr::rmarkdown. Both article and README render in fresh sessions with markdown, papaja and tidyverse absent from loaded namespaces. No artificial preview path was introduced to retain an obsolete dependency. |
| bookdown, rmarkdown | Declare direct documentation Suggests | New direct declarations, already present in the previous closure/distribution or host; no newly resolved or bundled package. bookdown supplies html_document2/cross-references and the retained bibliography request; rmarkdown is the actual engine and metadata provider. |
| MASS and other runtime Imports | Retain | Qualified calls and runtime functions still require them. Namespace narrowing is not dependency removal. |
| jaspBase, jaspGraphs | Retain legitimate Suggests | Existing JASP adapters still use them. The clean jamovi CRAN resolver still cannot fetch them, as before. No Remotes, host metadata or JASP installation was changed. |
| ggsci, party, purrr, plyr, magrittr and other dependencies | Retain | No palette, forest, pipe, companion-package or broad helper rewrite. |

Current DESCRIPTION has 21 Imports and 14 Suggests; R/stats Depends remain.
All DESCRIPTION fields other than the authorized documentation Suggests match
the post-cowplot baseline. License remains GPL-2.

## Namespace narrowing

Originating roxygen declarations were edited and NAMESPACE regenerated using
roxygen2 7.3.2. Whole imports of R6, tibble and withr are removed; those packages
remain declared and their qualified uses remain. Patchwork's whole import becomes
only plot_layout and plot_spacer; qualified composition APIs and operators retain
normal namespace dispatch. Unused MASS::boxcox, mgcv::gam, utils::packageVersion
and four ggsci scale imports are removed. MASS::rlm is now explicitly qualified.
Whole ggplot2/stats and dplyr's filter/lag exclusions remain, as do magrittr's pipe,
rlang :=, purrr %||% and lme4/graphics imports. Exports and S3 registrations are
byte-identical. Generated R/00jmv.R and four .h.R files remain unchanged.

The stale Box-Cox help claim that the function calls MASS::boxcox was corrected
in roxygen and its generated Rd; the existing profile-grid calculation is unchanged.
Unrelated Rd regeneration output was restored to its baseline.

## MASS/fitting-method correction

The old smoother passed the string "rlm" to ggplot2's delayed method lookup.
Importing rlm into Flexplot's namespace does not make it visible to that lookup.
The fresh installed session reproduced the missing fit without MASS attached.
Built-ins now pass MASS::rlm or explicit stats fitters as functions. Logistic,
Poisson, Gamma and polynomial formulas/families keep their previous semantics.

Two small internal resolvers, local to the existing bivariate source, preserve
semantic aliases and resolve caller-local names before their environment is lost.
They are fitting-name resolution, not a replacement smoothing architecture.
Function-valued methods pass through; unsafe closure/string comparisons in shared
preprocessing and the added-variable entry path become identical() guards.
Public signatures are unchanged.

Two closely related corrections are explicit review items: documented method="glm"
now fits the intended default Gaussian GLM instead of silently using loess, and
an unresolvable fitter name raises a clear error instead of silently using loess.
No supported numerical oracle or statistical decision was changed to accommodate
the implementation. Ten supported aliases are compared with independently fitted
predictions; function-valued/local-name tests check both identity and OLS values.

The native regression installs into a temporary library and launches Rscript
--vanilla, using only the installed package (no load_all or sourced production).
MASS is installed/namespace-loadable but never attached before or after fitting.
It checks rlm/lm/loess/glm and a closure whose local name no longer exists outside
its creating call. The same probe passes against the extracted built-module
library and jamovi's existing library versions.

## Documentation rendering and limitations

The active article renders successfully to bookdown::html_document2 with TOC,
linked figures, embedded images and Pandoc citations. All 21 images are embedded;
21 figure IDs, 37 bibliography entries and 40 rendered math spans are present.
All 76 internal links have targets; no unresolved cross-reference markers remain.
Prose/caption math spans and citation keys match the pre-cleanup source exactly.
Author, affiliation, abstract and author note remain visible. The two former raw
LaTeX figures become include_graphics chunks, retaining source images/captions.
Reference markers and LaTeX presentation-only wrappers were adapted for HTML;
no analysis chunk or substantive paragraph was removed. The five pre-existing
illustrative eval=FALSE chunks remain unchanged in evaluation policy. Their
installation/pseudocode examples were not treated as executable analyses.

The former papaja::apa6_pdf declaration is in a 48-line, front-matter-only .R
archive with a private bibliography path; it has no executable article body.
That file remains byte-identical. Automatic provisioning of papaja/APA6 PDF
styling ends; recreating that historic format requires separate tooling. The
new supported rendered target is standard HTML. No PDF/LaTeX or DOCX rendering
certification is claimed; no substantive article content is lost.

README examples execute/render in a separate clean session with Flexplot 0.27.0
asserted up front. Its pre-existing missing flexplot.svg logo emits a Pandoc
resource warning; the README source is unchanged. Pandoc also emits existing
syntax-highlighting deprecation notices. Existing vignette warning=FALSE chunk
settings were preserved; no new warning suppression was added. The article's
inherited modeling/loess warning policy is not a claim that every chunk is
warning-free.

**Existing ancillary example defect retained:** inst/datasets/hulk.R reaches a
four-coefficient/six-column matrix multiplication and stops with non-conformable
arguments. The pre-cleanup script reproduces the same failure when Flexplot is
attached (it previously also depended on a pre-attached Flexplot). A later
four-coefficient/six-column expression is likewise inconsistent. The dependency
cleanup neither invents intended coefficients nor hides these lines. The active
article/README and four module walkthroughs pass. Repairing this exploratory
scratch script needs an intended-model decision; it does not demonstrate a
failure of the module analyses. The complete ancillary script is therefore
**not** certified executable; do not describe all example scripts as green.
The missing logo is cosmetic; the scratch-script issue is a bounded follow-up
outside dependency substitution, rather than a reason to redesign the package.

## Exact closures and actual distribution

Counts exclude Flexplot and R itself, include installed base/recommended nodes,
and distinguish strict Depends/Imports from hard installation dependencies
(which also include LinkingTo). Builder closure includes all root Suggests and
hard transitive dependencies, not recursive Suggests. Missing jaspBase/jaspGraphs
are reported separately, not invented as resolved packages.

| Environment/stage | Strict runtime | Hard installation | Resolved builder nodes |
| --- | ---: | ---: | ---: |
| Ordinary R, pre-cowplot | 70 | 72 | 168 |
| Ordinary R, post-cowplot | 69 | 71 | 167 |
| Ordinary R, cleanup | 69 | 71 | 116 |
| jamovi, pre-cowplot | 73 | 75 | 168 |
| jamovi, post-cowplot | 72 | 74 | 167 |
| jamovi, cleanup | 72 | 74 | 116 |

Runtime closures are unchanged by this cleanup; the earlier migration removed
cowplot. The jamovi hard closure contains 75 packages when Flexplot is included.
There are 51 fewer resolved builder nodes and zero additions. The full exact
sets are in ../../.jamovi-dev/stage12d4/closures.json.

| Actual module archive | Bundled R trees, including Flexplot | ZIP bytes |
| --- | ---: | ---: |
| Stage 12D pre-cowplot | 45 | 20,359,561 |
| Stage 12D.2 post-cowplot | 45 | 20,360,084 |
| Stage 12D.4 cleanup | 14 | 10,359,140 |

Actual archive reduction versus Stage 12D.2 is **10,000,944 bytes
(9.538 MiB; 49.12%). Removed package members account for
9,868,025 compressed bytes; ZIP total also includes metadata,
entries and the rebuilt Flexplot payload. No retained bundled package version
changed. There are no newly bundled packages.

Exactly 31 removed trees: `DBI`, `assertthat`, `bit`, `bit64`, `blob`, `clipr`, `commonmark`, `conflicted`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `httr`, `ids`, `litedown`, `lubridate`, `markdown`, `papaja`, `readr`, `rematch2`, `reprex`, `rmdfiltr`, `rvest`, `selectr`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `vroom`.

Exactly 14 retained trees: `Rttf2pt1`, `bookdown`, `coin`, `extrafont`, `extrafontdb`, `flexplot`, `ggsci`, `libcoin`, `modeltools`, `party`, `pscl`, `randomForest`, `strucchange`, `vdiffr`.

The D3 retained-markdown/bookdown model predicted 48 builder nodes, 28 module
trees and ~8.966 MiB compressed members removed. The verified engine migration
also permits removal of markdown/commonmark/litedown: 51 builder nodes and 31
trees removed, ~9.411 MiB compressed members. Thus the extra saving has an explicit
cause and is not an unexplained discrepancy. Actual closure variants remain
version/host-specific; this is an ARM64 macOS build, not a universal CRAN or
cross-platform lockfile. Host cowplot or packages independently used by JASP
are not uninstalled or altered.

Compiler 28.17 resolved from an empty isolated build cache using the same
2025-05-25 Posit binary snapshot and jamovi 2.7.41 runtime as Stage 12D.2, compiled
all four definitions, installed Flexplot inside staging and wrote the archive.
The expected unavailable optional JASP warning remains in build.log. A packaging
refresh reused those dependencies to include whitespace/help synchronization and
the final source stamp; it did not change dependency resolution. The initial
sandbox-local refresh could not access jamovi; the authorized compiler refresh
succeeded with access to the local runtime. No global libraries, running-module
installation, root build receipt or app settings were changed.

Final source/build SHA256: `5ba454555299daacb661bfc85537da0a76db04fdba291b9481cc95b68728281b`.
Final archive SHA256: `7989707b9542a4e52da4abefea241d074727cc6099c86e563288e76589a735bc`.
Archive: ../../.jamovi-dev/artifacts/flexplot_0.27.0-stage12d4.jmo.
Archive members are verified byte-for-byte against the extracted isolated payload.
This is **not** an installation into the user's running jamovi application.
The app still has the previously verified Stage 12D.2 module; no GUI campaign or
new global installation is claimed. The changed source invalidates using its old
receipt as proof of installation of this cleanup.

## Verification results and honest iterations

| Check | Pass | Fail | Error | Structured warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Focused package | 3,144 | 0 | 0 | 0 | 0 | 59 |
| Focused native/renderer, including fresh install | 64 | 0 | 0 | 0 | 0 | 4 |
| Existing approved-visual file selection | 830 | 12 | 0 | 0 | 0 | 106 |
| Extracted-module integration/title checks | 46 | 0 | 0 | 0 | 0 | 2 |

All 140 approved visuals were observed: 128 exactly match the protected references;
the same 12 Stage 12D.2 patchwork layouts differ. All 140 current candidates are
**byte-identical to the Stage 12D.2 candidates**, including those 12. No reference
update, tolerance increase, waiver or newly accepted visual difference occurred.
The visual-file selection is the existing infrastructure, not a complete package
suite; its 12 failed assertions remain real pending approvals.

All four documented analyses render from the extracted built module's installed
R library, with independent LM/GLM/mixed coefficients agreeing. LM assumptions
render under ggplot2 3.5.2 / patchwork 1.3.0. Source focused/visual checks use the
approved ggplot2 4.0.3 / patchwork 1.3.2 environment. Ordinary R CMD INSTALL passes
staged load checks. Fresh installed rlm/custom-method checks pass in both contexts.
No host-window GUI acceptance or comprehensive JASP result is implied.

Initial diagnostic iterations are retained. New test fixture mistakes included
positional glm data, an uncreated visual candidate directory and forwarding
unevaluated ggplot weights through a custom wrapper; corrected fixtures now test
ordinary unweighted caller-local fitters. An existing categorical sample-of-eight
assertion was stochastic: it demanded all three groups even when random sampling
selected only two. A local seed now fixes a fixture containing all groups while
preserving the exact row-count, alpha and three-colour assertions. New tests
localize their RNG state. No statistical assertion was changed to its observed
value. A README render overlapping staged installation selected the older global
package; it was rerun sequentially with an explicit 0.27.0 assertion and its final
session proves the correct package. These discarded iterations are not reported
as final passing evidence. Existing testthat/dplyr/magrittr startup build-version
advisories are distinct from structured test warnings.

All 153 protected visual/numerical files, 269 indexed Stage 12D.2 evidence files
and 69 indexed Stage 12D.3 evidence files retain their hashes. Old visual galleries,
licensing action sheet, R6 definitions/generated sources and public registrations
remain unchanged by D4. git diff --check and packaged-test boundary tripwire pass.
No full package/native campaign, reference update, JASP campaign, dependency/license
substitution outside scope, version increment, commit, push, merge, tag or submission.

## Licensing and remaining release gates

Removing the bundled assertthat and clipr trees closes their inclusion in this
candidate's module archive, not the licensing status of unrelated host installs.
Papaja/tidyverse/markdown removal also reduces notices/redistribution surface.
Bookdown remains bundled and ggsci/reformulas and party-related clearance questions
remain. Removing an import directive does not remove a declared or transitive
dependency. No claim of overall license compatibility follows from the size
reduction. [LICENSING-CLEARANCE.md](LICENSING-CLEARANCE.md) and its correspondence
remain unchanged; no external correspondence or license change occurred.

Maintainer review is needed for the existing 12 patchwork comparisons and this
cleanup, including the explicit glm/unknown-name behavior correction. The ancillary
Hulk model decision and missing README logo are documented follow-ups, separate
from module rendering. After review, run the existing complete package/native
suites and approved comparisons against the accepted candidate; perform final
installation/acceptance as authorized. Cross-platform validation and the separate
licensing/distribution gate remain open. Nothing here approves submission.

## Diff and evidence separation

The original 28-file pending working tree (cowplot migration plus D3 audit) was
snapshotted before cleanup. Stage 12D.4's exact incremental patch and before/after
file hashes are ../../.jamovi-dev/stage12d4/cleanup-only.patch and
../../.jamovi-dev/stage12d4/cleanup-files.json. Full git diff still includes the
uncommitted migration. The patch is a review artifact, not an instruction to
revert the shared working tree. It records D4 overlays on shared files separately
from pre-existing changes. No production composition path was rewritten again.

Reviewable D4 files, grouped by purpose:

- Dependencies/generated namespace: DESCRIPTION, NAMESPACE.
- Roxygen narrowing: R/data_documentation.R, R/flexplot.R,
  R/flexplot_bivariate_object.R, R/flexplot_jasp2.R, R/geom_jitterd.R,
  R/helper_functions.R, R/marginal_plot.R, R/plot_avp.R; generated
  man/boxcox_my_mod.Rd synchronizes the corrected existing algorithm description.
- Bounded fitting lookup/closure guards: R/flexplot.R,
  R/flexplot_bivariate_object.R, R/flexplot_helper.R, R/flexplot_subroutines.R,
  R/plot_avp.R.
- Documentation/example dependencies: vignettes/flexplot_psychmeth.Rmd,
  inst/datasets/hulk.R, tests/testthat/testflexplot_unconventional.R.
- Focused regression protection: tests/testthat/test-flexplot-bivariate-object.R,
  tests/testthat/test-flexplot-categorical-object.R,
  dev/jamovi/tests/test-jamovi-diagnostic-renderer.R and its new
  fixtures/fitting-method-session.R.
- Release records: NEWS.md, DEPENDENCY-AUDIT.md, RELEASE-READINESS-AUDIT.md,
  DEVELOPMENT-HANDOFF.md and this record (the last four are under dev/jamovi).

Ignored evidence contains logs, sessions, result RDS/JSON/CSV, exact closure sets,
archive member sizes/versions, rendered article/README, source/content checks,
all SVG candidates and original diagnostic scripts. Evidence is local to this
workspace; share it explicitly if review is moved elsewhere.
