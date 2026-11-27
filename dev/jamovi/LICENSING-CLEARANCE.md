# Licensing clearance actions for Flexplot 0.27.0

Prepared 2026-11-27 from the [Stage 12B investigation](RELEASE-READINESS-AUDIT.md#stage-12b--licensing-and-distribution-investigation-2026-11-27).
No license or dependency has been changed. The drafts below have **not been sent**.
A declaration mismatch is evidence to resolve, not a finding of infringement.

| Issue / exact investigated version | Permission or compatibility question | Identifiable rights holders / contact route | Action and fallback | Distribution disposition |
| --- | --- | --- | --- | --- |
| Flexplot's own notices | Does `inst/DESCRIPTION.qml`'s existing GPL (>= 2) apply to the whole package, despite root DESCRIPTION's GPL-2? Does the maintainer have authority for all retained contributions? | Dustin Fife; relevant contributors and any employing institution owning their work | Confirm intended grant and rights inventory, then harmonize notices only with explicit authorization. Fallback: keep current grants pending permission; do not pretend metadata edits confer third-party rights. | **Clearance gate** before a broader grant is claimed. |
| cowplot **1.1.3**, supplied by jamovi | Source/website say GPL-2 and no “or later” grant was located. Is GPLv3-compatible combination/distribution with Flexplot and its GPLv3 dependencies permitted for this source? | Claus O. Wilke; [upstream project](https://github.com/wilkelab/cowplot). Others may own incorporated portions. | Direct clarification/permission is recommended unless an existing applicable grant is produced. Record the scope of any answer. Fallback: an explicit compatible exception/dual grant or separately approved dependency work; changing Flexplot alone is insufficient. | **Potential combined-work blocker**, unresolved. |
| party **1.3-18**, module-bundled | Same GPL-2-only versus GPLv3 combination issue; does a broader grant exist for the exact source, including its C code? | Torsten Hothorn (maintainer), Kurt Hornik, Carolin Strobl, Achim Zeileis and other relevant rights holders; [project](https://party.R-forge.R-project.org/) | Seek applicable grant/clarification through maintainer. Fallback: permission/exception or separately reviewed implementation alternative that preserves forest support. | **Potential combined-work blocker**, unresolved. |
| ggsci **3.2.0**, module-bundled | GPL (>= 3); its Shiny-derived helpers also identify GPLv3. Does the eventual Flexplot/dependency combination have a common permitted license? | Nan Xiao and contributors; Shiny contributors for attributed helpers; [upstream](https://github.com/nanxstats/ggsci) | Existing GPLv3 permission is clear; no correspondence needed merely to use GPLv3 terms. Resolve the GPL-2-only side. Fallback if retaining GPL-2: obtain a genuinely applicable additional grant, including incorporated-code rights; do not assume Nan Xiao can relicense others' code. | **Combination clearance gate**, not an independently defective ggsci grant. |
| reformulas **0.4.1**, jamovi-supplied | GPL-3; Flexplot calls findbars/nobars at runtime. A host-supplied library is not automatically exempt. | Ben Bolker and applicable lme4/reformulas contributors; [upstream](https://github.com/bbolker/reformulas) | Use its existing GPLv3 grant with a cleared combination. Fallback if retaining GPL-2: explicit compatible permission from all necessary holders. | **Combination clearance gate**; no blanket relicensing request needed under a viable GPLv3 path. |
| assertthat **0.2.1**, bookdown **0.43**, clipr **0.8.0** | GPL-3 packages arrive through documentation/development Suggests. Are they separate aggregated tools or part of a relevant combined work? Can the official builder omit them while preserving ordinary R/JASP declarations? | Hadley Wickham; Yihui Xie/bookdown contributors; Matthew Lincoln/clipr contributors, respectively. Distribution policy: jamovi build maintainers. | Ask jamovi about supported runtime-only staging and source/notice handling. Direct author correspondence is unnecessary if using their existing grants for independent tools. Preserve their notices and source obligations. Fallback: retain standard bundling after licensing clearance; do not delete root Suggests or split packages merely to reduce size. | **Clarification**, not proof that archive presence forces all Flexplot code to GPLv3. Runtime dependency conflict remains separately relevant. |
| ggplot2-derived code in `R/geom_jitterd.R` and related retained helpers | Which exact revisions were copied, and is a later MIT or other compatible grant available for those same portions? ggplot2 v3.2.1 was GPL-2 / standard GPLv2 LICENSE; current MIT is not automatic proof about old copies. | Relevant ggplot2 contributors/RStudio rights holder; [upstream](https://github.com/tidyverse/ggplot2) and retained-source history | Map retained portions to source revisions and preserve copyright/permission notices. If existing grants do not establish authority, ask the relevant rights holder. Fallback: explicit permission or a bounded independently implemented replacement after separate approval. | **Potential code-rights blocker** to license harmonization. |
| Stack Overflow-derived helpers: `extract_plot_method`, `keep_singles`, `fif` | Determine copied answer revisions, applicable CC BY-SA version, originality threshold, attribution and any independent GPL-compatible permission. The 2016/2017 source posts generally predate CC BY-SA 4.0. | Answer authors identified by the source links in `R/marginal_plot.R`, `R/partial_residual.R`, `R/hidden_functions.R`; ownership is not established merely by a username | Identify actual copied portions and answer revisions. `fif` closely follows its linked implementation; do not dismiss it as an acknowledgment. Seek independent permission where needed or review a narrowly scoped replacement. A citation URL alone is not GPL permission. | **Potential code-rights/notice blocker**, unresolved; not an adjudicated violation. |
| Public Data Library exports | Preserve original dataset permissions and attribution separately from code harmonization. | Income teaching data: Dustin Fife/Flexplot. School mathematics: existing `math`, matching nlme MathAchieve, nlme authors/R Core | Existing GPL package grants and source attribution are recorded in [data/EXAMPLES.md](../../data/EXAMPLES.md); no new license grant is introduced. No private/test data exported. | **Documented**, subject to the package-wide clearance gate; no separate external data permission request identified. |

## Contributor inventory: ownership is not authorship alone

Git author records establish provenance, not assignments or employment ownership.
No CLA/assignment inventory was located. The following deserve concrete review:

- **TimKDJ**, `d969ae17`: substantial R/QML changes across JASP
  adapters and shared helpers (hundreds of added/removed lines). This is materially
  different from merely reporting a bug. Establish an applicable broader grant
  or whether all copyrightable retained changes are otherwise cleared.
- **Joris Goosen**, `1c7235fd`: R adapter, namespace and QML changes. Inspect the
  retained edits and applicable grant before assuming sole maintainer ownership.
- **Don van den Bergh**, `6cff7b45`: jaspGraphs qualification changes. These may
  be mechanically small; record their provenance without automatically demanding
  a copyright assignment for a trivial edit.
- **Shun Wang**, `5cfcd220`: a small Unicode-string correction; **Tim Van Rillaer**,
  `7fce8efa`: a one-line missing-argument fix. These do not by themselves establish
  substantial copyrightable contributions or a need for relicensing consent.
- Article coauthorship, acknowledgments, suggestions and issue reports are not
  evidence that the person owns Flexplot source. Conversely, code copied from
  ggplot2 or a posted answer cannot be treated as the maintainer's original code.

## Recommended decision order

1. Confirm the intended scope of the existing GPL (>= 2) JASP notice and the
   rights inventory. Seek cowplot/party clarification on a GPLv3-compatible path.
2. Subject to rights clearance, prefer **GPL (>= 2)** for Flexplot's own work:
   this retains the existing GPLv2 option and allows selecting GPLv3 for a cleared
   combination. GPL-3 is an alternative requiring the same external clearance.
3. Retaining GPL-2 would instead require suitable additional permissions for the
   GPLv3 portions. Dependency removal/replacement is a fallback requiring separate
   approval, behavior protection and a new scope decision.
4. Keep JASP compatibility testing deferred. GPLv3/AGPLv3 have explicit combination
   provisions; a valid broader Flexplot grant does not itself establish a new
   JASP barrier. This does not certify the whole JASP distribution.

## Draft: cowplot or party maintainer

Subject: Clarification of license permissions for Flexplot integration

Hello [maintainer],

We are preparing Flexplot 0.27.0 for the jamovi library. It uses [package/version]
for [plot assembly / conditional-inference forest support]. The exact source
release declares GPL-2; we did not find an applied “or later” notice or exception.
Flexplot also uses GPLv3 packages, including ggsci and reformulas.

Could you point us to any existing grant allowing this source to be used and
distributed in a GPLv3-compatible combination, or clarify whether such permission
could be provided by the relevant rights holders? We want to preserve the current
functionality and attribution, and will not infer permission from other packages'
usage. Please identify any portions for which additional permission is needed.

Thank you,
[maintainer]

## Draft: jamovi maintainers

Subject: Flexplot 0.27.0 dependency staging and submission-ref clarification

Hello jamovi team,

We are preparing the updated Flexplot module. In jmvtools 28.17, Depends, Imports,
Suggests and LinkingTo are installed as targets and the cached R library is copied
into the .jmo. This includes papaja/tidyverse documentation tools. jaspBase and
jaspGraphs are optional JASP-only Suggests, absent from the accessible CRAN snapshot.
We want to retain the normal R and JASP package declarations and functionality.

Does the official library builder support a runtime-only dependency/staging
configuration, or should we retain standard bundling? How does it handle those
unavailable optional JASP packages? We are separately clearing the actual license
permissions and are not treating other modules as legal precedent.

Does submission support an explicit branch/tag/commit ref, or should the validated
candidate be on the repository's default branch? The public form has no ref field.

Thank you,
[maintainer]

## Draft: contributor / incorporated-code rights holder

Subject: Clarification of permission for retained Flexplot contributions

Hello [name],

We are reviewing the licensing notices for Flexplot. Root DESCRIPTION says GPL-2,
while its existing JASP descriptor says GPL (>= 2). Your retained contribution is
[commit/file/precise portion]. We are considering harmonizing our own code to
GPL (>= 2), subject to all required permissions.

Could you confirm the grant applicable to that portion, whether you hold the
necessary rights, and whether GPL (>= 2) distribution is permitted? If an existing
notice already establishes this, a pointer would help. We will preserve required
attribution and will not assume consent from a bug report or acknowledgment.

Thank you,
[maintainer]
