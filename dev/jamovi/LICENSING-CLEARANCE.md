# Licensing clearance actions for Flexplot 0.27.0

Prepared 2026-11-27 from the [Stage 12B investigation](RELEASE-READINESS-AUDIT.md#stage-12b--licensing-and-distribution-investigation-2026-11-27).
No license has been changed. Stage 12D.2 removes the direct cowplot dependency
and its active calls, under the maintainer's explicit authorization. The drafts
below have **not been sent**.
A declaration mismatch is evidence to resolve, not a finding of infringement.


**Current distribution inventory (2026-11-29):** final Stage 12D.6 validates 14 bundled packages,
not the historical 45 below. [LICENSING-INVENTORY.csv](LICENSING-INVENTORY.csv)
records the final 117 resolved builder nodes including Flexplot, distribution placement,
exact selected versions and runtime/documentation role. See
[STAGE-12D5-REVIEW.md](STAGE-12D5-REVIEW.md) for the exact bundled list and evidence.
Assertthat/clipr inclusion is closed for this archive; bookdown remains. Own grants,
party/ggsci/reformulas and incorporated-code questions remain unchanged. Metadata
is an inventory, not proof of actual licensing permissions. Historical sections
and **unsent drafts below predate this closure reduction**; their old package-count/
assertthat/clipr bundling assumptions are superseded by this inventory. No draft
was sent, and no new correspondence or legal investigation was undertaken.


| Issue / exact investigated version | Permission or compatibility question | Identifiable rights holders / contact route | Action and fallback | Distribution disposition |
| --- | --- | --- | --- | --- |
| Flexplot's own notices | Does `inst/DESCRIPTION.qml`'s existing GPL (>= 2) apply to the whole package, despite root DESCRIPTION's GPL-2? Does the maintainer have authority for all retained contributions? | Dustin Fife; relevant contributors and any employing institution owning their work | Confirm intended grant and rights inventory, then harmonize notices only with explicit authorization. Fallback: keep current grants pending permission; do not pretend metadata edits confer third-party rights. | **Clearance gate** before a broader grant is claimed. |
| cowplot **1.1.3**, independently supplied by jamovi | The earlier GPL-2-only working interpretation is preserved as provenance. Flexplot no longer imports or calls cowplot; the tested revised runtime closure excludes it. | Earlier upstream/rights-holder inventory remains historical; no correspondence was sent. | No cowplot permission request is needed for the removed direct-use path. Reassess only if a future optional/JASP distribution actually reintroduces it. Independent host presence is not itself proof of a combined-work conflict. | **Direct-use concern closed for this migration**; final source/closure validation passes, while overall Flexplot clearance remains open. |
| party **1.3-18**, module-bundled | Same GPL-2-only versus GPLv3 combination issue; does a broader grant exist for the exact source, including its C code? | Torsten Hothorn (maintainer), Kurt Hornik, Carolin Strobl, Achim Zeileis and other relevant rights holders; [project](https://party.R-forge.R-project.org/) | Seek applicable grant/clarification through maintainer. Fallback: permission/exception or separately reviewed implementation alternative that preserves forest support. | **Potential combined-work blocker**, unresolved. |
| ggsci **3.2.0**, module-bundled | GPL (>= 3); its Shiny-derived helpers also identify GPLv3. Does the eventual Flexplot/dependency combination have a common permitted license? | Nan Xiao and contributors; Shiny contributors for attributed helpers; [upstream](https://github.com/nanxstats/ggsci) | Existing GPLv3 permission is clear; no correspondence needed merely to use GPLv3 terms. Resolve the GPL-2-only side. Fallback if retaining GPL-2: obtain a genuinely applicable additional grant, including incorporated-code rights; do not assume Nan Xiao can relicense others' code. | **Combination clearance gate**, not an independently defective ggsci grant. |
| reformulas **0.4.1**, jamovi-supplied | GPL-3; Flexplot calls findbars/nobars at runtime. A host-supplied library is not automatically exempt. | Ben Bolker and applicable lme4/reformulas contributors; [upstream](https://github.com/bbolker/reformulas) | Use its existing GPLv3 grant with a cleared combination. Fallback if retaining GPL-2: explicit compatible permission from all necessary holders. | **Combination clearance gate**; no blanket relicensing request needed under a viable GPLv3 path. |
| bookdown **0.43**, module-bundled documentation dependency | GPL-3 declaration; independent-tool aggregation versus relevant combined-work status still needs the previously identified distribution clarification. | Yihui Xie/bookdown contributors; distribution policy: jamovi maintainers. | Retain its actual documented use and existing notices/source obligations. Stage 12D.4 removed the obsolete umbrella tooling; no further dependency optimization is requested. | **Clarification remains**; archive presence alone is not proof that all Flexplot code must be GPLv3. |
| assertthat **0.2.1**, clipr **0.8.0** (historical investigated versions) | Previously bundled through documentation tooling. | Historical provenance retained; no request sent. | Stage 12D.4 removes both from the resolved builder closure and actual 14-package archive. Independent host installations are outside this archive inventory. | **Inclusion concern closed for this archive**; not an overall legal clearance. |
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
   rights inventory. Seek party clarification on a GPLv3-compatible path; the removed cowplot path no longer requires that request.
2. Subject to rights clearance, prefer **GPL (>= 2)** for Flexplot's own work:
   this retains the existing GPLv2 option and allows selecting GPLv3 for a cleared
   combination. GPL-3 is an alternative requiring the same external clearance.
3. Retaining GPL-2 would instead require suitable additional permissions for the
   GPLv3 portions. Dependency removal/replacement is a fallback requiring separate
   approval, behavior protection and a new scope decision.
4. Keep JASP compatibility testing deferred. GPLv3/AGPLv3 have explicit combination
   provisions; a valid broader Flexplot grant does not itself establish a new
   JASP barrier. This does not certify the whole JASP distribution.

## Draft: cowplot or party maintainer (historical; cowplot request retired)

Stage 12D.2: retain this unsent draft as provenance. Its cowplot branch is no
longer an action for the migrated direct-use path; the party question remains.
Do not send it without explicit authorization.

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

## Stage 12D.2 distribution scope (2026-11-27)

**Established engineering evidence:** all 21 production calls, five test legend
inspections and six vignette composition calls were migrated. No active cowplot
import, namespace directive or plot_grid call remains. NAMESPACE already contained
no cowplot directive, so it requires no edit. Only DESCRIPTION's cowplot Import
was removed; patchwork was already imported. Historical audits, this sheet/draft
and an unused article bibliography entry remain provenance, not active dependency
edges. No third-party license text or permission record was removed.

The actual selected installed runtime closure changes from 76 to 75 packages,
with cowplot as its only removed member and no other version change. The fresh
compiler build bundles the same 45 packages as Stage 12D; neither archive bundles
cowplot because it was already supplied by jamovi. Cowplot 1.1.3 still exists in
jamovi's jmv library independently (for example host doBy imports it); this work
does not modify that application. Configured repositories again omit unavailable
optional jaspBase/jaspGraphs. These facts establish the tested jamovi distribution
path, not every optional installation on every user's machine.

The previously investigated historical jaspGraphs 1.0.82.03 declaration imported
cowplot. Current upstream [jaspGraphs 0.20.0 DESCRIPTION](https://raw.githubusercontent.com/jasp-stats/jaspGraphs/master/DESCRIPTION)
and [jaspBase 0.20.4 DESCRIPTION](https://raw.githubusercontent.com/jasp-stats/jaspBase/master/DESCRIPTION)
do not directly import it. These are unpinned upstream observations, not installed
or certified JASP dependency closures. A legacy JASP host may independently supply
cowplot, and an actual optional closure must be checked if that distribution is
later built. No optional dependency was removed or upgraded here.

**Licensing interpretation:** removal eliminates the previously identified direct
Flexplot–cowplot combination concern for the tested path. Host coexistence alone
does not establish a legal combination or certify the entire host distribution.
This is a bounded engineering conclusion, not a legal opinion about every JASP/
jamovi bundle. The own/contributor grant, party combination, residual incorporated
code and Stack Overflow permissions/notice questions remain unresolved. No overall
GPL compatibility clearance, broader grant or JASP certification is claimed.

## Stage 12D.6 technical freeze — licensing status unchanged (2026-11-29)

The final clean archive and running installation validate 14 bundled packages,
75 hard-runtime and 117 resolved builder nodes including Flexplot. Exact selected
versions/declarations match the accepted inventory; metadata evidence now names
Stage 12D.6. Technical regression/build/install gates pass; this is not licensing
clearance. See [STAGE-12D6-VALIDATION.md](STAGE-12D6-VALIDATION.md) for archive and
payload identities. The prior rights/compatibility/tool questions remain. No grant,
license, correspondence or dependency alternative was implemented; submission
remains blocked. Historical unsent drafts are unchanged.
