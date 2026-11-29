# Licensing clearance actions for Flexplot 0.27.0

## Stage 12E.4 — authorized repository publication; broader proposal separate

The maintainer accepted development/validation/integration and expressly authorized
normal publication of master, including preparation documentation and third-party
notices, without another licensing investigation or correspondence. The root
DESCRIPTION published at this checkpoint retains its existing **GPL-2** declaration.
The proposed `GPL (>= 2)` DESCRIPTION edit is saved separately in a local recovery
stash and is excluded from the commit/push. The explicit authorization for Dustin
Fife's own code remains preserved below; it is not a new package-wide grant for
retained third-party contributions. No third-party terms or notices are changed.

The existing specific permission gaps and combined-distribution concerns recorded
in Stage 12E.2 remain unresolved. Repository publication under this authorization
is not a finding of legal clearance or that retaining GPL-2 resolves those issues.
No external correspondence is planned or sent, and old drafts remain historical.
See [Stage 12E.4](STAGE-12E4-PUBLICATION.md) for packaging, commit, remote verification
and manual submission information. Earlier statements that all publication is held
describe the previous authorization boundary; the broader package-wide license
proposal remains held. No claim that jamovi's licensing requirement is satisfied
is made by proceeding with the authorized repository push.

## Stage 12E.2 — publication held; existing permissions narrowed

On 2026-11-29 the maintainer declined external licensing correspondence with JASP
or jamovi. No contact is planned or authorized. Older unsent drafts below are
preserved as historical evidence, not current action instructions.

The own-code GPL (>= 2) authorization above/below remains explicit and valid for
Dustin Fife's copyright. The proposed package-wide DESCRIPTION remains
**uncommitted and not cleared for publication**. Local master was fast-forwarded
from 69613312 to frozen candidate 12da7e66, retaining all 175 intervening commits;
the pending metadata proposal was restored without alteration before this update.

The completed Stage 12D provenance mapping, rather than the broader shorthand in
Stage 12E.1 below, establishes existing MIT permission for the matching ggplot2
wrappers/helpers. `inst/LICENSES/ggplot2-MIT.txt` now preserves the exact previously
examined upstream copyright/permission/disclaimer, with its limited mapping in
`inst/THIRD-PARTY-NOTICES.md`. These are notice/documentation additions only; no
third-party notice or production code was replaced. Extra blanket permission for
those demonstrably MIT-covered portions is unnecessary subject to its conditions.

Material unresolved evidence concerns retained TimKDJ contributions (d969ae17),
the historical has_flipped_aes heuristic tail, differing older collide expressions,
new_data_frame_flex, and nontrivial Stack Overflow-derived extract_plot_method/fif.
keep_singles has the same provenance gap but is small; copyrightability is not
established. These are gaps in the permission basis, not findings that a holder
refused permission or that infringement occurred. Simple structural/mechanical
edits by other catalogued contributors are not established independent blockers.

The party 1.3-18 / GPLv3-required ggsci 3.2.0 and host reformulas 0.4.1 common-license
question remains material to the combined distribution under the prior analysis.
Existing GPLv3 permissions are not themselves missing; Dustin's grant does not
broaden party's or historical third-party terms. Bookdown's documentation/tool
role and independent host copies must not be equated automatically with a linked
runtime work. Module precedent is not legal clearance. Existing source attribution
and dataset notices remain intact; complete Stack Overflow attribution/license
compliance and overall redistribution clearance have not been established.

See [Stage 12E.2 publication review](STAGE-12E2-PUBLICATION-REVIEW.md) for specific
code/evidence, source-identity checks, applicable prior technical evidence and the
held publication checklist/commands. The old GPL-2 build is not a build of the new
metadata/notices: refresh packaging and installed-payload identity after clearance
and approval. No full regression or JASP campaign was repeated. No new commit,
remote push, tag, submission, license replacement or dependency change was made
at this checkpoint. The following Stage 12E.1 and older records are preserved.

## Stage 12E.1 — explicit own-code grant; package-wide declaration proposed

**Review checkpoint: uncommitted.** Version remains 0.27.0. On 2026-11-29,
Dustin Fife explicitly stated:

> My intention is to license the Flexplot code for which I hold copyright under
> GPL version 2 or later, consistent with the existing JASP descriptor.

This establishes the maintainer's authorization for **code whose copyright he
holds**. It is not authorization on behalf of other contributors, their employers,
upstream projects or copied-code authors. No assignment or consent is inferred.
The earlier uncertainty about Dustin's own intended GPL-2-only restriction is
resolved; the scope/permissions for retained third-party material are not.

Root DESCRIPTION is proposed to change from `License: GPL-2` to
`License: GPL (>= 2)`. Because DESCRIPTION describes the package as a whole, this
is a **pending package-wide declaration**, left uncommitted until any necessary
contributor permissions are confirmed. It is not a finding that every retained
portion is already available under that broader grant. No dependency or
third-party license has been changed, and no correspondence has been sent.

### Active declaration check

| Location | Finding / action | Scope |
| --- | --- | --- |
| Root DESCRIPTION | Propose `GPL (>= 2)` in place of `GPL-2`; no other field changes. | Intended own-code harmonization; package-wide use remains pending third-party clearance. |
| inst/DESCRIPTION.qml | Already declares `GPL (>= 2)`; unchanged. | Consistent wording, but this existing descriptor alone is not proof of authority over other contributors. No JASP version or behavior changes. |
| data/EXAMPLES.md, Income training paragraph | Make the old GPL-2 package/export record explicitly historical and remove the stale claim that the package declaration is unchanged. | Preserve dataset provenance and existing terms; the code authorization is not silently extended to a separate dataset grant. |
| data/EXAMPLES.md, School mathematics paragraph | Existing nlme GPL (>= 2) statement and attribution unchanged. | Third-party dataset terms are not relicensed. |
| Other tracked active package/source/QML/YAML/README declarations | No other conflicting own-code declaration found in the bounded text check. No standalone root LICENSE/LICENCE/COPYING file was found to harmonize. | No new generic notice was placed over third-party material. |
| LICENSING-INVENTORY.csv and Stage 12B–12D.6 records / unsent drafts | Preserve as historical evidence. The inventory describes the validated D6 installation, whose Flexplot declaration is GPL-2. | The frozen archive is not relabeled as GPL (>= 2). Earlier “confirm own intent” actions below are superseded only for Dustin's own copyright. |

### Retained third-party material: broader permission not established

This list reuses the accepted provenance investigation, with a bounded check of
the previously identified paths/commits. Git attribution is evidence of history,
not proof of copyright ownership, originality, an assignment or an applicable grant.
No comprehensive contributor/licensing audit was repeated.

| Material / contributor | Retained locations and evidence | Remaining permission question |
| --- | --- | --- |
| TimKDJ, d969ae17 | Retained R/JASP/QML contributions in R/jasp_common.R, R/flexplot_jasp2.R, R/glinmod_jasp.R, R/linmod_jasp.R, R/mixedmod_jasp.R, R/make.formula.R and inst/qml/{Flexplot,glinmod,linmod,mixedmod}.qml. Current whitespace-insensitive blame still attributes portions to that commit; examples include theme selection/validation and addGgplotThemeLayer. | A broader grant or other applicable authority for retained copyrightable portions has not been established. Dustin's authorization does not supply it. |
| Joris Goosen, 1c7235fd | Previously catalogued R/QML edits; current blame retains six structural lines in inst/qml/Flexplot.qml (Form/VariablesForm scaffolding). Do not infer that all original R edits remain separately attributable. | No broader grant is recorded. Determine whether any retained copyrightable contribution needs permission; simple scaffolding/formatting is not automatically a blocker. |
| Don van den Bergh, 6cff7b45 | Eight jaspGraphs namespace qualifications in themeJasp in R/flexplot_jasp2.R are still present. Later edits are credited by current blame, so no line is currently attributed directly to this original commit. | Preserve the prior contribution history; later attribution is not proof of assignment or independent authorship. The changes may be mechanical, so no automatic copyright/permission conclusion is asserted. |
| Shun Wang, 5cfcd220; Tim Van Rillaer, 7fce8efa | Previously catalogued small Unicode correction in R/linmod_jasp.R and missing sd argument in R/estimates.R. Preserve existing provenance; no new ownership claim. | No broader grant is established by this authorization. Their small corrections are not by themselves proof of copyrightable material requiring individual consent. |
| ggplot2-derived code / helpers | R/geom_jitterd.R and related retained helpers, already identified in the prior investigation. | Applicable grant for the actual copied revisions remains unresolved; current upstream licensing is not automatically a grant for an older copy. Copyright and source notices remain unchanged. |
| Stack Overflow-derived helpers | extract_plot_method in R/marginal_plot.R; keep_singles in R/partial_residual.R; fif in R/hidden_functions.R. Existing links/attribution preserved. | Answer revisions, applicable license and any independent compatible permission remain as previously recorded. Dustin cannot broaden another author's grant. |

The separately distributed dependency questions are unchanged: party 1.3-18,
ggsci 3.2.0, host reformulas 0.4.1 and bookdown 0.43 retain their existing notices
and the previously identified combination/tool-distribution questions. This
own-code authorization does not relicense those packages or establish that every
package combination is cleared. Cowplot/removed assertthat/clipr conclusions remain
limited to the validated Flexplot archive/closure, as already recorded.

### Validation and checkpoint boundary

The proposed field is parsed with R's DCF/DESCRIPTION reader and checked with the
installed R tools license analyzer and package-license/description validators.
`GPL (>= 2)` is a canonical recognized expression; this is **syntax validation,
not verification of third-party permissions**. DESCRIPTION/module version remains
0.27.0, and every other DESCRIPTION field/dependency is unchanged. The complete
three-file diff and `git diff --check` are reviewed; no production R, QML,
third-party notice, attribution, dataset value or dependency changed.

The frozen technical candidate remains 12da7e66, including its historical GPL-2
archive and integrity receipts. This metadata-only proposal changes the working
source identity; existing D6 artifacts must not be represented as builds of the
proposed declaration. Numerical/visual regression evidence is preserved, not
rerun. Once permission questions are resolved and this declaration is confirmed,
refresh packaging/source/archive/payload identity records before distributing a
harmonized candidate. No build, install, full regression campaign, commit, push,
merge, tag, submission or external correspondence occurs in this checkpoint.

## Historical actions and unsent correspondence — through Stage 12D.6

The following record is preserved verbatim. Its earlier own-intent uncertainty and
“no license changed” status describe that checkpoint; the scoped authorization
and uncommitted proposal above are the current status. Unsent drafts below remain
historical text, not correspondence newly authorized or sent.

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
