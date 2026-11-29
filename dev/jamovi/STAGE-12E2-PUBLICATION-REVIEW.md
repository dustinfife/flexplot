# Stage 12E.2 — final publication review (2026-11-29)

**Historical checkpoint:** Stage 12E.4 subsequently authorized normal repository
publication with the existing GPL-2 declaration and the broader proposal kept
separate. See [the current publication record](STAGE-12E4-PUBLICATION.md). The
findings below are preserved; no unresolved licensing question is claimed cleared.

## Local integration and publication status

Local `master` was fast-forwarded from `696133126cdadc5f432e004cb0973f5e9cc39219`
to `12da7e66f42de7d7b86353e2f09470c1a8c9c9bf`, the frozen technical candidate.
All 175 intervening commits and existing history were preserved. `ggplot-objects`
remains at that same candidate. No new integration commit was necessary. Cached
`origin/master` and origin/HEAD still name the previous master; no fetch/push,
default-branch change, tag or submission was performed in this stage. Remote
state should be refreshed before any later publication; cached refs are not a
new remote observation.

The three pending Stage 12E.1 changes were backed up, stashed, then restored
byte-for-byte on master. The recovery stash is retained deliberately. Stage 12E.2
adds a scoped notice mapping, the verbatim previously examined MIT notice, this
review and current-status documentation. All pending changes remain uncommitted.
The broader DESCRIPTION declaration is **not cleared for publication**. Dustin
Fife's own-code authorization is preserved; it does not supply another holder's
rights. No external licensing correspondence is planned, requested or sent.

## Existing permission evidence and remaining restrictions

This reuses the completed Stage 12D provenance investigation, especially
[the mapped grants and residual portions](RELEASE-READINESS-AUDIT.md#ggplot2-derived-retained-code-mapped-grants-and-residual-portions),
its retained contributor inventory and existing Stage 12E.1 evidence. No broad
licensing audit was repeated. An evidentiary gap is not proof of infringement,
refused permission or copyrightability. The legal interpretation of a combined
work is separate from facts about notices, source matches and dependency use.

| Material | Established facts | Disposition / submission implication |
| --- | --- | --- |
| Dustin Fife's own copyright | Explicit GPL version 2 or later authorization, 2026-11-29; root proposed GPL (>= 2), existing JASP descriptor already uses it | Own intent resolved. Authorization is limited to copyright actually held; no assignment for others is inferred. |
| Matching ggplot2 MIT portions | Exact/substantial matches to MIT transition 1edc33aac743b27da2f1abc6fa112cc8d889fc18: jitter wrappers/positions, with_seed_null, collide_setup, create_layout_flex, scales_transform_df_flex, empty_flex and mapped matching portions of collide/orientation | Existing permission established for those portions. No blanket new permission needed. Full original MIT notice now included verbatim under inst/LICENSES, with scoped mapping in inst/THIRD-PARTY-NOTICES.md. Local additions and unmatched historical portions are not covered by inference. |
| Historical orientation residual | R/geom_jitterd.R: has_flipped_aes complete body matches GPL-2-era 9b667b94/b122e2ae; retained numeric/integer/regular-spacing tail absent from examined MIT transition | Material gap: no broader grant for this residual established by the completed investigation. The own-code grant cannot establish package-wide later-version permission for it. |
| Other historical ggplot2 residuals | R/geom_jitterd.R: collide retains differing older sorting/plyr/warning/return expressions. R/marginal_plot.R: new_data_frame_flex traces to 92d27779e210ce16f441eeec26926b8b045a47a8, absent from examined MIT transition | Limited material questions; do not reclassify the whole ggplot2-derived file as uncleared or presume newer upstream terms cover every old expression. Existing evidence does not establish a grant for all residuals. |
| TimKDJ contribution d969ae17 | Substantial retained theme_it/addGgplotThemeLayer in R/jasp_common.R; readiness/plot/table code in R/{flexplot_jasp2,glinmod_jasp,linmod_jasp,mixedmod_jasp,make.formula}.R and controls in four inst/qml forms | Material broader-grant/authority gap. Existing GPL (>= 2) JASP descriptor is supporting context, not proof of contributor ownership, assignment or an applicable grant for every retained portion. No CLA/assignment or explicit sufficient grant was located in the completed investigation. |
| Stack Overflow-derived helpers | extract_plot_method (R/marginal_plot.R), fif (R/hidden_functions.R), keep_singles (R/partial_residual.R) retain source-question links | Exact answer revisions, applicable terms and complete attribution/compatible permission not established. First two are substantive enough to retain as material provenance questions. Five-line keep_singles has the same evidence gap but uncertain originality; not automatically a separate legal blocker. No license/version/author invented from a question URL. An unused retained helper is still distributed. |
| Other catalogued contributors | Joris Goosen's retained structural QML lines; Don van den Bergh's mechanical jaspGraphs qualifications, later reattributed; Shun Wang Unicode and Tim Van Rillaer missing-argument corrections | Not established substantial copyrightable restrictions requiring separate consent. Preserve history; neither Git blame nor trivial size alone proves ownership/clearance. These speculative concerns should not expand into an indiscriminate consent campaign. |
| party 1.3-18 versus GPLv3-required components | Prior source/notice inspection did not establish an or-later grant for party's GPL-2 terms. Active forest extraction/varimp/prediction functionality requires it. ggsci 3.2.0 GPL >=3 and host reformulas 0.4.1 GPL-3 already supply their own GPLv3 permissions | Material common-license question under the prior combined-work analysis. Root GPL (>= 2) alone cannot broaden party or retained GPL-2 historical code. This is not a claim that ggsci/reformulas lack permission or that archive co-presence alone proves infringement. No dependency altered. |
| Documentation and independent host packages | Bookdown 0.43 role and host-owned packages classified in existing inventory; cowplot direct usage and bundled closure removed in prior accepted work | Do not equate documentation tools or independent host copies automatically with linked runtime work. No new broad investigation, host redistribution certification or module-precedent defense. |
| Datasets | Existing income export GPL-2 history retained; school/nlme source attribution and GPL (>= 2) terms unchanged | Code authorization does not invent a separate dataset grant. No values, attribution or original terms changed. |

**What specifically prevents substantiating the unqualified package-wide broader
declaration:** retained TimKDJ material, the identified older orientation/
constructor/collision portions, and substantive Stack Overflow helpers lack a
sufficiently established broader permission basis in the existing record. These
are specific unresolved rights questions, not confirmed refusals. Separately,
the party/GPLv3 combination remains a distribution gate even if every Flexplot
contribution were cleared. Retaining the old GPL-2 declaration alone would not
resolve that combination.

No further contact or production/dependency changes are authorized now. Publication
must remain held unless adequate existing grants/ownership evidence can be
established, or a separately authorized resolution removes a material restriction.
Other jamovi modules are not evidence of legal clearance. No particular retained
contributor has been shown to have expressly forbidden later-version licensing;
we cannot convert absence of evidence into either a prohibition or permission.

### Notices and obligations

Original source comments, Stack Overflow links, all third-party copyright text,
contributor history, dependency declarations and dataset attribution remain
unchanged. The previously examined ggplot2 MIT copyright, permission and disclaimer
were missing from distributable source as a complete notice; the added
`inst/LICENSES/ggplot2-MIT.txt` is byte-identical to the verified cached upstream
LICENSE.md (SHA-256 43157a6c01de01d38d6823030cc174400099c6665dc326fc321bcd36b1540c58).
Its scope is documented without relicensing whole files or residual portions.
`inst/` installs these notices for ordinary R users; no production R change is needed.

This closes that specific notice omission. Complete Stack Overflow attribution
and terms remain unverified, as do overall combined-distribution/source-provision
obligations. A dependency DESCRIPTION, canonical root license expression or
repository link alone is not certification of all redistribution duties. Existing
frozen archives and license inventory remain historical GPL-2 evidence, not
relabelled GPL (>= 2) distributions. No third-party grant was changed.

## Targeted technical checks and reuse of evidence

- Local master HEAD equals frozen 12da7e66; previous master is an ancestor. All
  777 frozen tracked files compared by content. Changes are limited to DESCRIPTION,
  data/EXAMPLES.md and clearance documentation, plus the new notice/review files.
- All 101 tracked R files, all 302 test files, NAMESPACE, QML, jamovi YAML, vignette
  source, dependencies and dataset contents match the candidate exactly. Required
  generated R/00jmv.R and four .h.R sources remain intact for package installation.
- All 140 approved visual references and 13 other protected numerical/provenance
  fixtures match the protected hash ledger with the 12 explicit D6 approvals.
- DESCRIPTION and jamovi/0000.yaml remain 0.27.0; four analyses and two registered
  Data Library examples remain present. README walkthroughs, analysis descriptions,
  NEWS pairwise confidence-interval account and data provenance remain present.
- R DCF/license/strict package-description checks pass. GPL (>= 2) is canonical
  syntax; syntax does not certify permissions. git diff --check passes.
- No new compiled distribution, binary build output, credentials, local paths,
  local configuration or temporary investigation file is proposed for tracking.
  Existing legitimate datasets, visual fixtures and historical documentation assets
  remain; generated R installation sources are not compiled artifacts.

Reuse the D6 consolidated results: **25,855 package assertions / 831 cases;
5,324 native assertions / 111 cases; 140/140 approved SVG comparisons; 46
installed title assertions / 2 cases**, zero failures/errors/test warnings/skips.
Source/statistical inputs and relevant dependencies have not changed. D6 clean
source build/fresh R install, isolated 14-package module compilation/install,
334-file exact installed-payload check and actual four-analysis Data Library/LM
diagnostic rendering evidence remain valid evidence for that technical candidate.
No expensive regression/GUI/install campaign was repeated here.

The old build-input fingerprint is
5ba454555299daacb661bfc85537da0a76db04fdba291b9481cc95b68728281b.
The proposed fingerprint is
912ef8e42383bf8eecbed10d93280de5ee178fabb4de241f6924ce6ae53598e9.
Only DESCRIPTION, data/EXAMPLES.md and the two new inst notice files differ in
that manifest. After final rights clearance/metadata approval, refresh package/
module compilation, installed notice/payload verification and identity receipts
for the final metadata; do not present D6's GPL-2 archive as the new package.
A full regression rerun is unnecessary solely for these metadata/notice changes.

Cross-platform limits remain explicit: local evidence is macOS ARM64, R 4.5,
jamovi 2.7.41. Windows, Linux and Intel library builds are not locally certified;
jamovi's library performs platform builds. No comprehensive JASP compatibility
campaign or new cross-platform certification is implied. Existing LM clipping
advisories and deferred scratch-script work are unchanged.

Evidence: ignored `.jamovi-dev/stage12e2/` contains the pre-integration refs and
proposal hashes/patch, recovery-stash ID, restoration log, identity comparison,
metadata validation log and final review results. D6 receipts remain untouched.

## Concise submission checklist

Official sources rechecked: https://dev.jamovi.org/submit and
https://dev.jamovi.org/tutorial/tuts0111-distributing-modules.

| Check | Category | Current status |
| --- | --- | --- |
| Distinctive module name; clear English analysis titles/descriptions; accurate author/maintainer/summary | Explicit library requirements | Satisfied by unchanged candidate metadata. |
| Bundled example data plus README/form instructions exercising analyses | Explicit requirement | Satisfied: two registered examples and four README walkthroughs; installed evidence retained. |
| Stable behavior, special/missing/empty data handling and successful build | Explicit requirement | Existing consolidated/GUI/installed evidence applicable to unchanged behavior; final metadata packaging identity refresh pending. |
| OSI license (jamovi excludes AGPL-3) and compliance with dependency terms | Explicit requirement | **Held:** own-code grant established, specific remaining rights and combination questions unresolved. |
| Clean repository free of compiled build/dist/module outputs | Explicit requirement | No new tracked build output; required generated R source and protected data/reference fixtures intentionally retained. Local ignored build caches are not submitted. |
| GPL version 2 or later | Official recommendation, not the only acceptable OSI license | Proposed and authorized for own code; package-wide publication held. |
| Submit approved candidate from the actual default branch | Conservative audit safeguard | Local master integrated. Cached origin/HEAD is master; verify actual remote state and publish only after approval. The form has no branch/tag selector and documentation gives no supported alternate-ref guarantee. |
| Exact versions, protected references, source identity and final artifact/installed hashes | Additional release safeguards | Version/source/reference checks pass; final notice/metadata packaging receipts pending clearance. |
| Remote publication and completed form | Explicit next publication actions | Not authorized/executed at this checkpoint. |

## Future publication commands — held, do not execute now

These commands describe publishing the **subsequently cleared and approved**
candidate. They are not authorization to publish today's unresolved proposal.
First establish the material permission basis and any required compatible
resolution, approve the final diff and refresh metadata packaging/install identity
using the existing infrastructure. Do not substitute an old license declaration
as an unreviewed workaround. If code/dependencies change in a separately authorized
resolution, reassess proportionate validation rather than reusing identity blindly.

From the repository root, after those gates and explicit publication approval:

```sh
git switch master
git fetch origin
git ls-remote --symref origin HEAD
git merge-base --is-ancestor origin/master HEAD
git diff --check
```

Confirm the actual default branch remains master and the ancestry command exits
zero; stop on divergence. Review all final permissions/notices and run targeted
metadata/build/installed-payload checks before the commit. The current known paths
for the final review commit are:

```sh
git add -- DESCRIPTION data/EXAMPLES.md inst/LICENSES/ggplot2-MIT.txt inst/THIRD-PARTY-NOTICES.md dev/jamovi/LICENSING-CLEARANCE.md dev/jamovi/STAGE-12E2-PUBLICATION-REVIEW.md dev/jamovi/RELEASE-READINESS-AUDIT.md dev/jamovi/DEVELOPMENT-HANDOFF.md
git diff --cached --check
git diff --cached
git commit -m "Finalize cleared licensing and submission preparation for Flexplot 0.27.0"
git push --dry-run origin master:master
git push origin master:master
git rev-parse HEAD
git ls-remote origin refs/heads/master
git status --short
```

Include any subsequently approved permission-evidence files explicitly in the add
list; if the reviewed scope changes, revise these commands before execution. The
remote master hash must equal the approved local commit. No force, squash, rebase,
tag, GitHub release or default-branch change is needed. Current stash is a recovery
copy of the pending E1 proposal; retaining it is harmless and it is not published.

## Suggested submission-form entries — held draft

Repository URL: `https://github.com/dustinfife/flexplot`

Subdirectory: leave blank (package/module source is at repository root).

Optional comments, **only after licensing and publication gates are satisfied**:

> Flexplot 0.27.0 updates Flexplot, Linear Model, Generalized Linear Model and
> Mixed Models. The README provides a walkthrough for each analysis using the
> bundled Income training and School mathematics Data Library examples. NEWS.md
> describes the changes, including individual unadjusted 95% residual-t pairwise
> confidence intervals for LM. Package/native regression and all 140 approved
> visual comparisons passed; the clean module and four documented analyses were
> verified on macOS ARM64 with jamovi 2.7.41. Please use the repository-root master
> candidate at [insert approved published commit]. Local testing does not certify
> Windows/Linux/Intel builds. Final license/notice disposition: [insert established
> and approved disposition; do not claim clearance before it exists].

The comment identifies a candidate for reviewers; it is not a proven builder ref
selector or a substitute for publishing the approved default-branch source. The
form requests repository URL, optional subdirectory/comments, and uses the listed
module maintainer's email for build confirmation/outcome. No form was sent.
