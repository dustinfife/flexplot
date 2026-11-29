# Stage 12E.4 — final repository publication preparation

Date: 2026-11-29. Version: **0.27.0**.

The maintainer explicitly accepted the completed development, dependency cleanup,
regression testing, visual review and local integration, and authorized a normal
master push. This stage performs documentation/notice review, final packaging and
metadata checks, and remote identity verification. It does not perform another
licensing investigation, correspondence, regression campaign or GUI campaign.

## Published scope and separate license proposal

The existing package-wide **License: GPL-2** field is retained byte-for-byte from
frozen candidate 12da7e66. The pending GPL (>= 2) DESCRIPTION edit is preserved
separately in a named local recovery stash, with a patch and stash identifier under
ignored `.jamovi-dev/stage12e4/`; it is excluded from the publication commit.
Dustin Fife's explicit GPL version 2 or later authorization for his own copyright
remains in LICENSING-CLEARANCE.md. It is not asserted as permission on behalf of
retained third-party contributors.

The accepted preparation diff comprises data provenance clarification, current
licensing/checkpoint/handoff documentation and the exact previously established
ggplot2 MIT notice plus its scoped attribution mapping. Original notices, dataset
terms, source attribution and historical findings/drafts are preserved. The
Stage 12E.2 review remains historical evidence; its held commands and publication
boundary are superseded by this stage's explicit authorization, not by a finding
that the outstanding rights questions disappeared.

**Existing licensing questions remain unresolved.** The specific retained-code
permission gaps and combined-distribution concerns are in LICENSING-CLEARANCE.md
and STAGE-12E2-PUBLICATION-REVIEW.md. Retaining GPL-2 does not resolve them. A normal
repository push is not certification that every jamovi licensing requirement has
been met. No new permission, exception, assignment or clearance is inferred, and
module precedent is not relied upon. No further licensing work or correspondence
was undertaken. The broader package-wide proposal must not be published as cleared.

## Final checks

- Master contains the complete frozen candidate
  `12da7e66f42de7d7b86353e2f09470c1a8c9c9bf`, preserving history through the prior
  175-commit fast-forward. The final preparation commit adds only authorized
  source documentation/notices. No squash, force push or version increment.
- DESCRIPTION and jamovi/0000.yaml both remain 0.27.0. R license and strict
  DESCRIPTION validation pass for the retained GPL-2 declaration. Four analysis
  entries and two Data Library registrations are intact.
- All 433 checked production/interface/test/metadata files match the frozen
  candidate, including DESCRIPTION, NAMESPACE, all R sources and all tests.
  All 140 approved visual SVGs and 13 protected numerical/provenance fixtures
  match the approved hash ledgers. Dependencies are unchanged.
- Required R/00jmv.R and four .h.R installation sources remain present. README
  walkthroughs, NEWS and analysis descriptions remain intact. Both registered
  .omv datasets match their source bytes in the final module archive.
- Source archive built successfully and installed into a fresh isolated R library;
  load checks, installed version/license and both new notices passed. The already
  validated unchanged D6 vignette output was reused; no article regeneration or
  regression-suite execution was needed for the metadata/notice refresh.
- All four analyses compiled successfully and a new .jmo was built in an isolated
  stage using the established dependency cache, without fresh dependency resolution,
  host app installation or additional GUI testing. There are still 14 bundled
  packages; all 286 non-Flexplot dependency payload files are byte-identical to D6.
- The final module contains 336 payload files (the two added notices account for
  the increase from 334); the installed package in compiler staging and fresh R
  installation includes the original MIT text and scoped notice mapping.
- `git diff --check` and staged diff review pass. No compiled archive, temporary
  file, credentials or local development configuration is included in the commit.
  Build outputs and detailed diagnostic receipts remain ignored. Existing datasets,
  protected fixtures and required generated R source are intentionally retained.

Source/build-input fingerprint:
`5362e4254816fd7f674f1791c8bb91bab19972eb8bb7fb21d32f3ea6fa79b630`.
Only data/EXAMPLES.md and the two new inst notice files differ from D6 in that
manifest; the package license and dependencies match D6 exactly.

Final local source archive: 6,105,133 bytes, SHA-256
`447902b07698efa60b0028bf8820b08d0b3b721c346f770c7469c875744a672e`.
Final local module archive: 10,361,362 bytes, SHA-256
`44e294f88231aeb658a81dbc54b0ef6cce86ec8df0c410500c319996d7049a8b`.
These build outputs are local verification artifacts, not GitHub release assets.

The accepted D6 results remain applicable: 25,855 package assertions / 831 cases,
5,324 native assertions / 111 cases, 140 approved visual comparisons and 46
installed title assertions / 2 cases; no failures/errors/test warnings/skips.
Actual four-analysis Data Library and LM rendering evidence is reused. No broader
JASP or cross-platform certification is added. Local build evidence is macOS
ARM64, R 4.5 and jamovi 2.7.41; jamovi performs its own library platform builds.

Detailed final receipts are under ignored `.jamovi-dev/stage12e4/`, including
source/module verification, metadata checks, build/install logs, the separate
license proposal and post-push local/remote commit comparison. The final response
reports the publication commit and verified remote hash. No tag, release or
submission form is created. If publication fails, the failure must be reported
rather than treating preparation as a successful push.

## Manual jamovi submission

Official form: **https://dev.jamovi.org/submit**.
Official requirements: https://dev.jamovi.org/tutorial/tuts0111-distributing-modules.

Enter:

- **GitHub repository URL:** `https://github.com/dustinfife/flexplot`
- **Subdirectory:** leave blank.
- **Comments:** use the draft below, inserting the final verified master commit.

> Flexplot 0.27.0 updates Flexplot, Linear Model, Generalized Linear Model and
> Mixed Models. README walkthroughs demonstrate all four analyses using the
> bundled Income training and School mathematics Data Library examples. NEWS.md
> documents the release changes, including LM pairwise confidence intervals.
> Package/native regression and all 140 approved visual comparisons passed.
> Final source/module packaging was verified on macOS ARM64 with jamovi 2.7.41;
> other platforms have not been locally certified. Submitted master commit:
> [insert verified published commit]. The package retains its existing GPL-2
> declaration. Existing unresolved incorporated-code permission and dependency
> combination questions are documented in dev/jamovi/LICENSING-CLEARANCE.md;
> this submission does not assert that those questions have been cleared.

The form lists only repository URL, optional subdirectory and optional comments;
there is no separate branch/tag field. The maintainer already listed in
jamovi/0000.yaml is Dustin Fife <fife.dustin@gmail.com>. The form states that this
address receives a confirmation email and later the outcome. No external
correspondence or submission is initiated by this stage. The repository can be
reviewed manually; licensing findings remain a disclosed limitation rather than
a claim of unconditional library eligibility.
