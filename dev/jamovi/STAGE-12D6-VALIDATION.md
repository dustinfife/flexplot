# Flexplot 0.27.0 — Stage 12D.6 technical release freeze

Validation date: 2026-11-29. Branch: `ggplot-objects`, remote
`origin/ggplot-objects` (https://github.com/dustinfife/flexplot).
The commit containing this completed record is the frozen technical release
candidate. Its resulting commit ID and verified remote HEAD are recorded in the
final execution report and local `freeze-result.json` after the authorized commit
and normal push; the candidate's content is identified below without a circular
self-referencing commit hash. No merge, release tag or jamovi submission is authorized
or performed.

**Technical readiness: PASS for the tested ARM64 macOS environment.** Complete
package/native regressions, approved visuals, metadata/coverage, ordinary R source
build/install, clean module resolution/build, running-app installation and relevant
installed checks pass. **Licensing/distribution readiness: NOT CLEARED.** Existing
licensing/rights questions remain a separate submission gate; this technical freeze
does not grant redistribution permission or cross-platform/JASP certification.

## Maintainer acceptance and source review

The user explicitly approved all 12 Stage 12D.5 patchwork comparisons and accepted
the D4 dependency cleanup/D5 fitting clarifications. Exactly those 12 references
were copied from the reviewed D2 candidates, already proven identical to D4.
No unrelated reference was regenerated. The other **128 SVGs and 13 protected
numerical/provenance files remain byte-identical**. The historical 153-file manifest
is retained as provenance; the explicit approved overrides are in
[stage12d6-visual-approval.json](stage12d6-visual-approval.json).

| Approved reference | Previous SHA256 | Approved replacement SHA256 |
| --- | --- | --- |
| `testvisualize_linearmodels/ttest.svg` | `7f9e0296823517ac61a9d4646c3f018f2184ad63ab902edb6305a355571d855c` | `22a1e2262d433778c52c0f56000702c13ee9d78c008176e46061e3d359ab5f75` |
| `testvisualize_linearmodels/regression.svg` | `71b19c5d48db543d0024fe9e109a210127fb78f01a2408b8a83dbf1ba5f7fa01` | `7e9c506ab173f69007fb849b611ea1540e20a9e55076a149879d3620dbb8300e` |
| `testvisualize_linearmodels/regression-residuals-only.svg` | `6e6bd780ad210c2fe47816020cc93c34e54c1e8b3b266f0b38ac054cc0dcf3c2` | `cd347daa531847e09ed09ed0b2d24db6472b112061de497a07b595b2aa33f3d4` |
| `testvisualize_linearmodels/ancova.svg` | `a9331d878f719b4f3596380c652a7672491156956c5a15042bf4d381c3776fb3` | `fb0b88bbf85b952a1792dc956a0caa6bbd82a90d581401294839cec301ffac2e` |
| `testvisualize_linearmodels/ancova-resids.svg` | `c9e90449a13637b33ebeea6a564ca1b3c6dc696aeb14213097703a669d352cdd` | `d065f34d7e713e33eacaa640fd91cd6f03a320e1b0c693af58345e017e59082b` |
| `testvisualize_linearmodels/factorial-anova.svg` | `390cc7ecab38588ce2979ae72d21f47c5ddf921b6b537cfd499a5b2ebf0963b3` | `a73044f71a490d2c81d886034ebceff3df2045abb58ad1b2d5c169f9b80b0017` |
| `testvisualize_linearmodels/multiple-regression.svg` | `4eb03e0bb16a25a05153a5ca724243dd7e294b724dc20e0f9398b7e78820350c` | `8a1c66b9d72db433a3ab399283098b6ddd2b4a5cc6838e7870ab0fa2ee5ffd28` |
| `testvisualize_linearmodels/visualize-with-formula.svg` | `e8d2150b91e317b3e32df64c25eb7d8ec5f33c93d2973934ae3f9e86d547e3db` | `b5c21d08855714434600bfaf442d73c382d4c7c173d710c526b5fa7d8dfee9cd` |
| `testvisualize_linearmodels/four-variables.svg` | `d86a3f947e36fb69335b99b734d4a9ee9f3e39a4c7f2c175d15815f6a8ce88eb` | `3de46d81333b77706109b3b8412ff3ece51b366d7cf10031e9a92d11e9e63aa2` |
| `testvisualize_linearmodels/related-t-test.svg` | `e5457b9f70deb6b1e580c414e8688dbf59c288f6ba8987adbe15d2fc9314d865` | `1a5395c9f9d7e9757b020be954b0a454cadf7469ddd5560608855180e1a25264` |
| `testvisualize_mixed/mixed-diff-lines.svg` | `a6c9438137e5da670fcf2eab5e5c677ace8a2ec5bc66c0cec993dc87f321dd62` | `a4e34f863b0c57aff1bf97d824f72116d603a6b98734836675a7d5085e6a8fb0` |
| `testvisualize_mixed/visualize-scaled-variable-with-mixed-model.svg` | `a23e1298c5d5824dd099380d50905adbe5b248595cf9152c45cba7ece3288f6e` | `2f49128409cb35eca5ac3c42f1a2bb86ce2ea6cdbb19d786e7d412cebe6eacec` |

The complete working diff from 69d29c24 was reviewed, including untracked release
records, all 21 composition migrations, adapters/class handling, namespace/roxygen
changes, fitting functions, documentation/examples, restored logo and these
references. Scope matches the accepted D2/D3/D4/D5 manifests and D6 authorization.
No unrelated production modification, credential, private key, machine-specific
configuration, temporary file or compiled/binary build artifact is included.
The restored historical SVG is a source asset, not generated build output.
Registered public datasets and generated R/00jmv.R/four .h.R installation sources
remain present and unchanged. Exports/S3 registrations and protected numerical
oracles remain intact. Version 0.27.0 is synchronized in DESCRIPTION/module YAML.

NEWS covers patchwork composition and returned classes/editing, the namespace/doc
cleanup, explicit built-in/caller-local/function-valued fitters and intentional
unknown-name error, all four analyses and previously accepted statistical changes,
including unadjusted 95% residual-t pairwise intervals. No new feature, statistical
policy, dependency optimization or license change was introduced in this stage.

One narrow test-contract correction was necessary: test-flexplot-logistic-object.R:33
still required the string "glm", despite the explicitly accepted stats::glm
function lookup fix. It now requires identity with stats::glm. The adjacent
binomial-family assertion, independent fitted probabilities, bounds, points,
labels, conditioning and jitter expectations remain unchanged; no tolerance was
changed. This follows approved behavior, not replacement of numerical expectations
with observations. An initial package run was interrupted after identifying this
stale assertion; it is retained as an **incomplete diagnostic**, not counted as a
completed green suite. The affected file then passed all 40 assertions / 4 cases. The first complete
package run passed 25,840 assertions but had two test-setup errors: bare rlm and
local_options depended on pkgload's exposure of removed namespace imports. Those
calls now use MASS::rlm and withr::local_options explicitly. The robust-model
sample-size expectation and all independent JASP confidence bounds/linewidth/
warning checks remain unchanged. Both affected files passed 159 assertions across
12 cases; the complete package suite was then rerun to completion. These are
three bounded test representation/setup corrections, not production/statistical
changes, hidden aliases or altered tolerances. No production defect was
found or corrected. The native suite completed against unchanged production,
metadata and native-test inputs; the three packaged-test-only corrections do not
invalidate it and did not require a second native campaign.

## Complete regression and validation results

| Check | Passed assertions | Failed | Errors | Test warnings | Skips | Cases |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Complete package suite | 25,855 | 0 | 0 | 0 | 0 | 831 |
| Complete native suite | 5,324 | 0 | 0 | 0 | 0 | 111 |
| Focused logistic representation check | 40 | 0 | 0 | 0 | 0 | 4 |
| Focused explicit-dependency test setup | 159 | 0 | 0 | 0 | 0 | 12 |
| Installed title regressions | 46 | 0 | 0 | 0 | 0 | 2 |

All **140/140 approved visual comparisons pass** in the complete package run
(no separate redundant visual campaign). Every explicit snapshot expectation was
matched to the existing inventory; zero missing/failed comparisons. Final rendered
SVG candidates equal the approved files, and the promoted 12 equal the reviewed
candidates exactly. Existing infrastructure and numerical references were reused;
no additional reference, test weakening, tolerance adjustment or unexpected-warning
suppression was used. Package elapsed 1169.09s; native
627.56s. Full structured case and expectation inventories are
preserved with their sessions/logs.

Metadata-only generation matches all three accepted frozen files exactly.
Coverage contains **152 option mappings**, with zero missing mappings; the accepted
77 scenarios and 156 independent fitted-checkpoint contracts remain. Hidden-field
initialization/restoration distinctions are preserved. Native E2E design/reconciliation
validators pass. All four definitions, references/citations, generated headers and
UI bundles compile in isolated output. The package source-boundary tripwire and
git diff --check pass. No full manual GUI or comprehensive JASP campaign was run.

Structured test warning counts above are zero. Raw native/package logs retain
known startup build-version advisories and normal diagnostic messages; the
retained advisory comparison records the same six jmvcore oversized-state console
advisories and one testthat startup build-version notice as D2. The two accepted
LM clipping warnings occur outside these suites in the installed walkthrough.
Expected-warning assertions
continue to protect known conditions rather than masking unexpected warnings.

## Ordinary R distribution

R CMD build --no-manual succeeded **with vignette generation enabled**. The built
source contains inst/doc/flexplot_psychmeth.html. R CMD INSTALL of that source
archive into a fresh isolated library passed all staged load checks, followed by
the fresh installed fitter probe. After the three test-only corrections, the source
archive was refreshed using the previously built unchanged vignette. The only
archive member changes are the three corrected tests and R's generated Packaged timestamp;
all documentation and production members remain identical. The final refreshed
source archive was installed into another fresh library and the fitter regression
passed again. This preserves the successful full vignette build rather than
claiming it was skipped or needlessly rendering the article again.

Root source build/install did not require attaching dependencies manually or
installing the JASP-only Suggests. The article/README content and logo rendering
results from D4/D5 remain valid: their source, renderer dependencies and completed
outputs are unchanged. The ancillary Hulk scratch script remains deferred and
is not claimed executable.

## Clean jamovi build, exact distribution and running installation

Compiler 28.17 / jamovi 2.7.41 resolved dependencies in a new empty isolated cache
using the established 2025-05-25 binary snapshot, compiled all four analyses,
installed the package in staging and built the module. This was not a skip-deps
resolution test. The fresh 14-package build cache is retained under ignored .jamovi-dev/cache
for the existing local rebuild command; no source/dependency choice changed.
The exact clean-built archive was then installed through the
existing compiler installer into the running app; it was not repackaged after
validation. Both public Data Library datasets are registered and their installed
files match the source hashes.

| Distribution | Bundled R package trees | Archive bytes |
| --- | ---: | ---: |
| Stage 12D, pre-cowplot | 45 | 20,359,561 |
| Stage 12D.2, post-cowplot | 45 | 20,360,084 |
| Final Stage 12D.6 | 14 | 10,359,141 |

The final archive saves **10,000,943 bytes
(9.538 MiB,
49.12%)** versus post-cowplot.
The 14-package set and every retained version match D4. The 31 removed package
trees and exact before/after closure sets remain recorded in the cleanup audit;
no further dependency optimization or substitution occurred.

| Final bundled package | Version | Declared license (inventory metadata only) |
| --- | --- | --- |
| Rttf2pt1 | 1.3.12 | file LICENSE |
| bookdown | 0.43 | GPL-3 |
| coin | 1.4-3 | GPL-2 |
| extrafont | 0.19 | GPL-2 |
| extrafontdb | 1.0 | GPL-2 |
| flexplot | 0.27.0 | GPL-2 |
| ggsci | 3.2.0 | GPL (>= 3) |
| libcoin | 1.0-10 | GPL-2 |
| modeltools | 0.2-24 | GPL-2 |
| party | 1.3-18 | GPL-2 |
| pscl | 1.5.9 | GPL-2 |
| randomForest | 4.7-1.2 | GPL (>= 2) |
| strucchange | 1.5-4 | GPL-2 | GPL-3 |
| vdiffr | 1.0.8 | MIT + file LICENSE |

The selected module closure has **73 strict runtime / 75 hard installation /
117 resolved builder nodes including Flexplot**. Hard includes LinkingTo; builder
includes root Suggests plus hard transitive dependencies. There is no active
cowplot dependency, import or call in Flexplot, nor any cowplot node in its
resolved closure/archive. Independent host/JASP packages may still provide it;
no host dependency was removed. The known unavailable jaspBase/jaspGraphs warning
is retained: they remain legitimate optional declarations, are not silently fetched
from an invented source, and are unnecessary for the tested jamovi analyses and
ordinary R functions. Their absence is not comprehensive JASP certification.

Source/build SHA256: `5ba454555299daacb661bfc85537da0a76db04fdba291b9481cc95b68728281b`.
Clean archive SHA256: `2e2a4ea6ecbb8066fb50d7b7120263bdc5c42800171563fecc9e041cb5724b42`.
Installed payload SHA256: `f88938980c4aace729268de7d4a2309e87b303854afa3d3c70cc26dd46c61150`.
Archive: ../../.jamovi-dev/artifacts/flexplot_0.27.0-stage12d6-clean.jmo.

All **334 archive payload files** match the installation byte-for-byte. A separate
whole-tree check finds exactly 334 installed files: no missing or extra files,
including no stale packages from the former 45-tree installation. The module/R
versions and source stamp match the checkout. A native accessibility observation
identified the existing GUI's server origin; the read-only /modules/flexplot
descriptor from that running instance reports the same version and build hash.
No InfoRequest WebSocket or GUI channel replacement was used. Session access keys
were not recorded in repository/evidence files. The running preflight passes,
including running_gui_verified=true; the source/archive/payload receipt is updated.
The package-only test corrections are not part of the module payload and does not
change its production identity.

## Installed analysis verification

The existing installed integration probe was reused, with dataset reads explicitly
pointing to the **installed Data Library files**, not working-tree copies:

| Configuration | Dataset / rows | Result |
| --- | --- | --- |
| Flexplot: conditioning, regression/reference display | Income training / 207 | Fit/run and actual adapter rendering pass |
| Linear Model: interaction and independent comparison | Income training / 207 | Main/comparison rendering and independent coefficients pass |
| Generalized Linear Model: binomial | Income training / 207 | Rendering and independent binomial coefficients pass |
| Mixed Models: cluster-adjusted display/comparison | School mathematics / 7,185 | Main/comparison rendering and independent mixed coefficients pass |

The existing installed title regressions pass 46 assertions / 2 cases. The actual
LM assumptions adapter renders a new PNG, byte-identical to the D4 isolated
installed-renderer image, with assumptions visible and saved state
present, under ggplot2 3.5.2 / patchwork 1.3.0. Fresh installed method tests pass
against both the final ordinary source installation and the actual module library;
MASS remains unattached and a caller-local closure survives its creating call.
The ordinary visual reference environment remains ggplot2 4.0.3 / patchwork 1.3.2.
The source/package/native test runners keep ordinary R libraries first (including
jmvcore 2.6.3, ggplot2 4.0.3, patchwork 1.3.2 and
lme4 2.1-0); their source package is the working-tree 0.27.0 loaded by
pkgload, not the older globally installed Flexplot. Installed probes instead select
the actual module/app libraries, including jmvcore 2.7.35 and lme4 1.1-37.
Exact version/path inventories and execution sessions are retained for both contexts.
These are real installed-library/adapter checks, not a claim that a complete new
manual GUI campaign was performed.

## Accepted limitations and unresolved distribution gate

- The two existing LM prediction-range warnings occur in the main/comparison
  walkthrough: predictions extend beyond observed outcome values, and the display
  retains the original y range. Fitted values/statistics are unchanged; the warning
  can signal clipped portions of a curve/interval. These predate the migration,
  were previously accepted and recur without being suppressed. They are not newly
  introduced defects or grounds for unrelated development in this freeze.
- The ancillary Hulk exploratory script has the documented coefficient/design-matrix
  mismatch. It is deferred, not invoked by supported APIs or public walkthroughs;
  no coefficients were invented and no script was hidden to claim a green result.
- Standard article HTML is supported; automatic historic APA6 PDF tooling is no
  longer provisioned. Legacy front matter remains. Full PDF/LaTeX certification
  is not claimed; substantive text/figures/math/citations were preserved.
- Validation is ARM64 macOS, R 4.5.0, jamovi 2.7.41. No Windows/Linux/Intel binary
  build or comprehensive JASP compatibility campaign is represented by these results.
  Existing broader GUI evidence is reused only for unchanged inputs; no new full
  GUI acceptance campaign was run.
- The explicit unknown-name error and working glm/custom fitters are accepted API
  clarifications/corrections, not new automatic family selection. Version stays 0.27.0.

[LICENSING-INVENTORY.csv](LICENSING-INVENTORY.csv) is refreshed against the final
selected versions/closure and installed archive. DESCRIPTION fields are inventory
facts, not proof of the underlying permission. [LICENSING-CLEARANCE.md](LICENSING-CLEARANCE.md)
retains the existing own/contributor grant, party/ggsci/reformulas common-license,
bookdown tool/distribution and incorporated ggplot2/Stack Overflow rights/notice
questions. Assertthat/clipr inclusion is closed for this archive; unrelated host
installs are not thereby cleared. No license, permission, dependency alternative
or external correspondence was introduced. **Submission remains blocked pending
licensing clearance.**

## Frozen-candidate provenance

The final source and all relevant tests/references are reviewed and included in
the authorized commit. The approved reference ledger, one-line test-contract trace,
complete suite/visual summaries, build receipts and installed-data checks are indexed
under ../../.jamovi-dev/stage12d6/. Source and final source-archive SHA256s, full
selected dependency versions, original logs, RDS results and protected-file checks
are preserved locally. Ignored artifacts must be explicitly transferred if another
reviewer needs to reproduce this host's evidence; none is silently committed.
The commit containing this record is normally pushed to origin/ggplot-objects;
post-push freeze-result.json records the local/remote match and clean working tree.
No master merge, force push, tag, license change, release publication or submission.
