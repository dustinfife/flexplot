# Stage 12D.3 — Comprehensive dependency audit

**Subsequent status (2026-11-29):** the maintainer approved the 12 visual
comparisons and accepted the cleanup/fitting clarifications. See the final
[Stage 12D.6 validation record](STAGE-12D6-VALIDATION.md). Pending-review language
below describes the historical checkpoint, not the final technical status.

**Latest implementation status:** Stage 12D.4 is recorded in the final section and
[cleanup record](STAGE-12D4-CLEANUP.md). Earlier inventory/models describe the
pre-cleanup audit baseline, not the current DESCRIPTION.

Audited 2026-11-28 on `ggplot-objects`, HEAD `69d29c24`, proposed version **0.27.0**. The uncommitted Stage 12D.2 migration and its pending visual review are preserved byte-for-byte. This is investigation only; no dependency, namespace, production, license, reference, version or branch change is implemented. Only this report and ignored audit evidence are new.

## Decision summary

**The largest low-risk opportunity is documentation tooling, not a rewrite of core graphics.** Replacing the article’s tidyverse attachment with the few existing packages it uses could remove 41 resolved builder-graph nodes and 24 current archive packages (~8.09 MiB of compressed members). Removing papaja is conditional: the legacy APA6 target and the active `write_bib(..., "bookdown")` request must be addressed explicitly. Keeping bookdown as a direct documentation dependency yields a combined 48-node / 28-bundled-package reduction (~8.97 MiB compressed), without production R changes. These are modeled reductions, not a rebuilt-module result.

**No direct package is confidently category B (unused with no legitimate relationship).** Several namespace bindings are unused. Markdown is a real implicit engine dependency; model-class packages are real indirect dependencies even with zero qualified calls. Do not equate a shorter DESCRIPTION with a smaller distribution.

The namespace-only pilot succeeded for four exact SVG comparisons and built-data/RNG checks. It also exposed an existing fresh-session robust-smoothing lookup failure in both baseline and narrowed temporary installs: `method="rlm"` cannot find the function unless MASS is attached. This is a separate finding requiring review, not a correction made by this audit. The 12 pending Stage 12D.2 reference differences remain pending.

## Scope, method and evidence

- Baseline source/build fingerprint: `35f888c730685570a776ed2996f3a3360b8c7e848f1d64c0ee928d35a7349ee5`. All 27 existing changed/untracked migration files and 269 indexed Stage 12D.2 evidence files were checked before work. The protected 153-file visual/numerical inventory is checked again at completion.
- Parsed R syntax and exact token locations, excluding comments; resolved namespace calls, imported functions/operators and qualified class/object references; inspected `codetools::findGlobals` for ordinary functions and R6 public/private methods, plus `codetools::checkUsagePackage`. Member calls such as `layout$setup()` are excluded from false package-function attribution. Bare-symbol matches remain explicitly marked as candidates, not proven calls.
- `tools::package_dependencies` and installed DESCRIPTION metadata provide version-specific directed graphs. Ordinary R uses the current standard R libraries; jamovi selects the installed module library, jmv library and base library first. JASP metadata is read without loading any JASP packages or executing a host campaign.
- Roxygen declarations and generated NAMESPACE were compared. Stored model documentation, S3 registrations, S4 slot access, method strings, lazy namespace loading, Rmd code, YAML/legacy formats, literal package names passed to citation functions and compiler source were inspected.
- The existing dev/jamovi/test-boundaries.R static tripwire reports zero packaged-test boundary violations; it evaluates no test cases. No full regression suite, module build/install, GUI campaign or JASP compatibility campaign was run. Two isolated ordinary-R installs and targeted diagnostic probes are described below. Temporary probe code/metadata changes never touched the active working tree.

Evidence under ignored `.jamovi-dev/stage12d3/`: `function-sites.csv` (exact file/line/API/context records), `free-symbols.csv`, `namespace-import-bindings.json`, `codetools-check-usage.txt`, `closure-scenarios.json`, per-environment package/edge CSVs, `archive-package-sizes.json`, JASP metadata, temporary-install/probe logs, exact SVG/data comparisons, preservation hashes and final evidence index. Main conclusions are in this report; the CSVs retain every scanned site for inspection.

Counts below mean **syntactic call sites**, not execution counts. H = handwritten production R (all supported R/jamovi/JASP paths), G = generated installation sources. Qualified references/classes, bare RHS pipe functions, dispatch and engine dependencies are additional relationships; a zero call count is not an unused verdict. Wide-package counts are parser/resolution inventories and can include name-shadowing candidates; all narrow cleanup candidates were manually inspected.

## One row per direct dependency

Categories: **A** essential to a substantial supported context; **B** unused; **C** redundant with an existing implementation; **D** narrowly used/replacement may be practical; **E** optional model-specific functionality; **F** development/documentation/testing only; **G** unresolved relationship. A host-specific A does not mean it should move from Suggests to Imports. Licensing uncertainty is recorded separately from functional classification.

S/J versions are exact installed metadata versions in ordinary source-R / selected jamovi libraries. “—” means unavailable in that selection. Licenses are declarations, not substitute evidence of permissions; established clearance questions remain governed by the existing action sheet.

| Dependency | Declaration | S / J version | Class | H / G calls | Namespace/access and role | Load / feature timing | Declared license (J, otherwise S) |
| --- | --- | --- | --- | ---: | --- | --- | --- |
| `stats` | Depends | 4.5.0 / 4.5.0 | A | 482 / 0 | whole; Core fits, predictions, terms, uncertainty, likelihoods and tests. Whole import; Depends also attaches it. | base platform | Part of R 4.5.0 |
| `R` | Depends | 4.5.0 (minimum >=4.1.0) / 4.5.0 (minimum >=4.1.0) | A | 0 / 0 | runtime; Language/minimum-version contract; native pipes already occur. Keep >=4.1; do not rely on newer base %\|\|% or newer pipe placeholder syntax. | R process | GPL-2 or GPL-3 |
| `MASS` | Imports | 7.3-65 / 7.3-65 | A | 2 / 0 | selective + qualified; Negative-binomial fitting and dynamic robust smoothing. rlm is meaningful despite zero literal rlm() calls. boxcox import is stale. | eager namespace, observed | GPL-2 or GPL-3 |
| `tibble` | Imports | 3.3.1 / 3.2.1 | D | 6 / 0 | whole + qualified; Six direct calls plus dplyr::tibble reexports; typed logistic summaries, input detection and printing. Replacing tibble returns with data.frame changes API behavior. | eager namespace, observed | MIT + file LICENSE |
| `withr` | Imports | 3.0.3 / 3.0.2 | D | 1 / 0 | whole + qualified; One shared seeded-evaluation helper with broad jitter/RNG consequences. Keep reliable implementation; narrow namespace only. | eager namespace, observed | MIT + file LICENSE |
| `dplyr` | Imports | 1.2.1 / 1.1.4 | A | 242 / 0 | whole except filter/lag + qualified; Grouping, summaries, joining, rows, selectors and data masks throughout core/model graphics. Keep substantive implementation. | eager namespace, observed | MIT + file LICENSE |
| `magrittr` | Imports | 2.0.5 / 2.0.3 | A | 148 / 0 | selective operator; 148 pipeline sites, including dot/subsetting and bare RHS functions. Native pipe is possible but not a blind substitution; no closure gain while dplyr remains. | eager namespace, observed | MIT + file LICENSE |
| `forcats` | Imports | 1.0.1 / 1.0.0 | D | 1 / 0 | qualified; One fct_rev on generated binned factors. Base factor reordering is practical; naive levels<- would change values. | feature-specific namespace | MIT + file LICENSE |
| `purrr` | Imports | 1.2.2 / 1.0.4 | D | 31 / 0 | selective %\|\|% + qualified; 31 calls over nine APIs across overlay grids, bins, labels and limit closures. Replacement possible but meaningful work; tidyr and doc roots retain it. | eager namespace, observed | MIT + file LICENSE |
| `plyr` | Imports | 1.8.9 / 1.8.9 | D | 2 / 0 | qualified; Two ddply branches in density-dodge collision code. Preserve grouping/order/attributes and seeded positions; not a trivial dplyr swap. | feature-specific namespace | MIT + file LICENSE |
| `R6` | Imports | 2.6.1 / 2.6.1 | A | 4 / 12 | whole + qualified; Four handwritten and twelve generated class-generator calls for jamovi. Framework dependency, not unused because it is outside ordinary plotting. | eager namespace, observed | MIT + file LICENSE |
| `ggplot2` | Imports | 4.0.3 / 3.5.2 | A | 426 / 0 | whole + qualified; Core graphics, ggproto positions/geoms, scales, build objects and registered methods. Preserve whole import for now. | eager namespace, observed | MIT + file LICENSE |
| `patchwork` | Imports | 1.3.2 / 1.3.0 | A | 35 / 0 | whole + qualified; Model/diagnostic/JASP compositions and marginal plots; operators use registered methods. Keep dependency; narrow whole import. | eager namespace, observed | MIT + file LICENSE |
| `ggsci` | Imports | 5.2.0 / 3.2.0 | D | 6 / 0 | four selective imports + qualified; Six palette constructors on one JASP line; five distinct APIs. No core fitting use. Removal changes named visual choices and needs explicit acceptance. | eager namespace, observed | GPL (>= 3) |
| `lme4` | Imports | 2.1-0 / 1.1-37 | A | 39 / 0 | selective + qualified; Mixed Models, random effects, ML/REML comparison, singularity checks and merMod class methods. Essential to a current jamovi analysis. | eager namespace, observed | GPL (>= 2) |
| `reformulas` | Imports | 0.4.4 / 0.4.1 | D | 3 / 0 | qualified; Three mixed-formula operations. Modern lme4 wrappers warn and delegate back to it; removing this declaration does not remove the package. Keep. | eager namespace, observed | GPL-3 |
| `party` | Imports | 1.3-23 / 1.3-18 | E | 1 / 0 | qualified + S3/S4 dispatch; Conditional-inference forest S4 slots, prediction dispatch, importance and stored small_rf example. Optionalization is feasible only with guards/data validation; no algorithm substitution. | feature-specific namespace | GPL-2 |
| `mgcv` | Imports | 1.9-1 / 1.9-1 | D | 0 / 0 | selective + qualified reference/dynamic; One gam function-identity reference plus ggplot2 automatic GAM/dynamic smoothing. Keep dependency; the unused gam import can be narrowed away. | eager namespace, observed | GPL (>= 2) |
| `rlang` | Imports | 1.3.0 / 1.1.6 | A | 36 / 0 | selective := + qualified/reexports; Symbols, quosures, evaluation, labels, aborts and tidy-evaluation operators/pronouns. Most consumers also depend on it. | eager namespace, observed | MIT + file LICENSE |
| `scales` | Imports | 1.4.0 / 1.4.0 | D | 1 / 0 | qualified; One rescale for overlay alpha. Existing Flexplot::rescale is mean/SD scaling, not a substitute. Keep direct dependency. | eager namespace, observed | MIT + file LICENSE |
| `tidyr` | Imports | 1.3.2 / 1.3.1 | C | 2 / 0 | qualified; Two selected-numeric-column drop_na operations; existing dplyr filtering can preserve their scoped behavior. Other doc/JASP parents still retain the package. | feature-specific namespace | MIT + file LICENSE |
| `utils` | Imports | 4.5.0 / 4.5.0 | A | 7 / 0 | selective + qualified/unqualified; globalVariables, tail, modifyList and diagnostics/metadata plumbing. Base-R package; no independent installation saving. packageVersion import is stale. | base platform | Part of R 4.5.0 |
| `grDevices` | Imports | 4.5.0 / 4.5.0 | A | 1 / 0 | qualified; JASP RGB/alpha color plus base-R graphics infrastructure. Base package, no separate installation saving. | base platform | Part of R 4.5.0 |
| `jmvcore` | Suggests (>=0.8.5) | 2.6.3 / 2.7.35 | A | 21 / 7 | qualified + inherited generated classes; Optional for ordinary R, essential jamovi runtime: generated Options/Analysis/results, R6 inheritance, marshalling and quosures. | lazy option construction, observed | GPL (>= 2) |
| `jaspBase` | Suggests | —; JASP DESCRIPTION 0.19.2_Local_JASP / —; JASP DESCRIPTION 0.19.2_Local_JASP | A | 1 / 0 | qualified + host-injected names; Essential within optional JASP host: explicit quit plus injected createJaspPlot/Table, read/name/error/state callbacks. Zero wholesale import does not mean unused. | optional host/feature | GPL2+ |
| `jaspGraphs` | Suggests | —; JASP DESCRIPTION 0.19.2_Local_JASP / —; JASP DESCRIPTION 0.19.2_Local_JASP | A | 8 / 0 | qualified; Optional JASP graph options, range frames, fonts/themes. Essential within that integration; test mocks are not host certification. | optional host/feature | GPL (unqualified) |
| `extrafont` | Suggests | 0.19 / 0.19 | D | 1 / 0 | guarded qualified; Optional youtube_plot font loading/registration; guarded requireNamespace and clear error. Removing it without a font-workflow decision removes behavior. | guarded youtube_plot only | GPL-2 |
| `rpart` | Suggests | 4.1.24 / 4.1.24 | E | 0 / 0 | S3/generic dispatch; Supplies fitted rpart class/methods used by registered prediction/fit methods, examples and tests; no literal fit call in production needed. | optional fitted-model methods | GPL-2 or GPL-3 |
| `pscl` | Suggests | 1.5.9 / 1.5.9 | E | 0 / 0 | S3/generic dispatch; Supplies zeroinfl class/methods for estimates and optional examples/tests. Already appropriately optional. | optional fitted-model methods | GPL-2 |
| `vdiffr` | Suggests | 1.0.8 / 1.0.8 | F | 0 / 0 | tests/dev qualified; Approved SVG rendering and read-only comparisons; retain testing contract. | tests/dev/docs only | MIT + file LICENSE |
| `knitr` | Suggests; VignetteBuilder | 1.50 / 1.50 | F | 0 / 0 | builder + documentation qualified; VignetteBuilder and active article engine/chunk hooks; implicit Markdown conversion and bibliography calls. | tests/dev/docs only | GPL |
| `testthat` | Suggests | 3.3.2 / 3.2.3 | F | 0 / 0 | tests/dev calls; Package/native tests and diagnostic helpers. No production dependency; Suggests remains standard and legitimate. | tests/dev/docs only | MIT + file LICENSE |
| `jsonlite` | Suggests | 2.0.0 / 2.0.0 | F | 0 / 0 | tests/dev qualified; Native/dev evidence, fixtures and manifest/receipt serialization; no handwritten runtime calls. | tests/dev/docs only | MIT + file LICENSE |
| `yaml` | Suggests | 2.3.10 / 2.3.10 | F | 0 / 0 | tests/dev qualified; Native/dev option/configuration inventory and build receipts; no handwritten runtime calls. | tests/dev/docs only | BSD_3_clause + file LICENSE |
| `randomForest` | Suggests | 4.7-1.2 / 4.7-1.2 | E | 0 / 0 | S3/generic dispatch; Fitted randomForest classes, prediction dispatch, stored models and tests. Distinct algorithm from party RandomForest. | optional fitted-model methods | GPL (>= 2) |
| `markdown` | Suggests | 2.0 / 2.0 | F | 0 / 0 | implicit vignette engine; Actually required by current knitr::knitr Rmd engine via knit2html -> markdown::mark_html. Do not remove based on literal-call search. | tests/dev/docs only | MIT + file LICENSE |
| `papaja` | Suggests | 0.1.5 / 0.1.3 | F | 0 / 0 | legacy format + transitive doc provision; Legacy article source names apa6_pdf; also currently supplies bookdown used by the active bibliography request. Root removal needs documentation-contract decision. | tests/dev/docs only | MIT + file LICENSE |
| `tidyverse` | Suggests | 2.0.0 / 2.0.0 | F | 0 / 0 | documentation attachment; One active article require plus legacy documentation context; umbrella supplies attached ggplot2/dplyr/pipe APIs. Replace doc attachments before removing Suggests. | tests/dev/docs only | MIT + file LICENSE |

**Additional base namespaces:** NAMESPACE imports `graphics::plot` (one H call); four grid calls/references supply units or draw fallback diagnostics. Base `methods`/S4 machinery is relevant through model inheritance and slots. They add no separately downloaded external dependency. The ordinary R version constraint is a language requirement, not a package node.

## Additional development and host declarations

These are not new required dependencies of the Flexplot R runtime. They explain tooling/string-based relationships outside the DESCRIPTION table.

| Package / asset | Exact selected metadata | Evidence / role | Disposition |
| --- | --- | --- | --- |
| bookdown | Source 0.46, module 0.43; GPL-3 declaration | Active Rmd line 624 passes the package name to knitr::write_bib; currently supplied through papaja | F, implicit documentation requirement. Preserve explicitly if papaja is removed and the citation request stays. |
| jmvtools / jamovi-compiler | 28.17; installed license field is the placeholder “What license is it under?” | dev/jamovi.R:192 resolves compiler assets by system.file; compiler/index.js and associated schemas/Node dependencies support development builds | F external tool, not bundled in the Flexplot archive. The placeholder is not a licensing grant; no tool redistribution clearance is asserted. Do not add the compiler to root Suggests merely for the source-only harness. |
| devtools | 2.4.5, MIT + file LICENSE | dev/jamovi.R and E2E preparation use load_all/test; README.Rmd uses install_github | F external maintainer/install tooling; no production call. |
| jmvReadWrite | 0.4.12 selected in jamovi libraries | dev/jamovi/fixture.R, prepare-library-examples.R and E2E harness read/write owned OMV fixtures | F external/native tooling; keep separate from packaged R-test dependencies. |
| RProtoBuf | 0.4.24 selected in jamovi libraries | dev fixtures/native tests manipulate real option/result messages; newer jmvcore wrappers abstract the runtime operations | F/native infrastructure in this repository; module-specific versions are not proof every ordinary R user needs it directly. |
| covr | 3.6.5, MIT + file LICENSE | .travis.yml explicitly provisions it and runs covr::codecov | F CI-only; historical CI configuration is not evidence of a current run. |
| jaspDescriptives | Host-only import of installed jaspVisualModeling, not this repository’s DESCRIPTION | Supplies host module functionality; its closure contributes independent packages including the route to doBy/cowplot | G outside the candidate’s direct API audit. No removal or host compatibility claim. |

## Function-level findings and likely cleanup candidates

### Core helpers and tidy dependencies

| Candidate | Exact current use and location | Existing alternative / assessment |
| --- | --- | --- |
| plyr | `ddply` at `R/geom_jitterd.R:448,451`, the two y/ymax collision branches | Base split/apply/bind or existing dplyr can implement the operation, but group ordering, NA/unused levels, names, attributes, reverse order and seeded positions must match. No general plyr adapter. Tier 3; small footprint reward. |
| magrittr | 148 `%>%` sites across fitted-data extraction, partial residuals, binning, grids and Mixed displays | Native `\|>` is allowed by R >=4.1, but bare RHS functions need calls and dot/nested/subsetting semantics need explicit anonymous functions. Do not introduce the newer `_` syntax/minimum-version assumption. dplyr still imports magrittr, so no closure reduction. Defer a broad modernization. |
| purrr | `partial` 2; `%\|\|%` 5; `map_chr` 5; `map` 6; `map_vec` 2; `set_names` 5; `pluck` 4; `imap` 1; `pmap_dfr` 1 | Base lapply/vapply/Map/[[/setNames, closures and existing dplyr::bind_rows cover the broad tasks. Preserve typed empty results, names, missing indices/defaults, row-binding/coercion and evaluation environments. `%\|\|%` can come from existing rlang; current R has a base version but the declared minimum does not guarantee it. Tier 3, not a one-line deletion. |
| forcats | `fct_rev` once, `R/flexplot_subroutines.R:286`, on generated binned factors | A factor reconstruction with reversed levels is practical; preserve values, NA/unused levels and ordered status. `levels(x) <- rev(levels(x))` renames values and is wrong. Tier 2, tiny benefit while documentation still needs forcats transitively. |
| tibble | `is_tibble` at `R/flexplot.R:150`, `R/helper_plot_avp.R:73`; typed `tibble` at `R/helper_estimates.R:58,85`, `R/plot_logistic_aligned.R:111`; `as_tibble` at `R/print_estimates_helper.R:158`; three dplyr::tibble calls | dplyr reexports tibble/as_tibble, not is_tibble. Base inherits can detect tbl_df, but output class/printing and zero-row column types are contracts. Metadata/qualification churn would retain tibble through dplyr/ggplot2. Keep direct use. |
| R6 | Four handwritten jamovi class generators plus twelve generated generators; inherited jmvcore classes | Essential framework for the native module. Whole import can be removed because calls are qualified; direct dependency stays and remains transitive via dplyr/jmvcore. Do not replace the framework. |
| withr | `with_seed` once, `R/geom_jitterd.R:163`, used by shared jitter-position code | Local seed handling must restore existing/absent .Random.seed, RNG state and errors. Reliable withr already remains via ggplot2; no reason to maintain a replacement. Whole import is unnecessary. |
| rlang | 36 explicit/resolved calls: sym/syms, eval_tidy, get_expr, is_call, as_string/as_name/as_label, is_bare_formula, abort; also :=, !!, .data and quosures | Substantive tidy evaluation across formulas, labels, facets and layouts. Bare variables in data masks are not missing packages. Removing rlang would not remove its many transitive edges and risks semantics. Keep. |
| scales | `rescale` once at `R/helper_logistic_overlay.R:65` maps counts to alpha .2–1 | Constant/nonfinite range behavior matters. Flexplot’s exported rescale standardizes to a requested mean/SD and is not equivalent. ggplot2 retains scales anyway. Keep. |
| tidyr | `drop_na(bin_means)` at `R/helper_logistic_overlay.R:294`; `drop_na(residual)` at `R/visualize.glm.R:188` | Both select generated numeric columns. Existing dplyr::filter(!is.na(.data$column)) is a small scoped candidate; preserve grouping, selected-column semantics, rows and NA/NaN behavior. Category C / Tier 2; do not implement a general drop_na clone. |

### Palette selection and licensing

ggsci is confined to `R/flexplot_jasp2.R:107`: six constructors for NPG, AAAS, Lancet, JCO and two Tron scales. The four selective imports at line 12 are unused because the calls are qualified. `inst/qml/Flexplot.qml:116–117` exposes the palette chooser, so this is a supported optional JASP visual feature, not safely removable dead code. Core Flexplot fitting and the four jamovi analysis computations do not call it.

Compatible engineering alternatives use existing APIs, **without copying ggsci implementation or palette tables**: retain ggplot2’s default discrete scale; provide approved qualitative HCL choices through grDevices::hcl.colors and existing scale_colour_manual; or accept maintainer/user-provided original colors. These are not visual equivalents of the named journal choices. Rename choices or explicitly migrate saved palette settings; do not silently label a new HCL palette “Nature”. Preserve legends, grouping, limits, ordering, light/dark contrast and saved options. The [ggsci index](https://nanx.me/ggsci/reference/index.html) identifies the original palette families; the [R palette manual](https://stat.ethz.ch/R-manual/R-devel/library/grDevices/html/palettes.html) documents the existing alternative API.

Removal would eliminate ggsci from the evaluated R/jamovi closure and one GPL>=3 edge, but not reformulas through lme4. It does not resolve Flexplot’s licensing gate. Moving ggsci to Suggests and guarding non-default palettes can lighten ordinary-R required installation while preserving palettes when installed, but this compiler still targets Suggests; that alone does not remove it from the jamovi distribution.

### Documentation and apparently obsolete declarations

- **tidyverse:** active article `require(tidyverse)` at `vignettes/flexplot_psychmeth.Rmd:57`; its line-50 import-looking comment is inside a vignette and does not generate NAMESPACE. Parsed chunks need ggplot2, dplyr (mutate), the pipe and already explicit patchwork/lme4/knitr APIs, not the whole readr/readxl/haven/network umbrella. Replace with explicit attachments of existing ggplot2/dplyr/magrittr in documentation and validate the article setup/figures/bibliography. No production R rewrite is needed.
- **markdown:** current engine declaration at Rmd line 39 is `knitr::knitr`; installed knitr forces its classic Rmd knit2html path, which calls markdown::mark_html. A traced minimal-engine probe confirmed the call. It is a legitimate F dependency even though no literal markdown call occurs in package code. Keep unless the documentation engine is deliberately migrated and fully checked.
- **papaja:** `vignettes/flexplot_psychmeth.R:36` names `papaja::apa6_pdf`. This is a legacy Rmd-shaped text with an .R extension, not the current vignette engine target or a parseable ordinary R script. It remains a documentation contract decision, not proof that users no longer need it. The active Rmd at line 624 also calls `knitr::write_bib(c(.packages(), "bookdown"),...)`; bookdown is currently supplied through papaja. Removing papaja while retaining that request requires declaring bookdown explicitly, or separately approving cleanup of the unused bibliography request/legacy format. Do not claim the maximal savings without that decision.
- **knitr, vdiffr, testthat, jsonlite, yaml:** genuine build/test/development dependencies. Suggests is standard; stripping them to evade this builder’s packaging policy would degrade reproducibility. Prefer a supported distribution solution if one becomes available, not a root declaration purge.
- **extrafont:** one guarded runtime path in youtube_plot at `R/helper_functions.R:135–138`; loadfonts registers requested fonts before ggsave. Optional already. Native graphics devices/font libraries may support an alternative, but a silent font change is behavior loss; platform/font/export validation is required. Keep before freeze.
- **MASS::boxcox import / utils::packageVersion import:** neither is called or passed as an active production object. boxcox_my_mod has its own implementation and its old prose/import are stale. MASS itself is still required for glm.nb and robust smoothing; utils is a base package with other actual uses. Clean bindings/prose, not the dependencies.

### Model-specific, S3/S4 and host relationships

`party` is not “one disposable importance function”: `estimates.RandomForest`, `visualize.RandomForest`, generated predictions, get_fitted/get_terms and extract_data_from_fitted_object inspect S4 responses/data slots and dispatch to model methods. The shipped `small_rf` is a party RandomForest, distinct from `small_randomForest`. Optionalization needs absent/present-package guards, serialized fixture/class access and real forest fit/predict/importance/render checks. Replacing it with randomForest changes the statistical algorithm and is outside this plan.

`randomForest`, `rpart` and `pscl` have real registered class-specific methods even with zero literal fitting calls in production. They are already Suggests. Keep class support, examples and tests. `lme4` is essential to the currently shipped Mixed Models analysis, merMod objects and common-sample inference, so optionalizing it is not a bounded freeze cleanup. `MASS` is needed for negative-binomial fits and robust method lookup.

`reformulas` has `findbars` at `R/plot_cas.R:47`, `nobars` at `R/plot_cas.R:174` and `R/helper_estimates.R:71`. Current source lme4 2.1-0’s similarly named exports warn and delegate back to reformulas. The tested jamovi lme4 1.1-37 also has a hard reformulas dependency. Do not reverse the prior direct-call correction: no closure/licensing gain, plus warnings/version risk.

`mgcv` has a qualified gam identity comparison at `R/marginal_plot.R:142`, plus implicit automatic GAM smoothing selected by ggplot2. The imported bare gam binding is unused, but the package is not. The namespace pilot exercises method identity and a 1,200-row automatic GAM.

`jmvcore` is optional for ordinary R but required for native options/results. Generated .h.R/00jmv.R are installation sources, not disposable binaries. They contain twelve R6 class constructors and references to Options, Analysis, Group, Html, Image, Table and OptionString/Bool/Variables/Variable/List/Array/Group/Integer/Terms/Number. A fresh installed namespace did not load jmvcore until an option object was constructed; top-level source guards and lazy serialized class references differ from load_all behavior. Do not infer absence from one namespace-load snapshot.

JASP uses qualified jaspBase/jaspGraphs plus injected createJaspPlot/createJaspTable, encodeColNames/decodeColNames, dataset/error/state callbacks. codetools exposes these as host-supplied unresolved names; they are not unused dependencies. QtQuick/JASP.Module/JASP.Controls QML imports are host APIs, not CRAN packages. The current root DESCRIPTION has no Remotes field: the jamovi builder does not automatically fetch the unavailable JASP packages from GitHub. The installed JASP host module separately declares Remotes for flexplot, jaspBase, jaspGraphs and jaspDescriptives; those are host metadata, not a resolver configured for this candidate. The repository’s QML descriptor has no independent R dependency list; the four readme package lists are descriptive, not an installation resolver.

## Namespace hygiene: source declarations first

| Roxygen source | Bounded candidate | Meaning / required validation |
| --- | --- | --- |
| `R/flexplot.R:60`, `R/plot_avp.R:29,90` | Remove wholesale tibble/R6 imports where all uses are qualified; retain ggplot2 and DESCRIPTION dependencies | Regenerate NAMESPACE, preserve typed tables/class loading; no package-removal benefit. |
| `R/geom_jitterd.R:158` | Remove whole withr import; retain qualified with_seed | RNG restoration and all jitter/density comparisons; no closure reduction. |
| `R/marginal_plot.R:15` | Whole patchwork → importFrom(plot_spacer, plot_layout) for six unqualified sites | Namespace loading still registers composition operators. Check marginal composition/print/save/nesting. |
| `R/flexplot_jasp2.R:12` | Remove four unused selective ggsci imports, retain qualified calls/declaration | Defers palette namespace loading; palette behavior must still be checked when requested. |
| `R/marginal_plot.R:123` | Remove unused gam import, retain mgcv dependency and qualified identity reference | Tested automatic GAM/identity path; older supported versions need proportionate checks when implemented. |
| `R/helper_functions.R:46` | Remove unused boxcox import and correct stale explanatory prose | Keep MASS for glm.nb and robust path; do not change Box-Cox calculations. |
| `R/data_documentation.R:105` | Remove unused packageVersion import | Metadata only; utils remains used/base. Not included in the temporary narrowing pilot, so verify regenerated namespace. |
| `R/visualize_lmer.R:183`, ggplot2/stats declarations | Keep broad substantive dplyr/ggplot2/stats imports before freeze | Many unqualified names, reexports, masks, methods and selectors. No blanket qualify-every-call rewrite. |

The temporary narrowed NAMESPACE removed R6/tibble/withr whole imports, four ggsci imports, gam and boxcox, and retained only patchwork plot_spacer/plot_layout imports. Root DESCRIPTION dependencies remained unchanged. Both temporary installs passed; numeric, categorical/beeswarm, robust-with-MASS and GAM SVGs match byte-for-byte, built data agree at zero tolerance, with_seed restores RNG state and %||% retains NULL/NA semantics. ggsci and mgcv cease to be eagerly loaded; R6 stays loaded transitively. No startup timing/memory claim is made. These focused probes are evidence for a future scoped change, not a substitute for its eventual regression gate.

## Dependency closure and installation/distribution impact

Closure definitions exclude Flexplot itself and the R-version pseudo-package, but include installed base/recommended package nodes. **Strict runtime** follows Depends/Imports only. **Hard installation closure** additionally follows LinkingTo; RcppEigen/cpp11 are header/build dependencies, not evidence of runtime function use. **Builder closure** takes all root Depends/Imports/Suggests/LinkingTo targets, then their hard transitive dependencies. It does not recursively install every transitive Suggests. Missing optional nodes are listed separately; no absent package metadata was invented.

| Selected environment | Strict runtime deps | Hard installation deps | Builder-style resolved deps | Limitation |
| --- | ---: | ---: | ---: | --- |
| Ordinary R, current library versions | 69 | 71 | 167 | jaspBase/jaspGraphs unavailable in this selection |
| jamovi selected libraries, jmvcore required | 72 | 74 | 167 | jaspBase/jaspGraphs unavailable in this selection |

Thus the earlier 75-node jamovi “runtime declaration closure” is **74 hard dependencies + Flexplot**, including two LinkingTo-only nodes. It should not be confused with 73 strict-runtime packages including Flexplot, or with the subset eagerly loaded in a session.

Compiler 28.17 `compilerr.js:114–116` concatenates root Imports, Suggests and LinkingTo with Depends, filters host-included/installed packages, then install.packages resolves remaining hard dependencies. The command-line interface has --skip-deps/--skip-remotes, not a supported per-Suggests exclusion switch. --skip-deps skips all resolution and assumes a supplied cache; it is not an official fine-grained exclusion mechanism. Moving a package from Imports to Suggests alone does not remove it from this module’s standard build. The existing clean archive has 45 R package trees including Flexplot.

### Per-candidate removal models

These are counterfactual metadata graphs after implementing the stated replacements/guards. They do not authorize removing a used dependency. R values below use the selected jamovi strict-runtime graph; ordinary-R differences and complete lost-node lists are in the JSON. ZIP savings sum actual current compressed members in the existing final archive, so they are estimates rather than a newly built size. Host libraries are not deleted by a Flexplot declaration change.

| Direct target | Strict runtime nodes gone | Builder nodes gone | Current bundled package trees gone | Estimated compressed archive saving | Why it may remain / disposition |
| --- | ---: | ---: | ---: | ---: | --- |
| `markdown` | 0 | 3 | 3 | 0.445 MiB | Engine needs it; removal model is unsafe without engine change. |
| `tidyverse` | 0 | 41 | 24 | 8.088 MiB | Replace documentation attachment first; none of its umbrella-only packages is required for core fits. |
| `papaja` | 0 | 6 | 5 | 1.782 MiB | Legacy APA6 + active bookdown request must be handled; this is the unconstrained model. |
| `forcats` | 1 | 0 | 0 | 0.000 MiB | Runtime package drops, but haven/tidyverse still retain it for builder; independently host supplied. |
| `plyr` | 1 | 1 | 0 | 0.000 MiB | Runtime package drops; host still supplies it; Rcpp remains via other dependencies. |
| `ggsci` | 1 | 1 | 1 | 0.069 MiB | One package disappears, including its module copy; reformulas GPL-3 remains. |
| `purrr` | 0 | 0 | 0 | 0.000 MiB | tidyr and documentation roots retain it; %\|\|% and eight other APIs need replacements. |
| `tidyr` | 3 | 0 | 0 | 0.000 MiB | Strict runtime can drop tidyr/stringr/stringi; doc roots retain them in builder. |
| `purrr_tidyr` | 4 | 0 | 0 | 0.000 MiB | Combined removal needed for purrr; documentation roots still retain these packages. |
| `magrittr` | 0 | 0 | 0 | 0.000 MiB | dplyr/tibble and other parents retain it; conversion alone has no footprint gain. |
| `withr` | 0 | 0 | 0 | 0.000 MiB | ggplot2/tidyselect retain it. |
| `tibble` | 0 | 0 | 0 | 0.000 MiB | dplyr/ggplot2 retain it. |
| `R6` | 0 | 0 | 0 | 0.000 MiB | dplyr/jmvcore retain it; class framework still required. |
| `rlang` | 0 | 0 | 0 | 0.000 MiB | ggplot2/dplyr and many other parents retain it. |
| `scales` | 0 | 0 | 0 | 0.000 MiB | ggplot2 retains it. |
| `reformulas` | 0 | 0 | 0 | 0.000 MiB | lme4 retains it; reverting calls adds deprecation warnings. |
| `party` | 14 | 14 | 5 | 1.731 MiB | Only a hypothetical loss from required R installation; keep it in Suggests to preserve forests and builder retains it. The shown builder-drop model would remove it entirely, not just optionalize. |
| `extrafont` | 0 | 3 | 3 | 0.132 MiB | Would remove optional font workflow unless replaced; do not delete blindly. |

The per-target models for class/font packages remove their declaration entirely only to expose graph bounds. **They are not recommendations to remove functionality.** Appropriate optionalization retains them as root Suggests and therefore produces zero standard-builder reduction.

### Cumulative models: do not add individual savings

| Scenario | Prerequisite / interpretation | Strict runtime nodes gone | Builder nodes gone | Current module packages gone | ZIP member saving |
| --- | --- | ---: | ---: | ---: | ---: |
| `tidyverse` | Replace article umbrella attachment only | 0 | 41 | 24 | 8.088 MiB |
| `papaja_keep_bookdown` | Replace papaja declaration with bookdown; approve legacy PDF contract | 0 | 5 | 4 | 0.878 MiB |
| `docs_keep_markdown_bookdown` | Both preceding actions; preserve active Markdown engine + bookdown request | 0 | 48 | 28 | 8.966 MiB |
| `docs_keep_markdown` | Remove tidyverse/papaja; keep markdown; also approve retirement/change of bookdown request + legacy APA6 target | 0 | 59 | 29 | 9.870 MiB |
| `bounded_combined_keep_bookdown` | Doc/bookdown plan + replace forcats/plyr/tidyr/purrr/ggsci; substantial optional work | 7 | 55 | 29 | 9.035 MiB |
| `bounded_combined` | Same broad work, also retire bookdown request; upper-bound scenario | 7 | 66 | 30 | 9.939 MiB |

The doc/bookdown combination removes 48 resolved nodes, not the sum of individually independent estimates: several nodes are retained until both parents disappear. The broader five-runtime-package replacement adds only about 0.07 MiB of current archive saving beyond that doc plan because most tidy dependencies are host supplied. It can reduce ordinary-R required installation, but is not the efficient path to a smaller jamovi submission. Actual rebuilt sizes may differ with snapshots, architecture, ZIP metadata/compression and optional package availability. No compressed-network-download size is inferred from installed-directory sizes.

### JASP metadata scope

The installed Visual Modeling module library was read without loading its R packages: module `jaspVisualModeling` DESCRIPTION 0.19.2_Local_JASP imports flexplot, jaspBase, jaspGraphs and jaspDescriptives; its cached Flexplot is **0.21.4**, not this candidate. jaspBase/jaspGraphs DESCRIPTION versions are 0.19.2_Local_JASP (installed metadata normalizes them to 0.19.2), ggplot2 is 3.5.1 and lme4 1.1-35.5, in an R 4.4 framework.

A metadata-only overlay of current 0.27.0 declarations plus JASP extensions has 151 declared hard nodes, **including unresolved reformulas**. The full installed host-module graph has 197 nodes in this overlay and retains cowplot through doBy; the candidate + extension subgraph does not require cowplot. This is not an installation or compatibility result. Removing Flexplot’s plyr declaration would still leave jaspBase’s direct plyr import. Other JASP/host consumers similarly retain R6/withr/rlang/scales and graphics dependencies. No full JASP closure/size reduction is claimed from the ordinary-R/jamovi scenarios.

## Licensing implications

- License cells above are DESCRIPTION metadata for exact selected versions. They do not establish all copyright permissions, “only” versus “or later” grants or combined-work compatibility. Existing Stage 12B/12D provenance and the [licensing action sheet](LICENSING-CLEARANCE.md) remain unchanged. No broad relicensing investigation or permission request was performed.
- ggsci’s declared GPL>=3 direct palette edge can be removed by an independently sourced/approved palette redesign; no copied code or palette definitions are proposed. reformulas remains a hard lme4 dependency in the tested jamovi environment, so ggsci removal alone does not clear the GPL-2 root declaration conflict.
- party remains subject to the existing exact-version GPL-2-only working interpretation/permission question; optionalizing it does not remove it from this compiler’s bundle targets. No replacement of forest algorithms or downgrade/version pinning is proposed.
- The tidyverse-only model removes clipr; the doc/bookdown model also removes assertthat, while bookdown remains. The larger doc model removes all three. These are distribution-scope reductions, not new legal rulings: previous source-grant findings (including grants beyond terse metadata) are preserved.
- Namespace narrowing does not remove installed dependency obligations. Own/contributor grants, remaining incorporated ggplot2/Stack Overflow code and other clearance questions are unaffected. No overall licensing clearance is claimed.

## Prioritized bounded implementation plan (not implemented)

| Tier / action | Required changes | Benefit / complexity | Risks and required validation | Licensing |
| --- | --- | --- | --- | --- |
| 1 — stale/overbroad namespace bindings | Edit the exact roxygen declarations listed above and regenerate NAMESPACE; retain direct dependencies. Correct stale Box-Cox prose. | Small metadata scope; no installation reduction. Two palette/GAM namespaces become lazy in the pilot. | Existing four exact probe results support it, but require appropriate eventual package/native/approved visual checks, class constructors and JASP palette call boundaries. Keep MASS::rlm import while the lookup issue is reviewed. | No distribution clearance change. |
| 1 — unused direct packages | None confirmed. Do not delete markdown or model-class packages based on zero literal calls. | Avoids breaking implicit contracts. | No implementation until evidence changes. | No speculative clearance claim. |
| 2 — tidyverse documentation umbrella | Replace the active/retained documentation attachment with existing ggplot2/dplyr/magrittr APIs; remove only tidyverse Suggests after documentation checks. | Highest benefit: 41 builder nodes, 24 current module trees, ~8.09 MiB compressed. Small doc/metadata implementation. | Evaluate current vignette engine, complete article/figures/hooks/bibliography, setup search-path masks and legacy document entry points. No production statistical change. | Fewer transitive doc packages; direct licensing gates remain. |
| 2 — papaja/bookdown contract | With explicit decision, replace papaja Suggests with bookdown for active citation; retain or separately provision legacy APA6 support. Alternatively approve removing obsolete citation/legacy build contract. | Combined with tidyverse: 48 nodes/28 module trees/~8.97 MiB, or conditional upper bound 59/29/~9.87 MiB if bookdown request retires. | Bibliography/template/legacy PDF support is user-visible tooling; do not silently lose it. No handwritten statistical R changes. | Removes some doc-only questions; bookdown remains if retained. |
| 2 — two drop_na calls | Scoped dplyr selected-numeric-column filtering; remove tidyr Import only after all references checked. | Small code change; required R closure can shrink, but standard jamovi bundle unchanged while doc roots retain it. | NA/NaN, grouping, empty frames, logistic bins/residuals, source/bundled versions and corresponding approved visuals. | No material current license resolution. |
| 2 — one fct_rev call (optional) | Base factor reconstruction for generated bins; remove forcats Import after verification. | Tiny change; one required R package, no archive gain until doc roots change. | Values/level order, NA/unused/ordered levels and all binned-facet references. Never relabel levels in place. | MIT dependency; no legal motivation. |
| 3 — ggsci palette replacement | Approve new palette identities/labels and saved-option policy; use existing ggplot2/grDevices APIs; remove declaration/imports only after every JASP chooser case is covered. | Small implementation surface but meaningful visual contract. One package, ~0.07 MiB current compressed payload. | All palette choices, arbitrary group counts, legends, NA/unused levels, light/dark themes and saved options. Focused host acceptance and later standard regression; no baseline auto-update. | Removes one GPL>=3 edge, not reformulas or overall gate. |
| 3 — plyr/purrr replacements | Rewrite only demonstrated helpers; use base/existing dplyr equivalents after writing behavior expectations. Update declarations/imports only when all uses are gone. | Two ddply branches versus 31 purrr sites; likely days including targeted validation. Limited jamovi archive reward. | Exact density-dodge order/RNG, grouped/empty/list inputs, strict vector types, names, partial closure environments and logistic prediction grids; retain frozen numerical/visual contracts. | Current MIT grants; little licensing benefit. |
| 3 — native-pipe modernization (defer) | Adapt 148 sites carefully; remove magrittr direct declaration only if no uses remain. | Many edits with zero evaluated closure reduction. | Dot/subsetting/bare-function and lazy-evaluation semantics, minimum R 4.1 and every affected model path. | No material licensing gain. |
| 3/4 — party/font optionalization | Preserve all models/export functionality when installed, add clear absent-package paths and validate stored class/font objects. | Can lighten ordinary-R required installation; no standard-builder win merely by moving to Suggests. | Forest fit/predict/importance/S4 example load and fonts/device behavior across platforms. Do not substitute algorithms or silently change fonts. | Party’s distribution question persists while targeted/bundled. |
| 4 — architecture/platform changes | Defer companion packages, package splitting, bespoke unsupported Suggests pruning, lme4/ggplot2/R6 rewrites, downgrades and broad JASP integration changes. | Large scope outside release preparation. | Separate explicit objective/design/validation needed. | Not a shortcut around source permissions. |

**Recommended scope before freeze:** finish the already pending cowplot visual review; authorize only the namespace/doc umbrella cleanup first. Choose the papaja/bookdown/legacy PDF contract explicitly. Consider ggsci separately if reducing its licensing edge is required. Leave the broad pipe/purrr/plyr/framework work deferred unless its small incremental benefit justifies another implementation/validation cycle.

## Outstanding baseline finding and decisions requiring approval

1. **Fresh installed ordinary-R robust lookup:** both unchanged baseline and narrowed temporary installs with ggplot2 4.0.3 fail to render `flexplot(..., method="rlm")` when MASS is only namespace-loaded. Attaching MASS makes both pass, and then their SVG/data agree. `importFrom(MASS, rlm)` is present in both; the existing string method is resolved in ggplot2/caller scope. This predates the proposed narrowing. No inference about every jamovi/JASP engine or older ggplot2 is made. Authorize a separate small lookup correction/targeted verification if this fresh-session public behavior is required before freeze; do not hide it by removing the test case or globally attaching MASS in production.
2. Approve which namespace bindings and documentation attachment changes to implement. This audit makes no such edit.
3. Decide whether legacy papaja APA6 support remains automatically provisioned, whether bookdown’s active bibliography request remains, and whether it should become a direct documentation declaration. These decisions set the real cumulative savings.
4. Decide whether a new palette family/saved-option migration is acceptable for ggsci removal; no permission to copy journal palette tables is assumed.
5. Any later optional model/font installation policy, large helper rewrite, licensing change, baseline update or commit remains separately authorized.

No new implementation, dependency or license change, visual acceptance, commit, push, merge, tag, submission or complete regression campaign is authorized by this report.

## Appendix: exact production API and source-site inventory

This appendix enumerates **all recorded handwritten calls and qualified class/object references**, grouped by direct provider. Generated classes are listed separately. The CSV also contains tests, development tooling, current Rmd/README chunks (with original line numbers) and explicitly marked bare-reference candidates. Comments/roxygen import declarations are not execution counts. Retained overlapping/legacy function bodies remain in the syntactic inventory; class dispatch sites below and loaded-namespace probes distinguish those from observed execution. Dynamic dispatch/host/engine relationships are documented above because syntax cannot enumerate their runtime multiplicity.

### stats

A — Core fits, predictions, terms, uncertainty, likelihoods and tests. Whole import; Depends also attaches it.

- `AIC` — 7 calls / 1 qualified references: `R/glmgeneralized.b.R:181`; `R/jamovi_mixed_comparison.R:55`; `R/model.comparison.R:73,78,83`
- `BIC` — 5 calls / 1 qualified references: `R/glmgeneralized.b.R:182`; `R/helper_estimates.R:261`; `R/jamovi_mixed_comparison.R:56`; `R/model.comparison.R:84`
- `Gamma` — 2 calls / 0 qualified references: `R/glmgeneralized.b.R:47`
- `aggregate` — 3 calls / 0 qualified references: `R/flexplot_subroutines.R:267`; `R/helper_compare_fits.R:212`; `R/visualize.R:489`
- `anova` — 14 calls / 0 qualified references: `R/helper_model_comparison.R:8,9,10`; `R/jasp_common.R:107,108,123,139,145,152,153,158,166,194,293`
- `as.formula` — 20 calls / 0 qualified references: `R/estimates.R:359`; `R/flexplot_jasp2.R:67,69,76`; `R/glinmod_jasp.R:256`; `R/helper_estimates.R:477`; `R/hidden_functions.R:192`; `R/linmod_jasp.R:347`; `R/marginal_plot.R:48,58`; `R/mixed.mod.visual.R:75,83`; `R/mixed_mod_functions.R:39`; `R/plot_avp.R:195`; `R/plot_logistic_aligned.R:53,150,154`; `R/plot_logistic_magnet.R:306`; `R/plot_logistic_overlay.R:103`; `R/visualize.R:264`
- `ave` — 1 calls / 0 qualified references: `R/flexplot_categorical_object.R:70`
- `binomial` — 4 calls / 0 qualified references: `R/flexplot_bivariate_object.R:79`; `R/flexplot_magnet_object.R:99`; `R/glmgeneralized.b.R:46`; `R/plot_logistic_magnet.R:189`
- `coef` — 34 calls / 0 qualified references: `R/estimates.R:363`; `R/estimates_binomial.R:183,189,190,191`; `R/glmbasic.b.R:41`; `R/glmgeneralized.b.R:57,62`; `R/helper-logistic-aligned.R:51`; `R/helper_estimates.R:113,390,507,512,521`; `R/helper_estimates_glm.R:92,151,152,153,166,167,174,175`; `R/icc.R:22,23`; `R/jamovi_glm_reporting.R:75`; `R/jamovi_model_comparison.R:14`; `R/jasp_common.R:131,309`; `R/partial_residual.R:159,163,164`; `R/plot_mediate_plot.R:37`
- `complete.cases` — 14 calls / 0 qualified references: `R/compare_fits_predictions.R:150`; `R/flexplot_magnet_object.R:117`; `R/flexplot_subroutines.R:503`; `R/flexplota.b.R:39`; `R/glmgeneralized.b.R:4`; `R/jamovi_generalized_comparison.R:9,11`; `R/jamovi_mixed_comparison.R:97,99`; `R/jamovi_model_comparison.R:25,27`; `R/mixedmodel.b.R:32`; `R/plot_logistic_magnet.R:74`; `R/prepare_flexplot.R:107`
- `contrasts` — 2 calls / 0 qualified references: `R/estimates_binomial.R:19`; `R/prepare_flexplot.R:161`
- `cor` — 2 calls / 0 qualified references: `R/estimates.R:469`; `R/helper_estimates.R:567`
- `delete.response` — 12 calls / 0 qualified references: `R/compare.fits_methods.R:612`; `R/compare_fits_predictions.R:239`; `R/estimates_binomial.R:4,28,126,173,236,239`; `R/helper-logistic-aligned.R:52`; `R/helper_estimates.R:68,376`; `R/jamovi_glm_reporting.R:145`
- `density` — 1 calls / 0 qualified references: `R/geom_jitterd.R:172`
- `df.residual` — 9 calls / 0 qualified references: `R/compare_fits_predictions.R:271`; `R/glmbasic.b.R:45`; `R/glmgeneralized.b.R:61,179`; `R/helper_estimates.R:396`; `R/jamovi_glm_reporting.R:93,132`; `R/jamovi_model_comparison.R:14`; `R/jamovi_model_layout.R:84`
- `drop.scope` — 1 calls / 0 qualified references: `R/helper_estimates.R:336`
- `drop.terms` — 1 calls / 0 qualified references: `R/helper_estimates.R:572`
- `family` — 12 calls / 0 qualified references: `R/compare_fits_predictions.R:70`; `R/estimates.R:685,686`; `R/helper_estimates.R:110`; `R/helper_estimates_glm.R:2,3,125,126,141,149,164,172`
- `fitted` — 2 calls / 0 qualified references: `R/plot_avp.R:53`; `R/visualize.R:463`
- `formula` — 64 calls / 0 qualified references: `R/compare_fits_predictions.R:6`; `R/estimates_binomial.R:7,21,76`; `R/glmbasic.b.R:6,10,32,33,116`; `R/helper_compare_fits.R:5,123`; `R/helper_estimates.R:71,572,575`; `R/helper_functions.R:51`; `R/helper_jamovi.R:46`; `R/helper_logistic_overlay.R:17`; `R/helper_model_comparison.R:149`; `R/helper_plot_avp.R:15`; `R/hidden_functions.R:107,129`; `R/jamovi_glm_reporting.R:188`; `R/jamovi_mixed_comparison.R:144,166`; `R/jamovi_model_layout.R:4,9`; `R/jamovi_plot_labels.R:209`; `R/jasp_common.R:98,106,179,190,290`; `R/linmod_jasp.R:223`; `R/marginal_plot.R:83`; `R/mixed.mod.visual.R:18`; `R/mixed_mod_functions.R:23,62,183`; `R/mixedmodel.b.R:119,137,173`; `R/partial_residual.R:27,64,172,207`; `R/plot_cas.R:12,47,49,67,134,174`; `R/plot_logistic_overlay.R:80`; `R/plot_univariate_lists.R:15`; `R/prepare_flexplot.R:96`; `R/visualize.R:30,56,106,128,210,244`; `R/visualize.glm.R:19,142`; `R/visualize_lmer.R:18`
- `gaussian` — 1 calls / 0 qualified references: `R/glmgeneralized.b.R:45`
- `getCall` — 6 calls / 0 qualified references: `R/estimates_binomial.R:6`; `R/hidden_functions.R:132,143,173`; `R/visualize.R:27,53`
- `glm` — 10 calls / 0 qualified references: `R/flexplot_magnet_object.R:98`; `R/flexplot_subroutines.R:132`; `R/glinmod_jasp.R:271`; `R/glmgeneralized.b.R:52`; `R/helper_logistic_overlay.R:280`; `R/plot_avp.R:53,114`; `R/plot_logistic_aligned.R:54`; `R/plot_logistic_magnet.R:186`; `R/plot_logistic_overlay.R:102`
- `lm` — 13 calls / 0 qualified references: `R/glinmod.R:28`; `R/glmbasic.b.R:125,219,245`; `R/helper_functions.R:74,94`; `R/jamovi_model_comparison.R:12`; `R/jasp_common.R:202,227`; `R/linmod_jasp.R:349`; `R/partial_residual.R:41`; `R/plot_avp.R:57`; `R/plot_mediate_plot.R:28`
- `lm.fit` — 1 calls / 0 qualified references: `R/helper_estimates.R:325`
- `lm.wfit` — 1 calls / 0 qualified references: `R/helper_estimates.R:326`
- `logLik` — 3 calls / 2 qualified references: `R/glmgeneralized.b.R:181`; `R/helper_model_comparison.R:11`; `R/jamovi_generalized_comparison.R:40`; `R/jamovi_mixed_comparison.R:64`
- `median` — 2 calls / 0 qualified references: `R/flexplot_categorical_object.R:6`; `R/flexplot_jasp2.R:151`
- `model.frame` — 17 calls / 0 qualified references: `R/compare.fits_methods.R:613`; `R/compare_fits_predictions.R:44,58,126`; `R/estimates_binomial.R:3,29,87`; `R/helper-logistic-aligned.R:56,60`; `R/helper_estimates.R:276,315`; `R/helper_functions.R:52`; `R/helper_jamovi.R:51`; `R/hidden_functions.R:115`; `R/jamovi_glm_reporting.R:122,144`; `R/plot_cas.R:18`
- `model.matrix` — 16 calls / 1 qualified references: `R/compare.fits_methods.R:614`; `R/compare_fits_predictions.R:239`; `R/estimates_binomial.R:172,236`; `R/helper-logistic-aligned.R:57,61`; `R/helper_estimates.R:67,313,376,382,501`; `R/jamovi_generalized_comparison.R:34,35`; `R/jamovi_table_notes.R:32`; `R/partial_residual.R:158,175`; `R/standardized.beta.R:15`
- `model.offset` — 3 calls / 0 qualified references: `R/compare.fits_methods.R:617`; `R/helper_estimates.R:318`; `R/plot_cas.R:178`
- `model.response` — 5 calls / 0 qualified references: `R/compare_fits_binned.R:9`; `R/compare_fits_predictions.R:71`; `R/helper_estimates.R:316`; `R/helper_jamovi.R:51`; `R/jamovi_glm_reporting.R:122`
- `model.weights` — 1 calls / 0 qualified references: `R/helper_estimates.R:317`
- `na.fail` — 0 calls / 4 qualified references: `R/glmgeneralized.b.R:51,52`; `R/jamovi_model_comparison.R:12`; `R/mixedmodel.b.R:43`
- `na.omit` — 9 calls / 0 qualified references: `R/flexplot_bivariate_object.R:73,89`; `R/flexplot_helper.R:75`; `R/flexplot_render_object.R:67`; `R/flexplot_reverse_categorical.R:21`; `R/flexplot_subroutines.R:343`; `R/helper_logistic_overlay.R:23,209`; `R/helper_plot_avp.R:82`
- `na.pass` — 0 calls / 4 qualified references: `R/compare.fits_methods.R:613`; `R/compare_fits_predictions.R:46,126`; `R/estimates_binomial.R:87`
- `nobs` — 7 calls / 0 qualified references: `R/glmgeneralized.b.R:179`; `R/helper_compare_fits.R:146`; `R/jamovi_generalized_comparison.R:57`; `R/jamovi_mixed_comparison.R:117`; `R/jamovi_model_comparison.R:68`; `R/mixedmodel.b.R:120`
- `pchisq` — 3 calls / 0 qualified references: `R/helper_model_comparison.R:11`; `R/jamovi_generalized_comparison.R:45`; `R/jamovi_mixed_comparison.R:85`
- `pf` — 4 calls / 0 qualified references: `R/jasp_common.R:158,333,355,380`
- `poisson` — 1 calls / 0 qualified references: `R/glmgeneralized.b.R:46`
- `poly` — 2 calls / 1 qualified references: `R/flexplot_bivariate_object.R:106,108`; `R/helper_estimates.R:300`
- `predict` — 41 calls / 0 qualified references: `R/compare.fits_methods.R:92,95,97,139,183,191,203,209,232,263`; `R/compare_fits_predictions.R:242`; `R/estimates.R:461,782,783`; `R/estimates_binomial.R:118,120`; `R/flexplot_magnet_object.R:100`; `R/flexplot_subroutines.R:133`; `R/glmgeneralized.b.R:97`; `R/helper_estimates.R:236`; `R/helper_logistic_overlay.R:281`; `R/helper_model_comparison.R:129,158`; `R/hidden_functions.R:75,76,78,79`; `R/linmod_jasp.R:564`; `R/mixed.mod.visual.R:63`; `R/partial_residual.R:85`; `R/plot_avp.R:144`; `R/plot_cas.R:36,40,50,54,201`; `R/plot_logistic_aligned.R:102,125`; `R/plot_logistic_magnet.R:194`; `R/plot_mediate_plot.R:32`; `R/visualize.glm.R:147`
- `qlogis` — 9 calls / 0 qualified references: `R/estimates_binomial.R:162`; `R/jamovi_generalized_comparison.R:120`; `R/jamovi_glm_logit_display.R:16,25`; `R/visualize_binomial_model.R:35,55,70,71,72`
- `qnorm` — 7 calls / 0 qualified references: `R/compare_fits_predictions.R:270`; `R/jamovi_glm_reporting.R:93`; `R/jamovi_model_layout.R:84`; `R/mixedmodel.b.R:75,76`; `R/visualize_binomial_model.R:66,67`
- `qt` — 7 calls / 0 qualified references: `R/compare_fits_predictions.R:271`; `R/glmbasic.b.R:46`; `R/helper_estimates.R:397,549`; `R/jamovi_glm_reporting.R:93`; `R/jamovi_model_layout.R:84`; `R/linmod_jasp.R:255`
- `quantile` — 8 calls / 0 qualified references: `R/compare.fits_methods.R:426`; `R/estimates.R:470`; `R/flexplot_categorical_object.R:7,8`; `R/helper_binning_functions.R:14,38`; `R/helper_logistic_overlay.R:181`; `R/hidden_functions.R:78`
- `rbinom` — 1 calls / 0 qualified references: `R/helper_logistic_overlay.R:85`
- `reformulate` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:160`
- `residuals` — 6 calls / 0 qualified references: `R/helper_functions.R:77`; `R/icc.R:24`; `R/partial_residual.R:151`; `R/plot_avp.R:57,186`; `R/visualize.R:461`
- `rnorm` — 3 calls / 0 qualified references: `R/helper_logistic_overlay.R:73,74,89`
- `runif` — 1 calls / 0 qualified references: `R/geom_jitterd.R:194`
- `sd` — 13 calls / 0 qualified references: `R/estimates.R:482`; `R/estimates_binomial.R:222`; `R/flexplot_categorical_object.R:13`; `R/helper_estimates.R:155`; `R/helper_logistic_overlay.R:258`; `R/jasp_common.R:132,310`; `R/linmod_jasp.R:255`; `R/rescale.R:17`; `R/visualize.glm.R:223`
- `setNames` — 15 calls / 0 qualified references: `R/compare.fits_methods.R:466,467`; `R/estimates_binomial.R:31`; `R/flexplot_magnet_object.R:56`; `R/helper_estimates.R:142,276,312,337`; `R/jamovi_comparison_style.R:11`; `R/jamovi_glm_reporting.R:159`; `R/jamovi_model_ghosts.R:89`; `R/jamovi_plot_labels.R:130,310`; `R/mixedmodel-labels.R:25`; `R/plot_cas.R:140`
- `terms` — 40 calls / 0 qualified references: `R/compare.fits_methods.R:612`; `R/compare_fits_predictions.R:44,126,239`; `R/estimates.R:351,353`; `R/estimates_binomial.R:4,27,148,173,236,239`; `R/glinmod_jasp.R:145`; `R/helper-logistic-aligned.R:52`; `R/helper_estimates.R:68,76,272,310,376,442,486,502,572,592`; `R/helper_estimates_glm.R:77`; `R/helper_model_comparison.R:16,17,36,37`; `R/hidden_functions.R:167,188`; `R/jamovi_glm_reporting.R:140,145`; `R/jamovi_model_terms.R:5`; `R/jasp_common.R:191`; `R/mixed_mod_functions.R:95,145`; `R/partial_residual.R:121,122`; `R/visualize.R:433`
- `update` — 7 calls / 0 qualified references: `R/helper_estimates.R:480,574`; `R/helper_model_comparison.R:102,103,105,106`; `R/hidden_functions.R:193`
- `var` — 2 calls / 0 qualified references: `R/helper_logistic_overlay.R:88`; `R/helper_model_comparison.R:160`
- `vcov` — 5 calls / 0 qualified references: `R/compare.fits_methods.R:594`; `R/compare_fits_predictions.R:251,265`; `R/glmbasic.b.R:44`; `R/helper_estimates.R:393`
- `weighted.mean` — 1 calls / 0 qualified references: `R/helper_estimates.R:329`

### R

A — Language/minimum-version contract; native pipes already occur. Keep >=4.1; do not rely on newer base %||% or newer pipe placeholder syntax.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### MASS

A — Negative-binomial fitting and dynamic robust smoothing. rlm is meaningful despite zero literal rlm() calls. boxcox import is stale.

- `glm.nb` — 2 calls / 0 qualified references: `R/glinmod_jasp.R:269`; `R/glmgeneralized.b.R:51`

### tibble

D — Six direct calls plus dplyr::tibble reexports; typed logistic summaries, input detection and printing. Replacing tibble returns with data.frame changes API behavior.

- `as_tibble` — 1 calls / 0 qualified references: `R/print_estimates_helper.R:158`
- `is_tibble` — 2 calls / 0 qualified references: `R/flexplot.R:150`; `R/helper_plot_avp.R:73`
- `tibble` — 3 calls / 0 qualified references: `R/helper_estimates.R:58,85`; `R/plot_logistic_aligned.R:111`

### withr

D — One shared seeded-evaluation helper with broad jitter/RNG consequences. Keep reliable implementation; narrow namespace only.

- `with_seed` — 1 calls / 0 qualified references: `R/geom_jitterd.R:163`

### dplyr

A — Grouping, summaries, joining, rows, selectors and data masks throughout core/model graphics. Keep substantive implementation.

- `across` — 22 calls / 0 qualified references: `R/compare.fits_methods.R:396,399`; `R/compare_fits_binned.R:64`; `R/flexplot.R:381`; `R/flexplot_categorical_object.R:144`; `R/flexplot_magnet_object.R:140,150,283`; `R/flexplot_object_predictions.R:151`; `R/flexplot_prediction_draws.R:55`; `R/flexplot_subroutines.R:348,361`; `R/helper-logistic-aligned.R:40`; `R/helper_estimates.R:446`; `R/helper_logistic_overlay.R:47`; `R/mixed_mod_functions.R:123`; `R/partial_residual.R:71`; `R/plot_avp.R:152`; `R/plot_logistic_magnet.R:116,141`; `R/visualize_lmer.R:95,100`
- `all_of` — 24 calls / 0 qualified references: `R/compare.fits_methods.R:396,399`; `R/compare_fits_binned.R:64`; `R/flexplot.R:381`; `R/flexplot_categorical_object.R:144`; `R/flexplot_magnet_object.R:140,150,283`; `R/flexplot_object_predictions.R:151`; `R/flexplot_prediction_draws.R:55`; `R/flexplot_subroutines.R:348,361`; `R/helper_logistic_overlay.R:47`; `R/mixed_mod_functions.R:112,123,126`; `R/partial_residual.R:71`; `R/plot_avp.R:152`; `R/plot_logistic_magnet.R:116,141`; `R/visualize_lmer.R:69,95,100`
- `arrange` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:221`
- `bind_rows` — 3 calls / 0 qualified references: `R/flexplot_magnet_object.R:142`; `R/helper_estimates.R:61`; `R/plot_logistic_magnet.R:211`
- `case_when` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:146`
- `contains` — 1 calls / 0 qualified references: `R/mixed_mod_functions.R:112`
- `desc` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:221`
- `filter` — 10 calls / 0 qualified references: `R/compare_fits_binned.R:65`; `R/flexplot.R:382`; `R/flexplot_categorical_object.R:145`; `R/flexplot_magnet_object.R:284`; `R/flexplot_object_predictions.R:150`; `R/flexplot_prediction_draws.R:65,72`; `R/helper_logistic_overlay.R:295`; `R/visualize_lmer.R:96,101`
- `full_join` — 2 calls / 0 qualified references: `R/partial_residual.R:73`; `R/visualize_lmer.R:88`
- `group_by` — 29 calls / 0 qualified references: `R/compare.fits_methods.R:396`; `R/compare_fits_binned.R:64`; `R/flexplot.R:381`; `R/flexplot_categorical_object.R:144`; `R/flexplot_magnet_object.R:140,148,283`; `R/flexplot_object_ghost.R:98,127`; `R/flexplot_object_predictions.R:151`; `R/flexplot_prediction_draws.R:55,64,71`; `R/flexplot_subroutines.R:348,360`; `R/geom_jitterd.R:193`; `R/helper-logistic-aligned.R:39`; `R/helper_logistic_overlay.R:47`; `R/mixed_mod_functions.R:123`; `R/partial_residual.R:71`; `R/plot_avp.R:149`; `R/plot_logistic_aligned.R:65`; `R/plot_logistic_magnet.R:115,126,140,216`; `R/visualize.glm.R:169`; `R/visualize_lmer.R:95,100`
- `group_by_at` — 7 calls / 0 qualified references: `R/flexplot_subroutines.R:565`; `R/helper_estimates.R:445`; `R/hidden_functions.R:30`; `R/visualize.R:327,329`; `R/visualize_lmer.R:57,69`
- `group_indices` — 1 calls / 0 qualified references: `R/flexplot_prediction_draws.R:55`
- `group_rows` — 1 calls / 0 qualified references: `R/compare.fits_methods.R:402`
- `group_split` — 1 calls / 0 qualified references: `R/flexplot_magnet_object.R:140`
- `if_else` — 1 calls / 0 qualified references: `R/flexplot_subroutines.R:366`
- `inner_join` — 2 calls / 0 qualified references: `R/plot_logistic_aligned.R:95,98`
- `intersect` — 20 calls / 0 qualified references: `R/compare.fits_methods.R:167`; `R/compare_fits_binned.R:60`; `R/compare_fits_predictions.R:128`; `R/flexplot_categorical_object.R:51`; `R/flexplot_object_ghost.R:243`; `R/geom_jitterd.R:111`; `R/helper_estimates.R:375`; `R/jamovi_glm_logit_display.R:15,18,19`; `R/jamovi_glm_reporting.R:46`; `R/jamovi_mixed_cas.R:52`; `R/jamovi_plot_labels.R:115,291`; `R/jamovi_table_notes.R:6,54`; `R/plot_cas.R:68,84,230`; `R/visualize_binomial_model.R:12`
- `left_join` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:133`
- `mutate` — 15 calls / 0 qualified references: `R/flexplot_subroutines.R:349,363,365`; `R/geom_jitterd.R:193`; `R/helper_estimates_glm.R:19,156`; `R/helper_logistic_overlay.R:59`; `R/plot_avp.R:161`; `R/plot_logistic_aligned.R:96`; `R/plot_logistic_magnet.R:127,143,145`; `R/visualize.glm.R:177,181,183`
- `mutate_at` — 1 calls / 0 qualified references: `R/partial_residual.R:74`
- `n` — 9 calls / 0 qualified references: `R/flexplot_categorical_object.R:145`; `R/flexplot_magnet_object.R:152`; `R/flexplot_subroutines.R:350`; `R/helper_logistic_overlay.R:49`; `R/plot_avp.R:157`; `R/plot_logistic_magnet.R:119`; `R/visualize.glm.R:173`; `R/visualize_lmer.R:96,101`
- `n_distinct` — 7 calls / 4 qualified references: `R/compare_fits_binned.R:65`; `R/flexplot.R:382`; `R/flexplot_magnet_object.R:284,325`; `R/flexplot_object_ghost.R:99,120`; `R/flexplot_object_predictions.R:152`; `R/flexplot_prediction_draws.R:65,72`; `R/flexplot_subroutines.R:131`; `R/mixed_mod_functions.R:115`
- `one_of` — 3 calls / 0 qualified references: `R/visualize.R:327,329`; `R/visualize_lmer.R:57`
- `pull` — 1 calls / 0 qualified references: `R/plot_logistic_magnet.R:222`
- `row_number` — 2 calls / 0 qualified references: `R/flexplot_subroutines.R:363`; `R/plot_logistic_magnet.R:143`
- `sample_n` — 1 calls / 0 qualified references: `R/mixed_mod_functions.R:124`
- `select` — 4 calls / 0 qualified references: `R/helper_estimates_glm.R:102`; `R/helper_functions.R:108`; `R/mixed_mod_functions.R:112,126`
- `setdiff` — 24 calls / 0 qualified references: `R/compare.fits_methods.R:554`; `R/compare_fits_predictions.R:148,216`; `R/estimates_binomial.R:226`; `R/flexplot_magnet_object.R:138`; `R/flexplot_object_ghost.R:19`; `R/glmbasic.b.R:6`; `R/helper_compare_fits.R:30,265`; `R/jamovi_glm_reporting.R:84,86,98,189`; `R/jamovi_mixed_cas.R:17`; `R/jamovi_mixed_comparison.R:166`; `R/jamovi_model_layout.R:12`; `R/marginal_plot.R:163`; `R/mixed_mod_functions.R:114`; `R/mixedmodel.b.R:137,173`; `R/plot_cas.R:230`; `R/plot_logistic_magnet.R:67`; `R/prepare_flexplot.R:90,134`
- `setequal` — 2 calls / 0 qualified references: `R/jamovi_mixed_comparison.R:192`; `R/prepare_flexplot.R:131`
- `summarise` — 8 calls / 0 qualified references: `R/compare.fits_methods.R:397`; `R/flexplot_magnet_object.R:147`; `R/flexplot_object_ghost.R:97,128`; `R/plot_avp.R:151`; `R/plot_logistic_magnet.R:118,217`; `R/visualize.glm.R:170`
- `summarize` — 10 calls / 0 qualified references: `R/flexplot_subroutines.R:565`; `R/helper-logistic-aligned.R:40`; `R/helper_estimates.R:446`; `R/helper_logistic_overlay.R:48`; `R/hidden_functions.R:31`; `R/plot_logistic_aligned.R:66`; `R/visualize.R:327,330`; `R/visualize_lmer.R:57,70`
- `summarize_at` — 1 calls / 0 qualified references: `R/partial_residual.R:72`
- `tibble` — 3 calls / 0 qualified references: `R/print_estimates_helper.R:121,123,137`
- `ungroup` — 13 calls / 0 qualified references: `R/compare_fits_binned.R:66`; `R/flexplot.R:383`; `R/flexplot_categorical_object.R:146`; `R/flexplot_magnet_object.R:285`; `R/flexplot_object_predictions.R:158`; `R/flexplot_prediction_draws.R:66,73`; `R/flexplot_subroutines.R:354,364`; `R/plot_logistic_magnet.R:130,144`; `R/visualize_lmer.R:97,102`
- `union` — 5 calls / 0 qualified references: `R/flexplot_sampling_structure.R:7`; `R/jamovi_comparison_style.R:6`; `R/jamovi_model_comparison.R:24`; `R/jamovi_plot_labels.R:236,250`
- `vars` — 4 calls / 0 qualified references: `R/visualize.R:327,329`; `R/visualize_lmer.R:57,69`
- `where` — 1 calls / 0 qualified references: `R/helper_functions.R:108`

### magrittr

A — 148 pipeline sites, including dot/subsetting and bare RHS functions. Native pipe is possible but not a blind substitution; no closure gain while dplyr remains.

- `%>%` — 148 calls / 0 qualified references: `R/compare.fits_methods.R:426,429`; `R/estimates.R:696,779,780`; `R/flexplot_helper.R:15,16,31,32`; `R/flexplot_subroutines.R:565`; `R/geom_jitterd.R:193`; `R/helper-logistic-aligned.R:16,17,38,39`; `R/helper_binning_functions.R:99`; `R/helper_compare_fits.R:183,268`; `R/helper_estimates.R:131,212,444,445,446`; `R/helper_estimates_glm.R:7,17,18,101,102,155`; `R/helper_functions.R:108`; `R/helper_logistic_overlay.R:22,23,46,47,58,181,208,209,293,294`; `R/helper_model_comparison.R:20,21,40,41,68`; `R/hidden_functions.R:17,18,28,29,30`; `R/mixed_mod_functions.R:44,45,46,47,48,49,50,51,72,73,74,75,96,112,122,123,124,125,126,127,132,146,149,243`; `R/partial_residual.R:70,71,72,73,74,129,130,140,141,142`; `R/partial_residual_helper.R:6,7,12,22,23`; `R/plot_avp.R:148,149,159`; `R/plot_logistic_aligned.R:57,64,65,73,74,76,77,82,95`; `R/plot_logistic_magnet.R:325,326`; `R/plot_logistic_overlay.R:102`; `R/print_estimates_helper.R:139`; `R/visualize.R:327,329`; `R/visualize.glm.R:168,169,175,179,181,186`; `R/visualize_lmer.R:57,69,84,86,94,95,96,99,100,101,149`

### forcats

D — One fct_rev on generated binned factors. Base factor reordering is practical; naive levels<- would change values.

- `fct_rev` — 1 calls / 0 qualified references: `R/flexplot_subroutines.R:286`

### purrr

D — 31 calls over nine APIs across overlay grids, bins, labels and limit closures. Replacement possible but meaningful work; tidyr and doc roots retain it.

- `%||%` — 5 calls / 0 qualified references: `R/geom_jitterd.R:109,143,144,417`
- `imap` — 1 calls / 0 qualified references: `R/plot_logistic_aligned.R:61`
- `map` — 6 calls / 0 qualified references: `R/helper-logistic-aligned.R:17`; `R/helper_compare_fits.R:183,268`; `R/hidden_functions.R:18`; `R/plot_logistic_aligned.R:74,77`
- `map_chr` — 5 calls / 0 qualified references: `R/helper_binning_functions.R:99`; `R/partial_residual.R:129,130`; `R/plot_logistic_aligned.R:57,68`
- `map_vec` — 2 calls / 0 qualified references: `R/helper_logistic_overlay.R:24,210`
- `partial` — 2 calls / 0 qualified references: `R/flexplot_sampling_structure.R:35,39`
- `pluck` — 4 calls / 0 qualified references: `R/mixed_mod_functions.R:74,75,127,149`
- `pmap_dfr` — 1 calls / 0 qualified references: `R/plot_logistic_aligned.R:110`
- `set_names` — 5 calls / 0 qualified references: `R/helper-logistic-aligned.R:18`; `R/plot_logistic_aligned.R:75,78`; `R/print_estimates_helper.R:140`; `R/visualize_lmer.R:87`

### plyr

D — Two ddply branches in density-dodge collision code. Preserve grouping/order/attributes and seeded positions; not a trivial dplyr swap.

- `ddply` — 2 calls / 0 qualified references: `R/geom_jitterd.R:448,451`

### R6

A — Four handwritten and twelve generated class-generator calls for jamovi. Framework dependency, not unused because it is outside ordinary plotting.

- `R6Class` — 4 calls / 0 qualified references: `R/flexplota.b.R:22`; `R/glmbasic.b.R:72`; `R/glmgeneralized.b.R:121`; `R/mixedmodel.b.R:181`

Generated installation sources: `R6Class` (12 sites). Exact file/line entries are retained in function-sites.csv.

### ggplot2

A — Core graphics, ggproto positions/geoms, scales, build objects and registered methods. Preserve whole import for now.

- `GeomPoint` — 0 calls / 2 qualified references: `R/flexplot_magnet_object.R:5,8`
- `Position` — 0 calls / 3 qualified references: `R/flexplot_categorical_object.R:132`; `R/geom_jitterd.R:99,138`
- `PositionDodge` — 0 calls / 1 qualified references: `R/flexplot_categorical_object.R:59`
- `PositionJitter` — 0 calls / 2 qualified references: `R/flexplot_magnet_object.R:71,77`
- `aes` — 77 calls / 0 qualified references: `R/flexplot.R:388,400`; `R/flexplot_association_object.R:10`; `R/flexplot_bivariate_object.R:15,21`; `R/flexplot_categorical_object.R:41,84,88,114,115`; `R/flexplot_distribution_object.R:10,19,20,29,38,55`; `R/flexplot_magnet_object.R:168,173,179,188,195,202,287`; `R/flexplot_object_ghost.R:20,33,108,168,169`; `R/flexplot_object_predictions.R:20,30,46,60,104,111,120,123,156`; `R/flexplot_prediction_draws.R:56,59`; `R/flexplot_related_object.R:24`; `R/flexplot_sampling_structure.R:92`; `R/helper_logistic_overlay.R:151`; `R/jamovi_model_layout.R:97,98`; `R/linmod_jasp.R:245`; `R/marginal_plot.R:45,55,65`; `R/mixed.mod.visual.R:67`; `R/mixed_mod_functions.R:207,217,222,236,245,249`; `R/partial_residual.R:97`; `R/plot_cas.R:243`; `R/plot_logistic_aligned.R:135,136`; `R/plot_logistic_magnet.R:272,284,293`; `R/plot_logistic_overlay.R:130`; `R/plot_mediate_plot.R:34`; `R/visualize.R:303,305,344,345,348,349,469`; `R/visualize_binomial_model.R:74`; `R/visualize_lmer.R:108,113,122,127`
- `coord_cartesian` — 9 calls / 0 qualified references: `R/compare_fits.R:244,260`; `R/flexplot_related_object.R:58`; `R/jamovi_mixed_cas.R:57`; `R/linmod_jasp.R:260`; `R/marginal_plot.R:46,56,66`; `R/visualize_lmer.R:237`
- `coord_flip` — 2 calls / 0 qualified references: `R/flexplot_distribution_object.R:40`; `R/flexplot_jasp2.R:190`
- `element_blank` — 13 calls / 0 qualified references: `R/flexplot_distribution_object.R:42,43,44`; `R/flexplot_related_object.R:36,37`; `R/linmod_jasp.R:294`; `R/marginal_plot.R:90,91,92,93`
- `element_rect` — 2 calls / 0 qualified references: `R/glmbasic.b.R:249`; `R/marginal_plot.R:94`
- `element_text` — 10 calls / 0 qualified references: `R/flexplot_association_object.R:18`; `R/flexplot_bivariate_object.R:68`; `R/flexplot_categorical_object.R:108`; `R/helper_functions.R:139`; `R/jasp_common.R:461`; `R/linmod_jasp.R:294`; `R/visualize.R:382,383,384,471`
- `facet_grid` — 7 calls / 0 qualified references: `R/flexplot_facets_object.R:19,26,33`; `R/flexplot_object_predictions.R:90`; `R/marginal_plot.R:48,58`; `R/plot_logistic_aligned.R:154`
- `facet_wrap` — 4 calls / 0 qualified references: `R/mixed.mod.visual.R:75,83`; `R/plot_logistic_aligned.R:150`; `R/plot_logistic_magnet.R:305`
- `flip_data` — 1 calls / 0 qualified references: `R/geom_jitterd.R:419`
- `geom_abline` — 1 calls / 0 qualified references: `R/plot_mediate_plot.R:37`
- `geom_bar` — 2 calls / 0 qualified references: `R/flexplot_association_object.R:13`; `R/flexplot_distribution_object.R:10`
- `geom_blank` — 2 calls / 0 qualified references: `R/flexplot_sampling_structure.R:91`; `R/partial_residual.R:100`
- `geom_boxplot` — 5 calls / 0 qualified references: `R/flexplot_categorical_object.R:137,155`; `R/flexplot_distribution_object.R:38`; `R/flexplot_related_object.R:47`; `R/flexplota.b.R:73`
- `geom_density` — 1 calls / 0 qualified references: `R/flexplot_distribution_object.R:29`
- `geom_errorbar` — 1 calls / 0 qualified references: `R/jamovi_model_layout.R:105`
- `geom_histogram` — 2 calls / 0 qualified references: `R/flexplot_distribution_object.R:54`; `R/visualize.R:470`
- `geom_hline` — 6 calls / 0 qualified references: `R/flexplot_magnet_object.R:234`; `R/flexplot_related_object.R:30`; `R/linmod_jasp.R:247`; `R/plot_logistic_aligned.R:138`; `R/plot_logistic_magnet.R:248`; `R/plot_logistic_overlay.R:150`
- `geom_jitter` — 2 calls / 0 qualified references: `R/mixed.mod.visual.R:50`; `R/plot_logistic_overlay.R:120`
- `geom_line` — 28 calls / 0 qualified references: `R/flexplot.R:386`; `R/flexplot_bivariate_object.R:45`; `R/flexplot_magnet_object.R:288`; `R/flexplot_object_ghost.R:37`; `R/flexplot_object_predictions.R:28,44,58,157`; `R/flexplot_prediction_draws.R:67`; `R/mixed.mod.visual.R:80,81`; `R/mixed_mod_functions.R:206,217,221,236,244,249`; `R/partial_residual.R:97`; `R/plot_logistic_aligned.R:136`; `R/plot_mediate_plot.R:34`; `R/visualize.R:302,304,345,349,493`; `R/visualize_lmer.R:111,125`
- `geom_point` — 19 calls / 0 qualified references: `R/compare_fits_binned.R:50,68`; `R/flexplot.R:398`; `R/flexplot_categorical_object.R:99`; `R/flexplot_magnet_object.R:4,217,225`; `R/flexplot_object_predictions.R:18,130`; `R/flexplot_prediction_draws.R:77`; `R/mixed.mod.visual.R:52,73,74`; `R/plot_logistic_magnet.R:282`; `R/plot_mediate_plot.R:33`; `R/visualize.R:344,348`; `R/visualize_lmer.R:106,120`
- `geom_rect` — 1 calls / 0 qualified references: `R/plot_logistic_overlay.R:140`
- `geom_ribbon` — 1 calls / 0 qualified references: `R/jamovi_model_layout.R:102`
- `geom_smooth` — 8 calls / 0 qualified references: `R/flexplot_bivariate_object.R:77,97,118`; `R/marginal_plot.R:47,57,67`; `R/plot_cas.R:356`; `R/visualize_binomial_model.R:79`
- `geom_text` — 2 calls / 0 qualified references: `R/flexplot_magnet_object.R:249`; `R/plot_logistic_magnet.R:291`
- `geom_violin` — 4 calls / 0 qualified references: `R/flexplot_categorical_object.R:147,157`; `R/flexplot_related_object.R:51`; `R/flexplota.b.R:75`
- `ggplot` — 17 calls / 0 qualified references: `R/flexplot_association_object.R:10`; `R/flexplot_bivariate_object.R:36`; `R/flexplot_categorical_object.R:107`; `R/flexplot_distribution_object.R:4`; `R/flexplot_magnet_object.R:233`; `R/flexplot_object_ghost.R:109,173`; `R/flexplot_related_object.R:22`; `R/linmod_jasp.R:245`; `R/marginal_plot.R:45,55,65`; `R/mixed.mod.visual.R:70,78`; `R/plot_logistic_aligned.R:135`; `R/plot_logistic_magnet.R:247`; `R/visualize.R:469`
- `ggplot_build` — 10 calls / 1 qualified references: `R/flexplot_magnet_object.R:319`; `R/flexplot_object_ghost.R:111,176,223`; `R/jamovi_mixed_cas.R:50`; `R/jamovi_plot_labels.R:122,261,289,371`; `R/mixed_mod_functions.R:73`; `R/modify_points.R:12`
- `ggplot_gtable` — 1 calls / 0 qualified references: `R/modify_points.R:18`
- `ggproto` — 13 calls / 2 qualified references: `R/compare_fits_binned.R:67`; `R/flexplot_categorical_object.R:116,131`; `R/flexplot_magnet_object.R:5,76`; `R/flexplot_sampling_structure.R:79`; `R/geom_jitterd.R:89,99,138,223`; `R/jamovi_generalized_comparison.R:107`; `R/jamovi_model_ghosts.R:27`; `R/jamovi_plot_labels.R:140,320`; `R/marginal_plot.R:150`
- `ggproto_parent` — 3 calls / 0 qualified references: `R/flexplot_categorical_object.R:59`; `R/flexplot_sampling_structure.R:15,28`
- `ggsave` — 1 calls / 0 qualified references: `R/helper_functions.R:141`
- `guide_legend` — 1 calls / 0 qualified references: `R/flexplot_magnet_object.R:265`
- `guides` — 3 calls / 0 qualified references: `R/flexplot_categorical_object.R:110`; `R/flexplot_magnet_object.R:264`; `R/plot_logistic_aligned.R:144`
- `labeller` — 3 calls / 0 qualified references: `R/jamovi_model_ghosts.R:92`; `R/mixed.mod.visual.R:75,83`
- `labs` — 51 calls / 3 qualified references: `R/flexplot_association_object.R:16`; `R/flexplot_distribution_object.R:12,22,31,61`; `R/flexplot_magnet_object.R:258`; `R/flexplot_related_object.R:34`; `R/glinmod_jasp.R:99,104`; `R/glmbasic.b.R:24`; `R/jamovi_generalized_comparison.R:114`; `R/jamovi_glm_ghosts.R:8`; `R/jamovi_mixed_cas.R:59`; `R/jamovi_mixed_comparison.R:181`; `R/jamovi_mixed_presentation.R:37`; `R/jamovi_model_comparison.R:89`; `R/jamovi_plot_labels.R:118,287`; `R/jasp_common.R:56,92`; `R/linmod_jasp.R:155,160,246`; `R/mixedmod_jasp.R:216,221`; `R/mixedmodel-labels.R:25`; `R/partial_residual.R:110,111`; `R/plot_avp.R:62,200,208`; `R/plot_logistic_aligned.R:139`; `R/plot_logistic_magnet.R:256`; `R/plot_logistic_overlay.R:105`; `R/visualize.R:129,136,142,150,153,472,478,488,496`; `R/visualize.glm.R:48,50,60,63,81,83,88,192,201,210`; `R/visualize_binomial_model.R:38`
- `layer` — 1 calls / 0 qualified references: `R/geom_jitterd.R:39`
- `pos_dodge` — 0 calls / 1 qualified references: `R/geom_jitterd.R:129`
- `position_dodge` — 8 calls / 0 qualified references: `R/flexplot_categorical_object.R:26,30,44,117`; `R/flexplot_object_predictions.R:25,37`; `R/linmod_jasp.R:249,259`
- `position_identity` — 6 calls / 0 qualified references: `R/flexplot_magnet_object.R:85,159,185`; `R/flexplot_object_predictions.R:103`; `R/flexplot_prediction_draws.R:57`; `R/plot_logistic_magnet.R:266`
- `position_jitter` — 2 calls / 0 qualified references: `R/flexplot_magnet_object.R:162`; `R/plot_logistic_magnet.R:264`
- `resolution` — 3 calls / 0 qualified references: `R/geom_jitterd.R:109,143,144`
- `scale_colour_continuous` — 0 calls / 1 qualified references: `R/flexplot_sampling_structure.R:48`
- `scale_colour_discrete` — 3 calls / 1 qualified references: `R/flexplot_bivariate_object.R:60`; `R/flexplot_magnet_object.R:274`; `R/flexplot_sampling_structure.R:49`; `R/jamovi_comparison_style.R:14`
- `scale_colour_grey` — 1 calls / 0 qualified references: `R/jasp_common.R:272`
- `scale_colour_ordinal` — 2 calls / 1 qualified references: `R/flexplot_bivariate_object.R:58`; `R/flexplot_magnet_object.R:272`; `R/flexplot_sampling_structure.R:49`
- `scale_fill_discrete` — 1 calls / 0 qualified references: `R/flexplot_association_object.R:15`
- `scale_fill_grey` — 1 calls / 0 qualified references: `R/jasp_common.R:272`
- `scale_linetype_discrete` — 1 calls / 1 qualified references: `R/flexplot_bivariate_object.R:64`; `R/flexplot_sampling_structure.R:51`
- `scale_linetype_manual` — 4 calls / 0 qualified references: `R/flexplot_object_predictions.R:69,162`; `R/jamovi_comparison_style.R:23`; `R/plot_logistic_aligned.R:137`
- `scale_shape_discrete` — 1 calls / 1 qualified references: `R/flexplot_bivariate_object.R:63`; `R/flexplot_sampling_structure.R:50`
- `scale_shape_manual` — 1 calls / 0 qualified references: `R/flexplot_object_predictions.R:138`
- `scale_x_discrete` — 3 calls / 1 qualified references: `R/flexplot_magnet_object.R:277`; `R/flexplot_object_ghost.R:110,175`; `R/flexplot_sampling_structure.R:47`
- `scale_y_continuous` — 5 calls / 0 qualified references: `R/flexplot.R:457`; `R/flexplot_magnet_object.R:19,23`; `R/jamovi_glm_logit_display.R:35`; `R/plot_logistic_magnet.R:253`
- `stat_qq` — 1 calls / 0 qualified references: `R/flexplot_distribution_object.R:19`
- `stat_qq_line` — 1 calls / 0 qualified references: `R/flexplot_distribution_object.R:20`
- `stat_smooth` — 1 calls / 0 qualified references: `R/flexplot_bivariate_object.R:111`
- `stat_summary` — 6 calls / 0 qualified references: `R/flexplot_categorical_object.R:24,27,40,121`; `R/linmod_jasp.R:249,251`
- `theme` — 21 calls / 0 qualified references: `R/compare_fits.R:248`; `R/flexplot_association_object.R:18`; `R/flexplot_bivariate_object.R:68`; `R/flexplot_categorical_object.R:108`; `R/flexplot_distribution_object.R:41`; `R/flexplot_jasp2.R:197`; `R/flexplot_related_object.R:35`; `R/glinmod_jasp.R:160`; `R/glmbasic.b.R:248`; `R/helper_functions.R:139`; `R/jamovi_mixed_presentation.R:36`; `R/jasp_common.R:461`; `R/linmod_jasp.R:289,294`; `R/marginal_plot.R:90`; `R/visualize.R:355,382,383,384,471`; `R/visualize_lmer.R:165`
- `theme_bw` — 25 calls / 0 qualified references: `R/compare_fits.R:258`; `R/flexplot_association_object.R:17`; `R/flexplot_bivariate_object.R:67`; `R/flexplot_categorical_object.R:107`; `R/flexplot_distribution_object.R:11,21,30,39,60`; `R/flexplot_magnet_object.R:263`; `R/flexplot_related_object.R:29`; `R/glmbasic.b.R:144,220,246`; `R/jasp_common.R:457`; `R/linmod_jasp.R:261`; `R/marginal_plot.R:89`; `R/mixed.mod.visual.R:76,84`; `R/plot_logistic_aligned.R:144`; `R/plot_logistic_magnet.R:261`; `R/visualize.R:471`; `R/visualize.glm.R:197,206,215`
- `theme_classic` — 1 calls / 0 qualified references: `R/jasp_common.R:459`
- `theme_dark` — 1 calls / 0 qualified references: `R/jasp_common.R:460`
- `theme_minimal` — 1 calls / 0 qualified references: `R/jasp_common.R:458`
- `theme_set` — 4 calls / 0 qualified references: `R/glmbasic.b.R:144,152,220,246`
- `transform_position` — 2 calls / 0 qualified references: `R/geom_jitterd.R:133,154`
- `vars` — 6 calls / 0 qualified references: `R/flexplot_facets_object.R:20,27,28,34`; `R/flexplot_object_predictions.R:91,92`

### patchwork

A — Model/diagnostic/JASP compositions and marginal plots; operators use registered methods. Keep dependency; narrow whole import.

- `plot_annotation` — 1 calls / 0 qualified references: `R/glmbasic.b.R:248`
- `plot_layout` — 3 calls / 0 qualified references: `R/marginal_plot.R:73,74`
- `plot_spacer` — 9 calls / 0 qualified references: `R/jasp_common.R:434`; `R/marginal_plot.R:51,61,70`; `R/visualize.R:392,405`
- `wrap_plots` — 22 calls / 0 qualified references: `R/glinmod_jasp.R:116`; `R/jamovi_mixed_cas.R:74`; `R/jasp_common.R:431,433,434,435`; `R/linmod_jasp.R:171`; `R/mixedmod_jasp.R:233`; `R/visualize.R:143,154,391,392,393,395,401,402,405,406,413,417,421`; `R/visualize.glm.R:89`

### ggsci

D — Six palette constructors on one JASP line; five distinct APIs. No core fitting use. Removal changes named visual choices and needs explicit acceptance.

- `scale_color_aaas` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:107`
- `scale_color_jco` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:107`
- `scale_color_lancet` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:107`
- `scale_color_npg` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:107`
- `scale_color_tron` — 2 calls / 0 qualified references: `R/flexplot_jasp2.R:107`

### lme4

A — Mixed Models, random effects, ML/REML comparison, singularity checks and merMod class methods. Essential to a current jamovi analysis.

- `VarCorr` — 7 calls / 0 qualified references: `R/estimates.R:146,223`; `R/icc.R:18`; `R/mixedmodel.b.R:83,90`; `R/rsq_change.R:22,23`
- `fixef` — 6 calls / 0 qualified references: `R/estimates.R:145,222`; `R/helper_estimates.R:112`; `R/helper_estimates_glm.R:142,143,144`
- `getME` — 11 calls / 1 qualified references: `R/compare_fits.R:157,159`; `R/jamovi_mixed_comparison.R:62,190,191,199,200`; `R/mixedmodel.b.R:51`; `R/plot_cas.R:3,44`; `R/prepare_flexplot.R:141`
- `isREML` — 7 calls / 1 qualified references: `R/jamovi_mixed_comparison.R:24,123,145`; `R/mixedmodel.b.R:123`; `R/model.comparison.R:59,63,67`
- `isSingular` — 2 calls / 1 qualified references: `R/jamovi_mixed_comparison.R:48,146`; `R/mixedmodel.b.R:57`
- `lmer` — 3 calls / 0 qualified references: `R/mixedmod_jasp.R:310`; `R/mixedmodel.b.R:42`; `R/plot_cas.R:324`
- `refitML` — 3 calls / 0 qualified references: `R/jamovi_mixed_comparison.R:26`; `R/model.comparison.R:64,68`

### reformulas

D — Three mixed-formula operations. Modern lme4 wrappers warn and delegate back to it; removing this declaration does not remove the package. Keep.

- `findbars` — 1 calls / 0 qualified references: `R/plot_cas.R:47`
- `nobars` — 2 calls / 0 qualified references: `R/helper_estimates.R:71`; `R/plot_cas.R:174`

### party

E — Conditional-inference forest S4 slots, prediction dispatch, importance and stored small_rf example. Optionalization is feasible only with guards/data validation; no algorithm substitution.

- `varimp` — 1 calls / 0 qualified references: `R/estimates.R:474`

### mgcv

D — One gam function-identity reference plus ggplot2 automatic GAM/dynamic smoothing. Keep dependency; the unused gam import can be narrowed away.

- `gam` — 0 calls / 1 qualified references: `R/marginal_plot.R:142`

### rlang

A — Symbols, quosures, evaluation, labels, aborts and tidy-evaluation operators/pronouns. Most consumers also depend on it.

- `abort` — 2 calls / 0 qualified references: `R/marginal_plot.R:168,180`
- `as_label` — 2 calls / 0 qualified references: `R/jamovi_plot_labels.R:193,222`
- `as_name` — 1 calls / 0 qualified references: `R/helper_logistic_overlay.R:6`
- `as_string` — 1 calls / 0 qualified references: `R/helper_logistic_overlay.R:4`
- `eval_tidy` — 2 calls / 0 qualified references: `R/flexplot_sampling_structure.R:70`; `R/jamovi_model_layout.R:76`
- `get_expr` — 2 calls / 0 qualified references: `R/helper_logistic_overlay.R:2`; `R/jamovi_plot_labels.R:215`
- `is_bare_formula` — 1 calls / 0 qualified references: `R/helper_plot_avp.R:45`
- `is_call` — 1 calls / 0 qualified references: `R/helper_logistic_overlay.R:3`
- `sym` — 23 calls / 0 qualified references: `R/flexplot_facets_object.R:18,27,28,34`; `R/flexplot_object_predictions.R:92`; `R/helper-logistic-aligned.R:39,40`; `R/helper_logistic_overlay.R:151,157,164,171`; `R/hidden_functions.R:31`; `R/linmod_jasp.R:245`; `R/marginal_plot.R:45,55,65`; `R/plot_logistic_aligned.R:96,136`
- `syms` — 1 calls / 0 qualified references: `R/flexplot_object_predictions.R:91`

### scales

D — One rescale for overlay alpha. Existing Flexplot::rescale is mean/SD scaling, not a substitute. Keep direct dependency.

- `rescale` — 1 calls / 0 qualified references: `R/helper_logistic_overlay.R:65`

### tidyr

C — Two selected-numeric-column drop_na operations; existing dplyr filtering can preserve their scoped behavior. Other doc/JASP parents still retain the package.

- `drop_na` — 2 calls / 0 qualified references: `R/helper_logistic_overlay.R:294`; `R/visualize.glm.R:188`

### utils

A — globalVariables, tail, modifyList and diagnostics/metadata plumbing. Base-R package; no independent installation saving. packageVersion import is stale.

- `globalVariables` — 1 calls / 0 qualified references: `R/check_bindings.R:5`
- `modifyList` — 1 calls / 0 qualified references: `R/jamovi_model_ghosts.R:30`
- `tail` — 5 calls / 0 qualified references: `R/compare_fits_binned.R:36`; `R/flexplot_magnet_object.R:320`; `R/flexplot_object_ghost.R:135,189`; `R/flexplot_prediction_draws.R:54`

### grDevices

A — JASP RGB/alpha color plus base-R graphics infrastructure. Base package, no separate installation saving.

- `rgb` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:82`

### jmvcore

A — Optional for ordinary R, essential jamovi runtime: generated Options/Analysis/results, R6 inheritance, marshalling and quosures.

- `enquo` — 10 calls / 0 qualified references: `R/glmbasic.R:92,93,94,95,96,97,98,99,100,101`
- `marshalData` — 1 calls / 0 qualified references: `R/glmbasic.R:103`
- `resolveQuo` — 10 calls / 0 qualified references: `R/glmbasic.R:92,93,94,95,96,97,98,99,100,101`

Generated installation sources: `Analysis` (4 sites), `Group` (4 sites), `Html` (21 sites), `Image` (8 sites), `OptionArray` (12 sites), `OptionBool` (57 sites), `OptionGroup` (12 sites), `OptionInteger` (11 sites), `OptionList` (16 sites), `OptionNumber` (5 sites), `OptionString` (73 sites), `OptionTerms` (6 sites), `OptionVariable` (16 sites), `OptionVariables` (24 sites), `Options` (4 sites), `Table` (16 sites), `enquo` (3 sites), `marshalData` (1 sites), `resolveQuo` (3 sites). Exact file/line entries are retained in function-sites.csv.

### jaspBase

A — Essential within optional JASP host: explicit quit plus injected createJaspPlot/Table, read/name/error/state callbacks. Zero wholesale import does not mean unused.

- `.quitAnalysis` — 1 calls / 0 qualified references: `R/linmod_jasp.R:356`

### jaspGraphs

A — Optional JASP graph options, range frames, fonts/themes. Essential within that integration; test mocks are not host certification.

- `geom_rangeframe` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:187`
- `getGraphOption` — 6 calls / 0 qualified references: `R/flexplot_jasp2.R:176,177,178,179,183,184`
- `themeJaspRaw` — 1 calls / 0 qualified references: `R/flexplot_jasp2.R:193`

### extrafont

D — Optional youtube_plot font loading/registration; guarded requireNamespace and clear error. Removing it without a font-workflow decision removes behavior.

- `loadfonts` — 1 calls / 0 qualified references: `R/helper_functions.R:138`

### rpart

E — Supplies fitted rpart class/methods used by registered prediction/fit methods, examples and tests; no literal fit call in production needed.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### pscl

E — Supplies zeroinfl class/methods for estimates and optional examples/tests. Already appropriately optional.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### vdiffr

F — Approved SVG rendering and read-only comparisons; retain testing contract.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### knitr

F — VignetteBuilder and active article engine/chunk hooks; implicit Markdown conversion and bibliography calls.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### testthat

F — Package/native tests and diagnostic helpers. No production dependency; Suggests remains standard and legitimate.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### jsonlite

F — Native/dev evidence, fixtures and manifest/receipt serialization; no handwritten runtime calls.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### yaml

F — Native/dev option/configuration inventory and build receipts; no handwritten runtime calls.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### randomForest

E — Fitted randomForest classes, prediction dispatch, stored models and tests. Distinct algorithm from party RandomForest.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### markdown

F — Actually required by current knitr::knitr Rmd engine via knit2html -> markdown::mark_html. Do not remove based on literal-call search.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### papaja

F — Legacy article source names apa6_pdf; also currently supplies bookdown used by the active bibliography request. Root removal needs documentation-contract decision.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### tidyverse

F — One active article require plus legacy documentation context; umbrella supplies attached ggplot2/dplyr/pipe APIs. Replace doc attachments before removing Suggests.

No handwritten literal/resolved call site. See documented dispatch, host, engine or test/documentation relationship; this is not an unused classification.

### graphics

A — Base plot generic in modify_points helper; namespace-only base dependency, not an extra downloadable package.

- `plot` — 1 calls / 0 qualified references: `R/modify_points.R:21`


## Appendix: exact modeled lost-node sets

All sets below are selected jamovi metadata, excluding Flexplot and unresolved JASP nodes. They assume the corresponding code/documentation prerequisites described above.

### tidyverse

Strict runtime lost: none.

Builder lost: `askpass`, `bit`, `bit64`, `blob`, `cellranger`, `clipr`, `conflicted`, `curl`, `data.table`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `hms`, `httr`, `ids`, `lubridate`, `modelr`, `openssl`, `prettyunits`, `progress`, `ragg`, `readr`, `readxl`, `rematch`, `rematch2`, `reprex`, `rstudioapi`, `rvest`, `selectr`, `sys`, `systemfonts`, `textshaping`, `tidyverse`, `timechange`, `tzdb`, `uuid`, `vroom`.

Bundled trees lost: `bit`, `bit64`, `blob`, `clipr`, `conflicted`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `httr`, `ids`, `lubridate`, `readr`, `rematch2`, `reprex`, `rvest`, `selectr`, `tidyverse`, `timechange`, `tzdb`, `vroom`.

### papaja_keep_bookdown

Strict runtime lost: none.

Builder lost: `assertthat`, `papaja`, `rmdfiltr`, `tinylabels`, `zip`.

Bundled trees lost: `assertthat`, `papaja`, `rmdfiltr`, `tinylabels`.

### docs_keep_markdown_bookdown

Strict runtime lost: none.

Builder lost: `askpass`, `assertthat`, `backports`, `bit`, `bit64`, `blob`, `broom`, `cellranger`, `clipr`, `conflicted`, `curl`, `data.table`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `hms`, `httr`, `ids`, `lubridate`, `modelr`, `openssl`, `papaja`, `prettyunits`, `progress`, `ragg`, `readr`, `readxl`, `rematch`, `rematch2`, `reprex`, `rmdfiltr`, `rstudioapi`, `rvest`, `selectr`, `sys`, `systemfonts`, `textshaping`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `uuid`, `vroom`, `zip`.

Bundled trees lost: `assertthat`, `bit`, `bit64`, `blob`, `clipr`, `conflicted`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `httr`, `ids`, `lubridate`, `papaja`, `readr`, `rematch2`, `reprex`, `rmdfiltr`, `rvest`, `selectr`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `vroom`.

### docs_keep_markdown

Strict runtime lost: none.

Builder lost: `askpass`, `assertthat`, `backports`, `bit`, `bit64`, `blob`, `bookdown`, `broom`, `bslib`, `cachem`, `cellranger`, `clipr`, `conflicted`, `curl`, `data.table`, `DBI`, `dbplyr`, `dtplyr`, `fontawesome`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `hms`, `httr`, `ids`, `jquerylib`, `lubridate`, `memoise`, `mime`, `modelr`, `openssl`, `papaja`, `prettyunits`, `progress`, `ragg`, `rappdirs`, `readr`, `readxl`, `rematch`, `rematch2`, `reprex`, `rmarkdown`, `rmdfiltr`, `rstudioapi`, `rvest`, `sass`, `selectr`, `sys`, `systemfonts`, `textshaping`, `tidyverse`, `timechange`, `tinylabels`, `tinytex`, `tzdb`, `uuid`, `vroom`, `zip`.

Bundled trees lost: `assertthat`, `bit`, `bit64`, `blob`, `bookdown`, `clipr`, `conflicted`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `googledrive`, `googlesheets4`, `haven`, `httr`, `ids`, `lubridate`, `papaja`, `readr`, `rematch2`, `reprex`, `rmdfiltr`, `rvest`, `selectr`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `vroom`.

### bounded_combined_keep_bookdown

Strict runtime lost: `forcats`, `ggsci`, `plyr`, `purrr`, `stringi`, `stringr`, `tidyr`.

Builder lost: `askpass`, `assertthat`, `backports`, `bit`, `bit64`, `blob`, `broom`, `cellranger`, `clipr`, `conflicted`, `curl`, `data.table`, `DBI`, `dbplyr`, `dtplyr`, `forcats`, `gargle`, `ggsci`, `googledrive`, `googlesheets4`, `haven`, `hms`, `httr`, `ids`, `lubridate`, `modelr`, `openssl`, `papaja`, `plyr`, `prettyunits`, `progress`, `purrr`, `ragg`, `readr`, `readxl`, `rematch`, `rematch2`, `reprex`, `rmdfiltr`, `rstudioapi`, `rvest`, `selectr`, `stringi`, `stringr`, `sys`, `systemfonts`, `textshaping`, `tidyr`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `uuid`, `vroom`, `zip`.

Bundled trees lost: `assertthat`, `bit`, `bit64`, `blob`, `clipr`, `conflicted`, `DBI`, `dbplyr`, `dtplyr`, `gargle`, `ggsci`, `googledrive`, `googlesheets4`, `haven`, `httr`, `ids`, `lubridate`, `papaja`, `readr`, `rematch2`, `reprex`, `rmdfiltr`, `rvest`, `selectr`, `tidyverse`, `timechange`, `tinylabels`, `tzdb`, `vroom`.

### forcats

Strict runtime lost: `forcats`.

Builder lost: none.

Bundled trees lost: none.

### plyr

Strict runtime lost: `plyr`.

Builder lost: `plyr`.

Bundled trees lost: none.

### ggsci

Strict runtime lost: `ggsci`.

Builder lost: `ggsci`.

Bundled trees lost: `ggsci`.

### tidyr

Strict runtime lost: `stringi`, `stringr`, `tidyr`.

Builder lost: none.

Bundled trees lost: none.

### purrr_tidyr

Strict runtime lost: `purrr`, `stringi`, `stringr`, `tidyr`.

Builder lost: none.

Bundled trees lost: none.

### extrafont

Strict runtime lost: none.

Builder lost: `extrafont`, `extrafontdb`, `Rttf2pt1`.

Bundled trees lost: `extrafont`, `extrafontdb`, `Rttf2pt1`.

### party

Strict runtime lost: `codetools`, `coin`, `libcoin`, `matrixStats`, `modeltools`, `multcomp`, `mvtnorm`, `party`, `sandwich`, `stats4`, `strucchange`, `survival`, `TH.data`, `zoo`.

Builder lost: `codetools`, `coin`, `libcoin`, `matrixStats`, `modeltools`, `multcomp`, `mvtnorm`, `party`, `sandwich`, `stats4`, `strucchange`, `survival`, `TH.data`, `zoo`.

Bundled trees lost: `coin`, `libcoin`, `modeltools`, `party`, `strucchange`.


## Appendix: registered fitted-class dispatch sites

These are legitimate dependency relationships independent of qualified-call counts. Both retained definitions are listed where source bodies overlap; static inventory is not execution frequency. No legacy-body removal is proposed.

| Provider | Registered method | Source site |
| --- | --- | --- |
| MASS | `generate_predictions.polr` | `R/compare.fits_methods.R:138` |
| MASS | `get_plotted_line.polr` | `R/compare.fits_methods.R:408` |
| lme4 | `estimates.glmerMod` | `R/estimates.R:221` |
| lme4 | `estimates.lmerMod` | `R/estimates.R:144` |
| lme4 | `generate_predictions.lmerMod` | `R/compare.fits_methods.R:89` |
| lme4 | `post_prediction_process_cf.lmerMod` | `R/compare.fits_methods.R:493` |
| lme4 | `prepare_data_for_compare_fits.lmerMod` | `R/compare.fits_methods.R:344` |
| lme4 | `visualize.glmerMod` | `R/visualize.R:195` |
| lme4 | `visualize.lmerMod` | `R/visualize_lmer.R:186` |
| party | `estimates.RandomForest` | `R/estimates.R:456` |
| party | `generate_predictions.RandomForest` | `R/compare.fits_methods.R:162` |
| party | `get_terms.RandomForest` | `R/helper_compare_fits.R:102` |
| party | `visualize.RandomForest` | `R/visualize.R:77` |
| pscl | `estimates.zeroinfl` | `R/estimates.R:764` |
| randomForest | `generate_predictions.randomForest` | `R/compare.fits_methods.R:201` |
| randomForest | `visualize.randomForest` | `R/visualize.R:50` |
| rpart | `generate_predictions.rpart` | `R/compare.fits_methods.R:230` |

S4 slot access also occurs in `R/estimates.R:458`, `R/visualize.R:79–80` and `R/hidden_functions.R:119–122`; stored `small_rf` is documented in `R/data_model_fixtures.R:21–23`.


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
