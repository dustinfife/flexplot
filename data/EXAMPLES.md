# Public jamovi Data Library examples

These data-only `.omv` files export existing public Flexplot datasets. They contain
no internal regression fixtures or precomputed analysis results. Original `.rda`
files and their R documentation are unchanged. Open an example from the jamovi
Data Library and follow the four walkthroughs in the repository README.

| Entry | Existing R data | Size | Analyses |
| --- | --- | --- | --- |
| Income training | `income` | 207 rows, 6 variables | Flexplot, Linear Model, Generalized Linear Model |
| School mathematics | `math` | 7,185 rows, 6 variables, 160 schools | Mixed Models |

## Sources and redistribution

**Income training** is simulated teaching data documented in `R/data_documentation.R`
and distributed in Flexplot by Dustin Fife. Attribute it to Dustin Fife, Flexplot.
When these exports were prepared, Flexplot's package declaration was GPL-2; no
separate data restriction or external source was found. That export/licensing
record is preserved. The proposed GPL (>= 2) code declaration does not assert a
new dataset grant or resolve the separate third-party permission questions; see
[the current licensing clearance record](../dev/jamovi/LICENSING-CLEARANCE.md).
These are not records of real people or evidence of real training benefits.
The existing implausible negative `hours` value is retained and described in its
column metadata; `hours` is not used in the walkthroughs. No observations are
removed, corrected, newly simulated or silently converted to missing.

**School mathematics** is the existing Flexplot `math` dataset. Every column's
values and row order match `nlme::MathAchieve` from nlme 3.1-168; that package's
DESCRIPTION declares GPL (>= 2), with no separate restriction found on this dataset.
Redistribute this unchanged dataset under those existing terms. Attribute the
source to **nlme, MathAchieve**, maintained by the nlme authors/R Core team; see
[the nlme package](https://CRAN.R-project.org/package=nlme) and its MathAchieve
help page. MathAchieve contains student achievement and school codes, not names
or direct identifiers. This export retains all rows and columns. It does not
invent clusters from an unrelated dataset or expose test fixtures.

## Types, labels and missing values

The original column names remain unchanged. Each column has an embedded jamovi
description. Numeric score columns are Continuous/Decimal, even when observed
values are whole numbers. `group` is nominal with levels **control**, **mo money**,
**wealth building**; `graduate` is nominal with levels **hs graduate**, **college
graduate**. Original category text is preserved; the explicit order makes the
binary event reproducible. Existing factor level order for `Minority` (No, Yes)
and `Sex` (Female, Male) is preserved. `School` is nominal, displaying the original
numeric school codes as category labels; it is not a continuous predictor.

Neither selected source dataset has missing values. The exports preserve this,
with no text "NA", zero replacement or special missing codes. Missingness in
other data is handled using the variables required by an analysis; model
comparisons use a common complete sample. Existing R datasets are unchanged.

Reproduce or verify these exports from the repository root with the existing
local development libraries:

```r
# Recreate the data-only files deliberately:
# Rscript --vanilla dev/jamovi/prepare-library-examples.R --write
# Verify the committed exports without rewriting:
# Rscript --vanilla dev/jamovi/prepare-library-examples.R
```

The exporter checks values, row order, categorical levels, missingness, measurement
types and column descriptions. Native jamovi import and Data Library packaging
are separate acceptance checks recorded in the development handoff.
