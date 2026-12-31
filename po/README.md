# R message catalogues

`R-flexplot.pot` is generated from the complete R source by `tools::xgettext2pot()`.
`R-sv.po` currently translates the 236 messages prepared for the four JASP
entrypoints and their shared rendering/validation helpers. The 116 remaining
extractable messages belong to other R APIs and Jamovi code; they retain English
fallback. This is not a claim that the entire flexplot or Jamovi interface is
translated. User variable names, data-column keys, model/family codes and
formulae remain unchanged.

The compiled Swedish catalogue is included at
`inst/po/sv/LC_MESSAGES/R-flexplot.mo` so ordinary `R CMD INSTALL` installs it
without requiring translators' tools on the end user's machine. The standard
namespace domain is `R-flexplot`.

To regenerate the template and compiled catalogues using R's translation tools:

```r
tools::update_pkg_po(".", bugs="https://github.com/dustinfife/flexplot/issues")
```

Review any new/fuzzy messages before committing the updated files. To compile
only the reviewed Swedish file with GNU gettext:

```sh
msgfmt --check --check-format -o inst/po/sv/LC_MESSAGES/R-flexplot.mo po/R-sv.po
```

The JASP module currently pins an older provider revision. Its dependency lock
has not been changed by this patch; the maintainer must choose a compatible
release or a reviewed backport before the JASP translations become available.
