test_that("baseline display translation cannot change interaction masking", {
  for (interaction in c(FALSE, TRUE)) {
    fixture = data.frame(
      terms=c("Baseline: Full Model", "x", "y", if (interaction) "x:y" else "z"),
      rsq=c(.1, .2, .3, .4),
      bayes=c(NA_real_, 2, 3, 4),
      teststat=c("", "t", "t", "F")
    )
    for (label in c("Localized baseline without punctuation", "Localized: full model")) {
      fill = .fill_linmod_table_modcomp
      # Substitute only source-data/name boundaries and the display translator.
      # Execute the production masking and final setData call unchanged.
      environment(fill) = list2env(list(
        return_tabdata=function(model) fixture,
        decodeColNames=identity,
        .jaspBaselineLabel=function(x) label
      ), parent=environment(fill))
      actual = NULL
      table = list(setData=function(value) actual <<- value)
      fill(table, NULL)
      expected = fixture
      expected$terms[1] = label
      if (interaction) {
        expected$rsq[2:3] = NA_real_
        expected$bayes[2:3] = NA_real_
        expected$teststat[2:3] = ""
      }
      expect_identical(actual, expected)
    }
  }
})

test_that("baseline identities stay independent of their display labels", {
  expect_identical(return_baseline_model(y~1), "Baseline: Zero Model")
  expect_identical(return_baseline_model(y~x), "Baseline: Mean Model")
  expect_identical(return_baseline_model(y~x+z), "Baseline: Full Model")
})

test_that("unknown family and storage codes pass through unchanged", {
  for (code in list("custom-family", "mode:custom", factor("custom-mode"))) {
    expect_identical(.jaspFamilyLabel(code), code)
    expect_identical(.jaspStorageModeLabel(code), code)
  }
  expect_identical(.jaspStorageModeLabel("NULL"), "NULL")
})
