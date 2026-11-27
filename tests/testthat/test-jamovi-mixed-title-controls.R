mixed_title_edit = function(rows,role,text) {
  index = which(vapply(rows,function(row)identical(row$role,role),logical(1)))
  stopifnot(length(index)==1L)
  rows[[index]]$label = text
  rows
}

test_that("Mixed title rows preserve legacy keys and unrelated catalogs", {
  plot = ggplot2::ggplot(data.frame(x=1:4,y=2:5),ggplot2::aes(x,y))+ggplot2::geom_point()
  legacy = flexplot:::jamovi_plot_label_catalog(plot,list(x="x"))
  rows = flexplot:::jamovi_mixed_label_catalog(plot,list(x="x"))
  expect_identical(vapply(rows[1:2],`[[`,character(1),"role"),c("title","subtitle"))
  expect_identical(vapply(rows[1:2],`[[`,character(1),"display"),c("Plot title","Plot subtitle"))
  expect_identical(rows[-(1:2)],legacy)
  expect_identical(rows[[1]]$key,flexplot:::jamovi_plot_label_row("title","plot",display="old")$key)
  expect_identical(flexplot:::jamovi_plot_label_catalog(plot,list(x="x")),legacy)
})

test_that("Mixed native rows render independent titles and retain disabled preferences", {
  skip_if_not_installed("jmvcore")
  withr::local_pdf(file=tempfile(fileext=".pdf"))
  analysis = jamovi_mixed_analysis(graphic=TRUE,comparisonGraphic=TRUE,compare=TRUE,
    modelTerms=list("x","z"),comparisonFixed="x",comparisonTerms=list("x"),
    predictionType="population",comparisonPredictionType="population",plotX="x",comparisonX="x")
  expect_true(analysis$run())
  options = analysis$options
  statistics = analysis$results$comparison$asDF
  fixed = analysis$results$fixed$asDF
  expect_true(jamovi_reporting_update(analysis,list(
    plotLabels=mixed_title_edit(mixed_title_edit(options$plotLabels,"title","Main <>& title"),"subtitle","Main subtitle"),
    comparisonPlotLabels=mixed_title_edit(options$comparisonPlotLabels,"title","Comparison title"))))
  capture = new.env(parent=emptyenv());original = flexplot:::jamovi_mixed_apply_labels
  local_mocked_bindings(jamovi_mixed_apply_labels=function(plot,entries) {
    result = original(plot,entries)
    capture[[if(isTRUE(attr(plot,"jamovi_mixed_comparison"))) "comparison" else "main"]] = result
    result
  },.package="flexplot")
  render = function() {
    expect_true(analysis$.__enclos_env__$private$.plot(analysis$results$plot))
    expect_true(analysis$.__enclos_env__$private$.comparisonplot(analysis$results$comparisonplot))
    expect_identical(capture$main$labels$title,"Main <>& title")
    expect_identical(capture$main$labels$subtitle,"Main subtitle")
    expect_identical(capture$comparison$labels$title,"Comparison title")
  }
  render()
  for (change in list(list(modifyPlotLabels=FALSE,modifyComparisonPlotLabels=FALSE),
      list(predictionType="cas",comparisonPredictionType="cas"),
      list(graphic=FALSE,comparisonGraphic=FALSE),list(graphic=TRUE,comparisonGraphic=TRUE),
      list(compare=FALSE),list(compare=TRUE))) {
    expect_true(jamovi_reporting_update(analysis,change))
    if(options$graphic && options$comparisonGraphic && options$compare) {
      # CAS comparison has two real child plots and applies its title to each.
      main = original(analysis$results$plot$state$displayPlot,options$plotLabels)
      comparison = original(analysis$results$comparisonplot$state$displayPlot,options$comparisonPlotLabels)
      expect_identical(main$labels$title,"Main <>& title")
      children=attr(comparison,"jamovi_cas_children")
      if(length(children))expect_true(all(vapply(children,function(plot)identical(plot$labels$title,"Comparison title"),logical(1)))) else
        expect_identical(comparison$labels$title,"Comparison title")
      expect_equal(analysis$results$comparison$asDF,statistics,tolerance=0)
      expect_equal(analysis$results$fixed$asDF,fixed,tolerance=0)
    }
    expect_true(any(vapply(options$plotLabelStore,function(row)identical(row$label,"Main <>& title"),logical(1))))
    expect_true(any(vapply(options$comparisonPlotLabelStore,function(row)identical(row$label,"Comparison title"),logical(1))))
  }
})
