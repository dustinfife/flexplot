jasp_theme_dispatch_probe = function(plot) {
  plot + ggplot2::labs(subtitle="JASP theme selected")
}

test_that("all active JASP theme selectors expose the supported values", {
  for (file in c("Flexplot.qml", "linmod.qml", "mixedmod.qml", "glinmod.qml")) {
    qml = readLines(system.file("qml", file, package="flexplot", mustWork=TRUE))
    start = grep('name: "theme"', qml, fixed=TRUE)
    expect_length(start, 1)
    entry = qml[start+1L]
    values = regmatches(entry, gregexpr('"[^"]+"', entry))[[1]]
    expect_identical(gsub('"', '', values, fixed=TRUE),
                       c("JASP", "Black and white", "Minimal", "Classic", "Dark"))
  }
})

test_that("JASP standard themes retain their existing appearance and plotted data", {
  plot = ggplot2::ggplot(small, ggplot2::aes(x=x, y=y, colour=b, group=b)) +
    ggplot2::geom_point() + ggplot2::geom_line()
  themes = list("Black and white"=ggplot2::theme_bw(), Minimal=ggplot2::theme_minimal(),
                  Classic=ggplot2::theme_classic(), Dark=ggplot2::theme_dark())
  for (name in names(themes)) {
    actual = theme_it(plot, name)
    expected = plot + themes[[name]] + ggplot2::theme(text=ggplot2::element_text(size=18))
    expect_equal(actual$theme, expected$theme)
    expect_equal(ggplot2::ggplot_build(actual)$data, ggplot2::ggplot_build(expected)$data)
    expect_identical(actual$labels, expected$labels)
    expect_no_warning(ggplot2::ggplotGrob(actual))
  }
  # Exercise the JASP dispatch branch without requiring its host/font runtime.
  local_mocked_bindings(themeJasp=jasp_theme_dispatch_probe)
  actual = theme_it(plot, "JASP")
  expect_identical(actual$labels$subtitle, "JASP theme selected")
  expect_equal(ggplot2::ggplot_build(actual)$data, ggplot2::ggplot_build(plot)$data)
  expect_error(theme_it(plot, "unknown"), "Invalid theme provided: unknown", fixed=TRUE)
})

test_that("legacy Tron theme values render identically to Dark", {
  plot = ggplot2::ggplot(small, ggplot2::aes(x=x, y=y, colour=b, group=b)) +
    ggplot2::geom_point() + ggplot2::geom_line()
  dark = theme_it(plot, "Dark")
  expected = ggplot2::ggplot_build(dark)
  for (name in c("Tron", "tron", "TRON")) {
    actual = theme_it(plot, name)
    built = ggplot2::ggplot_build(actual)
    expect_equal(actual$theme, dark$theme)
    expect_equal(built$data, expected$data)
    expect_equal(built$layout$layout, expected$layout$layout)
    expect_identical(actual$labels, dark$labels)
    expect_no_warning(ggplot2::ggplotGrob(actual))
  }
})


test_that("JASP diagnostic composition retains themes ordering spacers and grayscale", {
  p=ggplot2::ggplot(mtcars,ggplot2::aes(wt,mpg,colour=factor(cyl)))+ggplot2::geom_point()+ggplot2::geom_line()
  children=lapply(c("histogram","residual-dependent","spread-level"),function(t)p+ggplot2::labs(title=t))
  names(children)=c("histo","res.dep","sl")
  for(bw in c(TRUE,FALSE)) {
    composed=arrange_jasp_plots(children,"Minimal",bw=bw)
    expect_s3_class(composed,"patchwork")
    expect_identical(composed[[1]][[1]]$labels$title,"histogram")
    expect_identical(composed[[1]][[2]]$labels$title,"residual-dependent")
    expect_s3_class(composed[[2]][[1]],"spacer")
    expect_identical(composed[[2]][[2]]$labels$title,"spread-level")
    expect_equal(composed[[2]]$patches$layout$widths,c(.25,.5,.25))
    expect_no_warning(patchwork::patchworkGrob(composed))
    simple=arrange_jasp_plots(children[c("histo","sl")],"Minimal",bw=bw)
    expect_identical(simple$patches$layout$ncol,2)
    expect_identical(simple[[2]]$labels$title,"spread-level")
    expect_no_warning(patchwork::patchworkGrob(simple))
  }
})

test_that("three JASP univariate adapters assign renderable patchwork objects", {
  # Only host allocation/name boundaries are substituted; real adapter composition runs.
  for(name in c(".linmod_univariate_plot",".glinmod_univariate_plot",".mixedmod_univariate_plot")) {
    adapter=get(name,asNamespace("flexplot"))
    environment(adapter)=list2env(list(createJaspPlot=function(...) {
      result=new.env(parent=emptyenv());result$dependOn=function(...)NULL;result
    },encodeColNames=identity,decodeColNames=identity),parent=environment(adapter))
    for(n in c(1L,2L,3L,4L)) {
      options=list(dependent="mpg",variables=c("wt","hp","disp","qsec")[seq_len(n)],theme="Minimal",bw=FALSE)
      results=new.env(parent=emptyenv());adapter(results,options,TRUE,mtcars)
      p=results$uniplot$plotObject
      expect_s3_class(p,"patchwork")
      expect_equal(length(p),n+1L)
      expect_equal(p$patches$layout$ncol,if(n<3L)n+1L else if((n+1L)%%2L==0L)2 else 3)
      expect_identical(p[[1]]$labels$x,"mpg")
      expect_identical(p[[n+1L]]$labels$x,options$variables[n])
      expect_no_warning(patchwork::patchworkGrob(p))
    }
  }
})
