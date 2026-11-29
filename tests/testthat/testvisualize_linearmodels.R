#context("visualize function on linear models")
set.seed(1212)
d = exercise_data

test_that("visualize function plots", {
  
  #### VISUALIZE FUNCTIONS -- Linear Models
  ## t-test
  mod = lm(weight.loss~rewards, data=d)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/ttest.svg", "ttest",visualize(mod)))
  
  ### regression
  mod = lm(weight.loss~motivation, data=d)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/regression.svg", "regression",visualize(mod)))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/regression-residuals-only.svg", "regression residuals only",visualize(mod, plot="residuals")))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/regression-model.svg", "regression model",visualize(mod, plot="model")))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/regression-model-with-alpha.svg", "regression model with alpha",visualize(mod, plot="model", alpha=.2)))

  ### ancova
  mod = lm(weight.loss~motivation + rewards, data=d)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/ancova.svg", "ancova",visualize(mod)))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/ancova-resids.svg", "ancova resids",visualize(mod, plot="residuals")))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/ancova-model.svg", "ancova model",visualize(mod, plot="model")))
  
  ### factorial anova
  mod = lm(weight.loss~gender + rewards, data=d)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/factorial-anova.svg", "factorial anova",visualize(mod)))

  
  ### multiple regression
  mod = lm(weight.loss~gender + rewards + motivation, data=d)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/multiple-regression.svg", "multiple regression",visualize(mod)))
  
  ### visualize with a formula provided
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/visualize-with-formula.svg", "visualize with formula",visualize(mod, formula = weight.loss~motivation + rewards | gender)))
  load(file=system.file("datasets", "small.rda", package="flexplot"))
  mod = lm(y~a + b + x + z, data=small)
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/four-variables.svg", "four variables",visualize(mod)))
  
  # visualize related t
  m = data.frame(difference = rnorm(100, 2))
  related_t_as_glm = lm(difference~1, data=m)
  expect_flexplot_snapshot("testvisualize_linearmodels/related-t-test.svg", "related t test", visualize(related_t_as_glm))
  
  ### categorical binomial models use their supplied fitted probabilities
  model = glm(a ~ b, data=small, family=binomial())
  p = visualize(model, plot="model")
  prediction_layers = Filter(function(layer) is.data.frame(layer$data) &&
                              "prediction" %in% names(layer$data), p$layers)
  expect_true(length(prediction_layers) > 0)
  for (layer in prediction_layers) {
    expect_equal(layer$data$prediction,
                 unname(predict(model, newdata=layer$data, type="response")))
  }
})

test_that("added.plot function", {
  load(file=system.file("datasets", "small.rda", package="flexplot"))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/avp.svg", "avp",
    added.plot(y~x + b + a, data=small, method="lm")))
  expect_error(added.plot(y~xx+b, method="lm"))
  tib = tibble::as_tibble(small)
  tibble.test = added.plot(y~x+a, data=tib, method="lm")
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/testing-tibbles.svg", "testing tibbles",tibble.test))
  suppressWarnings(expect_flexplot_snapshot("testvisualize_linearmodels/testing-missing-values-on-added-plot.svg", "testing missing values on added.plot",
    added.plot(weight.loss~therapy.type + muscle.gain.missing, data=exercise_data)))
})


test_that("diagnostic compositions preserve every layout branch and child geometry", {
  base = ggplot2::ggplot(mtcars,ggplot2::aes(wt,mpg)) + ggplot2::geom_point()
  children = lapply(c("histogram","residual-dependent","spread-level","model"),
    function(title)base+ggplot2::labs(title=title,x="Weight",y="Mileage"))
  for(numeric in c(TRUE,FALSE)) for(single in c(TRUE,FALSE)) {
    terms = if(single) "a" else c("a","b")
    numbers = if(numeric) "x" else character()
    residual = arrange.plot(children[[1]],children[[2]],children[[3]],children[[4]],"residuals",terms,numbers)
    all = arrange.plot(children[[1]],children[[2]],children[[3]],children[[4]],"all",terms,numbers)
    expect_s3_class(residual,"patchwork");expect_s3_class(residual,"flexplot")
    expect_s3_class(all,"patchwork")
    expect_identical(all$patches$layout$heights,if(single) if(numeric)c(.5,.5) else c(.6,.4) else c(.7,.3))
    if(numeric) {
      expect_identical(residual[[1]][[1]]$labels$title,"histogram")
      expect_identical(residual[[1]][[2]]$labels$title,"residual-dependent")
      expect_s3_class(residual[[2]][[1]],"spacer")
      expect_identical(residual[[2]][[2]]$labels$title,"spread-level")
      expect_s3_class(residual[[2]][[3]],"spacer")
      expect_equal(residual[[2]]$patches$layout$widths,c(.25,.5,.25))
    } else {
      expect_identical(residual[[1]]$labels$title,"histogram")
      expect_identical(residual[[2]]$labels$title,"spread-level")
    }
    expect_no_warning(patchwork::patchworkGrob(residual))
    expect_no_warning(patchwork::patchworkGrob(all))
  }
  expect_identical(arrange.plot(children[[1]],children[[2]],children[[3]],children[[4]],"model","x","x")$labels$title,"model")
})

test_that("patchwork output prints saves nests and preserves child labels under canvas styling", {
  model=lm(mpg~wt,data=mtcars)
  p=visualize(model,plot="residuals")
  expect_s3_class(p,"patchwork")
  styled=p+patchwork::plot_annotation(title="Diagnostics",theme=ggplot2::theme(plot.background=ggplot2::element_rect(fill="white")))
  expect_identical(styled[[1]][[1]]$labels,p[[1]][[1]]$labels)
  expect_identical(styled[[2]][[2]]$labels,p[[2]][[2]]$labels)
  expect_no_warning(print(styled))
  nested=patchwork::wrap_plots(styled,styled,ncol=2)
  expect_no_warning(patchwork::patchworkGrob(nested))
  for(ext in c("png","pdf")) {
    file=tempfile(fileext=paste0(".",ext));on.exit(unlink(file),add=TRUE)
    expect_no_warning(ggplot2::ggsave(file,plot=nested,width=12,height=6))
    expect_gt(file.info(file)$size,1000)
  }
  expect_equal(ggplot2::ggplot_build(styled[[1]][[1]])$data,ggplot2::ggplot_build(p[[1]][[1]])$data)
})

test_that("GLM supplied-formula model composition retains its relative widths and both titles", {
  model=glm(mpg~wt+hp,data=mtcars)
  expect_warning(p <- visualize(model,plot="model",formula=mpg~wt+hp),
    "Some of the model\'s predicted values are beyond the range of the original y-values",fixed=TRUE)
  expect_s3_class(p,"patchwork")
  expect_equal(p$patches$layout$widths,c(.6,.4))
  expect_identical(p[[1]]$labels$title,"Analysis Plot")
  expect_identical(p[[2]]$labels$title,"Added Variable Plot")
  expect_no_warning(patchwork::patchworkGrob(p))
})


test_that("retained LM side-by-side branches compose both original panels", {
  # Existing branches inspect a free 'terms' symbol; bind its declared branch state
  # without changing production formula selection or broadening this migration.
  original=get("visualize.lm",asNamespace("flexplot"))
  plot=ggplot2::ggplot(mtcars,ggplot2::aes(wt,mpg))+ggplot2::geom_point()
  method=original
  environment(method)=list2env(list(terms=c("wt","hp"),f=mpg~wt+hp,
    compare_fits=function(...)plot,added.plot=function(...)plot),parent=environment(original))
  model=lm(mpg~wt+hp,data=mtcars)
  for(formula in list(NULL,mpg~wt+hp)) {
    p=method(model,plot="model",formula=formula)
    expect_s3_class(p,"patchwork")
    expect_equal(p$patches$layout$widths,c(.6,.4))
    expect_identical(p[[1]]$labels$title,"Analysis Plot")
    expect_identical(p[[2]]$labels$title,"Added Variable Plot")
    expect_no_warning(patchwork::patchworkGrob(p))
  }
})
