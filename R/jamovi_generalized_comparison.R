# GLM comparison is separate from the Linear Model adapter's F-test and R-squared.
jamovi_glm_generalized_comparison = function(options, data) {
  formulas = lapply(seq_len(2L), function(i) tryCatch(
    if (i == 1L) jamovi_glm_generalized_formula(options, data) else
      jamovi_glm_generalized_formula(options, data, options$comparisonTerms, options$comparisonQuadratic),
    error=function(error) stop(gettextf("Model %1$s specification: %2$s", i, conditionMessage(error)), call.=FALSE, domain=NA)))
  family_name = jamovi_glm_family(options,data)
  variables = unique(unlist(lapply(formulas, all.vars)))
  common = stats::complete.cases(data[, variables, drop=FALSE])
  additional = vapply(formulas,function(formula)
    sum(stats::complete.cases(data[,all.vars(formula),drop=FALSE]) & !common),integer(1))
  eligible = data[common, , drop=FALSE]
  if (!nrow(eligible)) stop("No complete observations are available for both models.", call.=FALSE)
  primary = tryCatch(jamovi_glm_generalized_fit(options, eligible, formulas[[1]],family_name=family_name),
    error=function(error) stop(gettextf("Model 1: %s", conditionMessage(error)), call.=FALSE, domain=NA))
  secondary = tryCatch(jamovi_glm_generalized_fit(options, eligible, formulas[[2]],family_name=family_name),
    error=function(error) stop(gettextf("Model 2: %s", conditionMessage(error)), call.=FALSE, domain=NA))
  # Fit helpers receive the common sample; reporting refers to the original input.
  primary$omitted = nrow(data)-nrow(primary$data)
  model1 = primary$model
  model2 = secondary$model
  # A stale saved plot role must not discard either fit or their statistics.
  layout = tryCatch(jamovi_comparison_layout(list(model1, model2), primary$data,
    options$comparisonX, options$comparisonPanels), error=identity)
  plot_error = if (inherits(layout,"error")) conditionMessage(layout) else NULL
  if (!is.null(plot_error)) layout = NULL
  # model.comparison supplies the established AIC/BIC/Bayes-factor presentation.
  comparison = model.comparison(model1, model2)
  # Test nesting in the fitted design space, including categorical contrasts.
  models = list(model1, model2)
  ranks = vapply(models, function(model) model$rank, integer(1))
  full = which.max(ranks)
  reduced = 3L-full
  matrix_full = stats::model.matrix(models[[full]])
  matrix_reduced = stats::model.matrix(models[[reduced]])
  nested = diff(range(ranks)) > 0L &&
    qr(cbind(matrix_full, matrix_reduced))$rank == ranks[full]
  lr = df = p = NA_real_
  if (nested) {
    likelihoods = lapply(models, stats::logLik)
    df = attr(likelihoods[[full]], "df")-attr(likelihoods[[reduced]], "df")
    lr = 2*as.numeric(likelihoods[[full]]-likelihoods[[reduced]])
    if (df > 0 && is.finite(lr) && lr >= -1e-8) {
      lr = max(0, lr)
      p = stats::pchisq(lr, df=df, lower.tail=FALSE)
    }
  }
  list(model1=model1, model2=model2, primary=primary, data=primary$data,
    formula=layout, plotError=plot_error, statistics=comparison$statistics, lr=lr, df=df, p=p,
    additionalExcluded=additional, warnings=unique(c(primary$warnings, secondary$warnings)))
}

jamovi_glm_generalized_comparison_table = function(table, state, includeP=FALSE) {
  jamovi_result_clear(table)
  table$getColumn("p")$setVisible(includeP)
  for (i in seq_len(2L)) {
    row = list(model=paste("Model", i), n=stats::nobs(state[[paste0("model", i)]]))
    for (name in c("aic", "bic", "bayes.factor")) {
      value = as.numeric(state$statistics[i, name])
      if (is.finite(value)) row[[name]] = value
    }
    if (i == 1L && is.finite(state$p)) {
      row$lr = state$lr
      row$df = state$df
      row$p = state$p
    }
    table$addRow(rowKey=i, values=row)
  }
  test_note = if (is.finite(state$p)) "Likelihood-ratio test; asymptotic chi-square reference." else
    jamovi_comparison_unavailable(state$model1,state$model2,"Likelihood-ratio test",state)
  if (inherits(state$model1, "negbin")) test_note = paste(test_note, "Size estimated separately per model.")
  jamovi_table_column_notes(table,
    c(n="N",bayes.factor="BIC Bayes factor",lr="Likelihood ratio",df="df",p="p"),
    list(population=jamovi_lm_sample_note(state),bayes=jamovi_bayes_note(),test=if(includeP) test_note else NULL),
    list(population="n",bayes="bayes.factor",test=c("lr","df","p")))
}

# GLM-only presentation: retain data, scales and model legend mappings.
jamovi_glm_comparison_emphasis = function(plot) {
  for (layer in plot$layers) {
    if (!is.data.frame(layer$data) || !all(c("prediction","model") %in% names(layer$data))) next
    if (inherits(layer$geom,"GeomLine")) layer$aes_params$linewidth = 1.2
    if (inherits(layer$geom,"GeomRibbon")) layer$aes_params$alpha = .13
  }
  plot
}

jamovi_glm_generalized_comparison_plot = function(state, se=TRUE, style="auto", scale="probability") {
  if (!is.null(state$plotError)) stop(state$plotError,call.=FALSE,domain=NA)
  model1 = state$model1
  model2 = state$model2
  x = flexplot_axis_given(state$formula)$axis[1]
  display = jamovi_glm_visualization(state$data, x, model1$family$family == "binomial", style, scale)
  overlay = display$overlay
  logit = model1$family$family == "binomial" && display$scale == "logit"
  plot = compare_fits(state$formula, state$data, model1=model1, model2=model2,
    pred.type="response", report.se=se, raw.data=!overlay)
  if (se) {
    # Reuse the single-model link-scale intervals with each model's own df.
    prediction_layers = plot$layers
    for (i in seq_len(2L)) {
      for (layer in prediction_layers) {
        if (!is.data.frame(layer$data) || !all(c("prediction", "model") %in% names(layer$data))) next
        rows = startsWith(as.character(layer$data$model), paste0("model", i, " ("))
        if (!any(rows)) next
        interval_plot = plot
        interval_plot$layers = list(ggplot2::ggproto(NULL, layer, data=layer$data[rows, , drop=FALSE]))
        interval_plot = jamovi_model_intervals(interval_plot, model=state[[paste0("model", i)]])
        if (length(interval_plot$layers) > 1L) plot = plot + interval_plot$layers[[2]]
      }
    }
  }
  plot = jamovi_glm_comparison_emphasis(jamovi_comparison_style(plot)) +
    ggplot2::labs(title="Model Comparison Visualization")
  if (!overlay) return(plot)
  summary = convert_formula_to_logistic_bins(state$formula, plot$data, n_bins=10)$summary_data
  if (logit) {
    plot = jamovi_glm_logit_display(plot,all.vars(state$formula)[1])
    corrected = pmax(.5/summary$count,pmin((summary$count-.5)/summary$count,summary$proportion))
    summary$proportion = stats::qlogis(corrected)
    for (aesthetic in c("colour","linetype")) {
      scale_object = plot$scales$get_scales(aesthetic)
      if (!is.null(scale_object)) scale_object$name = "Model (logit scale)"
    }
  }
  add_logistic_overlay_layers(plot, summary, "dot", if(logit) "logit" else "probability")
}
