flexplot_bivariate_object = function(data, outcome, axis, method="loess",
                                     se=FALSE, suppress_smooth=FALSE,
                                     alpha=.5, jitter=NULL, sample=Inf,
                                     raw.data=TRUE, plot.type="histogram") {
  
  if (is.null(jitter) && identical(method, "logistic")) jitter = c(0, .05)
  jitter = if (is.null(jitter)) c(0, 0) else match_jitter_categorical(jitter)
  points_data = sample.subset(sample, data)
  
  # separate the axes
  x = axis[1]
  group = if (length(axis) > 1) axis[2] else NULL
  
  # construct the mapping
  mapping = ggplot2::aes(
    x=.data[[x]],
    y=.data[[outcome]]
  )
  
  if (!is.null(group)) {
    mapping = ggplot2::aes(
      x=.data[[x]],
      y=.data[[outcome]],
      color=.data[[group]],
      group=.data[[group]]
    )
    original_group = sub("_binned$", "", group)
    binned_numeric = !identical(original_group, group) && is.numeric(data[[original_group]])
    n_groups = length(unique(data[[group]]))
    if (binned_numeric || n_groups <= 6) {
      mapping$linetype = mapping$colour
    }
    if (n_groups <= 6) mapping$shape = mapping$colour
  }
  
  p = ggplot2::ggplot(data, mapping) +
    geom_jitterd(
      data=points_data,
      alpha=raw.alph.func(raw.data, alpha),
      width=jitter[1],
      height=jitter[2]
    )
  
  if (identical(plot.type, "line")) {
    p = p + ggplot2::geom_line(data=points_data)
  } else if (!suppress_smooth) {
    p = p + flexplot_smooth_layer(data, outcome, method, se)
  }

  if (!is.null(mapping$shape)) {
    # Train all group aesthetics in full-data order, even when points are sampled.
    group_levels = if (is.factor(data[[group]])) {
      levels(droplevels(data[[group]]))
    } else {
      sort(unique(data[[group]]))
    }
    colour_scale = if (is.ordered(data[[group]])) {
      ggplot2::scale_colour_ordinal(limits=group_levels)
    } else {
      ggplot2::scale_colour_discrete(limits=group_levels)
    }
    p = p + colour_scale +
      ggplot2::scale_shape_discrete(limits=group_levels) +
      ggplot2::scale_linetype_discrete(limits=group_levels)
  }
  
  p + ggplot2::theme_bw() +
    ggplot2::theme(text=ggplot2::element_text(size=14))
}

flexplot_logistic_layer = function(data, outcome, se) {
  
  if (length(unique(stats::na.omit(data[[outcome]]))) != 2) {
    stop(gettext("To fit a logistic curve, the outcome must have exactly two levels."), domain=NA)
  }
  
  return(ggplot2::geom_smooth(
    method=stats::glm,
    method.args=list(family=stats::binomial()),
    formula=y~x,
    se=se
  ))
}


flexplot_smooth_layer = function(data, outcome, method, se) {
  
  if (identical(method, "logistic")) {
    if (length(unique(stats::na.omit(data[[outcome]]))) != 2) {
      stop(gettext("To fit a logistic curve, you must have only two levels of your outcome variable."), domain=NA)
    }
    
    return(return(flexplot_logistic_layer(data, outcome, se)))
  }
  
  if (is.character(method) && method %in% c("poisson", "Gamma")) {
    return(ggplot2::geom_smooth(
      method=stats::glm, method.args=list(family=if (method=="poisson") stats::poisson() else stats::Gamma()),
      se=se, formula=y~x
    ))
  }
  
  if (is.character(method) && method %in% c("polynomial", "quadratic", "cubic")) {
    degree = if (identical(method, "cubic")) 3 else 2
    smooth_formula = if (degree == 3) {
      y ~ poly(x, 3, raw=TRUE)
    } else {
      y ~ poly(x, 2, raw=TRUE)
    }
    
    return(ggplot2::stat_smooth(
      method=stats::lm, se=se, formula=smooth_formula
    ))
  }
  
  smooth_method = flexplot_smoothing_function(method, parent.frame())
  
  ggplot2::geom_smooth(
    method=smooth_method, se=se, formula=y~x
  )
}


# Resolve caller-supplied names while their lexical environment is available.
# Keep semantic aliases as strings for outcome coding and polynomial formula choice.
flexplot_method_specification = function(method, envir) {
  if (is.null(method) || is.function(method)) return(method)
  if (!is.character(method) || length(method)!=1L || is.na(method) || !nzchar(method))
    stop(gettext("method must be a fitting function or a single fitting-method name."), call.=FALSE, domain=NA)
  if (method %in% c("loess","lm","rlm","glm","logistic","poisson","Gamma",
                    "polynomial","quadratic","cubic")) return(method)
  fitter = get0(method,envir=envir,mode="function",inherits=TRUE)
  if (is.null(fitter)) stop(gettextf("Unknown fitting method: %s", method), call.=FALSE, domain=NA)
  fitter
}

# Passing a function prevents ggplot2's later lookup from depending on attached packages.
flexplot_smoothing_function = function(method, envir) {
  if (is.function(method)) return(method)
  switch(method,loess=stats::loess,lm=stats::lm,rlm=MASS::rlm,glm=stats::glm,
    flexplot_method_specification(method,envir))
}
