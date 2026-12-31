#' Visualize a fitted GLM model 
#'
#' Visualize a fitted GLM model, with special handling for logistic regression
#' @param object a glm object
#' @param plot what should be plotted? Residuals? Model plot? All of them?
#' @param formula A flexplot-style formula
#' @param plots.as.list Should the plots be returned as a list? Defaults to FALSE.
#' @param n_bins Number of bins for logistic regression overlay (when applicable)
#' @param overlay_type Type of overlay for logistic regression ("dot" or "bar")
#' @param ... Other arguments passed to flexplot
#' @return a plot containing a visual of the chosen model
#' @export
visualize.glm = function(object, plot=c("all", "residuals", "model"), formula = NULL, plots.as.list=FALSE, n_bins=10, overlay_type="dot", ...){

  plot = match.arg(plot, c("all", "residuals", "model"))
  
  d = object$model
  data = object$model
  variables = all.vars(formula(object))
  outcome = variables[1]
  predictors = variables[-1]
  
  # Check if this is a binomial GLM (logistic regression)
  is_logistic = object$family$family == "binomial"
  
  ## see if all predictors are categorical
  dv_is_factor = check.non.number(data[,outcome])
  all_ivs_factors = all(variable_types(predictors, data)$characters)
  if (dv_is_factor & all_ivs_factors & !is_logistic) {
    stop(gettext("Well, darn. You've found a limitation of flexplot. Flexplot cannot use visualize when\n         all your variables are categorical. Sorry!"), domain=NA)
  }
  
  #### use flexplot to visualize a model
  if ((plot=="all" | plot == "model" ) & is.null(formula)){
    
    #### generate formula as best we can
    #### get dataset
    
    #### now decide where things go
    if (length(predictors)>4){
      message(gettext("Note: to visualize more than four variables, I'm going to do an 'added variable plot.'"), domain=NA)
      
      f = object$call[[2]]
      if (is_logistic) {
        # For logistic regression with many predictors, still use added variable plot
        # but may need special handling for residuals
        step3 = added.plot(f, data=d, ...) + labs(title=gettext("Analysis Plot"))
      } else {
        step3 = added.plot(f, data=d, ...) + labs(title=gettext("Analysis Plot"))
      }
      class(step3) <- c("flexplot", class(step3))
      return(step3)
    } else {
      
      f = make_flexplot_formula(predictors, outcome, data)
      
      if (is_logistic) {
        step3 = visualize_binomial_model(object, f, data, n_bins, overlay_type, ...)
        step3 = step3 + labs(title=gettext("Logistic Regression Analysis"))
      } else {
        # Use existing compare.fits for other GLM families
        step3 = compare_fits(f, data=data, model1=object, ...) + labs(title=gettext("Analysis Plot"))
      }
      
      ### if they have more than two variables, also include a added variable plot
      # if (length(predictors)>1){
      #   if (is_logistic) {
      #     # For logistic, added variable plot might need special residual handling
      #     step3b = added.plot(f, data=d, ...)+ labs(title="Added Variable Plot")
      #   } else {
      #     step3b = added.plot(f, data=d, ...)+ labs(title="Added Variable Plot")
      #   }
      #   step3 = patchwork::wrap_plots(step3, step3b, ncol=2, widths=c(.6, .4))
      # }
    }
    
  } else if (plot=="all" | plot=="model"){
    if (is_logistic) {
      step3 = visualize_binomial_model(object, formula, data, n_bins, overlay_type, ...)
      step3 = step3 + labs(title=gettext("Logistic Regression Analysis"))
    } else {
      step3 = compare_fits(formula, data=data, model1=object, ...) + labs(title=gettext("Analysis Plot"))
    }
    
    ### if they have more than two variables, also include a added variable plot
    if (length(predictors)>1){
      step3b = added.plot(formula, data=d, ...)+ labs(title=gettext("Added Variable Plot"))
      step3 = patchwork::wrap_plots(step3, step3b, ncol=2, widths=c(.6, .4))
    }		
  }
  
  if (plot=="residuals"){
    if (is_logistic) {
      # Create logistic-specific residual plots using binned residuals
      res.plots = logistic_residual_plots(d, object, n_bins = n_bins, ...)
    } else {
      # Use existing residual plots for other GLM families
      res.plots = residual.plots(d, object, ...)
    }
    
    p = arrange.plot(histo=res.plots$histo, res.dep=res.plots$res.dep, sl=res.plots$sl, step3=NULL, plot=plot, terms=res.plots$terms, numbers=res.plots$numbers)
    if (plots.as.list){
      list(histo=res.plots$histo, res.dep=res.plots$res.dep, sl=res.plots$sl)
    } else {
      return(p)
    }
  } else if (plot=="model"){
    return(step3)
  } else {
    if (is_logistic) {
      res.plots = logistic_residual_plots(d, object, n_bins = n_bins, ...)
    } else {
      res.plots = residual.plots(d, object, ...)
    }
    p = arrange.plot(res.plots$histo, res.plots$res.dep, res.plots$sl, step3, plot, res.plots$terms, res.plots$numbers)
    return(p)
  }
}

#' Create residual plots for logistic regression models
#'
#' Creates a set of residual plots specifically designed for logistic regression,
#' using binned residuals instead of raw residuals which are not meaningful for binary outcomes.
#' @param data The model data frame
#' @param object The fitted glm object (binomial family)
#' @param n_bins Number of bins for creating binned residuals
#' @param plot_type Optional component name, such as \code{"histo"},
#'   \code{"res.dep"}, or \code{"sl"}. If \code{NULL}, return the complete list.
#' @param ... Additional arguments
#' @return A list containing histogram, residual dependence plot, and scale-location plot components
#' @details This function creates binned residuals by:
#' \itemize{
#'   \item Binning observations based on fitted probabilities
#'   \item Computing observed proportions within each bin
#'   \item Calculating residuals as observed - fitted proportions
#' }
#' @export
logistic_residual_plots = function(data, object, n_bins = 10, plot_type = NULL,...) {
  
  # Extract basic info
  variables = all.vars(formula(object))
  outcome = variables[1]
  predictors = variables[-1]
  
  # Get the fitted values (on logit scale)
  x_vals = predict(object, type = "link")
  
  # Convert outcome to 0/1 if factor
  if (is.factor(data[[outcome]])) {
    observed = as.numeric(data[[outcome]]) - 1  # Convert factor to 0/1
  } else {
    observed = as.numeric(data[[outcome]]) # Convert to 0/1 if factor
  }
  
  # Create bins based on X-axis predictor (same as logistic_overlay does)
  bin_info = calculate_bins_for_logistic_overlay(x_vals, n_bins)
  bin_breaks = bin_info$bin_breaks
  bin_centers = bin_info$bin_centers
  
  # Assign observations to bins based on X predictor
  data$bin = cut(x_vals, breaks = bin_breaks, include.lowest = TRUE)
  data$x_vals = x_vals
  data$observed = observed
  
  
  # Calculate observed proportions within each X bin
  binned_data = data %>%
    group_by(bin) %>%
    summarise(
      x_center = mean(x_vals, na.rm = TRUE),         # X location of bin
      observed_prop = mean(observed, na.rm = TRUE),  # Observed proportion in bin
      n_obs = n(),
      .groups = 'drop'
    ) %>%
    # correct probabilities for 100%/0%
    mutate(p_c = pmax(0.5/n_obs, 
                              pmin((n_obs - 0.5)/n_obs, 
                                   observed_prop))) %>% 
    # convert observed probabilities to observed logits
    mutate(observed_logit = log(p_c/(1-p_c))) %>%
    # Calculate residuals: observed - fitted at each X location
    mutate(
      residual = observed_logit - x_center,
      abs_residual = abs(residual)
    ) %>%
    # Remove empty bins
    tidyr::drop_na(residual)
  
  # 1. Histogram of binned residuals (equivalent to residual histogram)
  histo = flexplot(residual~1, data=binned_data) +
    labs(title=gettext("Distribution of Binned Residuals"), x=gettext("Binned Residuals (Logit Scale)"), y=gettext("Count")) +
    theme_bw()
  
  # 2. Residual dependence plot (binned residuals vs fitted)
  res.dep = flexplot(residual~x_center, data=binned_data) +
    labs(title=gettext("Binned Residuals vs Fitted Values"), x=gettext("Fitted (Logit Scale)"), y=gettext("Binned Residuals (Logit Scale)")) +
    theme_bw()
  
  # 3. Scale-location plot (sqrt of absolute binned residuals vs fitted)
  sl = flexplot(abs_residual~x_center, data=binned_data) +
    labs(title=gettext("Absolute Binned Residuals vs Fitted Values"), x=gettext("Fitted (Logit Scale)"), y=gettext("Absolute Binned Residuals (Logit Scale)")) +
    theme_bw()
  
  # Calculate terms and numbers (similar to what residual.plots might return)
  terms = length(predictors)
  numbers = list(
    n_bins = n_bins,
    n_obs = nrow(data),
    mean_residual = mean(binned_data$residual, na.rm = TRUE),
    sd_residual = sd(binned_data$residual, na.rm = TRUE)
  )
  
  # Return list in same format as residual.plots
  return_list = list(
    histo = histo,
    res.dep = res.dep, 
    sl = sl,
    terms = terms,
    numbers = numbers,
    binned_data = binned_data  # Extra component that might be useful
  )
  if (is.null(plot_type)) {
    return(return_list)
  } else {
    return_list[[plot_type]]
  }
  
  
}
