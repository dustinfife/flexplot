resolve_binned_var = function(var, data, return.name=FALSE) {

  binned_name = paste0(var, "_binned")
  
  # Return binned name if it's in the original dataset
  if (binned_name %in% names(data)) return(binned_name)
  
  # Return unbinned name if it's in the dataset
  if (return.name & var %in% names(data)) return(var)
  if (!return.name & var %in% names(data)) return(NA)
  
  stop(gettextf("Could not resolve '%1$s' or '%2$s' in the dataset.", var, binned_name), domain=NA)
}

create_prediction_grid = function(all_model_vars, data, resolution=100) {
  var_levels = all_model_vars %>% 
    purrr::map(~ return_ranges_or_unique(.x, data=data, resolution=resolution)) %>%
    purrr::set_names(all_model_vars)
  grid = expand.grid(var_levels)
  return(grid)
}

return_ranges_or_unique = function(var, data, means=NULL, resolution=100) {
  
  if (length(var) == 1){
    ## if it's not numeric, return unique values
    if (!is.numeric(data[[var]])) return(unique(data[[var]]))
    
    # otherwise span the range of the variable
    rng = range(data[[var]], na.rm = TRUE)
    return(seq(rng[1], rng[2], length.out = resolution))
  }
  
  binned_name   = names(var)[1]
  unbinned_name = gsub("_binned", "", binned_name)
  
  # compute mean within category
  mean_within_bin = data %>%
    group_by(!!sym(binned_name)) %>%
    summarize(across(!!sym(unbinned_name), mean))
  
  return(mean_within_bin[[unbinned_name]])
  
  

}


compute_logistic_threshold = function(row, x_var, model) {
  
  coefs = coef(model)
  terms_obj = delete.response(terms(model))
  
model
  row[[x_var]] = 0
  row0 = model.frame(terms_obj, data = row, na.action = na.pass)
  mm0 = model.matrix(terms_obj, row0)
  
  row[[x_var]] = 1
  row1 = model.frame(terms_obj, data = row, na.action = na.pass)
  mm1 = model.matrix(terms_obj, row1)
  
  # Compute the shift in linear predictor from changing x
  A = as.numeric(mm0 %*% coefs)
  B = as.numeric((mm1 - mm0) %*% coefs)
  
  
  if (B == 0) return(NA_real_)
  return(-A / B)
}

#' Build group ID from binned variables
#'
#' Creates a unique group ID column by combining binned versions of grouping and panel variables.
#'
#' @param grid Data frame of predicted values
#' @param group_var The grouping variable (e.g., color in plot)
#' @param panel_vars Character vector of paneling variables (facet_wrap/grid)
#' @return A character vector of group IDs
build_group_id = function(grid, group_var = NULL, panel_vars = character()) {
  group_id_vars = character()

  
  # group together all "binned" variables
  if (!is.null(group_var)) group_id_vars = c(group_id_vars, group_var)
  if (length(panel_vars) > 0) group_id_vars = c(group_id_vars, panel_vars)
  
  
  if (length(group_id_vars) == 0) return(rep("all", nrow(grid)))
  if (length(group_id_vars) == 1) return(factor(grid[[group_id_vars[1]]]))
  
  return(apply(grid[group_id_vars], 1, paste, collapse = "_"))
}
