formula_functions = function(formula, data) {
  
  if (is.null(data)) return(list(data=data, formula=formula))
  
  result = rewrite_formula_function(formula, data, environment(formula))
  
  return(list(data=result$data, formula=result$expr))
}

rewrite_formula_function = function(expr, data, formula_env) {
  
  operators = c("~", "|", "+", "-", "*", "/", ":", "^", "%in%", "(")
  
  if (!is.call(expr)) {
    return(list(expr=expr, data=data))
  }
  
  function_name = as.character(expr[[1]])[1]
  
  # Traverse operators without evaluating them
  if (function_name %in% operators) {
    for (i in seq.int(2, length(expr))) {
      result = rewrite_formula_function(expr[[i]], data, formula_env)
      expr[[i]] = result$expr
      data = result$data
    }
    
    return(list(expr=expr, data=data))
  }
  
  variable_names = all.vars(expr)
  
  if (length(variable_names) != 1 ||
      !variable_names %in% names(data)) {
    return(list(expr=expr, data=data))
  }
  
  value = eval(expr, envir=data, enclos=formula_env)
  
  if (length(value) != nrow(data)) {
    stop(gettext("Formula transformation must return one value per data row."), domain=NA)
  }
  
  data[[variable_names]] = value
  
  return(list(expr=as.name(variable_names), data=data))
}


# expect_true(length(names(flexplot_prep_variables(weight.loss~therapy.type, data=exercise_data)))==23)
# expect_true(length(flexplot_prep_variables(weight.loss~therapy.type + motivation, data=exercise_data)$variables)==3)
# this function takes all the arguments needed for the rest of the --------
# function and stores them as a list --------------------------------------
flexplot_prep_variables = function(formula, data, breaks=NULL, related=F, labels=NULL, bins=3, 
                                   jitter=NULL, suppress_smooth=F, method="loess", spread=c('quartiles', 'stdev', 'sterr'), 
                                   alpha=.99977, prediction=NULL){

  spread = match.arg(spread, c('quartiles', 'stdev', 'sterr'))
  
  variables = all.vars(formula, unique=FALSE)
  outcome = variables[1]
  predictors = variables[-1]
  
  ### extract given and axis variables
  given.axis = flexplot_axis_given(formula)
  given = given.axis$given
  axis = given.axis$axis
  flexplot_errors(variables = variables, data = data, axis=axis)
  
  #### identify which variables are numeric and which are factors
  vtypes = variable_types(predictors, data, return.names=T)
  numbers = vtypes$numbers
  categories = vtypes$characters
  if (outcome %in% categories){
    levels = length(unique(data[,outcome]))	### necessary for univariate plots
  }
  
  ### create the lists that contain the breaks
  break.me = flexplot_break_me(data, predictors, given, axis, bins)
  breaks = flexplot_create_breaks(break.me = break.me, breaks, data, labels, bins=bins)
  
  list(variables=variables, outcome=outcome, predictors=predictors, 
       given=given, axis=axis, numbers=numbers, categories=categories, 
       levels=levels, data=data, break.me=break.me, breaks=breaks, formula = formula, data = data,
       related = related, labels=labels, bins=bins, breaks=breaks, jitter=jitter, suppress_smooth=suppress_smooth,
       method = method, spread = spread, alpha = alpha, prediction = prediction)
}

#flexplot_random_names(10, data.names = c("h", "b"))
# flexplot_random_names = function(data.names=NULL, n=10) {
#   if (!is.null(data.names[1])){
#     nm = data.names[1]
#     while (nm %in% data.names) {
#       nm = paste(sample(LETTERS[1:26], size=n, replace=T), collapse="")    
#     }
#     return (nm)
#   }
#   
#   paste(sample(LETTERS[1:26], size=n, replace=T), collapse="")    
# 
# }  


### prep data for association plot
modify_association_plot_data = function(data, formula, outcome) {

  variables = all.vars(formula, unique=FALSE)
  predictors = variables[-1]
  
  ### extract given and axis variables
  given.axis = flexplot_axis_given(formula)
  given = given.axis$given
  axis = given.axis$axis
  
  # this needs to be here when using visualize (since formula is null and it will
  # say outcome and axis are not numeric (because they're null))
  if (is.na(axis[1]) | axis[1] == "1") return(data)
  if (all(is.na(data[,outcome])) | all(is.na(data[,axis]))) return(data)
  
  #maybe best to do log linear model (poisson?)
  if (!is.numeric(data[[outcome]]) & !is.numeric(data[[axis[1]]])) {
    # Aggregate the displayed conditioning categories, retaining their facet keys.
    for (variable in given[!is.na(given) & nzchar(given)]) {
      binned = paste0(variable, "_binned")
      if (!is.numeric(data[[variable]]) || !binned %in% names(data)) next
      predictors[predictors == variable] = binned
    }
    association_data = droplevels(data[,c(predictors, outcome), drop=FALSE])
    m = as.data.frame(table(association_data)); names(m)[1:(ncol(m)-1)] = c(predictors, outcome)
    # Constant margins add no information and cannot receive factor contrasts.
    varying = names(association_data)[vapply(association_data, dplyr::n_distinct, integer(1)) > 1]
    loglin = glm(make.formula("Freq", varying), data=m, family=poisson)
    predicted = predict(loglin, type="response")
    final.pred = (m$Freq - predicted)/predicted
    m$Freq = final.pred
    names(m)[names(m)=="Freq"] = "Proportion"
    # Retain ordered-factor metadata alongside the contingency-table classes.
    association_variables = c(predictors, outcome)
    attr(m, "association_ordered") = association_variables[
      vapply(data[association_variables], is.ordered, logical(1))
    ]
    return(m)
  }
  
  return(data)
}


# expect_true(is.factor(modify_univariate_data_numeric(data=data.frame(a=1:4), "1", "a")$a))
# expect_false(is.factor(modify_univariate_data_numeric(data=data.frame(a=1:5), "1", "a")$a))
# expect_false(is.factor(modify_univariate_data_numeric(data=data.frame(a=rnorm(111)), "1", "a")$a))
modify_univariate_data_numeric = function(data, axis, outcome) {
  if (axis[1] == "1" & is.numeric(data[,outcome]) & length(unique(data[,outcome]))<5){
    data[,outcome] = factor(data[,outcome], ordered=TRUE)
    return(data)
  }
  return(data)
}


# d = data.frame(group = rep(c(1,2), times=5), outcome = rnorm(10))
# modify_related_data(d, T, "group", "outcome", variables = c("group", "outcome"))
# modify_related_data(d, F, "group", "outcome", variables = c("group", "outcome"))
# d = data.frame(group = rep(c(1,2,3), times=5), outcome = rnorm(15))
# expect_error(modify_related_data(d, T, "group", "outcome", variables = c("group", "outcome")))
# d = data.frame(group = rep(c(1,2), times=5), outcome = rnorm(10), predictor = rnorm(10))
# expect_error(modify_related_data(d, T, "group", "outcome", variables = c("group", "outcome", "predictor")))
# d = data.frame(group = sample(c(1,2), size=18, replace=T, prob=c(.8, .3)), outcome = rnorm(18))
# expect_error(modify_related_data(d, T, "group", "outcome", variables = c("group", "outcome")))
modify_related_data = function(data, related, axis, outcome, variables) {
  
  if (!related) return(data)
  
  #### extract levels of the predictors
  levs = unique(data[,axis[1]])
  
  #### create difference scores
  g1 = data[data[, axis[1]]==levs[1], outcome]
  g2 = data[data[, axis[1]]==levs[2], outcome]		
  
  ### error checking
  if (length(variables)!=2) stop(gettext("Currently, the 'related' option is only available when there's a single predictor."), domain=NA)
  if (length(levs)!=2) stop(gettext("Sorry, I can only accept two levels of the grouping variable when related=T."), domain=NA)
  if (length(g1) != length(g2)) stop(gettext("Sorry, the length of the two groups are not the same. I can only create difference scores when the group sizes are identical."), domain=NA)
  
  lab = paste0("Difference (",levs[2], "-", levs[1], ')')
  data = data.frame(Difference=g2-g1)
  attr(data, "levels") = levs
  data[,variables] = NA
  return(data)
}


# expect_error(flexplot_modify_data(data=exercise_data, variables = "weight.loss"))  ### missing all variables
# expect_true(!is.tibble(flexplot_modify_data(formula = weight.loss~therapy.type, data=exercise_data %>% select(weight.loss, therapy.type))))### data as tibble
# expect_equal(flexplot_modify_data(therapy.type~gender, data=exercise_data)$Proportion[1], .12745098)  ### association plot data
# expect_error(flexplot_modify_data(weight.loss~gender + motivation, data=exercise_data, related=T))
# expect_error(flexplot_modify_data(formula = weight.loss~gender, data=exercise_data, related=T))
# expect_true(all(c("motivation_binned", "income_binned") %in% names(flexplot_modify_data(weight.loss~therapy.type + motivation | income, data=exercise_data))))
# expect_true(all(c("income_binned") %in% names(flexplot_modify_data(weight.loss~therapy.type + gender | income, data=exercise_data))))
flexplot_modify_data = function(formula = NULL, data, related = FALSE, variables = NULL, outcome = NULL, method = NULL, 
                                axis = NULL, given=NULL, labels = NULL, bins = NULL, breaks=NULL, break.me=NULL, 
                                spread=c('quartiles', 'stdev', 'sterr'), pred.data=FALSE, use_magnet = FALSE){
  
  if (is.null(data)) return(data) 

  # make all variables into objects from the formula
  # (I believe this is only to make it easier to test, so I don't have to provide so many objects)
  if (!is.null(formula) & is.null(variables)) {
    prep_vars = flexplot_prep_variables(formula, data=data)
    variables = prep_vars$variables; outcome = prep_vars$outcome; axis = prep_vars$axis; given = prep_vars$given
    break.me = prep_vars$break.me; breaks = prep_vars$breaks; predictors = prep_vars$predictors; spread = prep_vars$spread
  }
  
  if (pred.data) {
    outcome = "prediction"
    variables[1] = "prediction"
    data[,"model"] = factor(data[["model"]])
  }
  
  ### remove missing values
  data = flexplot_delete_na(data, variables)

  ### convert variables with < 5 categories to ordered factors
  data = flexplot_convert_to_categorical(data, axis, pred.data)

  ### prevent univariates from binning numeric variables with <5 levels
  data = modify_univariate_data_numeric(data=data, axis=axis, outcome=outcome)
  
  # prepare data for related test
  data = modify_related_data(data=data, related=related, axis=axis, outcome=outcome, variables=variables)
  
  data = bin_variables(data=data, bins=bins, labels=labels, break.me=break.me, breaks=breaks)
  
  # Identify the appropriate method
  method = identify_method(data, outcome, axis, method, use_magnet = use_magnet)
  
  if (use_magnet) {
    # Convert binary outcome to 0/1
    data = factor.to.logistic(
      data,
      outcome,
      method = "logistic"
    )
    
  } else {
    
    # Preserve existing association-plot processing
    data = modify_association_plot_data(
      data = data,
      formula = formula,
      outcome = outcome
    )
    
    data = factor.to.logistic(
      data,
      outcome,
      method = method
    )
  }
  
  #### reorder axis 1 it's not already ordered
  if(axis[1] != "1"){
    #### order by medians for numeric outcomes
    if (!is.numeric(data[,axis[1]]) & is.numeric(data[,outcome]) & !is.ordered(data[, axis[1]]) & !related){
      if (spread[1]=="quartiles"){ fn = "median"} else {fn = "mean"}
      ord = aggregate(data[,outcome]~data[, axis[1]], FUN=fn, na.rm=T)
      ord = ord[order(ord[,2], decreasing=T),]
      data[,axis[1]] = factor(data[, axis[1]], levels=ord[,1])
    }
    #### order by frequency for categorical outcomes
  } else if (!is.numeric(data[,outcome]) & !is.ordered(data[,outcome])){
    sizes = table(data[,outcome])
    ord = order(sizes, decreasing = T)
    data[,outcome] = factor(data[, outcome], levels=names(sizes)[ord])
  }

  ### reorder levels of given 2
  if (length(given)>1){ 
      ### for categorical variables, they're not binned, so we have to include the option where they're not
      variable = given[2]
      binned = paste0(variable, "_binned")
      if (binned %in% names(data) &&
          (!variable %in% names(data) ||
             (is.numeric(data[[variable]]) && length(unique(data[[variable]])) > bins))) {
        data[[binned]] = forcats::fct_rev(data[[binned]])
      }
  }
  return(data)
  
  
}


# expect_error(flexplot_errors("hello", exercise_data, method="logistic", axis="hello"))
# expect_error(flexplot_errors(c("weight.loss", "therapy.type"), exercise_data, method="logistic", axis="hello"))
# expect_error(flexplot_errors(c("gender", "therapy.type"), exercise_data, method="logistic", axis="therapy.type"))
# expect_error(flexplot_errors(c("weight.loss", "therapy.type"), NULL, method="logistic", axis="hello"))
flexplot_errors = function(variables, data, axis){
  
  if (is.null(data)){
    stop(gettext("Howdy! Looks like you forgot to include a dataset! Kinda hard to plot something with no data. Or so I've heard. What do I know? I'm just a computer. "), domain=NA)
  }
  
  if (any(duplicated(variables))){
    dup = variables[duplicated(variables)]
    stop(paste0(gettextf("You know what? It seems you have, my dear user, tried using a variable more than once (specifically, %s). That's not something I can do! \n\nBut we can still be friends", dup), collapse=""), domain=NA)
  }
  
  if (!all(variables %in% names(data))){
    not.there = variables[which(!(variables %in% names(data)))]
    stop(gettextf("Ru oh! Somebody done made a mistake! Looks like you either spelled something wrong, or included a variable not in your dataset! Have you considered spellcheck? (Oh, btw, it was the variable(s) %s that caused a problem", paste0(not.there, collapse=",")), domain=NA)
  }

}

check_error_for_logistic = function(variables, data, method, axis,
                                    use_magnet=FALSE) {
  
  if (!identical(method, "logistic") || length(variables) < 2) {
    return(NULL)
  }
  
  if (use_magnet) return(NULL)
  
  if (is.numeric(data[[axis[1]]]) || is.ordered(data[[axis[1]]])) return(NULL)
  
  stop(gettext("Logistic regression with a categorical predictor requires a magnet plot."), domain=NA)
}

prepare_magnet_data = function(data, outcome, axis, given = NA) {
  
  xvar = axis[1]
  data = data[!is.na(data[[outcome]]), , drop=FALSE]
  # Group by x, optional second axis, and facet variables
  groups = unique(c(axis, given))
  groups = groups[!is.na(groups) & nzchar(groups)]
  
  # Use existing 0/1 outcome coding
  if (!all(stats::na.omit(data[[outcome]]) %in% c(0, 1))) {
    stop(gettext("Magnet plots require an outcome coded 0/1."), domain=NA)
  }
  
  data = data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::mutate(
      n_total = dplyr::n(),
      n_0 = sum(.data[[outcome]] == 0),
      n_1 = sum(.data[[outcome]] == 1)
    ) |>
    dplyr::ungroup()
  
  # Scale relative to the largest group
  max_n = max(data$n_total, na.rm=TRUE)
  
  data = data |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(groups, outcome)))
    ) |>
    dplyr::mutate(stack_pos = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      y_scaled = dplyr::if_else(
        .data[[outcome]] == 0,
        (stack_pos - 0.5) / (2 * max_n),
        1 - (stack_pos - 0.5) / (2 * max_n)
      )
    )
  
  return(data)
}


  #### this function figures out which variables need to be binned
#expect_identical(flexplot_break_me(exercise_data, c("muscle.gain", "income"), given="income"), "income")
#expect_identical(flexplot_break_me(exercise_data, c("weight.loss", "income"), given="income"), "income")
#expect_equal(length(flexplot_break_me(exercise_data, c("weight.loss", "income"), given=NULL)), 0)
#expect_equal(length(flexplot_break_me(exercise_data, c("weight.loss", "income", "weight.loss", "motivation", "therapy.type"), given=c("weight.loss", "motivation"))), 2)
flexplot_break_me = function(data, predictors, given, axis, bins){

  ### without this line of code, there's an error for those situations where there is no second axis
  if (length(axis)<2){
    second.axis = NA
  } else {
    second.axis = axis[2]
  }
  
  ### with a ~1 as axis one, I need to add an if statement
  if (axis[1] != "1") non.axis.one = predictors[-1] else non.axis.one = predictors
  #### get the breaks for the needed variables (remove axis 1 because it's the axis and thus will never be binned)
  #### also, lapply fails when there's just one additional predictor, hence the if statement
  
  if (length(predictors)>2){
    # for when there's a numeric variable less than the number of bins, do NOT bin it!
    is_numeric = unlist(lapply(data[,non.axis.one], function(x) {is.numeric(x) & length(unique(x))>bins}))
    is.given   = (non.axis.one %in% given) | (second.axis %in% non.axis.one)
    break.me = non.axis.one[is_numeric & is.given]	
  } else {
    
    break.me = non.axis.one[is.numeric(data[,non.axis.one]) & length(unique(data[,non.axis.one]))>bins & ((non.axis.one %in% given) | (second.axis %in% non.axis.one))]	
  }
  
  # drop those break.me's that have the same number of levels as bins
  num_unique = apply(data[,break.me, drop=FALSE], 2, function(x) length(unique(x)))
  remove_these = which(num_unique<=bins)
  if (length(remove_these)>0) break.me = break.me[-remove_these]

  #if (length(break.me)==0) break.me = NA
  return(break.me)
}


#flexplot_create_breaks(c("weight.loss", "motivation"), breaks=NULL, data, labels=NULL)
#flexplot_create_breaks(c("weight.loss", "motivation"), breaks=list(weight.loss=c(30, 70)), data, labels=NULL)
#flexplot_create_breaks(NULL, breaks=list(weight.loss=c(30, 70)), data, labels=NULL)
#expect_error(flexplot_create_breaks(break.me = c("weight.loss", "motivation"), breaks=c(30,70), data = data, labels=NULL))
#expect_error(flexplot_create_breaks(break.me = c("weight.loss", "motivation"), breaks=list(weightloss = c(30,70)), data = data, labels=NULL))
#flexplot_create_breaks(break.me = c("weight.loss", "motivation"), breaks=list(weight.loss = c(30)), data = data, labels=list(weight.loss = c("low", "high")))
# This function creates the breaks for the binning
flexplot_create_breaks = function(break.me, breaks, data, labels, bins=3){

  #### did they provide the breaks?
  if (!is.null(breaks)) {
    named.breaks = names(breaks)
  } else {
    named.breaks = NA
  }	
  
  #### create a list of breaks
  if (length(break.me)>0){
    
    #### bark at them if they forgot to name their breaks
    if (is.null(named.breaks)){	
      stop(gettext("You must name your breaks if you provide them. Be sure to do that. (e.g., breaks = list(variable1=c(5, 10, 15)), variable2=c(0,1,2))"), domain=NA)
      
      #### make sure they spelled breaks right and such
    } else if (any(!is.na(named.breaks)) && any(!named.breaks %in% break.me)){
      stop(gettextf("I can't find %1$s in your list of variables to be binned (%2$s). Did you spell everything right?", paste0(named.breaks, collapse=""), paste0(break.me, collapse=",")), domain=NA)
    }
    
    #### make an empty list if they don't provide breaks
    if (is.null(breaks)){
      breaks = rep(list(NULL),length(break.me))
    }
    
    #### now make the breaks and convert the data
    for (i in 1:length(break.me)){
      
      #### figure out how many bins there are
      if (length(names(labels)) >= i){
        if (length(labels[[i]])>=i){
          bins = length(labels[[i]])
        } else {
          bins = bins
        }
      } else {
        bins = bins
      }
      
		
      breaks[[i]] = prep.breaks(variable=break.me[i], data, breaks=breaks[[break.me[i]]], bins)
    }
  } else {
    breaks = NULL
  }
  if (length(breaks)>0)  names(breaks) = break.me
  
  return(breaks)
}


# expect_true(is.na(flexplot_axis_given(formula(y~1))$given))
# expect_true(length(flexplot_axis_given(formula(y~x+z))$axis) ==2)
# expect_true(length(flexplot_axis_given(formula(y~x+z|z))$given) ==1)
flexplot_axis_given = function(formula){
  if (is.null(formula)) return(list(given=NA_character_, axis=NA_character_))
  rhs = formula[[3]]
  conditioned = is.call(rhs) && identical(rhs[[1]], as.name("|"))
  given = if (conditioned) formula_axis_names(rhs[[3]]) else NA_character_
  axis = formula_axis_names(if (conditioned) rhs[[2]] else rhs)
  list(given=given, axis=axis)
}

formula_axis_names = function(expr) {
  if (is.symbol(expr)) return(as.character(expr))
  if (is.call(expr) && identical(expr[[1]], as.name("+"))) {
    if (length(expr) == 2L) return(c("", formula_axis_names(expr[[2]])))
    return(unlist(lapply(as.list(expr)[-1], formula_axis_names), use.names=FALSE))
  }
  if (is.numeric(expr)) return(as.character(expr))
  stop(gettext("Plot axes must be column names joined with + after formula transformations."), call.=FALSE, domain=NA)
}

#expect_true(nrow(flexplot_delete_na(exercise_data, "muscle.gain.missing"))==167)
#expect_true(nrow(flexplot_delete_na(exercise_data, "muscle.gain"))==200)
#expect_true(nrow(flexplot_delete_na(exercise_data, NULL))==200)
flexplot_delete_na = function(data, variables){

  if (length(variables)>=0){
      keepers = complete.cases(data[,variables,drop=FALSE])
      data = data[keepers,, drop=FALSE]
      return(data)
    } 

  return(data)
}


#expect_true(is.ordered(flexplot_convert_to_categorical(data %>% mutate(gender = as.numeric(gender)), "gender")$gender))
#expect_true(is.ordered(flexplot_convert_to_categorical(data %>% mutate(gender = as.numeric(gender)), c("therapy.type", "gender"))$gender))
#expect_false(is.ordered(flexplot_convert_to_categorical(data, axis=NULL)$gender))
flexplot_convert_to_categorical = function(data, axis, pred=FALSE){

  # do nothing if they're doing a histogram
  if (length(axis)==0 | axis[1] == "1") return(data)
  
  # if x axis has less than 5 levels, convert to ordered factor
  data = convert_if_less_than_five(data, axis[1])
    
  # return data if they only have one axis
  if (length(axis) == 1) return(data)
  
  # if axis 2 has less than 5 levels, also convert to ordered factor
  data = convert_if_less_than_five(data, axis[2], check_pred = TRUE, pred = pred)
      
  return(data)
}

convert_if_less_than_five = function(data, col, check_pred = FALSE, pred = NULL) {
  # Check if conversion conditions are met.
  if (is.numeric(data[, col]) && length(unique(data[, col])) < 5 && (!check_pred || !pred)) {
    data[, col] <- factor(data[, col], ordered = TRUE)
  }
  data
}


calculate_bins_for_histograms = function(bins, levels) {
  if (bins != 3) return(bins)
  return(min(30, round(levels/2)))
}


flexplot_modify_prediction = function(prediction, axis, num.models, break.me, bins, labels, breaks, predictors){

    
  if (!is.na(axis[2]) & length(num.models)>1){
    stop(gettext("Sorry. I can't plot the model(s) lines when there are already lines in the plot. Try putting it in the given area (e.g., y~ x + z | b should become y~ x | b + z), or choose to display only one model"), domain=NA)
  }
  
  
  #### bin the predictions, where needed

  if (length(break.me)>0){
    for (i in 1:length(break.me)){
      ### find that variable in the model and bin it
      prediction[[break.me[i]]] = bin.me(break.me[i], prediction, bins, labels[i], breaks[[break.me[i]]])
      
    }
    ### now average fit within bin
    groups = c("model", paste0(break.me, "_binned"), predictors[-which(predictors%in%break.me)])
    prediction = prediction %>% group_by_at(groups) %>% summarize(prediction = mean(prediction)) %>% as.data.frame
  }

  
  return(prediction)
}


check_same_variables_in_prediction = function(formula, prediction=NULL) {
  if (is.null(prediction)) return(NULL)
  variables_in_formula = all.vars(formula, unique=FALSE)[-1]
  variables_in_dataset = names(prediction)
  not_there = which(!(variables_in_formula %in% variables_in_dataset))
  if (length(not_there)<1) return(NULL)
  missing_vars = paste0(variables_in_formula[not_there], collapse=",")
  stop(gettextf("The variable(s) '%s' are not in your prediction dataset.", missing_vars), domain=NA)
}
#
