data_type = function(u){
  if(is.character(u) | is.factor(u)){
    type = "cat"
  } else{
    u_unique = unique(u) |> sort()
    integers_to_check = 0:max(u_unique)
    if(all(u_unique %in% integers_to_check)){
      type = "count"
    } else{
      type = "contin"
    }
  }
  return(type)
}

really_has_method = function(mth, obj){
  sapply(class(obj), function(cl){!is.null(utils::getS3method(mth, cl, optional = TRUE))}) |> any()
}

#' Plot simulated data from a fitted regression model against the real data.
#'
#' @param obj The fitted regression model.
#' @param predictor Name of a predictor variable, or "model" for model predictions. Optional.
#' @details
#' The function produces a plot of the real data, along with three plots of data simulated from the fitted model. Major visual differences between the real and simulated data indicate that the model should be revised. Several types of plot can be produced.
#'
#' If "predictor" is not specified, then the marginal distribution of "y" is plotted. Kernel density estimates are used if "y" is continuous; bar plots of counts are used if "y" is discrete.

#' If "predictor" is "model", then scatterplots are produced with "y" vs. model predictions. These model predictions are on the link scale (rather than response scale) for generalized linear models, i.e. the model predictions are equivalent to the "linear predictor" (b0 + b1 x1 + b2 x2 + ...). This option is designed for models with multiple predictor variables.
#'
#' If "predictor" is a particular variable name, then the plot depends on the data types:
#' 1) "y" is continuous: scatter plot with "predictor" on the x-axis and "y" on the y-axis
#' 2) "predictor" is continuous and "y" is categorical or count: scatter plot with "predictor" on the x-axis and "y" (or a code for it if categorical) on the y-axis"
#' 3) "predictor" is categorical and "y" is categorical or count: bar plot of counts, separated by "predictor" (with different colors)
#' 4) "predictor" is count and "y" is categorical or count: "geom_count" style modified scatter plot with "predictor" on the x-axis and "y" (or a code for it if categorical) on the y-axis"; this will prevent overplotting
#'
#' @export
sim_plot = function(obj, predictor = NA, seed = NA){
  # set random seed (optionally)
  if(!is.na(seed)){
    set.seed(seed)
  }

  # get real data
  y = model.frame(obj)[,1]
  if(is.matrix(y)){
    yname = colnames(y)[1]
    y = y[,1] # annoying case with binomial models using "cbind" on the LHS of the model formula
  } else{
    yname = names(model.frame(obj))[1]
  }
  real_data = data.frame(y = y,
                         data_set = "real",
                         type = "real")
  if(is.factor(real_data$y)){ # fix factor data
    real_data$y = as.character(real_data$y)
  }
  y_data_type = data_type(real_data$y) # classify

  # simulate data from the fitted model
  sim_data = simulate(obj, nsim = 3, use.u = TRUE)
  if(is.factor(sim_data[,1])){ # fix factor data
    sim_data = sim_data |> lapply(as.character)
  } else if(is.matrix(sim_data[,1])){
    sim_data = as.matrix(sim_data)[, c(1, 3, 5)] |> as.data.frame() # annoying case with binomial models using "cbind" on the LHS of the model formula (only want number of "successes", i.e. odd-numbered columns)
    names(sim_data) = paste0("sim_", 1:3) # I'm doing all this weird hacky nonsense to get the simulated data in the same format as with other models
  }
  sim_data = sim_data |>
    stack() |>
    dplyr::rename(y = values, data_set = ind) |>
    dplyr::mutate(type = "simulated")

  # combine real and simulated data
  combo_data = rbind(real_data, sim_data)

  # add predictor if needed
  if(!is.na(predictor)){
    if(predictor == "model"){
      combo_data$predictor = predict(obj)
    } else{
      combo_data$predictor = model.frame(obj)[,predictor]
      pred_data_type = data_type(combo_data$predictor) # classify
    }
  }

  # make the plot
  if(is.na(predictor)){ # marginal distribution plot
    plot_obj = combo_data |>
      ggplot2::ggplot(aes(x = y)) +
      xlab(yname)
    if(y_data_type == "contin"){
      plot_obj = plot_obj + ggplot2::geom_density(fill = "lightblue") # continuous data
    } else{
      plot_obj = plot_obj + ggplot2::geom_bar() # discrete data
    }
  } else if(predictor == "model"){ # plot with model predictions
    plot_obj = combo_data |>
      ggplot2::ggplot(ggplot2::aes(x = predictor, y = y)) +
      ggplot2::geom_point() +
      xlab("model prediction (link scale)") +
      ylab(yname)
  } else{ # plot with individual predictor
    plot_obj = combo_data |> ggplot2::ggplot() +
      xlab(predictor) +
      ylab(yname)
    if(y_data_type == "contin"){
      plot_obj = plot_obj + ggplot2::geom_point(aes(x = predictor, y = y)) # case 1
    } else if(pred_data_type == "contin" & y_data_type %in% c("cat", "count")){
      plot_obj = plot_obj + ggplot2::geom_point(aes(x = predictor, y = y)) # case 2
    } else if(pred_data_type == "cat" & y_data_type %in% c("cat", "count")){
      plot_obj = plot_obj + ggplot2::geom_bar(aes(x = y, fill = predictor, group = predictor), position = position_dodge2(preserve = "single")) # case 3
    } else if(pred_data_type == "count" & y_data_type %in% c("cat", "count")){
      plot_obj = plot_obj + ggplot2::geom_count(aes(x = predictor, y = y)) # case 4
    }
  }
  plot_obj = plot_obj + ggplot2::facet_wrap(~ data_set)

  return(plot_obj)
}
