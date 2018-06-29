#' Calculating model error over time
#'
#' Computes the absolute error of a model's predictions a given time point k
#' weeks ahead of time, where k is an initially specified value that increments
#' by 1 for a set number of times, determined by the length of pi_vec. The error
#' for each number of weeks out from the target week is plotted in a single graph.
#'
#' @param pi_vec: The PI death data being inputted that will be split into training and
#'    testing sets.
#' @param model_type: The name of the time-series model inputted as a string, e.g., "auto.arima"
#' @param k: The length of the initial training set.
#' @param ...: Miscellaneous arguments passed to the function specified in \code{model_type}.
#'    These arguments are of two kinds: strings which will be converted into arguments
#'    for the model function, and values for any variables that may be contained in
#'    these arguments.
#' @return A dataframe with four columns, corresponding to the week number,
#'     the mean absolute error from predictions, the upper error interval,
#'     and the lower error interval.
#' @examples
#' get_mae(x, "auto.arima", 10, FALSE, "max.q = 5")
#' get_mae(x, "custom_ts_function", 18, TRUE, "custom_arg1", "custom_arg2")
get_mae <- function(pi_vec, model_type, k, ...) {
  model_args <- list(...)
  stopifnot(exprs = {
    k < length(pi_vec)
  })
  train <- pi_vec[1:k]
  unseen <- pi_vec[(k + 1):length(pi_vec)]

  stopifnot(exprs = {
    length(train) >= 1
    length(unseen) > 1
  })

  mean_error <- vector()
  upr_error <- vector()
  lwr_error <- vector()

  while (length(unseen) > 1) {
    test_predict <- unseen[1] %>% ifelse(is.na(.), mean(train, na.rm = TRUE), .)
    pred <- general_fit(train = train, model_type = model_type, n = 1, model_args)

    if (class(pred) == "forecast") {
      mean_error <- c(mean_error, abs(pred$mean - test_predict))
      upr_error <- c(upr_error, abs(pred$upper - test_predict))
      lwr_error <- c(lwr_error, abs(pred$lower - test_predict))
    } else if (is.atomic(pred)) {
      mean_error <- c(mean_error, abs(pred - test_predict))
      upr_error <- c(upr_error, 0)
      lwr_error <- c(lwr_error, 0)
    }
    # Currently deprecated - can't remember what this was for.
    # else {
    #   idx <- length(train)
    #   mean_error <- c(mean_error, abs(pred$mean[idx] - test_predict))
    #   upr_error <- c(upr_error, abs(pred$upper[idx] - test_predict))
    #   lwr_error <- c(lwr_error, abs(pred$lower[idx] - test_predict))
    # }

    train <- c(train, unseen[1])
    unseen <- unseen[-1]
  }

  stopifnot(exprs = {
    sum(is.na(mean_error)) == 0
    sum(is.na(upr_error)) == 0
    sum(is.na(lwr_error)) == 0
  })

  # Create the data frame
  d.frame <- as.data.frame(cbind(1:length(mean_error), mean_error, upr_error, lwr_error))
  names(d.frame) <- c("Weeks.Ahead", "MAE", "Upper", "Lower")

  return(d.frame)
}

#' Plotting model error over time
#'
#' \code{plot_preds()} plots the model error over time
#' calculated in \link{\code{get_mae()}}.
#'
#' @param d.frame: The dataframe outputted from get_mae().
#' @param with_bar: A boolean indicating whether or not confidence
#'     interval bar should be included.
#' @return The plot of the absolute errors in predicting the value at the last week - that
#'    is, the last value of pi_vec - from k weeks out from the beginning of the training
#'    set, k + 1 weeks out, k + 2 weeks out, and so on to 1 week out from the last week.
#' @examples
#' plot_preds(my_df1, TRUE)
#' plot_preds(my_df2, FALSE)
plot_preds <- function(d.frame, with_bar) {
  # Plot the declining prediction error, with or without confidence interval bars,
  # as specified in the with_bar argument

  stopifnot(exprs = {
    sum(names(d.frame) == c("Weeks.Ahead", "MAE", "Upper", "Lower")) == 4
  })

  if (with_bar == TRUE) {
    k_weeks_plot <- ggplot(data=d.frame, aes(x=Weeks.Ahead, y=MAE, group=1)) + geom_line() + geom_point() +
      geom_errorbar(data=d.frame, aes(ymax=Upper, ymin=Lower)) +
      xlab("Weeks Ahead") + ylab("Absolute Error") +
      scale_x_reverse()
  }
  else {
    k_weeks_plot <- ggplot(data=d.frame, aes(x=Weeks.Ahead, y=MAE, group=1)) + geom_line() + geom_point() +
      xlab("Weeks Ahead") + ylab("Absolute Error") +
      scale_x_reverse()
  }

  return(k_weeks_plot)
}

