## Auxiliary functions

# Box-Cox Reverse
bc_reverse <- function(x, lambda) {
  transformed <- sapply(x, function(x) ifelse(x == 0, exp(x),
                                              (lambda*x + 1)^(1 / lambda)))
  return(transformed)
}

# Log Reverse
log_reverse <- function(x) {
  transformed <- exp(x)
  return(transformed)
}

#' Rolling cross-validation for time-series.
#'
#' Runs Hyndman's rolling cross-validation on the time-series data and returns a plot of the
#' residuals.
#' @param pi_vec: The vector of PI deaths for the entire flu season in question.
#' @param train_length: The length of the initial training set, inputted as an integer.
#' @param model_type: The model type name used inputted as a string,
#'    e.g., "HoltWinters" or "auto.arima"
#' @param k: The number of weeks by which the size of the training set increases
#'    on each iteration, if an option for cross-validation is chosen in which the
#'    training set's size increases.
#' @param type: The method to be used for cross-validation. Available options are
#'    moving_train, where the training set remains the same size but is moved
#'    forward by one week on each iteration, \code{exp_fixed_k}, where the training
#'    set always begins at the original start but increases by \code{k} weeks in
#'    size (where \code{k} is the argument passed to \code{ts_cv()}), and
#'    \code{exp_moving_k}, which works the same way as \code{exp_fixed_k},
#'    except that \code{k} decreases by the reciprocal of \code{change_by} (which
#'    is passed as an argument to \code{ts_cv()}), until \code{k} decays to less
#'    than 1. At that point, the training set simply increases by 1 on each
#'    iteration until the completion of the validation.
#' @param change_by: The argument mentioned in \code{type}; it is the parameter
#'    by which k decays on each iteration of the cross-validation.
#' @param type_transform: The type of transformation to be applied to the
#'    time-series. Options are "log", "box.cox", or "none."
#' @param pred_values: An empty vector in which the prediction values will
#'     be stored.
#' @return
#'   Data frame of the residuals from the cross-validation predictions.
ts_cv <- function(pi_vec, train_length, model_type, k, type, change_by, type_transform, pred_values, ...) {
  # We first test to make sure that there is a gap of at least one week between the end of the
  # training set and the season's end; if there is, we proceed with cross-validation. If not,
  # the cross-validation is finished, and we skip to the end of the function.
  model_args <- list(...)

  if ((length(pi_vec) - train_length) > 0) {
    # This block checks to see what transformation, if any, should be used, and completes it
    # if one is specified. It then specifies the training set and testing set (a single
    # week which follows the training set).
    if (type_transform == "log") {
      to.each <- function(x) ifelse(is.na(x) == FALSE, x + 0.00001, mean(pi_vec, na.rm = TRUE) + 0.00001)
      log_pi <- pi_vec %>% sapply(., to.each) %>% log(.)
      train <- log_pi[1:train_length]
      test <- pi_vec[train_length + 1]
    }
    else if (type_transform == "box.cox") {
      this_lambda <<- BoxCox.lambda(pi_vec)
      bc_transform <- BoxCox(pi_vec, lambda = this_lambda)
      train <- bc_transform[1:train_length]
      test <- bc_transform[train_length + 1]
    }
    else if (type_transform == "none") {
      train <- pi_vec[1:train_length]
      test <- pi_vec[train_length + 1]
    }

    fit <- general_fit(train = train, model_type = model_type, n = 1, model_args)
    if (is.atomic(fit)) {
      pred <- fit
    }
    else {
      pred <- fit$mean
    }

    pred_values <- c(pred_values, pred)
    .GlobalEnv$res <- c(.GlobalEnv$res, (test - pred))

    # At this point the residual for this prediction has been determined and assigned to res,
    # and likewise the predicted value itself has been assigned to pred.values. Both are
    # global variables so that they can be incremented within this function and called directly
    # outside of the function.


    # The remaining conditionals determine the type of cross-validation preferred, and recursively
    # call ts.cv with parameters that are updated based on the type of cross-validation.
    if (type == "move_train") {
      train_length <- train_length + 1
      ts_cv(pi_vec = pi_vec, train_length = train_length, model_type = model_type, k = NULL,
            type = "move_train", change_by = NULL, type_transform = type_transform, pred_values, model_args)
    }
    else if (type == "exp_fixed_k") {
      train_length <- train_length + k
      ts_cv(pi_vec = pi_vec, train_length = train_length, model_type = model_type, k = k,
            type = "exp_fixed_k", change_by = NULL, type_transform = type_transform, pred_values, model_args)
    }
    else if (type == "exp_moving_k") {
      train_length <- ifelse(floor(train_length + k / change_by) == length(pi_vec),
                             train_length + 1, floor(train_length + k / change_by))
      ts_cv(pi_vec = pi_vec, train_length = train_length, model_type = model_type, k = (k / change_by),
            type = "exp_moving_k", change_by = change_by, type_transform = type_transform, pred_values,
            model_args)
    }
  }
  else if (length(pi_vec) - train_length <= 0) {
    # Finally, we complete the function by plotting the residuals by week. No return() statement is needed,
    # since res and pred.values are both global variables that can be accessed directly without having
    # to be called through this function's output.
    if (type_transform == "log") {
      for (i in 1:length(res)) {
        res[i] <- log_reverse(res[i])
      }
    }
    if (type_transform == "box.cox") {
      for (i in 1:length(res)) {
        res[i] <- bc_reverse(res[i], this_lambda)
      }
    }

    res.dat <- data.frame(residuals=res)
    # ggplot(res.dat, aes(x=1:length(residuals), y=residuals)) + geom_point(shape=1) + xlab("Intervals") +
    #   ylab("Residuals") + ggtitle("Residuals From Time-Series Cross-Validation")
    return(res.dat)
  }
}

plot_ts_cv <- function(pi_vec, train_length, model_type, k, type, change_by, type_transform, pred_values, ...) {
  # Call ts_cv()
  model_args <- list(...)
  res.dat <- ts_cv(pi_vec, train_length, model_type, k, type, change_by, type_transform, pred_values, model_args)

  # Plot the residuals data
  ggplot(res.dat, aes(x=1:length(residuals), y=residuals)) + geom_point(shape=1) + xlab("Intervals") +
    ylab("Residuals") + ggtitle("Residuals From Time-Series Cross-Validation")
}

