# Auxiliary function, not separately documented.
unearth_levels <- function(l) {
  next_level <- unlist(l, recursive = FALSE)
  if (length(next_level) == 1 & class(next_level) == "list") {
    unearth_levels(next_level)
  }
  else {
    return(next_level)
  }
}

#' Generalized model-fitting function
#'
#' \code{general_fit} fits a time-series model using
#' the model type specified and the training set,
#' and then predicts n steps ahead. This function
#' is agnostic to the specific type of model it is
#' called upon to fit, and can accommodate both
#' traditional time-series models like AR, MA,
#' or ARIMA, as well as newer models like method
#' of analogs.
#'
#' @param train Training set as a single vector.
#' @param model_type Type of model to fit. This
#'     should be inputted as the name of the
#'     function as it is defined in R, but
#'     without the parentheses; e.g., "lm"
#'     or "auto.arima"
#' @param n Number of steps ahead to predict.
#' @param ... Miscellaneous arguments passed to
#'     the function specified in model_type.
#'     These arguments are of two kinds: strings
#'     which will be converted into arguments for
#'     the model function, and values for any
#'     variables that may be contained in these
#'     arguments.
#' @return The n predicted values from the model
#'     function.
#'
#' @examples
#' general_fit(x, "auto.arima", 3)
#' general_fit(x, "auto.arima", 3, "max.q = q", q)
#' general_fit(x, "custom_ts_function", 18, "custom_arg1", "custom_arg2")
general_fit <- function(train, model_type, n, ...) {
  args <- list(...)

  # We have to see whether args represents a list of arguments, or whether
  # it is a list containing a list of arguments, as it will be if args is
  # passed from another function rather than as a series of arguments.

  args_list <- unearth_levels(args)

  # Now we actually fit the model and make predictions.
  fit_model_args <- lapply(args_list, function(x) ifelse(class(x) == "character", x, NA)) %>%
    unlist(.) %>%
    sapply(., function(x) if (is.na(x) == FALSE) {return(x)}) %>% unlist(.)
  fit_model <- paste0(model_type, "(train, ", paste(fit_model_args, collapse = ", "), ")")
  g <- eval(parse(text = fit_model))

  # Now we check a hard-coded set of conditions.
  if (is.atomic(g)) {
    result <- g
  } else if (is.numeric(g$mean)) {
    result <- g$mean[length(g$mean)]
  } else { # Need to figure out reason for this being here
    fcast_result <- forecast(g, h = n)
    result <- fcast_result$mean[length(fcast_result$mean)]
  }

  return(result)
}


