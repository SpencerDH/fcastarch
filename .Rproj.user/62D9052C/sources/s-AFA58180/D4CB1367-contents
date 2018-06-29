# Auxiliary function that creates a single prediction from noisy data,
# trained on the previous three data points.
noisy_prediction <- function(train, model_type, ...) {
  # Get noisy training set
  model_args <- list(...)
  noise_sd <- sd(train)
  noise <- c(rep(0, length(train) - 3), rnorm(n = 3, mean = 0, sd = noise_sd))
  noisy_train <- train + noise

  # Fit model
  pred <- general_fit(train = train, model_type = model_type, n = 1, model_args)

  # Return result
  return(pred)
}

# Auxiliary function that gets the mean and 95% confidence interval for
# a given noisy prediction.
get_row <- function(train, model_type, ...) {
  # Initialize dataframes
  model_args <- list(...)

  # Get pred_vector
  pred_vector <- replicate(n = 1000, expr = noisy_prediction(train = train,
                                                             model_type = model_type,
                                                             model_args))

  # Check pred_vector for bugs
  stopifnot(exprs = {
    length(pred_vector) == 1000
    sum(is.na(pred_vector)) == 0
    class(pred_vector) == "numeric"
  })

  # Set pred_distribution and get values to return
  pred_distr <- sort(pred_vector)
  pred_mean <- mean(pred_distr)
  lower_pct <- pred_distr[round(0.05*length(pred_distr))]
  upper_pct <- pred_distr[round(0.95*length(pred_distr))]

  return(list(pred_mean, lower_pct, upper_pct))
}

#' Simulating real-time predictions with noise
#'
#' Computes noisy predictions for specified number of steps ahead based on the
#' original training set and model, with new "observations" added to the training
#' set from the noisy predictions at each step. This function is called by
#' \code{plot_with_noise()}, but can be called on its own if desired.
#'
#' @param pi_vec: The PI death data being inputted that will be split into training and
#'    testing sets.
#' @param model_type: The name of the time-series model inputted as a string, e.g.,
#'    "auto.arima"
#' @param steps_ahead: Number of noisy predictions that will be made.
#' @param ...: Miscellaneous arguments passed to the function specified in
#'    model_type. These arguments are of two kinds: strings which will be
#'    converted into arguments for the model function, and values for any variables
#'    that may be contained in these arguments.
#' @return A list with two elements, one containing pred_interval, a dataframe
#'     containing the mean of each noisy prediction along with the real data
#'     (training and testing), and band_interval, a dataframe of the 95\%
#'     confidence interval for each noisy prediction.
#'
#' @examples
#' predict_with_noise(x, "auto.arima", 13, 2, 1993)
#' predict_with_noise(x, "custom_ts_function", 5, 2, 1993, "custom_arg1")
predict_with_noise <- function(pi_vec, model_type, steps_ahead, ...) {
  # Set up the training and testing vectors
  model_args <- list(...)
  cutoff <- length(pi_vec) - steps_ahead
  train <- pi_vec[1:cutoff]
  test <- pi_vec[(cutoff + 1):length(pi_vec)]

  # Setting up empty dataframe
  pred_interval <- data.frame(pred_mean = c(rep(NA, length(train)), rep(0, steps_ahead)),
                              test = c(rep(NA, length(train)), test),
                              train_vec = c(train, test[1], rep(NA, length(test) - 1)),
                              weeks = 1:length(pi_vec))
  band_interval <- data.frame(upper = rep(0, steps_ahead), lower = rep(0, steps_ahead),
                              weeks = (length(train) + 1):(length(train) + steps_ahead))

  # Basic sanity check on the dimensions of pred_interval and band_interval
  stopifnot(exprs = {
    sum(!is.na(pred_interval$test)) == nrow(band_interval)
  })

  # Main part of the code, where the dataframe is filled
  train_length <- length(train)
  for (i in 1:steps_ahead) {
    row <- get_row(train = train, model_type = model_type, model_args)
    pred_mean <- row[[1]]
    lower_pct <- row[[2]]
    upper_pct <- row[[3]]
    pred_interval$pred_mean[i + train_length] <- pred_mean
    band_interval$upper <- upper_pct
    band_interval$lower <- lower_pct
  }

  return(list(pred_interval, band_interval))
}

#' Plotting real-time predictions with noise
#'
#' Computes noisy predictions for specified number of steps ahead based on the
#' original training set and model, with new "observations" added to the training
#' set from the noisy predictions at each step. This computation comes from
#' \code{predict_with_noise()}, which is called within the body of
#' \code{plot_with_noise()}. Once the predictions are computed, they are plotted
#' with a 95\% confidence interval as a ggplot object.
#'
#' @param pi_vec: The PI death data being inputted that will be split into training and
#'    testing sets.
#' @param model_type: The name of the time-series model inputted as a string, e.g.,
#'    "auto.arima"
#' @param steps_ahead: Number of noisy predictions that will be made.
#' @param ...: Miscellaneous arguments passed to the function specified in
#'    model_type. These arguments are of two kinds: strings which will be
#'    converted into arguments for the model function, and values for any variables
#'    that may be contained in these arguments.
#' @return A ggplot object with the plot of the model's predictions for PI deaths
#'    for the number of weeks specified in steps.ahead, with the 95\% confidence
#'    band surrounding the predicted points.
#'
#' @examples
#' plot_with_noise(x, "auto.arima", 13, 2, 1993)
#' plot_with_noise(x, "custom_ts_function", 5, 2, 1993, "custom_arg1")
plot_with_noise <- function(pi_vec, model_type, steps_ahead, ...) {
  # Initialize a few variables
  model_args <- list(...)
  train_length <- length(pi_vec) - steps_ahead # For use in constructing rib_plot

  # Call predict_with_noise()
  pred_df <- predict_with_noise(pi_vec, model_type, steps_ahead,
                                model_args)

  # Extract dataframes
  pred_interval <- pred_df[[1]]
  band_interval <- pred_df[[2]]

  # Reshape pred_interval for plotting
  pred_interval <- melt(pred_interval, id = "weeks")

  # Construct ggplot
  rib_plot <- ggplot(data = pred_interval, aes(x = weeks, y = value, colour = variable)) +
    geom_line() + geom_point() +
    scale_colour_manual(values = c("skyblue", "magenta", "orange"),
                        name = "Series", breaks = c("pred_mean", "test", "train_vec"),
                        labels = c("Predicted", "Real", "Training Set")) +
    geom_ribbon(data = band_interval, aes(x = weeks, ymin = lower, ymax = upper), alpha = 0.3, inherit.aes = FALSE) +
    ggtitle("Predict With Noise") + scale_x_continuous(breaks = seq(1, train_length + steps_ahead, 1)) +
    xlab("Weeks") + ylab("Predicted PI Deaths")

  # Output the plot
  return(rib_plot)
}


