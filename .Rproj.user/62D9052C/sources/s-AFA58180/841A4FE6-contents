context("Testing get_df() and noisy_prediction()")

s <- sample(8:30, size = 25, replace = TRUE)

test_that("get_row() does something right", {
   expect_equal(length(get_row(s, "auto.arima")), 3)
   expect_equal(length(unlist(get_row(s, "auto.arima"))), 3)
})

test_that("get_row() can handle extraneous arguments", {
   expect_equal(length(get_row(s, "auto.arima", "max.q = 5")), 3)
   expect_equal(length(unlist(get_row(s, "auto.arima", "max.q = 5"))), 3)
})

test_that("predict_with_noise() does something right", {
   expect_equal(class(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                         steps_ahead = 8)), "list")
   expect_equal(length(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                          steps_ahead = 8)), 2)
})

test_that("predict_with_noise() can handle extraneous arguments", {
   expect_equal(class(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                         steps_ahead = 8, "max.q = 5")), "list")
   expect_equal(length(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                          steps_ahead = 8, "max.q = 5")), 2)
})

test_that("predict_with_noise() returns dataframes", {
  model <- predict_with_noise(pi_vec = s, model_type = "auto.arima",
                              steps_ahead = 8)
  expect_equal(class(model[[1]]), "data.frame")
  expect_equal(class(model[[2]]), "data.frame")
})

test_that("predict_with_noise() handles differing steps_ahead", {
  expect_equal(class(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                        steps_ahead = 18)), "list")
  expect_equal(length(predict_with_noise(pi_vec = s, model_type = "auto.arima",
                                         steps_ahead = 18)), 2)
})

test_that("plot_with_noise() returns ggplot", {
  expect_equal(sum(class(plot_with_noise(pi_vec = s, model_type = "auto.arima",
                                         steps_ahead = 8)) == c("gg", "ggplot")), 2)
})



