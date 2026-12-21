if (!all(vapply(c("mlr3", "mlr3learners", "mlr3pipelines", "mlr3tuning",
                 "paradox", "R6", "future"), requireNamespace, logical(1), quietly = TRUE)))
  exit_file("mlr3 stack not installed")
library(VIM)

# Offline API-compatible TabICL backend: quantiles increase with the first
# encoded predictor and are shifted by a fixed four-level grid.
seen <- new.env(parent = emptyenv())
seen$fit <- list()
seen$predict <- list()
make_regressor <- function(...) {
  model <- new.env()
  model$fit <- function(x, y) {
    seen$fit[[length(seen$fit) + 1L]] <- list(x = x, y = y)
    invisible(model)
  }
  model$predict <- function(x, output_type = NULL) {
    seen$predict[[length(seen$predict) + 1L]] <- list(x = x, output_type = output_type)
    base <- if (is.data.frame(x)) as.numeric(x[["x"]]) else as.numeric(x[, ncol(x)])
    base[is.na(base)] <- 0
    if (identical(output_type, "raw_quantiles")) {
      offsets <- c(-1.5, -0.5, 0.5, 1.5)
      matrix(rep(base, length(offsets)) + rep(offsets, each = length(base)),
             nrow = length(base))
    } else {
      as.numeric(base)
    }
  }
  model
}
api <- list(TabICLRegressor = make_regressor,
            FinetunedTabICLRegressor = make_regressor)
VIM:::register_tabicl_learners()

d <- data.frame(y = seq_len(12) / 2,
                x = c(1, 2, NA, 4, 5, 6, 7, 8, 9, 10, 11, 12),
                g = factor(rep(c("a", "b"), 6), levels = c("a", "b")))
task <- mlr3::TaskRegr$new("quantiles", d, target = "y")
learner <- mlr3::lrn("regr.tabicl2")
learner$param_set$values$tabicl_module <- api
learner$train(task)

newdata <- data.frame(g = factor(c("b", "unknown", "a"),
                                 levels = c("a", "b", "unknown")),
                      x = c(10, NA, 30), extra = 1:3)
q <- vim_predict_quantiles(learner, newdata)
expect_true(is.matrix(q))
expect_true(is.numeric(q))
expect_identical(dim(q), c(3L, 4L))
expect_equal(q[, 1L], c(10, 0, 30) - 1.5)
expect_equal(q[, 4L], c(10, 0, 30) + 1.5)

# Same encoding, feature order and row order as the ordinary prediction path.
last_predict <- seen$predict[[length(seen$predict)]]
expect_identical(last_predict$output_type, "raw_quantiles")
features <- learner$model$features
expected_input <- VIM:::.tabicl_input(newdata[, features, drop = FALSE],
                                      learner$model$encoding)
expect_identical(last_predict$x, expected_input)

# No fitted state is patched and response prediction keeps working.
model_before <- learner$model
q_again <- vim_predict_quantiles(learner, newdata)
expect_identical(q_again, q)
expect_identical(learner$model, model_before)
response <- learner$predict(task)$response
expect_equal(length(response), nrow(d))
expect_true(all(is.finite(response)))

# Row order follows newdata rather than the training data.
reordered <- newdata[c(3, 1, 2), ]
q_reordered <- vim_predict_quantiles(learner, reordered)
expect_equal(q_reordered[, 1L], c(30, 10, 0) - 1.5)

# The legacy matrix input type uses the same fitted encoding.
matrix_learner <- mlr3::lrn("regr.tabicl2")
matrix_learner$param_set$values$tabicl_module <- api
matrix_learner$param_set$values$input_type <- "matrix"
matrix_learner$train(task)
q_matrix <- vim_predict_quantiles(matrix_learner, newdata)
expect_true(is.matrix(q_matrix))
matrix_features <- matrix_learner$model$features
expect_identical(seen$predict[[length(seen$predict)]]$x,
                 VIM:::.tabicl_input(newdata[, matrix_features, drop = FALSE],
                                     matrix_learner$model$encoding,
                                     input_type = "matrix"))

# A constant response has no fitted estimator but still yields a drawable matrix.
constant_data <- d
constant_data$y <- 5
constant_learner <- mlr3::lrn("regr.tabicl2")
constant_learner$param_set$values$tabicl_module <- api
constant_learner$train(mlr3::TaskRegr$new("constant", constant_data, target = "y"))
q_constant <- vim_predict_quantiles(constant_learner, newdata)
expect_equal(q_constant, matrix(5, nrow(newdata), 2L))
expect_equal(vim_quantile_draw(q_constant, c(0, 0.5, 1)), rep(5, 3))

# Bad quantile shapes and values must be rejected with a clear message.
bad_module <- function(shape) {
  function(...) {
    model <- new.env()
    model$fit <- function(x, y) invisible(model)
    model$predict <- function(x, output_type = NULL) {
      n <- nrow(x)
      if (!identical(output_type, "raw_quantiles")) return(rep(0, n))
      switch(shape,
        rows = matrix(1, n + 1L, 4L),
        cols = matrix(1, n, 0L),
        array = array(1, c(2L, n, 4L)),
        text = matrix("x", n, 4L),
        nonfinite = { z <- matrix(1, n, 4L); z[1L, 1L] <- NaN; z })
    }
    model
  }
}
for (shape in c("rows", "cols", "array", "text", "nonfinite")) {
  bad_learner <- mlr3::lrn("regr.tabicl2")
  bad_learner$param_set$values$tabicl_module <-
    list(TabICLRegressor = bad_module(shape))
  bad_learner$train(task)
  expect_error(vim_predict_quantiles(bad_learner, newdata), "quantiles")
}

# Interpolation on the j / (m + 1) grid with clamped tails.
q <- rbind(c(0, 1, 2, 3), c(-2, 0, 2, 4))
expect_equal(vim_quantile_draw(q, rep(0.4, 2)), c(1, 0))
expect_equal(vim_quantile_draw(q, rep(0.5, 2)), c(1.5, 1))
expect_equal(vim_quantile_draw(q, c(0, 1)), c(0, 4))
expect_equal(vim_quantile_draw(q, c(0.1, 0.9)), c(0, 4))
expect_equal(vim_quantile_draw(q, c(0.2, 0.8)), c(0, 4))
expect_equal(vim_quantile_draw(q[1L, ], 0.5), 1.5)
expect_error(vim_quantile_draw(matrix(5, 3, 1), c(0, 0.5, 1)), "quantiles")
expect_equal(vim_quantile_draw(matrix(0, 0, 4), numeric()), numeric())

# Invalid draws are rejected.
expect_error(vim_quantile_draw(rbind(c(0, 1, 3, 2)), 0.5), "non-decreasing")
expect_error(vim_quantile_draw(q, -0.1), "probabilities")
expect_error(vim_quantile_draw(q, 1.1), "probabilities")
expect_error(vim_quantile_draw(q, NA_real_), "probabilities")
expect_error(vim_quantile_draw(q, Inf), "probabilities")
expect_error(vim_quantile_draw(q, c(0.5, 0.5, 0.5)), "one value per row")
expect_error(vim_quantile_draw(matrix("a", 1, 2), 0.5), "quantiles")
expect_error(vim_quantile_draw(matrix(c(0, NA, 1, 2), 1), 0.5), "quantiles")
