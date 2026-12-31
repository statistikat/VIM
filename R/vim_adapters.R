# Lazy mlr3 adapters for weighted VIM learners -------------------------------
#
# mlr3, R6 and paradox are only suggested. Nothing is evaluated at load time:
# the R6 generators are built on first use and cached, so VIM can be loaded
# and installed without the mlr3 stack.

.vim_adapter_cache <- new.env(parent = emptyenv())

.vim_adapter_deps <- function() {
  for (pkg in c("mlr3", "R6", "paradox")) {
    if (!requireNamespace(pkg, quietly = TRUE))
      stop(sprintf("'.vim_adapter()' requires the '%s' package.", pkg), call. = FALSE)
  }
}

# Training frame with syntactic, collision-free names (.y, .x1, ...).
.vim_adapter_frame <- function(task, target, features) {
  cols <- c(target, features)
  df <- as.data.frame(task$data(cols = cols))[, cols, drop = FALSE]
  out <- list(.y = df[[1L]])
  levs <- list()
  for (i in seq_along(features)) {
    v <- df[[i + 1L]]
    key <- paste0(".x", i)
    if (is.factor(v)) {
      levs[[key]] <- list(levels = levels(v), ordered = is.ordered(v))
      v <- factor(as.character(v), levels = levs[[key]]$levels,
                  ordered = levs[[key]]$ordered)
    }
    out[[key]] <- v
  }
  list(data = as.data.frame(out, stringsAsFactors = FALSE), levs = levs)
}

# Prediction frame: clip to training features in training order and align
# factor levels (unseen levels become NA).
.vim_adapter_newdata <- function(task, features, levs) {
  if (!length(features)) return(data.frame(row.names = seq_len(task$nrow)))
  df <- as.data.frame(task$data(cols = features))[, features, drop = FALSE]
  out <- list()
  for (i in seq_along(features)) {
    v <- df[[i]]
    key <- paste0(".x", i)
    lv <- levs[[key]]
    if (!is.null(lv))
      v <- factor(as.character(v), levels = lv$levels, ordered = lv$ordered)
    out[[key]] <- v
  }
  as.data.frame(out, stringsAsFactors = FALSE)
}

.vim_adapter_formula <- function(features) {
  if (!length(features)) return(stats::as.formula(".y ~ 1", env = parent.frame()))
  stats::reformulate(paste0(".x", seq_along(features)), response = ".y", env = parent.frame())
}

# Native weights via the task's weights_learner column, aligned to task rows.
.vim_adapter_weights <- function(task, learner) {
  if (identical(learner$use_weights, "ignore")) return(NULL)
  if (!length(task$col_roles$weights_learner)) return(NULL)
  w <- task$weights_learner
  w$weight[match(task$row_ids, w$row_id)]
}

.vim_adapter_build <- function(name) {
  .vim_adapter_deps()
  if (name == "multinom") {
    return(R6::R6Class(
      classname = "LearnerClassifVimMultinom",
      inherit = mlr3::LearnerClassif,
      public = list(
        initialize = function() {
          ps <- paradox::ps(
            maxit = paradox::p_int(lower = 1L, default = 100L),
            MaxNWts = paradox::p_int(lower = 1L, default = 1000L),
            trace = paradox::p_lgl(default = FALSE)
          )
          super$initialize(
            id = "classif.vim_multinom",
            feature_types = c("numeric", "integer", "factor", "ordered"),
            predict_types = c("response", "prob"),
            properties = c("twoclass", "multiclass", "weights", "featureless"),
            packages = c("nnet", "stats"),
            man = "nnet::multinom",
            param_set = ps
          )
          self$param_set$values = list(maxit = 100L, MaxNWts = 1000L, trace = FALSE)
        }
      ),
      private = list(
        .train = function(task) {
          pv <- utils::modifyList(list(maxit = 100L, MaxNWts = 1000L, trace = FALSE),
                                  self$param_set$get_values())
          prep <- .vim_adapter_frame(task, task$target_names, task$feature_names)
          w <- .vim_adapter_weights(task, self)
          f <- .vim_adapter_formula(task$feature_names)
          model <- if (is.null(w)) {
            nnet::multinom(f, data = prep$data, maxit = pv$maxit,
                           MaxNWts = pv$MaxNWts, trace = pv$trace)
          } else {
            nnet::multinom(f, data = prep$data, weights = w, maxit = pv$maxit,
                           MaxNWts = pv$MaxNWts, trace = pv$trace)
          }
          list(model = model, features = task$feature_names, levs = prep$levs,
               classes = task$class_names)
        },
        .predict = function(task) {
          st <- self$model
          nd <- .vim_adapter_newdata(task, st$features, st$levs)
          p <- stats::predict(st$model, newdata = nd, type = "probs")
          if (length(st$classes) == 2L) p <- cbind(1 - p, p)
          p <- matrix(p, ncol = length(st$classes), dimnames = list(NULL, st$classes))
          if (self$predict_type == "prob") return(list(prob = p))
          list(response = factor(st$classes[max.col(p, ties.method = "first")],
                                 levels = st$classes))
        }
      )
    ))
  }
  engine <- name
  R6::R6Class(
    classname = paste0("LearnerRegrVim_", engine),
    inherit = mlr3::LearnerRegr,
    public = list(
      initialize = function() {
        super$initialize(
          id = paste0("regr.vim_", engine),
          feature_types = c("numeric", "integer", "factor", "ordered"),
          predict_types = "response",
          properties = c("weights", "featureless"),
          packages = "stats",
          man = if (engine == "lm") "stats::lm" else "stats::glm",
          param_set = paradox::ps()
        )
      }
    ),
    private = list(
      .train = function(task) {
        prep <- .vim_adapter_frame(task, task$target_names, task$feature_names)
        w <- .vim_adapter_weights(task, self)
        f <- .vim_adapter_formula(task$feature_names)
        model <- if (engine == "lm") {
          if (is.null(w)) stats::lm(f, data = prep$data)
          else stats::lm(f, data = prep$data, weights = w)
        } else {
          if (is.null(w)) stats::glm(f, data = prep$data, family = stats::poisson())
          else stats::glm(f, data = prep$data, family = stats::poisson(), weights = w)
        }
        list(model = model, features = task$feature_names, levs = prep$levs)
      },
      .predict = function(task) {
        st <- self$model
        nd <- .vim_adapter_newdata(task, st$features, st$levs)
        response <- stats::predict(st$model, newdata = nd, type = "response")
        list(response = as.numeric(response))
      }
    )
  )
}

.vim_adapter <- function(name, task = NULL) {
  name <- match.arg(name, c("multinom", "lm", "poisson"))
  expected <- if (name == "multinom") "classif" else "regr"
  task_type <- if (is.null(task)) expected else if (is.character(task)) task[[1L]] else task$task_type
  if (!identical(as.character(task_type)[1L], expected))
    stop(sprintf("Adapter '%s' requires a '%s' task, not '%s'.",
                 name, expected, task_type), call. = FALSE)
  cls <- .vim_adapter_cache[[name]]
  if (is.null(cls)) {
    cls <- .vim_adapter_build(name)
    .vim_adapter_cache[[name]] <- cls
  }
  cls$new()
}
