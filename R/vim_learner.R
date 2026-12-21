#' Shared learner registry and factory
#'
#' Registration uses the same registry as [register_vimpute_method()].
#' The additional weighted multinomial, linear and Poisson adapters are
#' prediction-only and do not change the default imputation methods.
#' Lookup checks the R interface without fitting or loading Python weights.
#'
#' @param name A method name. The factory also accepts an untrained mlr3 learner.
#' @param learner Named list of mlr3 identifiers by task.
#' @param ... Additional arguments passed to [register_vimpute_method()].
#' @param task One of `"classif"` or `"regr"`.
#' @param params Named learner parameters. Unknown parameters are errors.
#' @param predict_type Optional mlr3 prediction type.
#' @param nthread Thread count for registry defaults.
#' @return Registration and removal return the same invisible values as
#'   their imputation counterparts. Listing returns a character vector.
#'   Inspection returns capabilities and any setup error. The factory
#'   returns a fresh, untrained mlr3 learner.
#' @examples
#' vim_learners()
#' if (requireNamespace("mlr3", quietly = TRUE)) {
#'   register_vim_learner("example_cart", list(regr = "regr.rpart"))
#'   tree <- make_vim_learner("example_cart", "regr")
#'   unregister_vim_learner("example_cart")
#' }
#' @export
register_vim_learner <- function(name, learner, ...) {
  register_vimpute_method(name, learner, ...)
}

#' @rdname register_vim_learner
#' @export
unregister_vim_learner <- function(name) unregister_vimpute_method(name)

#' @rdname register_vim_learner
#' @export
vim_learners <- function() sort(c(names(.vim_adapter_tasks), vimpute_methods()))

.vim_adapter_tasks <- c(multinom = "classif", lm = "regr", poisson = "regr")

#' @rdname register_vim_learner
#' @export
make_vim_learner <- function(name, task, params = list(), predict_type = NULL,
                             nthread = 1L) {
  if (!requireNamespace("mlr3", quietly = TRUE)) stop("Please install mlr3.")
  stopifnot(is.character(task), length(task) == 1L, task %in% c("classif", "regr"))
  if (!is.list(params) || (length(params) && (is.null(names(params)) ||
      anyNA(names(params)) || any(!nzchar(names(params))) || anyDuplicated(names(params)))))
    stop("params must be a named list with unique names.")
  registered <- FALSE
  if (inherits(name, "Learner")) {
    if (!is.null(name$model)) stop("Supply an untrained learner.")
    obj <- name$clone(deep = TRUE)
  } else if (name %in% names(.vim_adapter_tasks)) {
    obj <- .vim_adapter(name, task)
  } else {
    entry <- prepare_vimpute_method(name)
    ids <- entry$learner[[task]]
    if (!length(ids)) stop("Unsupported task for ", name, ": ", task)
    if (!any(ids %in% mlr3::mlr_learners$keys()))
      requireNamespace("mlr3learners", quietly = TRUE)
    ok <- intersect(ids, mlr3::mlr_learners$keys())
    if (!length(ok)) stop("No installed learner for ", name, ": ", paste(ids, collapse = ", "))
    obj <- mlr3::lrn(ok[1L])
    registered <- TRUE
  }
  if (!identical(obj$task_type, task)) stop("Incompatible learner task.")
  bad <- setdiff(names(params), obj$param_set$ids())
  if (length(bad)) stop("Unknown parameters for ", obj$id, ": ", paste(bad, collapse = ", "))
  if (registered) params <- resolve_method_params(name, list(obj), params, name, nthread)
  if (length(params)) obj$param_set$set_values(.values = params)
  if (!is.null(predict_type)) obj$predict_type <- predict_type
  obj
}

#' @rdname register_vim_learner
#' @export
vim_learner_info <- function(name, task) {
  entry <- get_vimpute_method(name)
  learner <- tryCatch(make_vim_learner(name, task), error = identity)
  ok <- !inherits(learner, "error")
  list(name = name, task = task, available = ok,
       error = if (!ok) conditionMessage(learner),
       id = if (ok) learner$id else NA_character_,
       candidates = if (is.null(entry) && ok) learner$id else entry$learner[[task]],
       packages = unique(c(entry$packages, if (ok) learner$packages)),
       predict_types = if (ok) learner$predict_types else character(),
       weights = ok && "weights" %in% learner$properties,
       supports_formula = isTRUE(entry$supports_formula),
       search_space = entry$search_space)
}
