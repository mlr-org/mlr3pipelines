#' @title Transforms Numeric Features into Spline Basis Expansions
#'
#' @usage NULL
#' @name mlr_pipeops_splines
#' @format [`R6Class`][R6::R6Class] object inheriting from [`PipeOpTaskPreproc`]/[`PipeOp`].
#'
#' @description
#' Replaces numeric features with columns representing spline basis expansions.
#'
#' Depending on the type parameter, constructs polynomial B-splines [`splines::bs()`] or natural cubic splines [`splines::ns()`] for the respective column.
#'
#' @section Construction:
#' ```
#' po("splines", param_vals = list())
#' ```
#'
#' * `id` :: `character(1)`\cr
#'   Identifier of resulting object, default `"splines"`.
#' * `param_vals` :: named `list`\cr
#'   List of hyperparameter settings, overwriting the hyperparameter settings that would otherwise be set during construction. Default `list()`.
#'
#' @section Input and Output Channels:
#' Input and output channels are inherited from [`PipeOpTaskPreproc`].
#'
#' The output is the input [`Task`][mlr3::Task] with the selected columns transformed according to the specified Splines Method.
#' Each affected feature `<name>` is replaced by the columns `<name>.splines.1`, ..., `<name>.splines.<k>`,
#' where `<k>` is the number of basis functions, even if `<k>` is 1.
#' These names are made syntactically valid with [make.names()], so a feature `my feature` gives `my.feature.splines.1`.
#'
#' @section State:
#' The `$state` is a named `list` with the `$state` elements inherited from [`PipeOpTaskPreproc`], as well as:
#' * `Boundary.knots` :: named `list`\cr
#'   Boundary knots of each affected feature, either given by the `Boundary.knots` hyperparameter
#'   or computed from the training data.
#' * `knots` :: named `list`\cr
#'   Interior knots of each affected feature, either given by the `knots` hyperparameter,
#'   computed from the training data according to `df`, or empty.
#'
#' @section Parameters:
#' The parameters are the parameters inherited from [`PipeOpTaskPreproc`], as well as:
#' * `type` :: `character(1)` \cr
#'   Controls the type of splines that are to be created. Can be either `polynomial` ([`splines::bs`]) 
#'   or `natural` ([`splines::ns`]). Initializied to `"natural"`.
#' * `df`  :: `integer(1)` \cr
#'   Number of degrees of freedom for calculation of the spline basis matrix. Initialized to `NULL`.
#'   Depending on `type`, see either [`splines::bs()`] or [`splines::ns()`].
#' * `knots` :: named `list` \cr
#'   Internal breakpoints that define the spline, given as a named list of numeric vectors,
#'   where each name corresponds to a feature and its value specifies the knots for that feature.
#'   Default is `NULL`. Depending on `type`, see either [`splines::bs()`] or [`splines::ns()`].
#' * `intercept` :: `logical(1)` \cr
#'   If `TRUE`, an intercept is included in the basis. Default is `FALSE`.
#'   Depending on `type`, see either [`splines::bs()`] or [`splines::ns()`].
#' * `degree` :: `integer(1)` \cr
#'   Degree of the polynomial used to compute polynomial splines. Only used if `type` is `"polynomial"`.
#'   Default is `3`. See [`splines::bs()`].
#' * `Boundary.knots` :: named `list` \cr
#'   Boundary points at which to anchor the spline basis, given as a named list of numeric vectors,
#'   where each name corresponds to a feature and its value specifies the boundary points for that feature.
#'   Default is `NULL`. Depending on `type`, see either [`splines::bs()`] or [`splines::ns()`].
#'
#' @section Internals:
#' Creates a spline basis using either [`splines::bs`] or [`splines::ns`] depending on the hyperparameter `type`.
#' After training, the `Boundary.knots` and the interior `knots`,
#' either provided by the user or calculated during training, are stored in the `PipeOp`'s `$state`.
#' During prediction, these knots are used to evaluate the same spline basis on the new data,
#' as [`predict()`][splines::predict.bs] does for [`splines::bs()`] and [`splines::ns()`].
#' Training fails for features with fewer than two distinct non-missing values for which no `Boundary.knots` are given,
#' since their range does not define a spline basis.
#'
#' @section Fields:
#' Only fields inherited from [`PipeOp`].
#'
#' @section Methods:
#' Only methods inherited from [`PipeOpTaskPreproc`]/[`PipeOp`].
#'
#' @examples
#' library("mlr3")
#'
#' task = tsk("iris")
#' pop = po("splines")
#'
#' pop$train(list(task))[[1]]$data()
#'
#' pobk = po("splines", Boundary.knots = list(
#'   Petal.Length = c(0, 4), Petal.Width = c(4, 7), Sepal.Length = c(1, 5), Sepal.Width = c(3, 6))
#' )
#' pobk$train(list(task))[[1]]$data()
#'
#' @family PipeOps
#' @template seealso_pipeopslist
#' @include PipeOpTaskPreproc.R
#' @export
PipeOpSplines = R6Class("PipeOpSplines",
  inherit = PipeOpTaskPreproc,
  public = list(
    initialize = function(id = "splines", param_vals = list()) {
      ps = ps(
        type = p_fct(levels = c("polynomial", "natural"), init = "natural", tags = c("train", "predict", "splines", "required")),
        df = p_int(lower = 1, upper = Inf, special_vals = list(NULL), default = NULL, tags = c("train", "predict",  "splines")),
        # NULL is the meaningful default value, it doesn't mean that we pass nothing to default.
        knots = p_uty(default = NULL, custom_check = function(x) check_list(x, any.missing = FALSE, null.ok = TRUE, names = "named"),
          tags = c("train", "predict", "splines")),
        degree = p_int(lower = 1, upper = Inf, default = 3, depends = quote(type == "polynomial"), tags = c("train", "predict", "splines")),
        intercept = p_lgl(default = FALSE, tags = c("train", "predict", "splines")),
        # NULL is the meaningful default value, it doesn't mean that we pass nothing to default.
        Boundary.knots = p_uty(default = NULL, custom_check = function(x) check_list(x, any.missing = FALSE, null.ok = TRUE, names = "named"), 
          tags = c("train", "splines"))
      )
      super$initialize(id = id, param_set = ps, param_vals = param_vals, packages = c("splines", "stats"))
    }
  ),
  private = list(
    .train_dt = function(dt, levels, target) {
      result = list()
      bk = list()
      kn = list()
      pv = self$param_set$get_values(tags = "splines")

      constant = names(dt)[map_lgl(dt, function(x) uniqueN(x, na.rm = TRUE) < 2L)]
      constant = setdiff(constant, names(pv$Boundary.knots))
      if (length(constant)) {
        # nolint next
        stopf("Cannot compute 'Boundary.knots' of features with fewer than two distinct non-missing values: %s. Exclude them using 'affect_columns' or set their 'Boundary.knots'.",
          str_collapse(constant, quote = "'"))
      }

      for (i in colnames(dt)) {
        args = pv
        args$type = NULL
        args$knots = pv$knots[[i]]
        args$Boundary.knots = pv$Boundary.knots[[i]]
        if (pv$type == "polynomial") {
          result[[i]] = invoke(splines::bs, .args = args, x = dt[[i]], warn.outside = FALSE)
        } else {
          result[[i]] = invoke(splines::ns, .args = args, x = dt[[i]])
        }
        colnames(result[[i]]) = paste0(i, ".splines.", seq_len(ncol(result[[i]])))
        bk[[i]] = attributes(result[[i]])$Boundary.knots
        kn[[i]] = attributes(result[[i]])$knots
      }
      self$state$Boundary.knots = bk
      self$state$knots = kn
      # Unnamed, so that as.data.table.list() keeps the matrix column names.
      # For a named list where every matrix had one column, it would only use
      # the list names instead of the column names prefixed with the list names.
      # cbind to avoid make.names in as.data.table.list().
      as.data.table(do.call(cbind, unname(result)))
    },
    .predict_dt = function(dt, levels) {
      pv = self$param_set$get_values(tags = "predict")

      result = list()
      for (i in colnames(dt)) {
        args = pv
        args$type = NULL
        # `df` is ignored when `knots` is given.
        # States from before #1067 that did not store `knots` fall back to `pv$knots`.
        args$knots = self$state$knots[[i]] %??% pv$knots[[i]]
        args$Boundary.knots = self$state$Boundary.knots[[i]]
        if (pv$type == "polynomial") {
          result[[i]] = invoke(splines::bs, .args = args, x = dt[[i]], warn.outside = FALSE)
        } else {
          result[[i]] = invoke(splines::ns, .args = args, x = dt[[i]])
        }
        colnames(result[[i]]) = paste0(i, ".splines.", seq_len(ncol(result[[i]])))
      }
      # See above
      as.data.table(do.call(cbind, unname(result)))
    }
  )
)

mlr_pipeops$add("splines", PipeOpSplines)
