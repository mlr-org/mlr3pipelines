context("PipeOpImputeLearner")

test_that("PipeOpImputeLearner - simple tests", {
  skip_if_not_installed("rpart")
  set.seed(1)
  # the diabetes task has several missing values
  task = mlr_tasks$get("diabetes")
  po = PipeOpImputeLearner$new(learner = lrn("regr.rpart"))
  tsk1 = po$train(list(task))[[1]]
  expect_true(all(tsk1$missings() == 0))
  tsk2 = po$predict(list(task))[[1]]
  expect_true(all(tsk2$missings() == 0))


  # Only imputes relevant columns
  mdata = data.table(
    a = c(1, 2, 3, 4, 5, NA),
    b = c(1, 2, 3, 4, 5, 6),
    c = c(1L, 2L, 3L, 4L, 5L, NA),
    d = factor(c(letters[1:5], NA), levels = letters[1:6]),
    e = factor(letters[1:6], levels = letters[1:6])
  )
  tsk3 = TaskRegr$new("b", mdata, target = "b")
  po = po("imputelearner", learner = lrn("regr.rpart"))
  out = po$train(list(tsk3))[[1]]
  expect_true(!out$missings()["d"] == 0)
  expect_true(all(out$missings()[c("a", "c")] == 0))
  out = po$predict(list(tsk3))[[1]]
  expect_true(!out$missings()["d"] == 0)
  expect_true(all(out$missings()[c("a", "c")] == 0))

  po = po("imputelearner", learner = lrn("classif.rpart"))
  out = po$train(list(tsk3))[[1]]
  expect_true(out$missings()["d"] == 0)
  expect_true(!all(out$missings()[c("a", "c")] == 0))
  out = po$predict(list(tsk3))[[1]]
  expect_true(out$missings()["d"] == 0)
  expect_true(!all(out$missings()[c("a", "c")] == 0))
})

test_that("PipeOpImputeLearner", {
  skip_if_not_installed("rpart")
  skip_on_cran()  # slow test, so we don't do it on cran
  set.seed(2)
  task = mlr_tasks$get("diabetes")
  expect_datapreproc_pipeop_class(PipeOpImputeLearner,
    constargs = list("learner" = lrn("regr.rpart")),
    task = task,
    predict_rows_independent = FALSE,
    affect_context_independent = FALSE,
    check_ps_default_values = FALSE)

  mdata = data.table(
    stringsAsFactors = FALSE,
    a = c(1, 2, 3, 4, 5, NA),
    b = c(1, 2, 3, 4, 5, 6),
    c = c(1L, 2L, 3L, 4L, 5L, NA),
    d = factor(c(letters[1:5], NA), levels = letters[1:6]),
    e = factor(letters[1:6], levels = letters[1:6]),
    f = ordered(c(letters[1:5], NA), levels = letters[1:6]),
    g = ordered(letters[1:6], levels = letters[1:6]),
    j = c(TRUE, FALSE, TRUE, FALSE, TRUE, FALSE),
    k = c(TRUE, FALSE, TRUE, FALSE, TRUE, NA),
    l = factor(letters[rep(1:2, 3)])
  )
  task = TaskClassif$new("mdata", as_data_backend(mdata), target = "l")

  expect_datapreproc_pipeop_class(PipeOpImputeLearner, task = task,
    affect_context_independent = FALSE, predict_rows_independent = FALSE,
    constargs = list("learner" = lrn("regr.rpart")),
    check_ps_default_values = FALSE)

  expect_datapreproc_pipeop_class(PipeOpImputeLearner, task = task,
    affect_context_independent = FALSE, predict_rows_independent = FALSE,
    constargs = list("learner" = lrn("classif.rpart")),
    check_ps_default_values = FALSE)
})

test_that("Test imputation matches, edge cases", {
  mdata = data.table(
    stringsAsFactors = FALSE,
    b = c(2, 4, 2, 4, NA, NA),
    d = factor(c(letters[rep(1L, 4)], "b", NA)),
    l = factor(letters[rep(1:2, 3)])
  )
  task = TaskClassif$new("mdata", as_data_backend(mdata), target = "l")

  po = PipeOpImputeLearner$new(learner = lrn("regr.featureless"))
  out = po$train(list(task))[[1]]$data()
  expect_true(!anyNA(out$b))
  expect_true(all(out$b[5:6] == 3))
  out = po$predict(list(task))[[1]]$data()
  expect_true(!anyNA(out$b))
  expect_true(all(out$b[5:6] == 3))

  po = PipeOpImputeLearner$new(learner = lrn("classif.featureless"))
  out = po$train(list(task))[[1]]$data()
  expect_true(!anyNA(out$d))
  expect_true(all(out$d[6] == "a"))
  out = po$predict(list(task))[[1]]$data()
  expect_true(!anyNA(out$d))
  expect_true(all(out$d[6] == "a"))

  # Full NA
  mdata = data.table(
    stringsAsFactors = FALSE,
    b = as.numeric(c(NA, NA, NA)),
    d = factor(c(letters[rep(1L, 4)], "b", NA)),
    l = factor(letters[rep(1:2, 3)])
  )
  task = TaskClassif$new("mdata", mdata, target = "l")
  po = PipeOpImputeLearner$new(learner = lrn("regr.featureless"))
  out = po$train(list(task))[[1]]$data()
  expect_true(!anyNA(out$b))
  expect_true(all(out$b == 0))
  out = po$predict(list(task))[[1]]$data()
  expect_true(!anyNA(out$b))
  expect_true(all(out$b == 0))

  mdata = data.table(
    stringsAsFactors = FALSE,
    b = as.numeric(c(NA, NA, NA)),
    d = factor(rep(NA, 6), levels = letters[1]),
    l = factor(letters[rep(1:2, 3)])
  )
  task = TaskClassif$new("mdata", mdata, target = "l")
  po = PipeOpImputeLearner$new(learner = lrn("classif.featureless"))
  out = po$train(list(task))[[1]]$data()
  expect_true(!anyNA(out$d))
  expect_true(all(out$d == "a"))
  out = po$predict(list(task))[[1]]$data()
  expect_true(!anyNA(out$d))
  expect_true(all(out$d == "a"))
})

test_that("PipeOpImputeLearner - model active binding to state", {
  po = PipeOpImputeLearner$new(learner = lrn("regr.featureless"))
  task = mlr_tasks$get("diabetes")

  # before training states are NULL and learner_model is the wrapped learner
  expect_null(po$state)
  expect_equal(po$learner$state, po$state)
  expect_equal(po$learner, po$learner_model)

  # after training learner's state is NULL
  train_out = po$train(list(task))
  train_state = po$state
  expect_null(po$learner$state)
  # after training learner_model is a Multiplicity of Learners, named by feature, with the models of the state
  models = po$state$model
  expect_class(po$learner_model, "Multiplicity")
  expect_equal(names(models), names(po$learner_model))
  expect_true(all(pmap_lgl(list(map(models, .f = "model"), map(po$learner_model, .f = "model")), .f = all.equal)))

  # after predicting state is unchanged and models still are equivalent
  predict_out = po$predict(list(task))
  expect_equal(po$state, train_state)
  expect_null(po$learner$state)
  expect_equal(names(models), names(po$learner_model))
  expect_true(all(pmap_lgl(list(map(models, .f = "model"), map(po$learner_model, .f = "model")), .f = all.equal)))

  # deprecated learner_models still works, but warns (setup.R disables deprecation warnings)
  oldopts = options(mlr3.warn_deprecated = TRUE)
  on.exit(options(oldopts), add = TRUE)
  expect_warning({learner_models = po$learner_models}, class = "Mlr3WarningDeprecated")
  expect_equal(map(learner_models, .f = "model"), map(po$learner_model, .f = "model"))
  expect_error({po$learner_models = list()}, "read-only")
})

test_that("PipeOpImputeLearner - learner_model omits features imputed by sampling, handles Multiplicity", {
  task = tsk("mtcars")$select(c("cyl", "hp"))
  task$cbind(data.table(..row_id = task$row_ids, allna = NA_real_))
  po = PipeOpImputeLearner$new(learner = lrn("regr.featureless"))
  po$train(list(task))
  expect_true(is.atomic(po$state$model$allna))
  expect_equal(names(po$learner_model), c("cyl", "hp"))

  po$train(list(Multiplicity(task, task)))
  expect_class(po$learner_model, "Multiplicity")
  expect_length(po$learner_model, 2)
  expect_class(po$learner_model[[1]], "Multiplicity")
  expect_equal(names(po$learner_model[[1]]), c("cyl", "hp"))
})

test_that("marshal", {
  task = tsk("penguins")
  po_im = po("imputelearner", learner = lrn("classif.debug"))
  po_im$train(list(task))

  s = po_im$state
  expect_class(s, "pipeop_impute_learner_state")
  sm = marshal_model(s)
  expect_class(sm, "marshaled")
  su = unmarshal_model(sm)
  expect_equal(s, su)
})

test_that("Imputing zero level factors", {
  # Tasks with zero levels cannot be directly created. However, they can occur within pipelines using FixFactors.
  base_task = TaskClassif$new("test", target = "target", backend = data.table(
    target = factor(c("C1", "C1", "C2", "C2", "C1")),
    fct = factor(rep(NA, 5), levels = "lvl"),
    ord = ordered(rep(NA, 5), levels = "lvl")
  ))
  task = po("fixfactors")$train(list(base_task))[[1L]]
  # Just to be robust for possible changes to FixFactors in the future, since the usage here is a bit hacky
  expect_equal(task$levels(), list(fct = character(0), ord = character(0), target = c("C1", "C2")))

  op = po("imputelearner", learner = lrn("classif.featureless"))
  expect_no_error({
    expect_equal(op$train(list(task))[[1L]]$data(), task$data())
  })
  expect_no_error({
    expect_equal(op$predict(list(task))[[1L]]$data(), task$data())
  })

})

test_that("PipeOpImputeLearner - correct levels, #691", {
  op = po("imputelearner", learner = lrn("classif.featureless"))
  task = TaskRegr$new("test", target = "y", backend = data.table(
    y = seq(1:5),
    x1 = factor(c(NA, "a", "a", "b", "b")),
    x2 = ordered(c(NA, "a", "a", "b", "b"))
  ))

  expect_equal(
    op$train(list(task))[[1L]]$levels(),
    list(x1 = c("a", "b"), x2 = c("a", "b"))
  )
  expect_equal(
    op$predict(list(task))[[1L]]$levels(),
    list(x1 = c("a", "b"), x2 = c("a", "b"))
  )

})

test_that("PipeOpImputeLearner - impute missings for unseen factor levels", {
  skip_if_not_installed("rpart")
  # Construct Learner incapable of handling missings
  learner = lrn("classif.rpart")
  learner$properties = setdiff(learner$properties, "missings")
  # Construct Tasks with unseen factor levels
  task_NA = as_task_classif(data.table(
    target = factor(rep(c("A", "B"), 3)),
    fct = factor(rep(c("a", "b", NA), 2))
  ), target = "target")
  task_noNA = as_task_classif(data.table(
    target = factor(rep(c("A", "B"), 3)),
    fct = factor(rep(c("a", "b", "c"), 2))
  ), target = "target")

  op = po("imputelearner", learner = lrn("classif.featureless"))

  expect_equal(sum(op$train(list(task_NA))[[1]]$missings()), 0)
  expect_equal(sum(op$predict(list(task_noNA))[[1]]$missings()), 0)

  glrn = op %>>% learner
  expect_no_error(glrn$train(task_NA))
  expect_no_error(glrn$predict(task_NA))

})
