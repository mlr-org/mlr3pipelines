context("PipeOpSplines")

skip_on_cran()

test_that("PipeOpSplines - basic properties", {
  skip_if_not_installed("splines")
  task = mlr_tasks$get("iris")
  expect_datapreproc_pipeop_class(PipeOpSplines, task = task)
  expect_datapreproc_pipeop_class(PipeOpSplines, constargs = list(param_vals = list(df = 5L)), task = task)
  expect_datapreproc_pipeop_class(PipeOpSplines, constargs = list(param_vals = list(type = "polynomial", df = 5L)),
    task = task)
})

test_that("prediction equals predict() of splines::ns() and splines::bs()", {
  skip_if_not_installed("splines")
  task = tsk("iris")
  train_rows = seq(1L, 150L, by = 2L)
  test_rows = seq(2L, 150L, by = 2L)
  quantiles = function(probs) sapply(task$feature_names, function(f) quantile(iris[[f]][train_rows], probs),
    simplify = FALSE)
  knots = quantiles(c(0.3, 0.6))
  boundary = quantiles(c(0.1, 0.9))
  settings = list(
    list(type = "natural"),
    list(type = "natural", df = 5L),
    list(type = "natural", df = 3L, intercept = TRUE),
    list(type = "natural", knots = knots, Boundary.knots = boundary),
    list(type = "polynomial"),
    list(type = "polynomial", df = 5L),
    list(type = "polynomial", df = 4L, degree = 2L, intercept = TRUE),
    list(type = "polynomial", degree = 1L, knots = knots, Boundary.knots = boundary)
  )
  for (i in seq_along(settings)) {
    pv = settings[[i]]
    op = po("splines", param_vals = pv)
    op$train(list(task$clone()$filter(train_rows)))
    result = op$predict(list(task$clone()$filter(test_rows)))[[1L]]$data()
    basis = if (pv$type == "natural") splines::ns else splines::bs
    for (feature in task$feature_names) {
      args = pv
      args$type = NULL
      args$knots = pv$knots[[feature]]
      args$Boundary.knots = pv$Boundary.knots[[feature]]
      expected = suppressWarnings(
        predict(invoke(basis, x = iris[[feature]][train_rows], .args = args), iris[[feature]][test_rows])
      )
      actual = as.matrix(result[, startsWith(names(result), feature), with = FALSE])
      expect_equal(unname(actual), matrix(expected, nrow = length(test_rows)),
        info = sprintf("setting %i, feature %s", i, feature))
    }
    expect_equal(op$predict(list(task$clone()$filter(test_rows[[1L]])))[[1L]]$data(), result[1L])
  }
})

test_that("output columns are always named <feature>.splines.<i>", {
  skip_if_not_installed("splines")
  task = tsk("iris")$select(c("Petal.Length", "Sepal.Width"))
  op = po("splines")
  expected = c("Petal.Length.splines.1", "Sepal.Width.splines.1")
  expect_equal(op$train(list(task))[[1L]]$feature_names, expected)
  expect_equal(op$predict(list(task))[[1L]]$feature_names, expected)

  op = po("splines", knots = list(Petal.Length = c(3, 5)))
  expected = c(paste0("Petal.Length.splines.", 1:3), "Sepal.Width.splines.1")
  expect_equal(op$train(list(task))[[1L]]$feature_names, expected)
  expect_equal(op$predict(list(task))[[1L]]$feature_names, expected)
})

test_that("output column names keep non-syntactic feature names", {
  skip_if_not_installed("splines")
  # mlr3 versions before 0.23.0 do not allow non-syntactic column names
  skip_if(packageVersion("mlr3") < "0.23.0")
  task = as_task_regr(data.table(y = 1:10, `my feature` = 1:10, `a-b` = 10:1), target = "y")
  op = po("splines", knots = list(`a-b` = 5))
  expected = c("a-b.splines.1", "a-b.splines.2", "my feature.splines.1")
  expect_equal(op$train(list(task))[[1L]]$feature_names, expected)
  expect_equal(op$predict(list(task))[[1L]]$feature_names, expected)
})

test_that("constant features give an error unless Boundary.knots are given", {
  skip_if_not_installed("splines")
  task = as_task_regr(data.table(y = 1:10, x = c(NA, rep(3, 9)), z = 1:10), target = "y")
  for (type in c("natural", "polynomial")) {
    expect_error(po("splines", type = type)$train(list(task)), "fewer than two distinct non-missing values: 'x'\\.")
    expect_task(po("splines", type = type, Boundary.knots = list(x = c(0, 10)))$train(list(task))[[1L]])
  }
})

test_that("only numeric and integer features are affected", {
  skip_if_not_installed("splines")
  task = tsk("german_credit")
  numerics = task$feature_types[type %in% c("numeric", "integer"), id]
  others = setdiff(task$feature_names, numerics)
  expect_true(length(others) > 0L)

  op = po("splines", df = 2L)
  trained = op$train(list(task))[[1]]
  expect_equal(trained$data(cols = others), task$data(cols = others))
  expect_set_equal(setdiff(trained$feature_names, others), paste0(rep(numerics, each = 2L), ".splines.", 1:2))
  expect_equal(op$predict(list(task))[[1]]$data(), trained$data())

  expect_task(po("splines")$train(list(task))[[1]])
})

test_that("degree follows the Paradox dormant-value contract", {
  skip_if_not_installed("splines")
  if (packageVersion("paradox") < "2.0.0") {
    expect_error(po("splines", type = "natural", degree = 3))
  } else {
    splines = po("splines", type = "natural", degree = 3)

    expect_identical(splines$param_set$values$degree, 3L)
    expect_false("degree" %in% names(splines$param_set$get_values()))

    splines$param_set$values$type = "polynomial"
    expect_identical(splines$param_set$get_values()$degree, 3L)
  }
})

test_that("results are identical as when calculating by hand", {
  skip_if_not_installed("splines")
  type = list("natural", "polynomial")
  intercept = list(TRUE, FALSE)
  degree = list(1, 2, 3, 4, 5)
  df = list(1, 2, 3, 4, 5)
  task = tsk("iris")
  for (j in degree) {
    for (k in intercept) {
    po = po("splines", type = "polynomial", df = j + 1, degree = j, intercept = k)
    result = po$train(list(task))[[1]]$data()[, -1]
    result_calc = as.data.table(
      cbind(
      splines::bs(iris$Petal.Length, df = j + 1, degree = j, intercept = k),
      splines::bs(iris$Petal.Width, df = j + 1, degree = j, intercept = k),
      splines::bs(iris$Sepal.Length, df = j + 1, degree = j, intercept = k),
      splines::bs(iris$Sepal.Width, df = j + 1, degree = j, intercept = k)))
    expect_equal(unname(as.matrix(result)), unname(as.matrix(result_calc)))
    }
  }
  for (j in degree) {
    for (k in intercept) {
      po = po("splines", type = "natural", df = j + 1, intercept = k)
      result = po$train(list(task))[[1]]$data()[, -1]
      result_calc = as.data.table(
        cbind(
        splines::ns(iris$Petal.Length, df = j + 1, intercept = k),
        splines::ns(iris$Petal.Width, df = j + 1, intercept = k),
        splines::ns(iris$Sepal.Length, df = j + 1, intercept = k),
        splines::ns(iris$Sepal.Width, df = j + 1, intercept = k)))
      expect_equal(unname(as.matrix(result)), unname(as.matrix(result_calc)))
    }
  }
})

test_that("Selector", {
  skip_if_not_installed("splines")
  type = list("natural", "polynomial")
  intercept = list(TRUE, FALSE)
  selector = list("Petal.Length", "Sepal.Length", "Petal.Width", "Sepal.Width")
  degree = list(1, 2, 3, 4, 5)
  df = list(1, 2, 3, 4, 5)
  task = tsk("iris")
  for (i in selector) {
    for (j in degree) {
      for (k in intercept) {
        po = po("splines", type = "polynomial", df = j + 1, degree = j, intercept = k, affect_columns = selector_grep(i))
        result = po$train(list(task))[[1]]$data()[, -1]
        result_calc = as.data.table(
          cbind(
            splines::bs(iris[[i]], df = j + 1, degree = j, intercept = k)))
        expect_subset(unname(as.matrix(result_calc)), unname(as.matrix(result)))
      }
    }
  }
  for (i in selector) {
    for (j in degree) {
      for (k in intercept) {
        po = po("splines", type = "natural", df = j + 1, intercept = k, affect_columns = selector_grep(i))
        result = po$train(list(task))[[1]]$data()[, -1]
        result_calc = as.data.table(
          cbind(
            splines::ns(iris[[i]], df = j + 1, intercept = k)))
        expect_subset(unname(as.matrix(result_calc)), unname(as.matrix(result)))
      }
    }
  }
})


test_that("Boundary Knots and Knots", {
  skip_if_not_installed("splines")
  type = list("natural", "polynomial")
  intercept = list(TRUE, FALSE)
  degree = list(1, 2, 3, 4, 5)
  df = list(1, 2, 3, 4, 5)
  Boundary.knots = list()

  for (col in names(iris)) {
    if (is.numeric(iris[[col]])) {
      Boundary.knots[[col]] = quantile(iris[[col]], probs = seq(0.1, 0.9, length.out = 2), na.rm = TRUE)
    }
  }
  knots = list()
  task = tsk("iris")

  for (j in degree) {
    for (col in names(iris)) {
      if (is.numeric(iris[[col]])) {
        knots[[col]] = quantile(iris[[col]], probs = seq(0.2, 0.8, length.out = (j + 1) - length(Boundary.knots[[col]])), na.rm = TRUE)
      }
    }
    for (k in intercept) {
      po = po("splines", type = "polynomial", df = j + 1, degree = j, intercept = k, knots = knots, Boundary.knots = Boundary.knots)
      result = po$train(list(task))[[1]]$data()[, -1]
      result_calc = as.data.table(
        cbind(
          suppressWarnings(splines::bs(iris$Petal.Length, df = j + 1,  degree = j, intercept = k, knots = knots[["Petal.Length"]], Boundary.knots = Boundary.knots[["Petal.Length"]])),
          suppressWarnings(splines::bs(iris$Petal.Width, df = j + 1,  degree = j, intercept = k, knots = knots[["Petal.Width"]], Boundary.knots = Boundary.knots[["Petal.Width"]])),
          suppressWarnings(splines::bs(iris$Sepal.Length, df = j + 1,  degree = j, intercept = k, knots = knots[["Sepal.Length"]], Boundary.knots = Boundary.knots[["Sepal.Length"]])),
          suppressWarnings(splines::bs(iris$Sepal.Width, df = j + 1,  degree = j, intercept = k, knots = knots[["Sepal.Width"]], Boundary.knots = Boundary.knots[["Sepal.Width"]]))))
      expect_equal(unname(as.matrix(result_calc)), unname(as.matrix(result)))
    }
  }
  for (j in degree) {
    for (col in names(iris)) {
      if (is.numeric(iris[[col]])) {
        knots[[col]] = quantile(iris[[col]], probs = seq(0.2, 0.8, length.out = (j + 1) - length(Boundary.knots[[col]])), na.rm = TRUE)
      }
    }
    for (k in intercept) {
      po = po("splines", type = "natural", df = j + 1, intercept = k, knots = knots, Boundary.knots = Boundary.knots)
      result = po$train(list(task))[[1]]$data()[, -1]
      result_calc = as.data.table(
        cbind(
          splines::ns(iris$Petal.Length, df = j + 1, intercept = k, knots = knots[["Petal.Length"]], Boundary.knots = Boundary.knots[["Petal.Length"]]),
          splines::ns(iris$Petal.Width, df = j + 1, intercept = k, knots = knots[["Petal.Width"]], Boundary.knots = Boundary.knots[["Petal.Width"]]),
          splines::ns(iris$Sepal.Length, df = j + 1, intercept = k, knots = knots[["Sepal.Length"]], Boundary.knots = Boundary.knots[["Sepal.Length"]]),
          splines::ns(iris$Sepal.Width, df = j + 1, intercept = k, knots = knots[["Sepal.Width"]], Boundary.knots = Boundary.knots[["Sepal.Width"]])))
      expect_equal(unname(as.matrix(result_calc)), unname(as.matrix(result)))
    }
  }
})
