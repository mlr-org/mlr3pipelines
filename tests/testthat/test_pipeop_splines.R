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

test_that("prediction uses the knots from training", {
  skip_if_not_installed("splines")
  task = tsk("iris")
  train_rows = seq(1L, 150L, by = 2L)
  test_rows = seq(2L, 150L, by = 2L)
  for (type in c("natural", "polynomial")) {
    op = po("splines", type = type, df = 5L)
    op$train(list(task$clone()$filter(train_rows)))
    result = op$predict(list(task$clone()$filter(test_rows)))[[1L]]$data()
    basis = if (type == "natural") splines::ns else splines::bs
    for (feature in task$feature_names) {
      expected = suppressWarnings(predict(basis(iris[[feature]][train_rows], df = 5L), iris[[feature]][test_rows]))
      expect_equal(unname(as.matrix(result[, paste0(feature, ".splines.", 1:5), with = FALSE])), matrix(expected, ncol = 5L))
    }
    expect_equal(op$predict(list(task$clone()$filter(test_rows[[1L]])))[[1L]]$data(), result[1L])
  }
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
