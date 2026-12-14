context("PipeOpClassBalancing")

test_that("PipeOpClassBalancing - basic properties", {
  op = PipeOpClassBalancing$new()
  task = mlr_tasks$get("iris")

  expect_datapreproc_pipeop_class(PipeOpClassBalancing, task = task,
    predict_like_train = FALSE, deterministic_train = FALSE)
})

test_that("PipeOpClassBalancing", {
  op = PipeOpClassBalancing$new()
  task = mlr_tasks$get("diabetes")

  op$param_set$values = list(ratio = 0.5, reference = "major", adjust = "major", shuffle = TRUE)
  nt = op$train(list(task))[[1L]]
  expect_true(table(task$truth())[["pos"]] == table(nt$truth())[["pos"]])
  expect_true(table(task$truth())[["neg"]] > table(nt$truth())[["neg"]])

  op$param_set$values = list(ratio = 0.5, reference = "major", adjust = "minor", shuffle = TRUE)
  nt = op$train(list(task))[[1L]]
  expect_true(table(task$truth())[["pos"]] > table(nt$truth())[["pos"]])
  expect_true(table(task$truth())[["neg"]] == table(nt$truth())[["neg"]])

  op$param_set$values = list(ratio = 0.5, reference = "major", adjust = "all", shuffle = TRUE)
  nt = op$train(list(task))[[1L]]
  expect_true(table(task$truth())[["pos"]] > table(nt$truth())[["pos"]])
  expect_true(table(task$truth())[["neg"]] > table(nt$truth())[["neg"]])
})


test_that("PipeOpClassBalancing: rate and multiple classes", {
  task = mlr_tasks$get("zoo")
  op = PipeOpClassBalancing$new()
  intbl = table(task$truth())

  op$param_set$values$reference = "nonmajor"
  op$param_set$values$adjust = "downsample"
  nt = op$train(list(task))[[1L]]
  outtbl = intbl
  outtbl[outtbl > 10] = 10
  expect_equal(table(nt$truth()), outtbl)

  op$param_set$values$reference = "nonmajor"
  op$param_set$values$adjust = "upsample"
  nt = op$train(list(task))[[1L]]
  outtbl = intbl
  outtbl[outtbl < 10] = 10
  expect_equal(table(nt$truth()), outtbl)

  op$param_set$values$reference = "nonmajor"
  op$param_set$values$adjust = "major"
  nt = op$train(list(task))[[1L]]
  outtbl = intbl
  outtbl[which.max(outtbl)] = 10
  expect_equal(table(nt$truth()), outtbl)

  op$param_set$values$reference = "nonmajor"
  op$param_set$values$adjust = "minor"
  nt = op$train(list(task))[[1L]]
  outtbl = intbl
  outtbl[which.min(outtbl)] = 10
  expect_equal(table(nt$truth()), outtbl)

  op$param_set$values$reference = "one"
  op$param_set$values$adjust = "all"
  nt = op$train(list(task))[[1L]]
  outtbl = intbl
  outtbl[TRUE] = 1
  expect_equal(table(nt$truth()), outtbl)
})

test_that("PipeOpClassBalancing ignores classes without rows", {
  task = tsk("zoo")
  task$filter(task$row_ids[task$truth() != "fish"])
  task_dropped = task$clone(deep = TRUE)$droplevels()
  op = po("classbalancing", ratio = 1.5)

  for (reference in op$param_set$levels$reference) {
    for (adjust in op$param_set$levels$adjust) {
      op$param_set$set_values(reference = reference, adjust = adjust)
      nt = op$train(list(task))[[1L]]
      nt_dropped = op$train(list(task_dropped))[[1L]]
      info = paste(reference, adjust)
      expect_identical(nt$class_names, task$class_names, info = info)
      expect_identical(table(nt$truth())[["fish"]], 0L, info = info)
      expect_identical(table(nt$truth())[task_dropped$class_names], table(nt_dropped$truth()), info = info)
    }
  }

  task = tsk("iris")$filter(1:100)
  for (reference in c("all", "minor")) {
    nt = po("classbalancing", reference = reference)$train(list(task))[[1L]]
    expect_identical(c(table(nt$truth())), c(setosa = 50L, versicolor = 50L, virginica = 0L))
  }
})

test_that("PipeOpClassBalancing with a single observed class", {
  task = tsk("iris")$filter(1:50)
  op = po("classbalancing", ratio = 2)

  expected_class = c(all = 100L, major = 100L, minor = 100L, nonmajor = 50L, nonminor = 50L, upsample = 100L,
    downsample = 50L)
  expected_one = c(all = 2L, major = 2L, minor = 2L, nonmajor = 50L, nonminor = 50L, upsample = 50L, downsample = 2L)
  for (reference in op$param_set$levels$reference) {
    expected = if (reference == "one") expected_one else expected_class
    for (adjust in op$param_set$levels$adjust) {
      op$param_set$set_values(reference = reference, adjust = adjust)
      nt = op$train(list(task))[[1L]]
      expect_identical(c(table(nt$truth())), c(setosa = expected[[adjust]], versicolor = 0L, virginica = 0L),
        info = paste(reference, adjust))
    }
  }

  task = tsk("iris")$filter(integer(0))
  for (adjust in op$param_set$levels$adjust) {
    op$param_set$set_values(reference = "major", adjust = adjust)
    expect_identical(op$train(list(task))[[1L]]$nrow, 0L)
  }
})
