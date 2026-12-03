source(testthat::test_path("..", "test_models.R"))

make_partable <- function(model) {
  lavaan::lavaanify(
    model$model,
    warn = FALSE,
    auto = TRUE,
    model_type = model$type
  )
}

test_that("scaling returns logical and object outputs", {
  logical_out <- scaling(
    make_partable(test_models$sem_scaling_pass),
    lv = "L1",
    return_type = "logical",
    lav_fun = NA
  )
  object_out <- scaling(
    make_partable(test_models$sem_scaling_pass),
    lv = "L1",
    return_type = "object",
    lav_fun = NA
  )

  expect_identical(logical_out, c(L1 = TRUE))
  expect_s3_class(object_out, "semscale")
  expect_true(object_out$Scaling[[1]]$scaled)
  expect_identical(object_out$Scaling[[1]]$lv, "L1")
  expect_false(object_out$Scaling[[1]]$mean_structure)
})

test_that("explicit equality constraints reduce free parameter counts", {
  partable <- lavaan::lavaanify(
    test_models$sem_explicit_equalities$model,
    warn = FALSE,
    auto = FALSE,
    model.type = "sem"
  )

  expect_equal(get_ntheta(partable), 13)

  redundant_constraint_partable <- lavaan::lavaanify(
    paste(test_models$sem_explicit_equalities$model, "l11 == l31", sep = "\n"),
    warn = FALSE,
    auto = FALSE,
    model.type = "sem"
  )
  expect_equal(get_ntheta(redundant_constraint_partable), 13)

  fixed_loading_partable <- lavaan::lavaanify(
    "L =~ a*x + b*y\nL ~~ NA*L\na == 1",
    warn = FALSE,
    auto = FALSE,
    model.type = "sem"
  )
  expect_equal(get_ntheta(fixed_loading_partable), 2)

  labeled_equality_partable <- lavaan::lavaanify(
    "L =~ a*x + a*y\nL ~~ NA*L",
    warn = FALSE,
    auto = FALSE,
    model.type = "sem"
  )
  expect_equal(get_ntheta(labeled_equality_partable), 2)
})

test_that("scaling printing shows mean structure and the revised messages", {
  pass_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_scaling_pass), lv = "L1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )
  mean_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_scaling_mean_pass), lv = "f1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )
  fail_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_scaling_fail), lv = "L1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )

  expect_true(any(grepl("Latent Variable Scaling", pass_out)))
  expect_true(any(grepl("LV is scaled\\s*:\\s*Yes", pass_out)))
  expect_true(any(grepl("Mean structure\\s*:\\s*No", pass_out)))
  expect_true(any(grepl("Scaling method(s):", pass_out, fixed = TRUE)))
  expect_true(any(grepl("L1", pass_out)))

  expect_true(any(grepl("LV is scaled\\s*:\\s*Yes", mean_out)))
  expect_true(any(grepl("Mean structure\\s*:\\s*Yes", mean_out)))
  expect_true(any(grepl("Scaling method(s):", mean_out, fixed = TRUE)))

  expect_true(any(grepl("Latent Variable Scaling", fail_out)))
  expect_true(any(grepl("Scaling error", fail_out)))
  expect_true(any(grepl("Neither scaling indicator nor fixed latent variance", fail_out, fixed = TRUE)))
})

test_that("scaling printing handles edge cases", {
  two_scaling_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_two_scaling_ind), lv = "L1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )
  zero_loading_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_zero_loading), lv = "L1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )
  negative_loading_out <- capture.output(
    print(
      scaling(make_partable(test_models$sem_negative_loading), lv = "L1", lav_fun = NA),
      print_msgs = TRUE,
      window = 120
    )
  )

  expect_true(any(grepl("Latent Variable Scaling", two_scaling_out)))
  expect_true(any(grepl("Scaling indicator\\(s\\)[\\s\\S]*?Y1, Y2", two_scaling_out, perl = TRUE)))

  expect_true(any(grepl("Latent Variable Scaling", zero_loading_out)))
  expect_true(any(grepl("Scaling indicator\\(s\\)[\\s\\S]*?None", zero_loading_out, perl = TRUE)))

  expect_true(any(grepl("Latent Variable Scaling", negative_loading_out)))
  expect_true(any(grepl("Scaling indicator\\(s\\)[\\s\\S]*?Y1", negative_loading_out, perl = TRUE)))
})