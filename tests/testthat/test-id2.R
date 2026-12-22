source(testthat::test_path("..", "test_models.R"))

make_partable <- function(model) {
  lavaan::lavaanify(
    model$model,
    warn = FALSE,
    auto = TRUE,
    model_type = model$type
  )
}

test_that("id2 returns the two-step object structure", {
  out <- id(
    make_partable(list(
      type = "sem",
      model = test_models$sem_complex$model
    )),
    twostep = TRUE,
    lav_fun = NA
  )

  expect_s3_class(out, "semid2")
  expect_named(out, c("id_model_type", "id_cfa", "id_reg", "partable", "lav_fun", "scaling", "print_options"))
  expect_s3_class(out$id_cfa, "semid")
  expect_s3_class(out$id_reg, "semid")
})

test_that("id2 printing shows both steps", {
  out <- capture.output(
    print(
      id2(
        make_partable(list(
          type = "sem",
          model = test_models$sem_complex$model
        )),
        lav_fun = NA
      )
    )
  )

  expect_true(any(grepl("Two-Step Rule Check", out)))
  expect_true(any(grepl("Step 1: Measurement Model", out)))
  expect_true(any(grepl("Step 2: Latent Variable/Structural Model", out)))
})

test_that("id2() creates the expected CFA and simultaneous-equations partables", {
  model <- test_models$sem_complex$model

  expect_no_error(
    out <- id2(model, lav_fun = "sem")
  )

  expect_s3_class(out, "semid2")
  expect_s3_class(out$id_cfa, "semid")
  expect_s3_class(out$id_reg, "semid")

  cfa_pt <- out$id_cfa$partable
  reg_pt <- out$id_reg$partable

  # Step 1: measurement relations remain unchanged.
  expect_true(any(
    cfa_pt$lhs == "L1" &
      cfa_pt$op == "=~" &
      cfa_pt$rhs == "Y1"
  ))

  expect_true(any(
    cfa_pt$lhs == "L2" &
      cfa_pt$op == "=~" &
      cfa_pt$rhs == "Y6"
  ))

  # Step 1: the latent structural path becomes a covariance.
  expect_false(any(
    cfa_pt$lhs == "L2" &
      cfa_pt$op == "~" &
      cfa_pt$rhs == "L1"
  ))

  expect_true(any(
    cfa_pt$op == "~~" &
      (
        (cfa_pt$lhs == "L2" & cfa_pt$rhs == "L1") |
          (cfa_pt$lhs == "L1" & cfa_pt$rhs == "L2")
      )
  ))

  # Step 2: the latent structural path remains a regression.
  expect_true(any(
    reg_pt$lhs == "L2" &
      reg_pt$op == "~" &
      reg_pt$rhs == "L1"
  ))

  # Step 2: observed measurement-indicator loadings are removed.
  expect_false(any(
    reg_pt$op == "=~" &
      reg_pt$rhs %in% c("Y1", "Y2", "Y3", "Y4", "Y5", "Y6")
  ))

  # Step 2: causal indicators become regressions.
  expect_true(any(
    reg_pt$lhs == "L1" &
      reg_pt$op == "~" &
      reg_pt$rhs == "X1"
  ))

  # Confirm the transformed components carry their intended classifications.
  expect_identical(out$id_cfa$id_model_type, "cfa")
  expect_identical(out$id_reg$id_model_type, "reg")
})

test_that("id2() rejects non-SEM models", {
  model <- test_models$cfa_three_pass$model
  expect_error(
    id2(model, lav_fun = "cfa"),
    "only applicable to full SEMs"
  )

  model <- test_models$reg_pass$model
  expect_error(
    id2(model, lav_fun = "sem"),
    "only applicable to full SEMs"
  )
})

test_that("sem_to_cfa() and sem_to_reg() produce valid partables", {
  partable <- make_partable(test_models$sem_complex)

  expect_no_error(
    cfa_pt <- sem_to_cfa(partable)
  )
  expect_no_error(
    reg_pt <- sem_to_reg(partable)
  )

  expect_identical(class(cfa_pt), class(partable))
  expect_identical(class(reg_pt), class(partable))

  expect_identical(classify_model(cfa_pt), "cfa")
  expect_identical(classify_model(reg_pt), "reg")

  expect_false(any(cfa_pt$op == "~"))
  expect_false(any(cfa_pt$op == "<~"))
  expect_false(any(reg_pt$op == "=~"))
})

test_that("sem_to_reg() leaves no observed indicators", {
  pt <- lavaan::lavaanify(test_models$sem_basic$model)  # use the same options id2() uses
  pt2 <- sem_to_reg(pt)
  expect_false(any(grepl("^y", c(pt2$lhs, pt2$rhs))))
  expect_setequal(get_partable_vars(pt2, "ov")$ov, c("L1", "L2"))
})

test_that("indicator regressions and indicator/non-indicator covariances are flagged", {
  flagged <- c(
    "Y1 ~ X1",       # indicator as outcome
    "L1 ~ Y1",       # indicator as predictor
    "Y1 ~~ X1"       # indicator/non-indicator covariance
  )
  for (extra in flagged) {
    pt <- lavaan::lavaanify(paste(test_models$sem_basic$model, extra, sep = "\n"))
    expect_true(has_ind_struc(pt), info = extra)
    expect_error(id2(paste(test_models$sem_basic$model, extra, sep = "\n")), "indicator")
  }
})

test_that("measurement-only extras are not flagged", {
  ok <- c(
    "",             # plain SEM with an exogenous observed predictor
    "Y1 ~~ Y4",     # correlated errors across factors
    "Y1 ~~ Y2"      # correlated errors within a factor
  )
  for (extra in ok) {
    pt <- lavaan::lavaanify(paste(test_models$sem_exogenous_x_basic$model, extra, sep = "\n"))
    expect_false(has_ind_struc(pt), info = extra)
  }
})