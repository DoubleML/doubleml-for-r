context("Unit tests for exception handling of non-finite and boundary predictions")

library("mlr3learners")

lgr::get_logger("mlr3")$set_threshold("warn")

LearnerClassifConst = R6::R6Class("LearnerClassifConst",
  inherit = mlr3::LearnerClassif,
  public = list(
    prob_one = 0.5,
    initialize = function(prob_one = 0.5) {
      self$prob_one = prob_one
      super$initialize(
        id = "classif.const",
        feature_types = c("numeric", "integer"),
        predict_types = "prob",
        properties = "twoclass"
      )
    }
  ),
  private = list(
    .train = function(task) list(),
    .predict = function(task) {
      n = task$nrow
      p1 = rep(self$prob_one, n)
      prob = cbind("0" = 1 - p1, "1" = p1)
      list(prob = prob)
    }
  )
)

test_that("IIVM throws error on boundary propensity scores when trimming_threshold = 0", {
  set.seed(3141)
  double_mliivm_obj = DoubleMLIIVM$new(
    data = data_iivm$dml_data,
    n_folds = 5,
    ml_g = mlr3::lrn("regr.rpart", cp = 0.01, minsplit = 20),
    ml_m = mlr3::lrn("classif.rpart", cp = 0.01, minsplit = 20),
    ml_r = mlr3::lrn("classif.rpart", cp = 0.01, minsplit = 20),
    dml_procedure = "dml2",
    trimming_threshold = 0,
    score = "LATE"
  )
  msg = "Estimated probabilities / propensity scores for ml_m must be in \\(0, 1\\)"
  expect_error(double_mliivm_obj$fit(), regexp = msg)

  set.seed(3141)
  double_mliivm_trimmed = DoubleMLIIVM$new(
    data = data_iivm$dml_data,
    n_folds = 5,
    ml_g = mlr3::lrn("regr.rpart", cp = 0.01, minsplit = 20),
    ml_m = mlr3::lrn("classif.rpart", cp = 0.01, minsplit = 20),
    ml_r = mlr3::lrn("classif.rpart", cp = 0.01, minsplit = 20),
    dml_procedure = "dml2",
    trimming_threshold = 1e-12,
    score = "LATE"
  )
  double_mliivm_trimmed$fit()
  expect_true(is.finite(double_mliivm_trimmed$coef))
  expect_true(is.finite(double_mliivm_trimmed$se))
  double_mliivm_trimmed$bootstrap(method = "normal", n_rep_boot = 50)
  expect_true(all(is.finite(double_mliivm_trimmed$boot_coef)))
})

test_that("IRM throws error on boundary propensity scores when trimming_threshold = 0", {
  for (score in c("ATE", "ATTE")) {
    for (prob_one in c(0, 1)) {
      dml_irm_obj = DoubleMLIRM$new(
        data = data_irm$dml_data,
        n_folds = 2,
        ml_g = mlr3::lrn("regr.rpart"),
        ml_m = LearnerClassifConst$new(prob_one),
        score = score,
        trimming_threshold = 0
      )
      msg = "Estimated probabilities / propensity scores for ml_m must be in \\(0, 1\\)"
      expect_error(dml_irm_obj$fit(), regexp = msg)

      dml_irm_trimmed = DoubleMLIRM$new(
        data = data_irm$dml_data,
        n_folds = 2,
        ml_g = mlr3::lrn("regr.rpart"),
        ml_m = LearnerClassifConst$new(prob_one),
        score = score,
        trimming_threshold = 1e-12
      )
      dml_irm_trimmed$fit()
      expect_true(is.finite(dml_irm_trimmed$coef))
    }
  }
})

test_that("SSM checks propensity score ml_m in (0, 1) and selection prob ml_pi in (0, 1]", {
  for (score in c("missing-at-random", "nonignorable")) {
    dml_data = if (score == "missing-at-random") {
      data_ssm_mar$dml_data
    } else {
      data_ssm_nonignorable$dml_data
    }

    for (prob_one in c(0, 1)) {
      dml_ssm_bad_m = DoubleMLSSM$new(
        data = dml_data,
        n_folds = 2,
        ml_g = mlr3::lrn("regr.rpart"),
        ml_pi = LearnerClassifConst$new(0.5),
        ml_m = LearnerClassifConst$new(prob_one),
        score = score,
        trimming_threshold = 0
      )
      msg_m = "Estimated probabilities / propensity scores for ml_m must be in \\(0, 1\\)"
      expect_error(dml_ssm_bad_m$fit(), regexp = msg_m)
    }

    dml_ssm_bad_pi = DoubleMLSSM$new(
      data = dml_data,
      n_folds = 2,
      ml_g = mlr3::lrn("regr.rpart"),
      ml_pi = LearnerClassifConst$new(0),
      ml_m = LearnerClassifConst$new(0.5),
      score = score,
      trimming_threshold = 0
    )
    msg_pi = "Estimated probabilities / propensity scores for ml_pi must be in \\(0, 1\\]"
    expect_error(dml_ssm_bad_pi$fit(), regexp = msg_pi)

    dml_ssm_trimmed_pi = DoubleMLSSM$new(
      data = dml_data,
      n_folds = 2,
      ml_g = mlr3::lrn("regr.rpart"),
      ml_pi = LearnerClassifConst$new(0),
      ml_m = LearnerClassifConst$new(0.5),
      score = score,
      trimming_threshold = 1e-12
    )
    dml_ssm_trimmed_pi$fit()
    expect_true(is.finite(dml_ssm_trimmed_pi$coef))

    dml_ssm_pi_one = DoubleMLSSM$new(
      data = dml_data,
      n_folds = 2,
      ml_g = mlr3::lrn("regr.rpart"),
      ml_pi = LearnerClassifConst$new(1),
      ml_m = LearnerClassifConst$new(0.5),
      score = score,
      trimming_threshold = 0
    )
    dml_ssm_pi_one$fit()
    expect_true(is.finite(dml_ssm_pi_one$coef))
  }
})

test_that("Non-propensity boundary predictions and no-cross-fitting still succeed", {
  # IIVM with always_takers = FALSE / never_takers = FALSE sets r0_hat = 0 / r1_hat = 1
  dml_iivm_subgroups = DoubleMLIIVM$new(
    data = data_iivm$dml_data,
    n_folds = 2,
    ml_g = mlr3::lrn("regr.rpart"),
    ml_m = LearnerClassifConst$new(0.5),
    ml_r = LearnerClassifConst$new(0),
    subgroups = list(always_takers = FALSE, never_takers = FALSE),
    trimming_threshold = 0
  )
  dml_iivm_subgroups$fit()
  expect_true(is.finite(dml_iivm_subgroups$coef))

  # IRM with binary outcome (ml_g predicting 0/1) and no cross-fitting (n_folds = 2)
  dml_irm_nocf = DoubleMLIRM$new(
    data = data_irm_binary$dml_data,
    n_folds = 2,
    ml_g = LearnerClassifConst$new(1),
    ml_m = LearnerClassifConst$new(0.5),
    trimming_threshold = 0,
    apply_cross_fitting = FALSE
  )
  dml_irm_nocf$fit()
  expect_true(is.finite(dml_irm_nocf$coef))

  # PLR with classifier ml_m predicting 0/1
  dml_plr_const = DoubleMLPLR$new(
    data = data_irm$dml_data,
    n_folds = 2,
    ml_l = mlr3::lrn("regr.rpart"),
    ml_m = LearnerClassifConst$new(1)
  )
  dml_plr_const$fit()
  expect_true(is.finite(dml_plr_const$coef))
})

test_that("Non-finite predictions trigger informative errors", {
  for (bad_val in c(NA_real_, NaN, Inf, -Inf)) {
    expect_error(
      check_finite_predictions(c(0.1, bad_val), learner_id = "regr.mock", nuisance_id = "nuis_g"),
      regexp = "Predictions from learner regr\\.mock for nuis_g are not finite\\."
    )

    mock_rr = list(
      learner = list(id = "regr.mock"),
      task = list(id = "nuis_l"),
      prediction = function(set = "test") {
        data.table::data.table(row_ids = 1:2, response = c(1.0, bad_val))
      }
    )
    expect_error(
      extract_prediction(list(mock_rr), task_type = "regr", n_obs = 2),
      regexp = "Predictions from learner regr\\.mock for nuis_l are not finite\\."
    )
  }
})
