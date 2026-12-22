#
# Test model calculations and model output
#

library(testthat)
library(volker)

# Load and recode the sample data
data <- volker::chatgpt |>
  dplyr::filter(sd_gender != "diverse") |>
  dplyr::mutate(
    age_group = factor(ifelse(sd_age > 40, "40+", "40 or younger"))
  )

# --- Model calculations -----------------------------------------------------

test_that("Linear regression agrees with lm", {
  scores <- add_model(data, use_work, metric = sd_age)
  fit <- attr(scores$prd_use_work, "lm.fit")
  reference <- stats::lm(use_work ~ sd_age, data = data)

  expect_s3_class(fit, "lm")
  expect_false(inherits(fit, "glm"))
  expect_equal(stats::coef(fit), stats::coef(reference))
  expect_equal(as.numeric(scores$prd_use_work),
               as.numeric(stats::fitted(reference)))
})

test_that("Logistic regression agrees with binomial glm", {
  scores <- add_model(data, sd_gender, metric = sd_age, method = "binomial")
  fit <- attr(scores$prd_sd_gender, "glm.fit")
  reference <- stats::glm(sd_gender ~ sd_age, data = data,
                          family = stats::binomial())

  expect_s3_class(fit, "glm")
  expect_identical(fit$family$family, "binomial")
  expect_identical(fit$family$link, "logit")
  expect_equal(stats::coef(fit), stats::coef(reference))
  expect_equal(as.numeric(scores$prd_sd_gender),
               as.numeric(stats::fitted(reference)))
  expect_true(all(scores$prd_sd_gender >= 0 & scores$prd_sd_gender <= 1))
})

test_that("Logistic regression supports interactions", {

  scores <- add_model(
    data,
    sd_gender ~ sd_age * use_work,
    method = "binomial"
  )

  fit <- attr(scores$prd_sd_gender, "glm.fit")

  reference <- stats::glm(
    sd_gender ~ sd_age * use_work,
    data = data,
    family = stats::binomial()
  )

  expect_equal(coef(fit), coef(reference))

})

test_that("Linear regression supports categorical predictors", {
  scores <- add_model(data, use_work, categorical = sd_gender)
  fit <- attr(scores$prd_use_work, "lm.fit")
  reference <- stats::lm(use_work ~ sd_gender, data = data)

  expect_equal(stats::coef(fit), stats::coef(reference))
})

test_that("Logistic regression supports categorical predictors", {
  scores <- add_model(data, sd_gender, categorical = age_group, method = "binomial")
  fit <- attr(scores$prd_sd_gender, "glm.fit")
  reference <- stats::glm(sd_gender ~ age_group, data = data,
                          family = stats::binomial())

  expect_equal(stats::coef(fit), stats::coef(reference))
})

test_that("Linear regression supports interactions", {

  scores <- add_model(
    data,
    sd_gender ~ sd_age * use_work,
    method = "lm"
  )

  fit <- attr(scores$prd_sd_gender, "lm.fit")

  reference <- stats::lm(
    sd_gender ~ sd_age * use_work,
    data = data
  )

  expect_equal(coef(fit), coef(reference))

})

# --- Formula mode and interactions -----------------------------------------

test_that("Linear regression interfaces agree", {
  scores <- add_model(data, use_work, categorical = sd_gender,
                      metric = sd_age, interactions = c(sd_gender * sd_age))
  formula <- add_model(data, use_work ~ sd_gender * sd_age)
  reference <- stats::lm(use_work ~ sd_gender * sd_age, data = data)

  expect_equal(stats::coef(attr(scores$prd_use_work, "lm.fit")),
               stats::coef(reference))
  expect_equal(as.numeric(scores$prd_use_work),
               as.numeric(formula$prd_use_work))
})

test_that("Logistic regression interfaces agree", {
  scores <- add_model(data, sd_gender, categorical = age_group,
                      metric = use_work, interactions = c(age_group * use_work),
                      method = "binomial")
  formula <- add_model(data, sd_gender ~ age_group * use_work, method = "binomial")
  reference <- stats::glm(sd_gender ~ age_group * use_work, data = data,
                          family = stats::binomial())

  expect_equal(stats::coef(attr(scores$prd_sd_gender, "glm.fit")),
               stats::coef(reference))
  expect_equal(as.numeric(scores$prd_sd_gender),
               as.numeric(formula$prd_sd_gender))
})

test_that("Model predictions support a custom column name", {
  scores <- add_model(data, sd_gender, metric = sd_age, newcol = "prediction",
                      method = "binomial")

  expect_true("prediction" %in% names(scores))
  expect_s3_class(attr(scores$prediction, "glm.fit"), "glm")
  expect_false(is.null(attr(scores$prediction, "comment")))
})

# --- Model tables -----------------------------------------------------------

test_that("Linear regression table", {
  expect_snapshot(
    model_metrics_tab(data, use_work, categorical = sd_gender, metric = sd_age),
    cran = TRUE
  )
})

test_that("Logistic regression table", {
  expect_snapshot(
    model_counts_tab(data, sd_gender, categorical = age_group, metric = use_work),
    cran = TRUE
  )
})

test_that("Linear regression table is consistent with stored model", {
  scores <- add_model(data, use_work, categorical = sd_gender, metric = sd_age)
  direct <- model_metrics_tab(data, use_work, categorical = sd_gender, metric = sd_age)
  stored <- model_metrics_tab(scores, prd_use_work)

  expect_s3_class(direct, "vlkr_list")
  expect_named(direct, c("coefficients", "effects", "model"))
  expect_equal(direct$coefficients, stored$coefficients)
  expect_equal(direct$effects, stored$effects)
  expect_equal(direct$model, stored$model)
  expect_s3_class(attr(direct, "lm.fit"), "lm")
})

test_that("Logistic regression table is consistent with stored model", {
  scores <- add_model(data, sd_gender, categorical = age_group, metric = use_work,
                      method = "binomial")
  direct <- model_counts_tab(data, sd_gender, categorical = age_group, metric = use_work)
  stored <- model_counts_tab(scores, prd_sd_gender)

  expect_s3_class(direct, "vlkr_list")
  expect_named(direct, c("coefficients", "effects", "model"))
  expect_equal(direct$coefficients, stored$coefficients)
  expect_equal(direct$effects, stored$effects)
  expect_equal(direct$model, stored$model)
  expect_s3_class(attr(direct, "glm.fit"), "glm")
  expect_true(any(grepl("(Reference)", direct$coefficients$Term, fixed = TRUE)))
  expect_false(any(grepl("standard beta", names(direct$coefficients), fixed = TRUE)))
  expect_true(all(c("odds ratio", "or ci low", "or ci high") %in%
                    names(direct$coefficients)))
})

test_that("Odds ratios and confidence intervals agree with glm", {
  reference <- stats::glm(sd_gender ~ sd_age, data = data,
                          family = stats::binomial())
  result <- model_counts_tab(data, sd_gender, metric = sd_age, adjust = FALSE)
  row <- result$coefficients[result$coefficients$Term == "sd_age", , drop = FALSE]
  ci <- exp(suppressMessages(stats::confint(reference, parm = "sd_age")))

  expect_equal(nrow(row), 1L)
  # Table values retain their precision; only the printed output is rounded.
  expect_equal(as.numeric(row[["odds ratio"]]),
               unname(exp(stats::coef(reference)["sd_age"])))
  expect_equal(as.numeric(row[["or ci low"]]), unname(ci[1]))
  expect_equal(as.numeric(row[["or ci high"]]), unname(ci[2]))
})

test_that("Logistic model statistics agree with likelihood calculations", {
  result <- model_counts_tab(data, sd_gender, metric = sd_age)
  fit <- attr(result, "glm.fit")
  null <- stats::glm(sd_gender ~ 1, data = data, family = stats::binomial())
  ll <- as.numeric(stats::logLik(fit))
  ll0 <- as.numeric(stats::logLik(null))
  n <- stats::nobs(fit)

  expected <- c(
    "McFadden's R squared" = 1 - ll / ll0,
    "Nagelkerke's R squared" = (1 - exp(2 * (ll0 - ll) / n)) /
      (1 - exp(2 * ll0 / n)),
    "AIC" = stats::AIC(fit),
    "AUC" = .model_auc(fit)
  )

  expect_true(all(names(expected) %in% as.character(result$model$Statistic)))
  # The model-summary table currently stores values rounded to two decimals.
  # Allow that display precision without requiring the raw values to be rounded.
  actual <- as.numeric(result$model$value[
    match(names(expected), as.character(result$model$Statistic))
  ])
  expect_true(all(abs(actual - unname(expected)) <= 0.005 + 1e-8))
})

# --- Model plots ------------------------------------------------------------

test_that("Linear model plots include optional diagnostics", {
  scores <- add_model(data, use_work, metric = sd_age)
  plt <- model_metrics_plot(scores, prd_use_work)
  expect_s3_class(plt, "vlkr_list")
  expect_named(plt, "coefficients")

  plt <- model_metrics_plot(scores, prd_use_work, diagnostics = TRUE)
  expect_true(all(c("coefficients", "residuals", "qq", "location", "cooksd") %in%
                    names(plt)))
  expect_no_error(ggplot2::ggplot_build(plt$coefficients))
})

test_that("Logistic model plots include optional diagnostics", {
  scores <- add_model(data, sd_gender, metric = sd_age, method = "binomial")
  plt <- model_counts_plot(scores, prd_sd_gender)
  expect_s3_class(plt, "vlkr_list")
  expect_named(plt, "coefficients")

  plt <- model_counts_plot(scores, prd_sd_gender, diagnostics = TRUE)
  direct <- model_counts_plot(data, sd_gender, metric = sd_age, diagnostics = TRUE)

  expect_true(all(c("coefficients", "residuals", "roc", "cooksd") %in%
                    names(plt)))
  expect_equal(names(plt), names(direct))
  expect_equal(plt$coefficients$data, direct$coefficients$data)
  expect_no_error(ggplot2::ggplot_build(plt$coefficients))
  expect_no_error(ggplot2::ggplot_build(plt$roc))
})

# Visual tests follow test-plots.R: enabled only via R_LOCALTESTS.
test_that("Model plots render as expected", {
  skip_if(Sys.getenv("R_LOCALTESTS") != "1",
          "R_LOCALTESTS not set; skipping visual tests.")
  skip_if_not_installed("vdiffr")
  skip_if(utils::packageVersion("testthat") < "3.0.3")

  old_theme <- ggplot2::theme_set(ggplot2::theme_test())
  tryCatch({
    linear <- model_metrics_plot(data, use_work, categorical = sd_gender,
                                 metric = sd_age, diagnostics = TRUE)
    logistic <- model_counts_plot(data, sd_gender, categorical = age_group,
                                  metric = use_work, diagnostics = TRUE)

    vdiffr::expect_doppelganger("model_metrics coefficients", linear$coefficients)
    vdiffr::expect_doppelganger("model_counts odds ratios", logistic$coefficients)
    vdiffr::expect_doppelganger("model_counts ROC", logistic$roc)
    vdiffr::expect_doppelganger("model_counts residuals", logistic$residuals)
    vdiffr::expect_doppelganger("model_counts Cooks distance", logistic$cooksd)
  }, finally = ggplot2::theme_set(old_theme))
})

# --- ROC and AUC ------------------------------------------------------------

test_that("AUC handles perfect, reversed and tied predictions", {
  # Small artificial examples have a known exact AUC.
  fit <- list(y = c(0, 0, 1, 1), fitted.values = c(.1, .2, .8, .9))
  expect_equal(.model_auc(fit), 1)

  fit$fitted.values <- c(.9, .8, .2, .1)
  expect_equal(.model_auc(fit), 0)

  fit$fitted.values <- rep(.5, 4)
  expect_equal(.model_auc(fit), .5)

  fit$fitted.values <- c(.1, .5, .5, .9)
  expect_equal(.model_auc(fit), .875)
})

test_that("ROC curve agrees with AUC", {
  scores <- add_model(data, sd_gender, metric = sd_age, method = "binomial")
  fit <- attr(scores$prd_sd_gender, "glm.fit")
  plt <- diagnostics_roc(fit)
  roc <- plt$data

  expect_s3_class(plt, "ggplot")
  expect_equal(roc$FPR[c(1, nrow(roc))], c(0, 1))
  expect_equal(roc$Sensitivity[c(1, nrow(roc))], c(0, 1))
  expect_true(all(diff(roc$FPR) >= 0))
  expect_true(all(diff(roc$Sensitivity) >= 0))

  # Trapezoidal area under the ROC curve
  auc <- sum(diff(roc$FPR) *
               (utils::head(roc$Sensitivity, -1) +
                  utils::tail(roc$Sensitivity, -1)) / 2)
  expect_equal(.model_auc(fit), auc)
})

# --- Missing values and invalid input --------------------------------------

test_that("Models remove missing values according to the cleaning option", {
  old <- options(vlkr.na.omit = TRUE)
  tryCatch({
    incomplete <- data
    incomplete$sd_age[1] <- NA
    incomplete$use_work[2] <- NA
    incomplete$sd_gender[2] <- NA

    linear <- add_model(incomplete, use_work, metric = sd_age)
    logistic <- add_model(incomplete, sd_gender, metric = sd_age,
                          method = "binomial")

    expect_equal(nrow(linear), nrow(data) - 2L)
    expect_equal(nrow(logistic), nrow(data) - 2L)
    expect_length(linear$prd_use_work, nrow(linear))
    expect_length(logistic$prd_sd_gender, nrow(logistic))
    expect_false(is.null(attr(linear, "missings")))
    expect_false(is.null(attr(logistic, "missings")))
  }, finally = options(old))
})

test_that("Logistic regression rejects nonbinary outcomes", {
  invalid <- data |>
    dplyr::mutate(group = factor(rep(c("A", "B", "C"), length.out = nrow(data))))
  expect_error(add_model(invalid, group, metric = sd_age, method = "binomial"), "binary")

  invalid$group <- factor(rep("A", nrow(invalid)))
  expect_error(add_model(invalid, group, metric = sd_age, method = "binomial"), "binary")
})

# --- Reports ----------------------------------------------------------------

test_that("Linear model reports support both interfaces", {
  explicit <- report_metrics(data, use_work, cross = sd_gender,
                             metric = sd_age, model = TRUE)
  formula <- report_metrics(data, use_work ~ sd_gender + sd_age)

  expect_s3_class(explicit, "vlkr_rprt")
  expect_s3_class(formula, "vlkr_rprt")
  expect_true("Model: Plot" %in% vapply(explicit, function(x) {
    value <- attr(x, "comment")
    if (is.null(value)) "" else as.character(value)[1]
  }, character(1)))
  expect_true("Model: Table" %in% vapply(formula, function(x) {
    value <- attr(x, "comment")
    if (is.null(value)) "" else as.character(value)[1]
  }, character(1)))
})

test_that("Logistic model reports support both interfaces", {
  explicit <- report_counts(data, sd_gender, cross = age_group,
                            metric = use_work, model = TRUE, diagnostics = TRUE)
  formula <- report_counts(data, sd_gender ~ age_group + use_work,
                           diagnostics = TRUE)

  expect_s3_class(explicit, "vlkr_rprt")
  expect_s3_class(formula, "vlkr_rprt")

  # Outside knitting, report chunks keep their original table/plot objects.
  tab <- Filter(function(x) identical(attr(x, "comment"), "Model: Table"), explicit)
  plt <- Filter(function(x) identical(attr(x, "comment"), "Model: Plot"), explicit)
  tab_formula <- Filter(function(x) identical(attr(x, "comment"), "Model: Table"), formula)

  expect_length(tab, 1L)
  expect_length(plt, 1L)
  expect_length(tab_formula, 1L)
  expect_s3_class(attr(tab[[1]], "glm.fit"), "glm")
  expect_true("roc" %in% names(plt[[1]]))
  expect_equal(tab[[1]]$coefficients, tab_formula[[1]]$coefficients)
  expect_equal(tab[[1]]$effects, tab_formula[[1]]$effects)
  expect_equal(tab[[1]]$model, tab_formula[[1]]$model)
})

test_that("Linear regression is the default model method", {

  default <- add_model(data, use_work, metric = sd_age)

  explicit <- add_model(
    data,
    use_work,
    metric = sd_age,
    method = "lm"
  )

  expect_equal(
    coef(attr(default$prd_use_work, "lm.fit")),
    coef(attr(explicit$prd_use_work, "lm.fit"))
  )
})

test_that("Model tables retain numeric precision", {

  result2 <- model_tab(
    data, use_work,
    metric = sd_age,
    digits = 2
  )

  result4 <- model_tab(
    data, use_work,
    metric = sd_age,
    digits = 4
  )

  expect_true(is.numeric(result2$model$value))

  expect_equal(
    result2$model$value,
    result4$model$value
  )

  expect_equal(attr(result2$model, "digits"), 2)
  expect_equal(attr(result4$model, "digits"), 4)
})
