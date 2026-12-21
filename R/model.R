#' Output a regression table with estimates and macro statistics
#' for multiple categorical or metric independent variables
#'
#' @description
#' The regression output comes from \code{stats::\link[stats:lm]{lm}}.
#' The effect sizes are calculated by \code{heplots::\link[heplots:etasq]{etasq}}.
#' The variance inflation is calculated by \code{car::\link[car:vif]{vif}}.
#' The standardized beta (in the column standard beta) is calculated by
#' multiplying the estimate with the ratio `x_sd / y_sd` where x_sd contains
#' the standard deviation of the predictor values and y_sd the standard deviation of
#' the predicted value.
#'
#' `r lifecycle::badge("experimental")`
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The target column holding metric values.
#' @param categorical A tidy column selection holding independent categorical variables.
#' @param metric A tidy column selection holding independent metric variables.
#' @param interactions A vector of interaction effects to calculate.
#'                     Each interaction effect should be provided as multiplication of the variables.
#'                     Example: `c(sd_gender * adopter)`.
#' @param adjust Performing multiple significance tests inflates the alpha error.
#'               Thus, p values need to be adjusted according to the number of tests.
#'               Set a method supported by  \code{stats::\link[stats:p.adjust]{p.adjust}},
#'               e.g. "fdr" (the default) or "bonferroni". Disable adjustment with FALSE.
#' @param method The regression method to use. Either "lm" (default), "binomial".
#' @param labels If TRUE (default) extracts labels from the attributes, see \link{codebook}.
#' @param clean Prepare data by \link{data_clean}.
#' @param ... Placeholder to allow calling the method with unused parameters from \link{effect_metrics}.
#' @return A volker list object containing volker tables with the requested statistics.
#' @examples
#' library(volker)
#' data <- volker::chatgpt
#'
#' data |>
#'   filter(sd_gender != "diverse") |>
#'   model_metrics_tab(use_work, categorical = c(sd_gender, adopter), metric = sd_age)
#'
#' @export
#' @aliases model_tab
#' @importFrom rlang .data
model_metrics_tab <- function(data, col, categorical = NULL, metric = NULL, interactions = NULL, adjust = "fdr", method = "lm", labels = TRUE, clean = TRUE, ...) {

  fit <- .model_fit(data, {{ col }})

  # Check: if model was not yet calculated, add it and recall model_metrics_tab() on the new column
  if (is.null(fit)) {

    interactions <- .model_interactions(rlang::enexpr(interactions))

    scores <- add_model(data, {{ col }}, {{ categorical }}, {{ metric }}, !!interactions, labels = labels, clean = clean, ...)

    newcol <- setdiff(colnames(scores), colnames(data))
    result <- model_metrics_tab(scores, tidyselect::all_of(newcol), adjust = adjust, labels = labels, clean = clean, ...)
    return(result)
  }

  # Regression parameters
  lm_params <- .model_coefficients(fit, adjust = adjust)

  # Effect sizes (replace labels by numbers to avoid the message
  # "one or more coefficients in the hypothesis include arithmetic operators in their names"
  fit_cleaned <- fit
  names(fit_cleaned$coefficients) <- c(1:length(fit_cleaned$coefficients))
  lm_effects <- heplots::etasq(fit_cleaned, anova = TRUE, partial = TRUE, type=2) |>
    tibble::as_tibble(rownames = "Item")

  colnames(lm_effects) <- c("Item", "Partial Eta Squared", "Sum of Squares", "Df", "F","p")

  # Adjust and round
  lm_effects <- lm_effects %>%
    adjust_p("p", method = adjust)

  if (nrow(lm_effects) > 2) {


    lm_vif <- suppressMessages(car::vif(fit, type = "terms") )|>
      tibble::as_tibble(rownames = "Item") |>
      dplyr::select(-tidyselect::any_of("Df"))

    if ("value" %in% colnames(lm_vif)) {
      colnames(lm_vif)[colnames(lm_vif) == "value"] <- "VIF"
    }

    lm_effects <- dplyr::left_join(lm_effects, lm_vif, by = "Item")
  }

  # Regression model statistics
  lm_model <- broom::glance(fit) |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), function(x) as.character(round(x,2)))) |>
    dplyr::mutate(stars = get_stars(.data$p.value)) |>
    tidyr::pivot_longer(
      tidyselect::everything(),
      names_to="Statistic",
      values_to="value"
    ) |>
    labs_replace("Statistic", tibble::tibble(
      value_name=c(
        "adj.r.squared", "df", "df.residual",
        "AIC", "vif", "statistic", "p.value", "stars"
      ),
      value_label=c(
        "Adjusted R squared", "Degrees of freedom", "Residuals' degrees of freedom",
        "AIC", "VIF", "F", "p", "stars"
      )
    ), na.missing = TRUE) |>
    stats::na.omit() |>
    dplyr::arrange(.data$Statistic)

  result <- c(
    coefficients = list(.to_vlkr_tab(lm_params, digits=2)),
    effects = list(.to_vlkr_tab(lm_effects, digits=2)),
    model = list(.to_vlkr_tab(lm_model, digits=2))
  )

  result <- .attr_transfer(result, data, "missings")
  attr(result, "lm.fit") <- fit
  .to_vlkr_list(result)
}


#' Plot regression coefficients
#'
#' @description
#' The regression output comes from \code{stats::\link[stats:lm]{lm}}.
#'
#' `r lifecycle::badge("experimental")`
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The target column holding metric values.
#' @param categorical A tidy column selection holding categorical variables.
#' @param metric A tidy column selection holding metric variables.
#' @param interactions A vector of interaction effects to calculate.
#'                     Each interaction effect should be provided as multiplication of the variables.
#'                     Example: `c(sd_gender * adopter)`.
#' @param diagnostics If TRUE, include diagnostic plots.
#' @param method The regression method to use. Either "lm" (default), "binomial".
#' @param labels If TRUE (default) extracts labels from the attributes, see \link{codebook}.
#' @param clean Prepare data by \link{data_clean}.
#' @param ... Placeholder to allow calling the method with unused parameters from \link{effect_metrics}.
#' @return A volker list object containing volker plots
#' @examples
#' library(volker)
#' data <- volker::chatgpt
#'
#' data |>
#'   filter(sd_gender != "diverse") |>
#'   model_metrics_plot(use_work, categorical = c(sd_gender, adopter), metric = sd_age)
#'
#' @export
#' @aliases model_plot
#' @importFrom rlang .data
model_metrics_plot <- function(data, col, categorical = NULL, metric = NULL, interactions = NULL, diagnostics = FALSE, method = "lm", labels = TRUE, clean = TRUE, ...) {

  interactions <- .model_interactions(rlang::enexpr(interactions))

  model_data <- model_metrics_tab(data, {{ col }}, {{ categorical }}, {{ metric }}, interactions = !!interactions, method = method, labels = labels, clean = clean, ...)

  coef_data <-  model_data$coefficients |>
    dplyr::filter(.data$Term != "(Intercept)") |>
    dplyr::filter(.data$estimate != "") |>
    dplyr::select(
      item = tidyselect::all_of("Term"),
      value = tidyselect::all_of("estimate"),
      low = tidyselect::all_of("ci low"),
      high = tidyselect::all_of("ci high")
    )

  # Keep order of coefficients in plot
  coef_levels <- unique(coef_data$item)
  coef_data$item <- factor(coef_data$item, levels = coef_levels)

  pl_coef <- .plot_cor(coef_data, ci = TRUE) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.5, color= VLKR_COLOR_SMOOTH) +
    ggplot2::coord_flip()

  # Assemble list
  result <- c(
    coefficients = list(pl_coef)
  )

  if (diagnostics) {
    fit <- attr(model_data, "lm.fit")

    result <- c(
      result,
      residuals = list(.to_vlkr_plot(diagnostics_resid_fitted(fit), rows=8)),
      qq =        list(.to_vlkr_plot(diagnostics_qq(fit), rows=8)),
      location =  list(.to_vlkr_plot(diagnostics_scale_location(fit), rows=8)),
      cooksd =    list(.to_vlkr_plot(diagnostics_cooksd(fit), rows=4))
    )
  }

  result <- .attr_transfer(result, model_data, "missings")
  .to_vlkr_list(result)
}


#' @export
model_plot <- model_metrics_plot

#' @export
model_tab <- model_metrics_tab



#' Output a logistic regression table with estimates and macro statistics
#' for multiple categorical or metric independent variables
#'
#' @description
#' The regression output comes from \code{stats::\link[stats:glm]{glm}}
#' with a binomial family.
#' Odds ratios are calculated by exponentiating the regression coefficients.
#' Likelihood ratio tests are calculated using
#' \code{car::\link[car:Anova]{Anova}}.
#' The variance inflation is calculated by \code{car::\link[car:vif]{vif}}.
#'
#' `r lifecycle::badge("experimental")`
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The target column holding binary categorical values.
#' @param categorical A tidy column selection holding independent categorical variables.
#' @param metric A tidy column selection holding independent metric variables.
#' @param interactions A vector of interaction effects to calculate.
#'                     Each interaction effect should be provided as multiplication of the variables.
#'                     Example: `c(sd_age * adopter)`.
#' @param adjust Performing multiple significance tests inflates the alpha error.
#'               Thus, p values need to be adjusted according to the number of tests.
#'               Set a method supported by \code{stats::\link[stats:p.adjust]{p.adjust}},
#'               e.g. "fdr" (the default) or "bonferroni". Disable adjustment with FALSE.
#' @param labels If TRUE (default) extracts labels from the attributes, see \link{codebook}.
#' @param clean Prepare data by \link{data_clean}.
#' @param ... Placeholder to allow calling the method with unused parameters.
#' @return A volker list object containing volker tables with the requested statistics.
#' @examples
#' library(volker)
#' data <- volker::chatgpt
#'
#' data |>
#'   filter(sd_gender != "diverse") |>
#'   model_counts_tab(sd_gender, categorical = adopter, metric = sd_age)
#'
#' @export
#' @importFrom rlang .data
model_counts_tab <- function(data, col, categorical = NULL, metric = NULL, interactions = NULL, adjust = "fdr", method = "binomial", labels = TRUE, clean = TRUE, ...) {

  fit <- .model_fit(data, {{ col }})

  # Check: if model was not yet calculated, add it and recall model_counts_tab() on the new column
  if (is.null(fit)) {

    interactions <- .model_interactions(rlang::enexpr(interactions))

    scores <- add_model(data, {{ col }}, {{ categorical }}, {{ metric }}, !!interactions, method = method, labels = labels, clean = clean, ...)

    newcol <- setdiff(colnames(scores), colnames(data))

    if (length(newcol) != 1 || is.null(attr(scores[[newcol]], "glm.fit"))) {
      stop("Logistic regression requires a binary categorical dependent variable.",
           call. = FALSE)
    }

    result <- model_counts_tab(scores, tidyselect::all_of(newcol), adjust = adjust, labels = labels, clean = clean, ...)
    return(result)
  }

  # Regression parameters
  glm_params <- .model_coefficients(fit, adjust = adjust)

  # Likelihood ratio tests
  glm_effects <- car::Anova(fit, type = 2, test.statistic = "LR") |>
    tibble::as_tibble(rownames = "Item")

  colnames(glm_effects) <- c("Item", "Chi Squared", "Df", "p")

  # Adjust and round
  glm_effects <- glm_effects %>%
    adjust_p("p", method = adjust)

  if (nrow(glm_effects) > 1) {

    glm_vif <- suppressMessages(car::vif(fit)) |>
      tibble::as_tibble(rownames = "Item") |>
      dplyr::select(-tidyselect::any_of("Df"))

    if ("value" %in% colnames(glm_vif)) {
      colnames(glm_vif)[colnames(glm_vif) == "value"] <- "VIF"
    }

    glm_effects <- dplyr::left_join(glm_effects, glm_vif, by = "Item")
  }

  # Regression model statistics
  glm_model <- broom::glance(fit) |>
    dplyr::mutate(
      mcfadden.r.squared = 1 - (
        as.numeric(stats::logLik(fit)) /
          (as.numeric(stats::logLik(fit)) -
             (.data$null.deviance - .data$deviance) / 2)
      ),
      nagelkerke.r.squared = (
        1 - exp((.data$deviance - .data$null.deviance) / .data$nobs)
      ) / (
        1 - exp((2 * .data$logLik + .data$deviance - .data$null.deviance) / .data$nobs)
      ),
      statistic = .data$null.deviance - .data$deviance,
      df = .data$df.null - .data$df.residual,
      p.value = stats::pchisq(.data$statistic, .data$df, lower.tail = FALSE),
      stars = get_stars(.data$p.value),
      auc = .model_auc(fit)
    ) |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), function(x) as.character(round(x,2)))) |>
    tidyr::pivot_longer(
      tidyselect::everything(),
      names_to = "Statistic",
      values_to = "value"
    ) |>
    labs_replace("Statistic", tibble::tibble(
      value_name = c(
        "mcfadden.r.squared", "nagelkerke.r.squared",
        "df", "df.residual",
        "AIC", "BIC", "deviance", "null.deviance",
         "statistic", "p.value", "stars", "auc"
      ),
      value_label = c(
        "McFadden's R squared", "Nagelkerke's R squared",
        "Degrees of freedom", "Residuals' degrees of freedom",
        "AIC", "BIC", "Deviance", "Null deviance",
        "Chi Squared", "p", "stars", "AUC"
      )
    ), na.missing = TRUE) |>
    stats::na.omit() |>
    dplyr::arrange(.data$Statistic)

  result <- c(
    coefficients = list(.to_vlkr_tab(glm_params, digits=2)),
    effects = list(.to_vlkr_tab(glm_effects, digits=2)),
    model = list(.to_vlkr_tab(glm_model, digits=2))
  )

  result <- .attr_transfer(result, data, "missings")
  attr(result, "glm.fit") <- fit
  .to_vlkr_list(result)
}


#' Plot logistic regression odds ratios
#'
#' @description
#' The regression output comes from \code{stats::\link[stats:glm]{glm}}
#' with a binomial family.
#' Odds ratios are plotted on a logarithmic scale.
#'
#' `r lifecycle::badge("experimental")`
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The target column holding binary categorical values.
#' @param categorical A tidy column selection holding categorical variables.
#' @param metric A tidy column selection holding metric variables.
#' @param interactions A vector of interaction effects to calculate.
#'                     Each interaction effect should be provided as multiplication of the variables.
#'                     Example: `c(sd_age * adopter)`.
#' @param diagnostics Whether to add diagnostic plots (default FALSE).
#' @param method The regression method to use.
#' @param labels If TRUE (default) extracts labels from the attributes, see \link{codebook}.
#' @param clean Prepare data by \link{data_clean}.
#' @param ... Placeholder to allow calling the method with unused parameters.
#' @return A volker list object containing volker plots.
#' @examples
#' library(volker)
#' data <- volker::chatgpt
#'
#' data |>
#'   filter(sd_gender != "diverse") |>
#'   model_counts_plot(sd_gender, categorical = adopter, metric = sd_age)
#'
#' @export
#' @importFrom rlang .data
model_counts_plot <- function(data, col, categorical = NULL, metric = NULL, interactions = NULL, diagnostics = FALSE, method = "binomial", labels = TRUE, clean = TRUE, ...) {

  interactions <- .model_interactions(rlang::enexpr(interactions))

  model_data <- model_counts_tab(data, {{ col }}, {{ categorical }}, {{ metric }}, interactions = !!interactions, method = method, labels = labels, clean = clean, ...)

  coef_data <- model_data$coefficients |>
    dplyr::filter(.data$Term != "(Intercept)") |>
    dplyr::filter(.data$estimate != "") |>
    dplyr::select(
      item = tidyselect::all_of("Term"),
      value = tidyselect::all_of("odds ratio"),
      low = tidyselect::all_of("or ci low"),
      high = tidyselect::all_of("or ci high")
    )

  # Keep order of coefficients in plot
  coef_levels <- unique(coef_data$item)
  coef_data$item <- factor(coef_data$item, levels = coef_levels)

  pl_coef <- .plot_cor(coef_data, ci = TRUE) +
    ggplot2::geom_hline(yintercept = 1, linewidth = 0.5, color = VLKR_COLOR_SMOOTH) +
    ggplot2::scale_y_log10() +
    ggplot2::coord_flip()

  # Assemble list
  result <- c(
    coefficients = list(pl_coef)
  )

  if (diagnostics) {
    fit <- attr(model_data, "glm.fit")

    result <- c(
      result,
      residuals = list(.to_vlkr_plot(diagnostics_resid_fitted(fit), rows=8)),
      roc =       list(.to_vlkr_plot(diagnostics_roc(fit), rows=8)),
      cooksd =    list(.to_vlkr_plot(diagnostics_cooksd(fit), rows=4))
    )
  }

  result <- .attr_transfer(result, model_data, "missings")
  .to_vlkr_list(result)
}


#' Add a column with predicted values from a regression model
#'
#' @description
#' You can either provide variables in dedicated parameters or use a formula.
#'
#' The regression output comes from \code{stats::\link[stats:lm]{lm}}.
#' The effect sizes are calculated by \code{heplots::\link[heplots:etasq]{etasq}}.
#' The variance inflation is calculated by \code{car::\link[car:vif]{vif}}.
#'
#' `r lifecycle::badge("experimental")`
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The target column holding metric values or a model formula.
#'            If you provide a formula, skip the parameters for independent variables.
#' @param categorical A tidy column selection holding categorical variables.
#' @param metric A tidy column selection holding metric variables.
#' @param interactions A vector of interaction effects to calculate.
#'                     Each interaction effect should be provided as multiplication of the variables.
#'                     The interaction effect can be provided as character value (e.g. `c("sd_gender * adopter")`)
#'                     or as unquoted column names (e.g. `c(sd_gender * adopter)`).
#' @param method The regression method to use. Either "lm" (default), "binomial".
#' @param newcol Name of the new column with predicted values.
#'              Set to NULL (default) to use the outcome variable name, prefixed with "prd_".
#' @param labels If TRUE (default) extracts labels from the attributes, see \link{codebook}.
#' @param clean Prepare data by \link{data_clean}.
#' @param ... Placeholder to allow calling the method with unused parameters from \link{effect_metrics}.
#' @return The input tibble with one additional column.
#'         The new column will have an attribute "lm.fit" with the fit model.
#' @examples
#' library(volker)
#' data <- filter(volker::chatgpt, sd_gender != "diverse")
#'
#' data <- data |>
#'   add_model(use_work, categorical = c(sd_gender, adopter), metric = sd_age)
#'
#' @export
#' @importFrom rlang .data
add_model <- function(data, col, categorical = NULL, metric = NULL, interactions = NULL,method = "lm",  newcol = NULL, labels = TRUE, clean = TRUE, ...) {

  col_q <- rlang::enquo(col)

  # Formula mode
  if (rlang::quo_is_call(col_q, "~")) {

    terms <- .extract_terms_from_formula(rlang::eval_tidy(col_q), data)

    lhs <- terms$lhs
    categorical_vars <- terms$categorical
    metric_vars <- terms$metric
    interaction_terms <- terms$interactions

  }

  # Tidyselect mode
  else {

    lhs <- rlang::as_label(col_q)
    categorical_vars <- names(tidyselect::eval_select(enquo(categorical), data = data))
    metric_vars <- names(tidyselect::eval_select(enquo(metric), data = data))
    interaction_terms <- .interactions_to_text(enquo(interactions))

  }

  # 1. Checks, clean, remove missings
  # Determine regression method
  check_is_param(method, c("lm", "binomial"))

  lhs_categorical <- method == "binomial"

  cols_factor <- if (lhs_categorical) lhs else character(0)
  cols_numeric <- if (lhs_categorical) metric_vars else c(lhs, metric_vars)

  data <- data_prepare(
    data,
    !!rlang::sym(lhs),
    tidyselect::all_of(c(categorical_vars, metric_vars)),
    cols.categorical = tidyselect::all_of(categorical_vars),
    cols.factor = tidyselect::all_of(cols_factor),
    cols.numeric = tidyselect::all_of(cols_numeric),
    clean = clean
  )

  # 2. Regression
  rhs_terms <- .clean_terms(c(categorical_vars, metric_vars, interaction_terms))
  rhs_full <- paste(rhs_terms, collapse = " + ")
  formula_str <- paste0(lhs, " ~ ", rhs_full)

  # 2. Regression
  if (method == "binomial") {

    check_is_binary(
      data,
      !!rlang::sym(lhs),
      msg = "Currently, only binary logistic regression is supported."
    )

    fit <- stats::glm(
      stats::as.formula(formula_str),
      data = data,
      family = stats::binomial()
    )

  } else {

    fit <- stats::lm(
      stats::as.formula(formula_str),
      data = data
    )

  }

  # Determine column name
  if (is.null(newcol)) {
    newcol <- paste0("prd_", lhs)
  }

  # Add column with fitted values and add the fit object as attribute
  data[[newcol]] <- fit$fitted.values
  base_label <- get_title(data, !!rlang::sym(lhs))
  attr(data[[newcol]], "comment") <- paste0("Predicted: ", base_label)

  if (lhs_categorical) {
    attr(data[[newcol]], "glm.fit") <- fit
  } else {
    attr(data[[newcol]], "lm.fit") <- fit
  }

  data

}


#' Residuals vs Fitted plot
#'
#' @keywords internal
#' @param fit The fit object (lm or glm).
#' @return A ggplot object.
#' @examples
#' library(volker)
#' data <- filter(volker::chatgpt, sd_gender != "diverse")
#'
#' data <- add_model(data, use_work, metric = sd_age)
#'
#' fit <- attr(data$prd_use_work, "lm.fit")
#' diagnostics_resid_fitted(fit)
#' @export
diagnostics_resid_fitted <- function(fit) {

  df <- data.frame(
    Fitted = stats::fitted(fit),
    Residuals = stats::resid(fit)
  )

  df <- df[is.finite(df$Residuals), , drop = FALSE]

  ggplot2::ggplot(df, ggplot2::aes(x = .data$Fitted, y = .data$Residuals)) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(
      method = "loess",
      formula = stats::as.formula("y ~ x"),
      se = FALSE,
      linewidth = 1,
      col = VLKR_COLOR_SMOOTH
    ) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed") +
    ggplot2::labs(
      title = "Residuals vs Fitted",
      x = if (inherits(fit, "glm")) "Predicted probability" else "Fitted values",
      y = if (inherits(fit, "glm")) "Deviance residuals" else "Residuals"
    )
}

#' Normal Q-Q
#'
#' @keywords internal
#' @param fit The lm fit object
#' @return A ggplot object
#' @examples
#' library(volker)
#' data <- filter(volker::chatgpt, sd_gender != "diverse")
#'
#' data <- add_model(data, use_work, metric = sd_age)
#'
#' fit <- attr(data$prd_use_work, "lm.fit")
#' diagnostics_qq(fit)
#'
#' @importFrom rlang .data
#' @export
diagnostics_qq <- function(fit) {

  df <- data.frame(stdres = stats::rstandard(fit))
  # TODO: Keep but set to 0?
  df <- df[is.finite(df$stdres),, drop = FALSE]

  ggplot2::ggplot(df, ggplot2::aes(sample = .data$stdres)) +
    ggplot2::stat_qq() +
    ggplot2::stat_qq_line(color = VLKR_COLOR_SMOOTH, linewidth = 1) +
    ggplot2::labs(
      title = "Normal Q-Q",
      x = "Theoretical Quantiles",
      y = "Standardized Residuals"
    )
}


#' Scale-Location (Spread-Location)
#'
#' @keywords internal
#' @param fit The lm fit object
#' @return A ggplot object
#' @examples
#' library(volker)
#' data <- filter(volker::chatgpt, sd_gender != "diverse")
#'
#' data <- add_model(data, use_work, metric = sd_age)
#'
#' fit <- attr(data$prd_use_work, "lm.fit)
#' diagnostics_scale_location(fit")
#'
#' @importFrom rlang .data
#' @export
diagnostics_scale_location <- function(fit) {
  df <- data.frame(
    Fitted = stats::fitted(fit),
    Sqrt_Std_Resid = sqrt(abs(stats::rstandard(fit)))
  )

  # TODO: Keep but set to 0?
  df <- df[is.finite(df$Sqrt_Std_Resid),, drop = FALSE]

  ggplot2::ggplot(df, ggplot2::aes(x = .data$Fitted, y = .data$Sqrt_Std_Resid)) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(method = "loess", formula = stats::as.formula("y ~ x"), se = FALSE, linewidth = 1, col = VLKR_COLOR_SMOOTH) +
    ggplot2::labs(
      title = "Scale-Location",
      x = "Fitted values",
      y = expression(sqrt("|Standardized residuals|"))
    )
}

#' Cook's distance plot
#'
#' @keywords internal
#' @param fit The lm fit object
#' @return A ggplot object
#' @examples
#' library(volker)
#' data <- filter(volker::chatgpt, sd_gender != "diverse")
#'
#' data <- add_model(data, use_work, metric = sd_age)
#'
#' fit <- attr(data$prd_use_work, "lm.fit")
#' diagnostics_cooksd(fit)
#'
#' @importFrom rlang .data
#' @export
diagnostics_cooksd <- function(fit) {

  cooksd <- stats::cooks.distance(fit)
  cooksd[!is.finite(cooksd)] <- 0

  df <- data.frame(
    Observation = seq_along(cooksd),
    CookD = cooksd
  )

  ggplot2::ggplot(df, ggplot2::aes(x = .data$Observation, y = .data$CookD)) +
    ggplot2::geom_bar(stat = "identity", width = 0.3, fill = vlkr_colors_discrete(1)) +
    ggplot2::labs(
      title = "Cook's distance",
      x = "Observation",
      y = "Cook's distance"
    )
}

#' Receiver operating characteristic (ROC) curve
#'
#' @keywords internal
#' @param fit The binomial glm fit object.
#' @return A ggplot object.
#' @importFrom rlang .data
#' @export
diagnostics_roc <- function(fit) {

  df <- data.frame(
    Observed = fit$y,
    Predicted = stats::fitted(fit)
  )

  df <- df |>
    dplyr::group_by(.data$Predicted) |>
    dplyr::summarise(
      Positive = sum(.data$Observed == 1),
      Negative = sum(.data$Observed == 0),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$Predicted)) |>
    dplyr::mutate(
      Sensitivity = cumsum(.data$Positive) / sum(.data$Positive),
      FPR = cumsum(.data$Negative) / sum(.data$Negative)
    ) |>
    dplyr::select("Sensitivity", "FPR")

  # Add starting point
  df <- dplyr::bind_rows(
    data.frame(Sensitivity = 0, FPR = 0),
    df
  )

  ggplot2::ggplot(df, ggplot2::aes(x = .data$FPR, y = .data$Sensitivity)) +
    ggplot2::geom_abline(
      intercept = 0, slope = 1, linetype = "dashed"
    ) +
    ggplot2::geom_line(
      color = VLKR_COLOR_SMOOTH, linewidth = 1
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "ROC Curve",
      subtitle = paste0("AUC = ", round(.model_auc(fit), 3)),
      x = "1 - Specificity",
      y = "Sensitivity"
    )
}

#' Calculate the area under the ROC curve (AUC)
#' @param fit The binomial glm fit object.
#' @return The AUC value.
.model_auc <- function(fit) {
  observed <- fit$y
  predicted <- stats::fitted(fit)

  n_pos <- sum(observed == 1)
  n_neg <- sum(observed == 0)

  ranks <- rank(predicted)

  (sum(ranks[observed == 1]) -
      n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

#' Resolve an interaction specification to a character vector of terms
#'
#' @keywords internal
#'
#' @param expr An interaction expression, captured via \code{\link[rlang:enexpr]{enexpr}}
#'             at the public function boundary. Can be a character value
#'             (e.g. `c("sd_gender * adopter")`), unquoted column names
#'             (e.g. `c(sd_gender * adopter)`), or NULL.
#' @return A character vector of interaction terms, or NULL.
.model_interactions <- function(expr) {
  if (is.null(expr)) {
    return(NULL)
  } else if (is.character(expr)) {
    return(expr)
  } else if (rlang::is_call(expr, "c")) {
    return(vapply(as.list(expr)[-1], rlang::expr_text, character(1)))
  } else {
    return(rlang::expr_text(expr))
  }
}


#' Assemble the regression coefficient table for a fitted model
#'
#' Returns term, estimate, confidence interval and test statistic on a
#' model-appropriate scale: odds ratios for a logistic model (`glm`),
#' standardized betas for a linear model (`lm`).
#'
#' @keywords internal
#'
#' @param fit A fitted model, either \code{\link[stats:glm]{glm}} or \code{\link[stats:lm]{lm}}.
#' @param adjust The method used to adjust p values, see \link{adjust_p}.
#' @return A tibble with the coefficient table.
.model_coefficients <- function(fit, adjust = "fdr") {
  params <- tidy_lm_levels(fit)

  if (inherits(fit, "glm")) {

    params <- params |>
      dplyr::mutate(
        Term = .data$term,
        "odds ratio" = .data$odds_ratio,
        "or ci low" = exp(.data$conf.low),
        "or ci high" = exp(.data$conf.high),
        "standard error" = .data$std.error,
        z = .data$statistic,
        p = .data$p.value,
        stars = get_stars(.data$p.value),
      ) |>
      dplyr::select(tidyselect::all_of(c(
        "Term", "estimate", "standard error", "z", "p",
        "odds ratio", "or ci low", "or ci high"
      )))

  } else {
    params <- params |>
      dplyr::mutate(
        Term = .data$term,
        "ci low" = .data$conf.low,
        "ci high" = .data$conf.high,
        "standard beta" = .data$beta_std,
        "standard error" = .data$std.error,
        t = .data$statistic,
        p = .data$p.value,
        stars = get_stars(.data$p.value),
      ) |>
      dplyr::select(tidyselect::all_of(c(
        "Term", "estimate", "ci low", "ci high", "standard beta", "standard error", "t", "p"
      )))
  }

  adjust_p(params, "p", method = adjust)
}


#' Get the fitted model stored as an attribute of a column
#'
#' @keywords internal
#'
#' @param data A tibble.
#' @param col The column holding the predicted values.
#' @return The fitted model object, or NULL if the column carries no fit.
.model_fit <- function(data, col) {
  model_col <- dplyr::select(data, {{ col }})
  attr(model_col[[1]], "glm.fit") %||% attr(model_col[[1]], "lm.fit")
}


.interactions_to_text <- function(q) {
  expr <- rlang::get_expr(q)

  if (is.null(expr)) return(character(0))
  if (is.character(expr)) return(expr)

  if (rlang::is_call(expr, "c")) {
    return(vapply(as.list(expr)[-1], rlang::expr_text, character(1)))
  }

  rlang::expr_text(expr)
}

.extract_terms_from_formula <- function(f, data) {
  lhs <- all.vars(f[[2]])
  rhs_terms <- attr(stats::terms(f), "term.labels")

  interaction_terms <- rhs_terms[grepl("[:*]", rhs_terms)]
  simple_terms <- setdiff(rhs_terms, interaction_terms)

  factor_vars <- simple_terms[vapply(data[simple_terms], is.factor, logical(1))]
  character_vars <- simple_terms[vapply(data[simple_terms], is.character, logical(1))]
  categorical_vars <- c(factor_vars, character_vars)
  metric_vars <- setdiff(simple_terms, categorical_vars)

  list(
    lhs = lhs,
    categorical = categorical_vars,
    metric = metric_vars,
    interactions = interaction_terms
  )
}

.clean_terms <- function(x) {
  x <- unlist(x, use.names = FALSE)
  x[!is.na(x) & nzchar(x)]
}
