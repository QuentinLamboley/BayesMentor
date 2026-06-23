# Model specification ------------------------------------------------------

.bm_prepare_design <- function(formula, data, group = NULL, standardize = TRUE) {
  needed <- unique(c(all.vars(formula), group))
  if (!all(needed %in% names(data))) {
    missing <- setdiff(needed, names(data))
    .bm_abort("Variables missing from 'data': ", paste(missing, collapse = ", "))
  }
  if (any(!stats::complete.cases(data[, needed, drop = FALSE]))) {
    .bm_abort("Missing values are present in model variables. Resolve them explicitly before fitting, or create a custom missing-data model with bayes_custom().")
  }
  mf <- stats::model.frame(formula, data = data, na.action = stats::na.fail)
  tt <- stats::terms(mf)
  if (attr(tt, "intercept") != 1L) {
    .bm_abort("BayesMentor templates currently require an intercept. Use an explicit custom Stan/JAGS/NIMBLE model for no-intercept specifications.")
  }
  y_raw <- stats::model.response(mf)
  X_full <- stats::model.matrix(stats::delete.response(tt), mf)
  intercept_col <- which(colnames(X_full) == "(Intercept)")
  X <- if (length(intercept_col)) X_full[, -intercept_col, drop = FALSE] else X_full

  center <- numeric(ncol(X)); scale <- rep(1, ncol(X))
  names(center) <- names(scale) <- colnames(X)
  if (ncol(X) && isTRUE(standardize)) {
    for (j in seq_len(ncol(X))) {
      z <- X[, j]
      uniq <- sort(unique(z))
      is_dummy <- length(uniq) <= 2L && all(uniq %in% c(0, 1))
      s <- stats::sd(z)
      if (!is.finite(s) || s <= .Machine$double.eps) {
        .bm_abort("Predictor column has no usable variation after formula expansion: ", colnames(X)[j])
      }
      if (!is_dummy) {
        center[j] <- mean(z)
        scale[j] <- s
        X[, j] <- (z - center[j]) / scale[j]
      }
    }
  }

  group_index <- NULL
  group_levels <- NULL
  if (!is.null(group)) {
    g <- factor(data[[group]])
    group_index <- as.integer(g)
    group_levels <- levels(g)
  }
  list(
    y_raw = y_raw,
    X = unname(X),
    x_names = colnames(X),
    center = center,
    scale = scale,
    group_index = group_index,
    group_levels = group_levels
  )
}

.bm_encode_outcome <- function(y, family) {
  if (is.factor(y) || is.character(y) || is.logical(y)) {
    yy <- factor(y)
    if (length(levels(yy)) != 2L) {
      .bm_abort("Template models currently support binary categorical outcomes only. Use bayes_custom() for multinomial or ordinal likelihoods.")
    }
    y <- as.integer(yy) - 1L
  }
  y <- as.numeric(y)
  if (identical(family, "bernoulli") && !.bm_is_binary(y)) {
    .bm_abort("Bernoulli outcomes must be coded as 0/1 or supplied as a two-level factor.")
  }
  if (family %in% c("poisson", "neg_binomial") && !.bm_is_count(y)) {
    .bm_abort("Count outcomes must be non-negative integers for this template.")
  }
  if (family %in% c("bernoulli", "poisson", "neg_binomial")) y <- as.integer(y)
  if (identical(family, "gaussian") && (!is.numeric(y) || any(!is.finite(y)))) {
    .bm_abort("Gaussian outcomes must be finite numeric values.")
  }
  y
}

#' Define a guided Bayesian regression or hierarchical model
#'
#' @param formula Two-sided R formula. An intercept is required in version 0.1.0.
#' @param data A data frame.
#' @param family Likelihood family: auto, gaussian, bernoulli, poisson, or neg_binomial.
#' @param group Optional grouping column for a non-centred random intercept.
#' @param priors A bayes_mentor_prior_set or bayes_mentor_prior_advice object.
#' @param backend Inference backend. Templates currently run through CmdStanR.
#' @param standardize Whether to standardize non-binary design columns before fitting.
#' @param name Model name used in saved artifacts.
#' @return A bayes_mentor_model object.
#' @export
bayes_model <- function(formula, data,
                        family = c("auto", "gaussian", "bernoulli", "poisson", "neg_binomial"),
                        group = NULL,
                        priors = NULL,
                        backend = c("auto", "cmdstanr"),
                        standardize = TRUE,
                        name = "bayesmentor-model") {
  if (!inherits(formula, "formula") || length(formula) != 3L) {
    .bm_abort("'formula' must be a two-sided R formula, for example outcome ~ exposure + age.")
  }
  .bm_check_data_frame(data)
  family <- match.arg(family)
  backend <- match.arg(backend)
  name <- .bm_scalar_character(name, "name")
  if (!is.null(group)) group <- .bm_scalar_character(group, "group")

  prepared <- .bm_prepare_design(formula, data, group = group, standardize = standardize)
  inferred <- .bm_infer_family(prepared$y_raw)
  if (identical(family, "auto")) family <- if (identical(inferred, "count")) "neg_binomial" else inferred
  if (!family %in% c("gaussian", "bernoulli", "poisson", "neg_binomial")) {
    .bm_abort("Supported template families are gaussian, bernoulli, poisson, and neg_binomial.")
  }
  y <- .bm_encode_outcome(prepared$y_raw, family)

  if (inherits(priors, "bayes_mentor_prior_advice")) priors <- priors$priors
  if (is.null(priors)) priors <- .bm_default_prior_set(family, y, has_group = !is.null(group), strength = "moderate")
  if (!inherits(priors, "bayes_mentor_prior_set")) {
    .bm_abort("'priors' must be a bayes_prior_set() or bayes_prior_advice() result.")
  }
  needed_prior <- "intercept"
  if (ncol(prepared$X) > 0L) needed_prior <- c(needed_prior, "slopes")
  if (identical(family, "gaussian")) needed_prior <- c(needed_prior, "sigma")
  if (identical(family, "neg_binomial")) needed_prior <- c(needed_prior, "dispersion")
  if (!is.null(group)) needed_prior <- c(needed_prior, "group_sd")
  absent <- needed_prior[vapply(needed_prior, function(nm) is.null(priors[[nm]]), logical(1))]
  if (length(absent)) .bm_abort("Missing prior declarations for: ", paste(absent, collapse = ", "))

  outcome_name <- all.vars(formula[[2]])
  structure(list(
    type = "template",
    created_at = .bm_now(),
    name = name,
    formula = formula,
    family = family,
    backend = backend,
    group = group,
    y = y,
    outcome_name = outcome_name,
    X = prepared$X,
    x_names = prepared$x_names,
    group_index = prepared$group_index,
    group_levels = prepared$group_levels,
    priors = priors,
    standardization = list(
      applied = isTRUE(standardize),
      center = prepared$center,
      scale = prepared$scale,
      transformed_columns = prepared$x_names
    ),
    data_hash = .bm_hash_data(data),
    data_n = nrow(data),
    metadata = list(
      R_version = R.version.string,
      constructor = "bayes_model"
    )
  ), class = c("bayes_mentor_model", "list"))
}

#' @export
print.bayes_mentor_model <- function(x, ...) {
  cat("BayesMentor model\n")
  cat("  Name: ", x$name, "\n", sep = "")
  cat("  Formula: ", paste(deparse(x$formula), collapse = " "), "\n", sep = "")
  cat("  Family: ", x$family, "\n", sep = "")
  cat("  Template: ", x$type, "\n", sep = "")
  cat("  Random intercept: ", ifelse(is.null(x$group), "no", paste0("yes (", x$group, ")")), "\n", sep = "")
  cat("  Predictors: ", if (length(x$x_names)) paste(x$x_names, collapse = ", ") else "intercept only", "\n", sep = "")
  cat("  Data SHA-256: ", x$data_hash, "\n", sep = "")
  invisible(x)
}
