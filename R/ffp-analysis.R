# Distributional analysis -------------------------------------------------


# Model resolution --------------------------------------------------------

#' @noRd
analysis_model <- function(x, call = rlang::caller_env()) {
  if (inherits(x, "ffp_opinion_pool")) {
    validate_ffp_opinion_pool(x, call = call)

    return(x$fit$model)
  }

  if (inherits(x, "ffp_fit")) {
    validate_ffp_fit(x, call = call)

    return(x$model)
  }

  if (inherits(x, "ffp_model")) {
    validate_ffp_model(x, call = call)

    return(x)
  }

  ffp_abort(
    c(
      "Unsupported object for distributional analysis.",
      "x" = "Received an object of class {.cls {class(x)[[1L]]}}.",
      "i" = paste0(
        "Supply an {.cls ffp_model}, {.cls ffp_fit}, ",
        "or {.cls ffp_opinion_pool} object."
      )
    ),
    class = "ffp_error_invalid_analysis_object",
    call = call
  )
}


# Probability resolution --------------------------------------------------

#' @noRd
analysis_probabilities <- function(x, call = rlang::caller_env()) {
  probabilities <- ffp_probabilities(x)

  if (all(is.na(probabilities$prior))) {
    ffp_abort(
      c(
        "The model does not contain a prior distribution.",
        "i" = paste0(
          "Assign a prior with {.fn ffp_prior} ",
          "before computing distributional statistics."
        )
      ),
      class = "ffp_error_missing_prior",
      call = call
    )
  }

  probabilities[
    c("prior", "full_confidence", "posterior")
  ]
}


# Expression labels -------------------------------------------------------

#' @noRd
analysis_expression_label <- function(expression) {
  expr <- rlang::quo_get_expr(expression)

  paste(
    deparse(expr, width.cutoff = 500L),
    collapse = " "
  )
}


# Feature normalization ---------------------------------------------------

#' @noRd
analysis_feature_set <- function(
    values,
    n_scenarios,
    label = NULL,
    call = rlang::caller_env()
) {
  tryCatch(
    as_scenario_features(
      x = values,
      n_scenarios = n_scenarios,
      arg = "...",
      expression_label = label,
      call = call
    ),
    error = function(error) {
      ffp_abort(
        c(
          "Invalid scenario features for distributional analysis.",
          "i" = paste0(
            "Each feature must contain exactly one value ",
            "per scenario."
          )
        ),
        class = "ffp_error_invalid_analysis_features",
        parent = error,
        call = call
      )
    }
  )
}


# Feature names -----------------------------------------------------------

#' @noRd
analysis_feature_names <- function(
    features,
    label = NULL,
    name = NULL
) {
  n_features <- feature_count(features)
  feature_names <- features$names

  named_expression <- !is.null(name) && nzchar(name)

  if (n_features == 1L) {
    if (named_expression) {
      return(name)
    }

    if (!is.null(feature_names) && !is.na(feature_names[[1L]]) &&
        nzchar(feature_names[[1L]])) {
      return(feature_names[[1L]])
    }

    if (!is.null(label)) {
      return(label)
    }

    return("x")
  }

  if (
    is.null(feature_names) ||
    all(is.na(feature_names) | !nzchar(feature_names))
  ) {
    feature_names <- paste0("variable_", seq_len(n_features))
  }

  if (named_expression) {
    feature_names <- paste0(name, "$", feature_names)
  }

  feature_names
}


# Feature extraction ------------------------------------------------------

#' @noRd
analysis_feature_columns <- function(
    features,
    label = NULL,
    name = NULL
) {
  columns <- lapply(
    seq_len(feature_count(features)),
    function(i) {
      feature_column(features, i)
    }
  )

  names(columns) <- analysis_feature_names(
    features = features,
    label = label,
    name = name
  )

  columns
}


# Expression evaluation ---------------------------------------------------

#' @noRd
evaluate_analysis_expression <- function(
    expression,
    data,
    n_scenarios,
    name = NULL,
    call = rlang::caller_env()
) {
  if (rlang::quo_is_missing(expression)) {
    ffp_abort(
      c(
        "Analysis expressions must not be empty.",
        "i" = "Supply a scenario variable or a valid expression."
      ),
      class = "ffp_error_invalid_analysis_expression",
      call = call
    )
  }

  label <- analysis_expression_label(expression)

  values <- tryCatch(
    rlang::eval_tidy(
      expression,
      data = data
    ),
    error = function(error) {
      ffp_abort(
        c(
          "Failed to evaluate an analysis expression.",
          "x" = "Could not evaluate {.code {label}}.",
          "i" = paste0(
            "Expressions are evaluated against the scenario variables ",
            "and the environment in which they were supplied."
          )
        ),
        class = "ffp_error_invalid_analysis_expression",
        parent = error,
        call = call
      )
    }
  )

  features <- analysis_feature_set(
    values = values,
    n_scenarios = n_scenarios,
    label = label,
    call = call
  )

  analysis_feature_columns(
    features = features,
    label = label,
    name = name
  )
}


# Feature type ------------------------------------------------------------

#' @noRd
analysis_feature_type <- function(x, type) {
  switch(
    type,
    numeric = is.numeric(x),
    logical = is.logical(x),
    FALSE
  )
}


# Feature validation ------------------------------------------------------

#' @noRd
validate_analysis_columns <- function(
    columns,
    type,
    n_scenarios,
    call = rlang::caller_env()
) {
  if (length(columns) == 0L) {
    ffp_abort(
      c(
        "No eligible scenario variables were found.",
        "i" = "Supply at least one {.val {type}} scenario feature."
      ),
      class = "ffp_error_empty_analysis_features",
      call = call
    )
  }

  labels <- names(columns)

  if (
    is.null(labels) ||
    anyNA(labels) ||
    any(!nzchar(labels))
  ) {
    ffp_abort(
      "Analysis features must have non-empty names.",
      class = "ffp_error_invalid_analysis_names",
      call = call
    )
  }

  duplicated_labels <- unique(labels[duplicated(labels)])

  if (length(duplicated_labels) > 0L) {
    ffp_abort(
      c(
        "Analysis feature names must be unique.",
        "x" = "Duplicated names: {.val {duplicated_labels}}.",
        "i" = "Supply explicit names to distinguish the expressions."
      ),
      class = "ffp_error_duplicate_analysis_names",
      call = call
    )
  }

  valid_dimensions <- vapply(
    columns,
    function(column) {
      is.null(dim(column)) && length(column) == n_scenarios
    },
    logical(1)
  )

  if (!all(valid_dimensions)) {
    invalid <- labels[!valid_dimensions]

    ffp_abort(
      c(
        "Analysis features have incompatible dimensions.",
        "x" = "Invalid features: {.val {invalid}}.",
        "i" = "Each feature must contain one value per scenario."
      ),
      class = "ffp_error_invalid_analysis_features",
      call = call
    )
  }

  valid_types <- vapply(
    columns,
    analysis_feature_type,
    logical(1),
    type = type
  )

  if (!all(valid_types)) {
    invalid <- labels[!valid_types]

    ffp_abort(
      c(
        "Analysis features must be {.val {type}}.",
        "x" = "Incompatible features: {.val {invalid}}."
      ),
      class = "ffp_error_invalid_analysis_type",
      call = call
    )
  }

  finite <- vapply(
    columns,
    function(column) {
      all(is.finite(column))
    },
    logical(1)
  )

  if (!all(finite)) {
    invalid <- labels[!finite]

    ffp_abort(
      c(
        "Analysis features must contain only finite values.",
        "x" = "Non-finite values found in {.val {invalid}}."
      ),
      class = "ffp_error_non_finite_analysis_features",
      call = call
    )
  }

  invisible(columns)
}


# Feature resolution ------------------------------------------------------

#' @noRd
resolve_analysis_features <- function(
    model,
    expressions,
    type = c("numeric", "logical"),
    call = rlang::caller_env()
) {
  type <- match.arg(type)

  scenarios <- model$scenarios
  n_scenarios <- scenario_count(scenarios)

  if (length(expressions) == 0L) {
    features <- analysis_feature_set(
      values = scenarios,
      n_scenarios = n_scenarios,
      call = call
    )

    columns <- analysis_feature_columns(features)

    eligible <- vapply(
      columns,
      analysis_feature_type,
      logical(1),
      type = type
    )

    columns <- columns[eligible]
  } else {
    data <- scenario_data_mask(scenarios)
    expression_names <- rlang::names2(expressions)

    evaluated <- lapply(
      seq_along(expressions),
      function(i) {
        evaluate_analysis_expression(
          expression = expressions[[i]],
          data = data,
          n_scenarios = n_scenarios,
          name = expression_names[[i]],
          call = call
        )
      }
    )

    columns <- do.call(c, evaluated)
  }

  validate_analysis_columns(
    columns = columns,
    type = type,
    n_scenarios = n_scenarios,
    call = call
  )

  values <- do.call(cbind, unname(columns))
  colnames(values) <- names(columns)

  new_ffp_feature_set(
    values = values,
    feature_names = names(columns),
    source_class = "matrix"
  )
}


# Analysis inputs ---------------------------------------------------------

#' @noRd
prepare_analysis_inputs <- function(
    x,
    expressions,
    type = c("numeric", "logical"),
    call = rlang::caller_env()
) {
  type <- match.arg(type)

  model <- analysis_model(
    x = x,
    call = call
  )

  probabilities <- analysis_probabilities(
    x = x,
    call = call
  )

  features <- resolve_analysis_features(
    model = model,
    expressions = expressions,
    type = type,
    call = call
  )

  confidence <- if (inherits(x, "ffp_opinion_pool")) {
    x$confidence
  } else {
    NULL
  }

  list(
    features = features,
    probabilities = probabilities,
    n_scenarios = scenario_count(model$scenarios),
    confidence = confidence
  )
}


# Statistic constructor ---------------------------------------------------

#' @noRd
new_ffp_statistic <- function(
    data,
    statistic,
    n_scenarios,
    confidence = NULL
) {
  tibble::new_tibble(
    as.list(data),
    nrow = nrow(data),
    statistic = statistic,
    n_scenarios = n_scenarios,
    confidence = confidence,
    class = c(
      paste0("ffp_", statistic),
      "ffp_statistic"
    )
  )
}


# Univariate statistics ---------------------------------------------------

#' @noRd
compute_analysis_statistic <- function(
    inputs,
    estimator,
    statistic,
    call = rlang::caller_env()
) {
  features <- inputs$features
  probabilities <- inputs$probabilities

  n_features <- feature_count(features)

  columns <- lapply(
    seq_len(n_features),
    function(i) {
      feature_column(features, i)
    }
  )

  estimates <- lapply(
    probabilities,
    function(p) {
      if (all(is.na(p))) {
        return(rep(NA_real_, n_features))
      }

      vapply(
        columns,
        function(values) {
          estimator(values, p)
        },
        numeric(1),
        USE.NAMES = FALSE
      )
    }
  )

  data <- tibble::tibble(
    variable = features$names,
    prior = estimates$prior,
    full_confidence = estimates$full_confidence,
    posterior = estimates$posterior
  )

  new_ffp_statistic(
    data = data,
    statistic = statistic,
    n_scenarios = inputs$n_scenarios,
    confidence = inputs$confidence
  )
}

# Analysis arguments ------------------------------------------------------

#' @noRd
validate_analysis_arguments <- function(
    expressions,
    call = rlang::caller_env()
) {
  expression_names <- rlang::names2(expressions)

  if ("given" %in% expression_names) {
    ffp_abort(
      c(
        "Conditional analysis is not yet available.",
        "x" = "{.arg given} is reserved for conditional statistics.",
        "i" = paste0(
          "Remove {.arg given} to evaluate the unconditional ",
          "distribution."
        )
      ),
      class = "ffp_error_unsupported_analysis_condition",
      call = call
    )
  }

  invisible(expressions)
}
