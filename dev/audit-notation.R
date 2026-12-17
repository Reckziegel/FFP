# Mathematical notation audit
#
# Inspects mathematical expressions in Roxygen documentation,
# vignettes, and README.Rmd.
#
# This script is read-only. All findings require editorial review.

audit_notation <- function(root = ".") {
  paths <- list.files(
    file.path(root, "R"),
    pattern = "\\.r$",
    recursive = TRUE,
    ignore.case = TRUE
  )

  files <- c(
    file.path("R", paths),
    file.path(
      "vignettes",
      list.files(
        file.path(root, "vignettes"),
        pattern = "\\.(rmd|qmd|md)$",
        recursive = TRUE,
        ignore.case = TRUE
      )
    ),
    "README.Rmd"
  )

  files <- files[file.exists(file.path(root, files))]

  if (!length(files)) {
    stop("No documentation sources found. Check root.")
  }

  # Patterns identify candidates for manual review.
  rules <- c(
    weight = r"((?<![a-zA-Z\\])p(?![a-zA-Z]))",
    prior = r"((?<![a-zA-Z\\])q(?![a-zA-Z]))",
    tilde = r"(\\tilde\s*\{?\s*p\b|\\tilde\s*p_)",
    time = r"((?<![a-zA-Z\\])[Tt](?![a-zA-Z]))",
    value = r"(\b[XY]_\{?[jt](?![a-zA-Z]))",
    operator = r"((?<![a-zA-Z\\])(?:E|P)(?=[_({\[]))",
    target = r"((?:\\ast\b|\^\{?\*))",
    confidence = r"(p\^\{?\(?c(?![a-zA-Z]))"
  )

  advice <- c(
    weight = paste(
      "Keep p for prior or generic weights.",
      "Check posterior weights."
    ),
    prior = paste(
      "Check q: use p for the prior",
      "or x^star for a quantile target."
    ),
    tilde = "Use \\widetilde p for full confidence.",
    time = paste(
      "Keep t/T for time.",
      "Use j/J for general scenarios."
    ),
    value = paste(
      "Use lowercase for realizations.",
      "Check time series separately."
    ),
    operator = "Use \\mathbb{E} or \\mathbb{P} for statistical operators.",
    target = paste(
      "Use \\star for user targets.",
      "Keep optimization symbols if needed."
    ),
    confidence = "Check p_c for confidence-weighted probabilities."
  )

  scan_file <- function(file) {
    lines <- readLines(
      file.path(root, file),
      warn = FALSE,
      encoding = "UTF-8"
    )

    # Preserve original line numbers when filtering Roxygen comments.
    if (startsWith(file, "R/")) {
      lines[!grepl("^\\s*#'", lines)] <- ""
      lines <- sub("^\\s*#' ?", "", lines)
    }

    # Exclude fenced code blocks without removing their lines.
    fence <- ""

    for (i in seq_along(lines)) {
      s <- trimws(lines[i])

      if (nzchar(fence)) {
        lines[i] <- ""

        if (startsWith(s, fence)) {
          fence <- ""
        }
      } else if (grepl("^(```|~~~)", s)) {
        fence <- substr(s, 1, 3)
        lines[i] <- ""
      }
    }

    # Exclude inline Markdown code.
    lines <- gsub(r"(`[^`]*`)", "", lines)

    source <- paste(lines, collapse = "\n")

    # Recursive matching handles nested mathematical expressions.
    pattern <- paste0(
      r"(\\d?eqn\s*(\{(?:[^{}]++|(?1))*\}))",
      r"(|\$\$[\s\S]*?\$\$)",
      r"(|(?<!\\)\$[^$\n]+(?<!\\)\$)",
      r"(|\\\[[\s\S]*?\\\]|\\\([^\n]*?\\\))"
    )

    hits <- gregexpr(pattern, source, perl = TRUE)
    math <- regmatches(source, hits)[[1]]

    if (!length(math)) {
      return(NULL)
    }

    starts <- gregexpr("\n", source, fixed = TRUE)[[1]]

    line <- findInterval(
      as.integer(hits[[1]]),
      c(0L, starts[starts > 0])
    )

    math <- trimws(gsub("\\s+", " ", math))

    lapply(names(rules), function(rule) {
      x <- math

      # Avoid flagging already identified posterior probabilities.
      if (rule == "weight") {
        x <- gsub(
          r"(\\(?:wide)?tilde\s*\{?\s*p|p_\{?c)",
          "",
          x,
          perl = TRUE
        )
      }

      idx <- grep(rules[[rule]], x, perl = TRUE)

      if (!length(idx)) {
        return(NULL)
      }

      data.frame(
        file = file,
        line = line[idx],
        rule = rule,
        equation = math[idx],
        suggestion = advice[[rule]]
      )
    }) |>
      do.call(what = rbind)
  }

  out <- do.call(rbind, lapply(files, scan_file))

  if (is.null(out)) {
    out <- data.frame(
      file = character(),
      line = integer(),
      rule = character(),
      equation = character(),
      suggestion = character()
    )
  }

  out <- out[order(out$file, out$line, out$rule), ]
  rownames(out) <- NULL

  if (requireNamespace("tibble", quietly = TRUE)) {
    tibble::as_tibble(out)
  } else {
    out
  }
}
