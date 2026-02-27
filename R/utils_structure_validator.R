# utils_structure_validator.R
# Validates the structure of a parsed markdown file against a rubric.
# Maximum 50 points. Returns a scored result with issues and suggestions.

# ---- Rubric -------------------------------------------------------------------
# Rule                                      Points  Applies To
# YAML frontmatter present                   15     All
# name: present and non-empty                10     All
# description: present and >= 20 chars       10     All (partial: 5 if < 20)
# tools: present and non-empty               10     SKILL only
# model: present and non-empty               10     AGENT only
# Markdown body > 50 chars                   15     All (partial: 5 if <= 50)
# Total                                      50

# ---- Public API ---------------------------------------------------------------

#' Validate the structure of a parsed markdown file
#'
#' @param parsed   Named list returned by parse_md_file()
#' @param file_type Character: "SKILL" | "CONTEXT" | "AGENT" | "UNKNOWN"
#' @return Named list:
#'   - structure_score  integer 0–50
#'   - issues           character vector  (hard failures, shown as errors)
#'   - warnings         character vector  (soft failures, shown as suggestions)
#'   - suggestions      character vector  (actionable improvement tips)
validate_structure <- function(parsed, file_type = "UNKNOWN") {
  score       <- 50L
  issues      <- character(0)
  warnings    <- character(0)
  suggestions <- character(0)

  # Helper to deduct and record
  deduct <- function(pts, issue_msg) {
    score    <<- score - pts
    issues   <<- c(issues, issue_msg)
  }
  warn <- function(pts, warn_msg, sug_msg = NULL) {
    score    <<- score - pts
    warnings <<- c(warnings, warn_msg)
    if (!is.null(sug_msg)) suggestions <<- c(suggestions, sug_msg)
  }

  # ------------------------------------------------------------------
  # Rule 1: YAML frontmatter (15 pts)
  # ------------------------------------------------------------------
  if (!isTRUE(parsed$has_frontmatter)) {
    deduct(15L, "No YAML frontmatter detected. Add a --- block at the top of the file.")
    # Can't check field-level rules without frontmatter; apply max deductions
    deduct(10L, "name: field cannot be evaluated (no frontmatter).")
    deduct(10L, "description: field cannot be evaluated (no frontmatter).")
    if (file_type == "SKILL")  deduct(10L, "tools: field cannot be evaluated (no frontmatter).")
    if (file_type == "AGENT")  deduct(10L, "model: field cannot be evaluated (no frontmatter).")
  } else {
    fm <- parsed$frontmatter %||% list()

    # ------------------------------------------------------------------
    # Rule 2: name: field (10 pts)
    # ------------------------------------------------------------------
    if (is.null(fm$name) || !nzchar(trimws(as.character(fm$name)))) {
      deduct(10L, "name: field is missing or empty.")
      suggestions <- c(suggestions, "Add 'name: my-skill-name' to the YAML frontmatter.")
    }

    # ------------------------------------------------------------------
    # Rule 3: description: field (10 pts, partial 5)
    # ------------------------------------------------------------------
    if (is.null(fm$description)) {
      deduct(10L, "description: field is missing.")
      suggestions <- c(suggestions, "Add a 'description:' field explaining what this file does.")
    } else {
      desc_len <- nchar(trimws(paste(as.character(fm$description), collapse = " ")))
      if (desc_len == 0) {
        deduct(10L, "description: field is present but empty.")
        suggestions <- c(suggestions, "Write a description of at least 20 characters.")
      } else if (desc_len < 20) {
        warn(5L,
          sprintf("description: is too short (%d chars; aim for >= 20).", desc_len),
          "Expand the description to at least 20 characters for better discoverability."
        )
      }
    }

    # ------------------------------------------------------------------
    # Rule 4: tools: field — SKILL only (10 pts)
    # ------------------------------------------------------------------
    if (file_type == "SKILL") {
      if (is.null(fm$tools)) {
        deduct(10L, "SKILL files must include a 'tools:' field.")
        suggestions <- c(suggestions, "Add 'tools: [tool1, tool2]' listing the tools this skill uses.")
      } else {
        tools_vec <- .coerce_chr_vec(fm$tools)
        if (length(tools_vec) == 0 || all(!nzchar(tools_vec))) {
          deduct(10L, "'tools:' field is present but empty.")
          suggestions <- c(suggestions, "List at least one tool in the 'tools:' field.")
        }
      }
    }

    # ------------------------------------------------------------------
    # Rule 5: model: field — AGENT only (10 pts)
    # ------------------------------------------------------------------
    if (file_type == "AGENT") {
      if (is.null(fm$model) || !nzchar(trimws(as.character(fm$model)))) {
        deduct(10L, "AGENT files must include a non-empty 'model:' field.")
        suggestions <- c(suggestions,
          "Add 'model: claude-opus-4-6' (or your target model) to the YAML frontmatter.")
      }
    }
  }

  # ------------------------------------------------------------------
  # Rule 6: Markdown body (15 pts, partial 5)
  # ------------------------------------------------------------------
  body_len <- nchar(trimws(parsed$body %||% ""))
  if (body_len == 0) {
    deduct(15L, "No markdown body content found. Add instructions after the frontmatter.")
  } else if (body_len <= 50) {
    warn(10L,
      sprintf("Markdown body is very short (%d chars). More detail improves usability.", body_len),
      "Expand the markdown body to at least 50 characters with meaningful instructions."
    )
  }

  list(
    structure_score = max(0L, score),
    issues          = issues,
    warnings        = warnings,
    suggestions     = suggestions
  )
}

# ---- Internal helpers ---------------------------------------------------------

.coerce_chr_vec <- function(x) {
  if (is.null(x)) return(character(0))
  if (is.list(x)) return(unlist(lapply(x, as.character)))
  as.character(x)
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
