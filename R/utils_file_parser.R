# utils_file_parser.R
# Detects file type (SKILL / CONTEXT / AGENT), parses YAML frontmatter, and
# extracts the markdown body. No external calls — pure R + yaml package.

# ---- Public API ---------------------------------------------------------------

#' Parse an uploaded .md file
#'
#' @param content  Character string: raw file content
#' @param filename Character string: original filename (used as type hint)
#' @return Named list with fields:
#'   - file_type       character  "SKILL" | "CONTEXT" | "AGENT" | "UNKNOWN"
#'   - has_frontmatter logical
#'   - frontmatter     list       parsed YAML (NULL if no frontmatter)
#'   - body            character  markdown body text (after frontmatter)
#'   - name            character  value of frontmatter$name or "" if missing
#'   - description     character  value of frontmatter$description or "" if missing
#'   - tools           character vector  (SKILL files); empty vector otherwise
#'   - parse_error     character  "" if OK, error message if YAML parse failed
parse_md_file <- function(content, filename = "") {
  result <- list(
    file_type       = "UNKNOWN",
    has_frontmatter = FALSE,
    frontmatter     = NULL,
    body            = "",
    name            = "",
    description     = "",
    tools           = character(0),
    parse_error     = ""
  )

  # Normalise line endings
  content <- gsub("\r\n", "\n", content)
  content <- gsub("\r",   "\n", content)

  # Extract frontmatter
  fm_parsed <- .extract_frontmatter(content)
  result$has_frontmatter <- fm_parsed$found
  result$frontmatter     <- fm_parsed$data
  result$body            <- fm_parsed$body
  result$parse_error     <- fm_parsed$error

  # Populate convenience fields from frontmatter
  if (!is.null(fm_parsed$data)) {
    fm <- fm_parsed$data
    result$name        <- .coerce_str(fm$name)
    result$description <- .coerce_str(fm$description)
    if (!is.null(fm$tools)) {
      result$tools <- .coerce_chr_vec(fm$tools)
    }
  }

  # Detect file type (frontmatter `type:` field takes priority over filename)
  result$file_type <- .detect_type(fm_parsed$data, filename)

  result
}

# ---- Internal helpers ---------------------------------------------------------

.extract_frontmatter <- function(content) {
  out <- list(found = FALSE, data = NULL, body = content, error = "")

  # A valid YAML frontmatter block starts at position 1 with "---"
  if (!grepl("^---[ \t]*\n", content)) return(out)

  # Find the closing "---" or "..."
  lines  <- strsplit(content, "\n", fixed = TRUE)[[1]]
  if (length(lines) < 2) return(out)

  # First line is "---"; find second delimiter starting from line 2
  close_idx <- NA_integer_
  for (i in seq(2, length(lines))) {
    if (grepl("^---[ \t]*$", lines[i]) || grepl("^[.]{3}[ \t]*$", lines[i])) {
      close_idx <- i
      break
    }
  }

  if (is.na(close_idx)) return(out)

  yaml_text <- paste(lines[2:(close_idx - 1)], collapse = "\n")
  body_lines <- if (close_idx < length(lines)) lines[(close_idx + 1):length(lines)] else character(0)
  body_text  <- paste(body_lines, collapse = "\n")

  parsed <- tryCatch(
    yaml::yaml.load(yaml_text),
    error = function(e) {
      out$error <<- conditionMessage(e)
      NULL
    }
  )

  out$found <- TRUE
  out$data  <- parsed
  out$body  <- trimws(body_text)
  out
}

.detect_type <- function(fm, filename) {
  # 1. Explicit frontmatter `type:` field wins
  if (!is.null(fm$type)) {
    fm_type <- toupper(trimws(as.character(fm$type)))
    if (fm_type %in% c("SKILL", "CONTEXT", "AGENT")) return(fm_type)
  }

  # 2. Filename-based heuristics (case-insensitive)
  fn_lower <- tolower(filename)
  if (grepl("skill",   fn_lower)) return("SKILL")
  if (grepl("context", fn_lower)) return("CONTEXT")
  if (grepl("agent",   fn_lower)) return("AGENT")

  # 3. Frontmatter content hints
  if (!is.null(fm)) {
    if (!is.null(fm$tools))  return("SKILL")
    if (!is.null(fm$model))  return("AGENT")
  }

  "UNKNOWN"
}

# Safely coerce a value to a single character string
.coerce_str <- function(x) {
  if (is.null(x)) return("")
  trimws(paste(as.character(x), collapse = " "))
}

# Safely coerce a value to a character vector (handles YAML lists and scalars)
.coerce_chr_vec <- function(x) {
  if (is.null(x)) return(character(0))
  if (is.list(x)) return(unlist(lapply(x, as.character)))
  as.character(x)
}
