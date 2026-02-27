# utils_ui_helpers.R
# Reusable UI fragment helpers for consistent rendering across modules.

#' Quality score badge
#'
#' @param score    Integer 0–100
#' @param grade    Character "A"|"B"|"C"|"D"|"F"
#' @return shiny.tag
quality_badge_ui <- function(score, grade = NULL) {
  if (is.null(grade)) grade <- .score_to_grade(score)
  cls <- switch(grade,
    A = "bg-success",
    B = "bg-primary",
    C = "bg-warning text-dark",
    D = "bg-orange text-dark",
    "bg-danger"
  )
  shiny::tags$span(
    class = paste("badge rounded-pill fs-6", cls),
    sprintf("%d / 100", as.integer(score))
  )
}

#' File type badge
#'
#' @param file_type Character "SKILL"|"CONTEXT"|"AGENT"|"UNKNOWN"
#' @return shiny.tag
file_type_badge_ui <- function(file_type) {
  info <- switch(toupper(file_type),
    SKILL   = list(label = "SKILL",   cls = "bg-skill"),
    CONTEXT = list(label = "CONTEXT", cls = "bg-context"),
    AGENT   = list(label = "AGENT",   cls = "bg-agent"),
    list(label = "UNKNOWN", cls = "bg-secondary")
  )
  shiny::tags$span(
    class = paste("badge", info$cls),
    info$label
  )
}

#' Status badge
#'
#' @param status Character "published"|"pending"|"rejected"|"deleted"
#' @return shiny.tag
status_badge_ui <- function(status) {
  info <- switch(status,
    published = list(label = "Published", cls = "bg-success"),
    pending   = list(label = "Pending",   cls = "bg-warning text-dark"),
    rejected  = list(label = "Rejected",  cls = "bg-danger"),
    deleted   = list(label = "Deleted",   cls = "bg-secondary"),
    list(label = status, cls = "bg-secondary")
  )
  shiny::tags$span(class = paste("badge", info$cls), info$label)
}

#' Threat severity badge
#'
#' @param is_flagged Logical
#' @param severity   Character "Critical"|"High"|"Medium"|"Clean"
#' @return shiny.tag
threat_badge_ui <- function(is_flagged, severity = "Clean") {
  if (!is_flagged) {
    return(shiny::tags$span(class = "badge bg-success", shiny::icon("shield-check"), " Clean"))
  }
  cls <- switch(severity,
    Critical = "bg-danger",
    High     = "bg-warning text-dark",
    Medium   = "bg-info text-dark",
    "bg-secondary"
  )
  shiny::tags$span(class = paste("badge", cls), shiny::icon("triangle-exclamation"), severity)
}

#' Marketplace file card
#'
#' @param record     Named list (index row)
#' @param ns         Shiny namespace function
#' @param card_id    Unique suffix for the click button id
#' @return bslib card tag
file_card_ui <- function(record, ns, card_id) {
  score <- as.integer(record$quality_score %||% 0)
  grade <- .score_to_grade(score)

  bslib::card(
    class = "file-card h-100",
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center",
      shiny::tags$span(
        file_type_badge_ui(record$file_type),
        shiny::tags$strong(class = "ms-2", record$name)
      ),
      quality_badge_ui(score, grade)
    ),
    bslib::card_body(
      shiny::tags$p(
        class = "text-muted small mb-1",
        .truncate(record$description %||% "", 120)
      ),
      .tag_pills(record$tags %||% ""),
      shiny::tags$small(
        class = "text-muted",
        shiny::icon("user"), " ", record$uploaded_by %||% "",
        shiny::tags$span(class = "mx-1", "|"),
        shiny::icon("code-branch"), " v", record$version %||% "?"
      )
    ),
    bslib::card_footer(
      shiny::actionButton(
        ns(paste0("view_", card_id)),
        "View Details",
        class = "btn-sm btn-outline-primary w-100"
      )
    )
  )
}

#' Render a horizontal rule + section header
section_header <- function(title, icon_name = NULL) {
  shiny::tags$div(
    class = "section-header d-flex align-items-center gap-2 mb-3 mt-4",
    if (!is.null(icon_name)) shiny::icon(icon_name),
    shiny::tags$h5(class = "mb-0", title)
  )
}

#' Issues/warnings checklist for structure validator results
structure_feedback_ui <- function(structure_result) {
  issues   <- structure_result$issues   %||% character(0)
  warnings <- structure_result$warnings %||% character(0)
  sugs     <- structure_result$suggestions %||% character(0)

  items <- c(
    purrr::map(issues,   ~shiny::tags$li(class = "text-danger",  shiny::icon("circle-xmark"), " ", .x)),
    purrr::map(warnings, ~shiny::tags$li(class = "text-warning", shiny::icon("triangle-exclamation"), " ", .x)),
    purrr::map(sugs,     ~shiny::tags$li(class = "text-info",    shiny::icon("lightbulb"), " ", .x))
  )

  if (length(items) == 0) {
    return(shiny::tags$p(class = "text-success", shiny::icon("circle-check"), " Structure looks good!"))
  }

  shiny::tags$ul(class = "list-unstyled small", items)
}

#' Threat scan summary card body
threat_summary_ui <- function(threat_result) {
  if (!threat_result$is_flagged) {
    return(shiny::tags$p(
      class = "text-success",
      shiny::icon("shield-check"), " No threat signals detected."
    ))
  }

  flag_items <- purrr::imap(threat_result$details, function(detail, rule_name) {
    sev_cls <- switch(detail$severity,
      CRITICAL = "text-danger",
      HIGH     = "text-warning",
      "text-info"
    )
    shiny::tags$li(
      class = sev_cls,
      shiny::tags$strong(sprintf("[%s]", detail$severity)),
      " ", detail$description,
      shiny::tags$br(),
      shiny::tags$code(class = "small", detail$snippet)
    )
  })

  shiny::tags$ul(class = "list-unstyled small", flag_items)
}

# ---- Internal helpers --------------------------------------------------------

.score_to_grade <- function(score) {
  if (score >= 90) "A"
  else if (score >= 75) "B"
  else if (score >= 60) "C"
  else if (score >= 40) "D"
  else "F"
}

.truncate <- function(x, n) {
  if (nchar(x) <= n) x else paste0(substr(x, 1, n), "\u2026")
}

.tag_pills <- function(tag_str) {
  tags_vec <- trimws(strsplit(tag_str, ",", fixed = TRUE)[[1]])
  tags_vec <- tags_vec[nzchar(tags_vec)]
  if (length(tags_vec) == 0) return(NULL)
  shiny::tags$div(
    class = "d-flex flex-wrap gap-1 mb-2",
    purrr::map(tags_vec, ~shiny::tags$span(class = "badge bg-light text-dark border", .x))
  )
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
