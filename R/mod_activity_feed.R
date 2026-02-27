# mod_activity_feed.R
# Sidebar widget: shows the last 5 newly published files.

mod_activity_feed_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$strong(class = "text-muted small text-uppercase", icon("rss"), " Recent Uploads"),
    uiOutput(ns("feed"))
  )
}

mod_activity_feed_server <- function(id, file_index) {
  moduleServer(id, function(input, output, session) {
    output$feed <- renderUI({
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) {
        return(tags$p(class = "text-muted small", "Nothing yet."))
      }

      recent <- idx |>
        dplyr::filter(.data$status == "published") |>
        dplyr::arrange(dplyr::desc(.data$uploaded_at)) |>
        utils::head(5)

      if (nrow(recent) == 0) {
        return(tags$p(class = "text-muted small", "No published files yet."))
      }

      tags$ul(
        class = "list-unstyled mb-0",
        purrr::map(seq_len(nrow(recent)), function(i) {
          row <- recent[i, ]
          tags$li(
            class = "small py-1 border-bottom",
            tags$div(
              file_type_badge_ui(row$file_type),
              tags$strong(class = "ms-1", row$name)
            ),
            tags$div(
              class = "text-muted",
              icon("user"), " ", row$uploaded_by %||% "?",
              tags$span(class = "mx-1", "·"),
              .relative_time(row$uploaded_at)
            )
          )
        })
      )
    })
  })
}

.relative_time <- function(ts) {
  if (is.null(ts) || is.na(ts)) return("?")
  diff_secs <- as.numeric(difftime(Sys.time(), as.POSIXct(ts), units = "secs"))
  if (diff_secs < 60)        return("just now")
  if (diff_secs < 3600)      return(sprintf("%dm ago", floor(diff_secs / 60)))
  if (diff_secs < 86400)     return(sprintf("%dh ago", floor(diff_secs / 3600)))
  if (diff_secs < 604800)    return(sprintf("%dd ago", floor(diff_secs / 86400)))
  format(as.POSIXct(ts), "%b %d")
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
