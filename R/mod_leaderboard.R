# mod_leaderboard.R
# Sidebar widget: top 5 published files by quality score.

mod_leaderboard_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$strong(class = "text-muted small text-uppercase", icon("trophy"), " Top Quality"),
    uiOutput(ns("list"))
  )
}

mod_leaderboard_server <- function(id, file_index) {
  moduleServer(id, function(input, output, session) {
    output$list <- renderUI({
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) {
        return(tags$p(class = "text-muted small", "No files yet."))
      }

      top5 <- idx |>
        dplyr::filter(.data$status == "published") |>
        dplyr::arrange(dplyr::desc(.data$quality_score)) |>
        utils::head(5)

      if (nrow(top5) == 0) {
        return(tags$p(class = "text-muted small", "No published files yet."))
      }

      tags$ol(
        class = "ps-3 mb-0",
        purrr::map(seq_len(nrow(top5)), function(i) {
          row <- top5[i, ]
          score <- as.integer(row$quality_score %||% 0)
          tags$li(
            class = "small py-1",
            tags$div(
              class = "d-flex justify-content-between align-items-center",
              tags$span(
                file_type_badge_ui(row$file_type),
                tags$span(class = "ms-1", row$name)
              ),
              tags$span(
                class = "badge bg-secondary ms-1",
                score
              )
            )
          )
        })
      )
    })
  })
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
