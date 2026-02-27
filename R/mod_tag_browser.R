# mod_tag_browser.R
# Sidebar widget: clickable tag pills that filter the marketplace.
# Communicates active tags back to parent server via a shared reactiveVal.

mod_tag_browser_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$strong(class = "text-muted small text-uppercase", icon("tags"), " Browse by Tag"),
    uiOutput(ns("tag_pills"))
  )
}

mod_tag_browser_server <- function(id, file_index, active_tags_rv = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Internal active tag state (also propagated to parent if active_tags_rv provided)
    active_tags <- reactiveVal(character(0))

    # Tally all tags from published files
    tag_counts <- reactive({
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) return(tibble::tibble(tag = character(0), n = integer(0)))

      published <- dplyr::filter(idx, .data$status == "published")
      if (nrow(published) == 0) return(tibble::tibble(tag = character(0), n = integer(0)))

      all_tags <- unlist(purrr::map(published$tags, function(tag_str) {
        trimws(strsplit(tag_str %||% "", ",", fixed = TRUE)[[1]])
      }))
      all_tags <- all_tags[nzchar(all_tags)]
      if (length(all_tags) == 0) return(tibble::tibble(tag = character(0), n = integer(0)))

      tibble::tibble(tag = all_tags) |>
        dplyr::count(.data$tag, sort = TRUE) |>
        utils::head(30)
    })

    # Render clickable pills
    output$tag_pills <- renderUI({
      tc  <- tag_counts()
      at  <- active_tags()

      if (nrow(tc) == 0) {
        return(tags$p(class = "text-muted small", "No tags yet."))
      }

      pills <- purrr::map(seq_len(nrow(tc)), function(i) {
        tag   <- tc$tag[i]
        count <- tc$n[i]
        is_active <- tag %in% at
        cls <- if (is_active) "btn btn-sm btn-primary me-1 mb-1"
               else           "btn btn-sm btn-outline-secondary me-1 mb-1"
        actionButton(
          ns(paste0("tag_", gsub("[^a-zA-Z0-9]", "_", tag))),
          label = tagList(tag, tags$sup(class = "ms-1 opacity-75", count)),
          class = cls
        )
      })

      tagList(
        div(class = "d-flex flex-wrap", pills),
        if (length(at) > 0)
          actionLink(ns("clear_all"), tags$small("Clear all"), class = "text-muted mt-1")
      )
    })

    # Wire each tag button toggle
    observe({
      tc <- tag_counts()
      purrr::walk(seq_len(nrow(tc)), function(i) {
        tag    <- tc$tag[i]
        btn_id <- paste0("tag_", gsub("[^a-zA-Z0-9]", "_", tag))
        local({
          local_tag <- tag
          observeEvent(input[[btn_id]], {
            current <- active_tags()
            if (local_tag %in% current) {
              active_tags(setdiff(current, local_tag))
            } else {
              active_tags(c(current, local_tag))
            }
          }, ignoreInit = TRUE)
        })
      })
    })

    observeEvent(input$clear_all, { active_tags(character(0)) })

    # Propagate to parent via shared reactiveVal (optional)
    observe({
      if (!is.null(active_tags_rv)) {
        active_tags_rv(active_tags())
      }
    })

    # Also send to marketplace module via session message
    observe({
      session$sendInputMessage("tag_filter_update", active_tags())
    })
  })
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
