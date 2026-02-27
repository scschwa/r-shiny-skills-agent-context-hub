# mod_marketplace.R
# Browse/search module: grid/list card layout, type filter, score slider,
# full-text search, tag filter, and bulk bundle export checkbox selection.

# ---- UI ----------------------------------------------------------------------

mod_marketplace_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyjs(),
    div(
      class = "container-fluid py-3",

      # ---- Toolbar -----------------------------------------------------------
      card(
        class = "mb-3",
        card_body(
          class = "py-2",
          layout_columns(
            col_widths = c(4, 2, 2, 2, 2),

            # Full-text search
            div(
              class = "input-group",
              tags$span(class = "input-group-text", icon("magnifying-glass")),
              textInput(ns("search"), NULL, placeholder = "Search name, description, tags…",
                        width = "100%")
            ),

            # Type filter
            selectInput(
              ns("type_filter"),
              NULL,
              choices  = c("All Types" = "", FILE_TYPES),
              selected = ""
            ),

            # Min quality score
            div(
              class = "d-flex align-items-center gap-2",
              tags$small(class = "text-nowrap text-muted", "Min Score"),
              sliderInput(ns("min_score"), NULL, min = 0, max = 100, value = 0,
                          step = 5, ticks = FALSE, width = "100%")
            ),

            # View mode toggle
            div(
              class = "d-flex align-items-center justify-content-end gap-2",
              tags$small(class = "text-muted", "View"),
              radioButtons(ns("view_mode"), NULL,
                           choices  = c("Grid" = "grid", "List" = "list"),
                           selected = "grid",
                           inline   = TRUE)
            ),

            # Active tag display / clear
            div(
              class = "d-flex align-items-center gap-1",
              uiOutput(ns("active_tag_pills"))
            )
          )
        )
      ),

      # ---- Results count + bundle button ------------------------------------
      div(
        class = "d-flex justify-content-between align-items-center mb-2",
        textOutput(ns("result_count"), inline = TRUE),
        div(
          class = "d-flex gap-2",
          uiOutput(ns("bundle_btn_ui"))
        )
      ),

      # ---- Card grid / list --------------------------------------------------
      uiOutput(ns("cards"))
    )
  )
}

# ---- Server ------------------------------------------------------------------

mod_marketplace_server <- function(id, file_index, admin_mode,
                                   on_view_detail) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Active tags from tag browser (shared via parent; default empty)
    active_tags <- reactiveVal(character(0))

    # Receive tag updates from mod_tag_browser (called from server.R via session message)
    observeEvent(input$tag_filter_update, {
      active_tags(input$tag_filter_update)
    })

    # ---- Filtered data -------------------------------------------------------
    filtered <- reactive({
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) return(idx %||% tibble::tibble())

      # Non-admins see published only
      if (!admin_mode()) {
        idx <- dplyr::filter(idx, .data$status == "published")
      }

      # Type filter
      if (nzchar(input$type_filter %||% "")) {
        idx <- dplyr::filter(idx, .data$file_type == input$type_filter)
      }

      # Quality score
      min_s <- input$min_score %||% 0
      idx <- dplyr::filter(idx, (.data$quality_score %||% 0) >= min_s)

      # Active tag filter
      at <- active_tags()
      if (length(at) > 0) {
        idx <- dplyr::filter(idx, purrr::map_lgl(.data$tags, function(tag_str) {
          file_tags <- trimws(strsplit(tag_str %||% "", ",", fixed = TRUE)[[1]])
          any(at %in% file_tags)
        }))
      }

      # Full-text search
      q <- trimws(input$search %||% "")
      if (nzchar(q)) {
        q_lower <- tolower(q)
        idx <- dplyr::filter(idx, purrr::map_lgl(seq_len(nrow(idx)), function(i) {
          row <- idx[i, ]
          any(stringr::str_detect(
            tolower(c(row$name %||% "", row$description %||% "",
                      row$tags %||% "", row$uploaded_by %||% "")),
            stringr::fixed(q_lower)
          ))
        }))
      }

      idx
    })

    # ---- Results count -------------------------------------------------------
    output$result_count <- renderText({
      n <- nrow(filtered() %||% tibble::tibble())
      sprintf("%d file%s", n, if (n == 1) "" else "s")
    })

    # ---- Active tag pills ----------------------------------------------------
    output$active_tag_pills <- renderUI({
      at <- active_tags()
      if (length(at) == 0) return(NULL)
      tagList(
        tags$small(class = "text-muted me-1", "Tag:"),
        purrr::map(at, ~tags$span(
          class = "badge bg-primary me-1",
          .x,
          actionLink(ns(paste0("remove_tag_", .x)), icon("xmark"), class = "ms-1 text-white")
        )),
        actionLink(ns("clear_tags"), tags$small("Clear all"), class = "text-muted")
      )
    })

    observeEvent(input$clear_tags, { active_tags(character(0)) })

    # ---- Bundle button -------------------------------------------------------
    output$bundle_btn_ui <- renderUI({
      n <- nrow(filtered() %||% tibble::tibble())
      if (n == 0) return(NULL)
      downloadButton(
        ns("bundle_download"),
        label = tagList(icon("file-zipper"), " Bundle Selected"),
        class = "btn-outline-secondary btn-sm"
      )
    })

    output$bundle_download <- downloadHandler(
      filename = function() {
        paste0("skills-hub-bundle-", format(Sys.time(), "%Y%m%d%H%M%S"), ".zip")
      },
      content = function(file) {
        ids <- filtered()$record_id
        tmp <- tempdir()
        written <- character(0)
        for (rid in ids) {
          rec <- get_file(rid)
          if (!is.null(rec)) {
            fname <- file.path(tmp, paste0(rec$name, ".md"))
            writeLines(rec$content, fname)
            written <- c(written, fname)
          }
        }
        if (length(written) > 0) {
          zip::zipr(file, files = written)
        } else {
          file.create(file)
        }
      }
    )

    # ---- Card rendering ------------------------------------------------------
    output$cards <- renderUI({
      df <- filtered()
      if (is.null(df) || nrow(df) == 0) {
        return(div(
          class = "text-center text-muted py-5",
          icon("folder-open", class = "fa-3x mb-3"),
          tags$p("No files found. Try adjusting your filters or upload one!")
        ))
      }

      if (input$view_mode %||% "grid" == "grid") {
        .render_grid(df, ns)
      } else {
        .render_list(df, ns)
      }
    })

    # ---- Card click handlers (dynamic) ---------------------------------------
    # Use a single observer pattern with event delegation via shinyjs
    observe({
      df <- filtered()
      if (is.null(df) || nrow(df) == 0) return()

      purrr::walk(seq_len(nrow(df)), function(i) {
        card_id  <- .row_card_id(df[i, ])
        btn_id   <- paste0("view_", card_id)
        local({
          local_rid <- df$record_id[i]
          observeEvent(input[[btn_id]], {
            on_view_detail(local_rid)
          }, ignoreInit = TRUE)
        })
      })
    })
  })
}

# ---- Internal renderers ------------------------------------------------------

.row_card_id <- function(row) {
  # Stable id based on record_id
  gsub("[^a-zA-Z0-9]", "_", row$record_id)
}

.render_grid <- function(df, ns) {
  items <- purrr::map(seq_len(nrow(df)), function(i) {
    row     <- df[i, ]
    card_id <- .row_card_id(row)
    tags$div(
      class = "col",
      file_card_ui(row, ns, card_id)
    )
  })
  tags$div(
    class = "row row-cols-1 row-cols-md-2 row-cols-xl-3 g-3",
    items
  )
}

.render_list <- function(df, ns) {
  items <- purrr::map(seq_len(nrow(df)), function(i) {
    row     <- df[i, ]
    card_id <- .row_card_id(row)
    score   <- as.integer(row$quality_score %||% 0)
    card(
      class = "mb-2",
      card_body(
        class = "py-2",
        layout_columns(
          col_widths = c(1, 5, 2, 2, 2),
          file_type_badge_ui(row$file_type),
          tags$div(
            tags$strong(row$name),
            tags$br(),
            tags$small(class = "text-muted", .truncate(row$description %||% "", 80))
          ),
          .tag_pills(row$tags %||% ""),
          quality_badge_ui(score),
          actionButton(
            ns(paste0("view_", card_id)),
            "View",
            class = "btn-sm btn-outline-primary"
          )
        )
      )
    )
  })
  tagList(items)
}

.truncate <- function(x, n) {
  if (nchar(x) <= n) x else paste0(substr(x, 1, n), "\u2026")
}

.tag_pills <- function(tag_str) {
  tags_vec <- trimws(strsplit(tag_str %||% "", ",", fixed = TRUE)[[1]])
  tags_vec <- tags_vec[nzchar(tags_vec)]
  if (length(tags_vec) == 0) return(NULL)
  tags$div(
    class = "d-flex flex-wrap gap-1",
    purrr::map(tags_vec, ~tags$span(class = "badge bg-light text-dark border", .x))
  )
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
