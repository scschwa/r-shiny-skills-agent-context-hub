# mod_detail.R
# File detail viewer: metadata card, rendered content, copy button,
# version history accordion, "Works With" suggestions.

# ---- UI ----------------------------------------------------------------------

mod_detail_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyjs(),
    div(
      class = "container py-4",
      style = "max-width: 900px;",

      # Header: name, type badge, quality badge, back button
      uiOutput(ns("header")),

      # Two-column layout: metadata left, content right
      layout_columns(
        col_widths = c(4, 8),

        # --- Left column: metadata + version history -------------------------
        tagList(
          uiOutput(ns("metadata_card")),
          br(),
          uiOutput(ns("version_history")),
          br(),
          uiOutput(ns("works_with_suggestions"))
        ),

        # --- Right column: file content --------------------------------------
        card(
          card_header(
            class = "d-flex justify-content-between align-items-center",
            tags$span(icon("file-code"), " File Content"),
            div(
              class = "d-flex gap-2",
              actionButton(ns("copy_btn"),     tagList(icon("copy"),     " Copy"),
                           class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_btn"),     tagList(icon("download"), " Download"),
                             class = "btn-sm btn-outline-secondary")
            )
          ),
          card_body(
            class = "p-0",
            verbatimTextOutput(ns("content_display"))
          )
        )
      )
    )
  )
}

# ---- Server ------------------------------------------------------------------

mod_detail_server <- function(id, selected_record_id, file_index) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive: full record (includes content)
    selected_record <- reactive({
      rid <- selected_record_id()
      if (is.null(rid)) return(NULL)
      get_file(rid)
    })

    # ---- Header --------------------------------------------------------------
    output$header <- renderUI({
      rec <- selected_record()
      if (is.null(rec)) return(tags$p("No file selected."))

      score <- as.integer(rec$quality_score %||% 0)
      div(
        class = "mb-3",
        div(
          class = "d-flex align-items-center gap-3 flex-wrap",
          file_type_badge_ui(rec$file_type),
          tags$h3(class = "mb-0", rec$name),
          quality_badge_ui(score),
          status_badge_ui(rec$status %||% "published")
        )
      )
    })

    # ---- Metadata card -------------------------------------------------------
    output$metadata_card <- renderUI({
      rec <- selected_record()
      if (is.null(rec)) return(NULL)

      rows <- list(
        .meta_row("Version",      rec$version %||% "—",          "code-branch"),
        .meta_row("Type",         rec$file_type %||% "—",         "tag"),
        .meta_row("Uploaded by",  rec$uploaded_by %||% "—",       "user"),
        .meta_row("Uploaded",     .fmt_ts(rec$uploaded_at),       "calendar"),
        .meta_row("Contact",      rec$contact_email %||% "—",     "envelope"),
        if (nzchar(rec$repo_url %||% ""))
          .meta_row("Repo",
            tags$a(href = rec$repo_url, target = "_blank",
                   icon("code-fork"), " Repository"),
            "link"),
        if (nzchar(rec$tags %||% ""))
          list(
            tags$dt("Tags"),
            tags$dd(.tag_pills(rec$tags))
          ),
        if (nzchar(rec$changelog %||% ""))
          .meta_row("Changelog",  rec$changelog, "clock-rotate-left")
      )

      card(
        card_header(icon("circle-info"), " Metadata"),
        card_body(
          tags$dl(class = "row small mb-0", Filter(Negate(is.null), rows))
        )
      )
    })

    # ---- File content display ------------------------------------------------
    output$content_display <- renderText({
      rec <- selected_record()
      if (is.null(rec)) return("")
      rec$content %||% ""
    })

    # ---- Copy to clipboard ---------------------------------------------------
    observeEvent(input$copy_btn, {
      rec <- selected_record()
      req(!is.null(rec))
      content_json <- jsonlite::toJSON(rec$content %||% "", auto_unbox = TRUE)
      shinyjs::runjs(glue::glue(
        "navigator.clipboard.writeText({content_json}).then(function() {{",
        "  Shiny.setInputValue('{ns(\"copy_done\")}', Math.random());",
        "}});"
      ))
    })

    observeEvent(input$copy_done, {
      showNotification("Copied to clipboard!", type = "message", duration = 2)
    })

    # ---- Download handler ----------------------------------------------------
    output$dl_btn <- downloadHandler(
      filename = function() {
        rec <- selected_record()
        paste0(rec$name %||% "file", ".md")
      },
      content = function(file) {
        rec <- selected_record()
        writeLines(rec$content %||% "", file)
      }
    )

    # ---- Version history -----------------------------------------------------
    output$version_history <- renderUI({
      rec <- selected_record()
      if (is.null(rec)) return(NULL)

      versions <- list_files(name = rec$name, include_all = TRUE)
      if (is.null(versions) || nrow(versions) <= 1) return(NULL)

      panels <- purrr::map(seq_len(nrow(versions)), function(i) {
        v <- versions[i, ]
        is_current <- identical(v$record_id, rec$record_id)
        accordion_panel(
          sprintf("v%s %s", v$version %||% "?",
                  if (is_current) "(current)" else ""),
          tags$small(
            tags$strong("Status: "), status_badge_ui(v$status %||% ""), tags$br(),
            tags$strong("Quality: "), sprintf("%d / 100", v$quality_score %||% 0), tags$br(),
            tags$strong("Uploaded: "), .fmt_ts(v$uploaded_at), tags$br(),
            if (nzchar(v$changelog %||% ""))
              tagList(tags$strong("Note: "), v$changelog)
          )
        )
      })

      tagList(
        tags$strong(class = "small text-muted", "Version History"),
        do.call(accordion, c(list(open = FALSE), panels))
      )
    })

    # ---- "Works With" suggestions -------------------------------------------
    output$works_with_suggestions <- renderUI({
      rec <- selected_record()
      if (is.null(rec)) return(NULL)

      # Gather tools from this file's frontmatter
      fm <- tryCatch(
        jsonlite::fromJSON(rec$frontmatter_json %||% "{}"),
        error = function(e) list()
      )
      tools_vec <- unlist(fm$tools) %||% character(0)

      # Explicit "works_with" references
      explicit_names <- trimws(strsplit(rec$works_with %||% "", ",", fixed = TRUE)[[1]])
      explicit_names <- explicit_names[nzchar(explicit_names)]

      # Tool-based suggestions from other published files
      if (length(tools_vec) == 0 && length(explicit_names) == 0) return(NULL)

      all_published <- list_files(status = "published")
      if (is.null(all_published) || nrow(all_published) == 0) return(NULL)

      # Exclude self
      candidates <- dplyr::filter(all_published, .data$record_id != rec$record_id)

      # Score by tool overlap
      suggestions <- purrr::map_df(seq_len(nrow(candidates)), function(i) {
        row <- candidates[i, ]
        row_fm  <- tryCatch(jsonlite::fromJSON(row$frontmatter_json %||% "{}"),
                             error = function(e) list())
        row_tools <- unlist(row_fm$tools) %||% character(0)
        overlap   <- length(intersect(tools_vec, row_tools))
        explicit  <- row$name %in% explicit_names
        tibble::tibble(
          record_id = row$record_id,
          name      = row$name,
          file_type = row$file_type,
          overlap   = overlap,
          explicit  = explicit
        )
      }) |>
        dplyr::filter(.data$overlap > 0 | .data$explicit) |>
        dplyr::arrange(dplyr::desc(.data$explicit), dplyr::desc(.data$overlap)) |>
        utils::head(5)

      if (nrow(suggestions) == 0) return(NULL)

      card(
        card_header(icon("link"), " Works Well With"),
        card_body(
          class = "p-2",
          purrr::map(seq_len(nrow(suggestions)), function(i) {
            s <- suggestions[i, ]
            tags$div(
              class = "d-flex justify-content-between align-items-center py-1 border-bottom",
              tags$span(
                file_type_badge_ui(s$file_type),
                tags$span(class = "ms-1 small", s$name)
              ),
              if (s$overlap > 0)
                tags$small(class = "text-muted",
                  sprintf("%d shared tool%s", s$overlap, if (s$overlap > 1) "s" else ""))
            )
          })
        )
      )
    })
  })
}

# ---- Internal helpers --------------------------------------------------------

.meta_row <- function(label, value, icon_name = NULL) {
  list(
    tags$dt(class = "col-sm-5 text-muted",
      if (!is.null(icon_name)) tagList(icon(icon_name), " "),
      label
    ),
    tags$dd(class = "col-sm-7", value)
  )
}

.fmt_ts <- function(ts) {
  if (is.null(ts) || is.na(ts)) return("—")
  format(as.POSIXct(ts), "%Y-%m-%d %H:%M UTC", tz = "UTC")
}

.tag_pills <- function(tag_str) {
  tags_vec <- trimws(strsplit(tag_str %||% "", ",", fixed = TRUE)[[1]])
  tags_vec <- tags_vec[nzchar(tags_vec)]
  if (length(tags_vec) == 0) return(tags$span("—"))
  tags$div(
    class = "d-flex flex-wrap gap-1",
    purrr::map(tags_vec, ~tags$span(class = "badge bg-light text-dark border", .x))
  )
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
