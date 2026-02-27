# mod_upload.R
# Upload module: lightweight 5-field form, scan/validate/score pipeline, storage.

# ---- UI ----------------------------------------------------------------------

mod_upload_ui <- function(id) {
  ns <- NS(id)

  tagList(
    useShinyjs(),
    div(
      class = "container py-4",
      style = "max-width: 720px;",

      h3(icon("upload"), "Upload a File"),
      p(class = "text-muted",
        "Upload a ", tags$code("skills.md"), ", ", tags$code("context.md"),
        ", or ", tags$code("agents.md"), " file. ",
        "The file will be scanned automatically for threats and structure quality."),

      card(
        card_header("File & Metadata"),
        card_body(
          # Row 1: file input
          fileInput(
            ns("file"),
            label    = tags$span(icon("file-code"), " Markdown File (.md)"),
            accept   = ".md",
            multiple = FALSE,
            placeholder = "No file selected"
          ),

          hr(),

          # Row 2: version + repo URL side by side
          layout_columns(
            col_widths = c(4, 8),
            textInput(
              ns("version"),
              label = tags$span(icon("code-branch"), " Version"),
              value = "1.0.0",
              placeholder = "e.g. 1.0.0"
            ),
            textInput(
              ns("repo_url"),
              label = tags$span(icon("code-fork"), " Repository URL"),
              placeholder = "https://github.com/org/repo (optional)"
            )
          ),

          # Row 3: contact email (auto-populated on Connect)
          textInput(
            ns("contact_email"),
            label = tags$span(icon("envelope"), " Contact / Owner Email"),
            placeholder = "your.email@company.com"
          ),

          # Row 4: changelog note
          textAreaInput(
            ns("changelog"),
            label = tags$span(icon("clock-rotate-left"), " Changelog Note"),
            placeholder = "What changed or why are you uploading this? (optional)",
            rows = 2
          ),

          # Row 5: tags
          textInput(
            ns("tags"),
            label = tags$span(icon("tags"), " Tags"),
            placeholder = "e.g. git, python, code-review  (comma-separated)"
          ),

          # Row 6: works-with (optional)
          textInput(
            ns("works_with"),
            label = tags$span(icon("link"), " Works With"),
            placeholder = "Names of compatible skills/contexts/agents (optional)"
          )
        ),
        card_footer(
          actionButton(
            ns("submit"),
            label = tagList(icon("bolt"), " Upload & Scan"),
            class = "btn-primary"
          )
        )
      ),

      # Scan result panel (shown after submit)
      uiOutput(ns("scan_result"))
    )
  )
}

# ---- Server ------------------------------------------------------------------

mod_upload_server <- function(id, session_user, on_upload_complete) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Auto-populate email from Connect session user
    observe({
      user <- session_user()
      if (!is.null(user) && nzchar(user) && !identical(user, "local-dev")) {
        # Heuristic: username@company.com (user can override)
        current_val <- isolate(input$contact_email)
        if (!nzchar(current_val)) {
          updateTextInput(session, "contact_email", value = paste0(user, "@company.com"))
        }
      }
    })

    # ---- Upload & scan pipeline ----------------------------------------------
    scan_result_rv <- reactiveVal(NULL)

    observeEvent(input$submit, {
      req(input$file)

      # Validate file size (belt-and-suspenders; Shiny also enforces shiny.maxRequestSize)
      if (input$file$size > MAX_UPLOAD_BYTES) {
        showNotification(
          sprintf("File exceeds the %d MB limit.", MAX_UPLOAD_MB),
          type = "error"
        )
        return()
      }

      # Read raw content
      content <- tryCatch(
        readLines(input$file$datapath, warn = FALSE) |> paste(collapse = "\n"),
        error = function(e) {
          showNotification("Could not read file.", type = "error")
          return(NULL)
        }
      )
      req(!is.null(content))

      # Parse
      parsed    <- parse_md_file(content, filename = input$file$name)
      file_type <- parsed$file_type

      # Scan + validate
      threat    <- scan_threats(content)
      structure <- validate_structure(parsed, file_type)
      quality   <- compute_quality_score(structure, threat)

      # Determine upload status
      status    <- if (threat$is_flagged) "pending" else "published"

      # Build the stored record
      record <- list(
        name             = if (nzchar(parsed$name)) parsed$name else tools::file_path_sans_ext(input$file$name),
        file_type        = file_type,
        version          = trimws(input$version),
        changelog        = trimws(input$changelog),
        status           = status,
        quality_score    = quality$quality_score,
        structure_score  = quality$structure_score,
        threat_score     = quality$threat_score,
        tags             = trimws(input$tags),
        repo_url         = trimws(input$repo_url),
        contact_email    = trimws(input$contact_email),
        works_with       = trimws(input$works_with),
        uploaded_by      = session_user(),
        threat_flags     = jsonlite::toJSON(threat$flags, auto_unbox = FALSE),
        threat_details   = jsonlite::toJSON(threat$details, auto_unbox = TRUE),
        content          = content,
        frontmatter_json = jsonlite::toJSON(parsed$frontmatter, auto_unbox = TRUE),
        description      = parsed$description
      )

      record_id <- tryCatch(
        store_file(record),
        error = function(e) {
          showNotification(paste("Storage error:", conditionMessage(e)), type = "error")
          NULL
        }
      )
      req(!is.null(record_id))

      # Audit event
      append_audit_event(
        record_id   = record_id,
        record_name = record$name,
        event_type  = "UPLOADED",
        actor       = session_user(),
        detail      = list(
          file_type     = file_type,
          status        = status,
          quality_score = quality$quality_score,
          threat_flags  = threat$flags
        )
      )

      # Store result for display
      scan_result_rv(list(
        record_id = record_id,
        record    = record,
        threat    = threat,
        structure = structure,
        quality   = quality,
        status    = status
      ))

      on_upload_complete()
    })

    # ---- Render scan result card --------------------------------------------
    output$scan_result <- renderUI({
      res <- scan_result_rv()
      req(!is.null(res))

      header_cls <- if (res$status == "published") "text-bg-success" else "text-bg-warning"
      header_txt <- if (res$status == "published") {
        tagList(icon("circle-check"), " Published successfully!")
      } else {
        tagList(icon("triangle-exclamation"), " Flagged — queued for admin review")
      }

      card(
        class = "mt-4",
        card_header(class = header_cls, header_txt),
        card_body(
          layout_columns(
            col_widths = c(6, 6),

            # Left: quality scores
            card(
              class = "border-0",
              card_header(class = "bg-light", "Quality Score"),
              card_body(
                tags$div(class = "text-center mb-2",
                  quality_badge_ui(res$quality$quality_score, res$quality$grade)
                ),
                tags$table(
                  class = "table table-sm table-borderless mb-0",
                  tags$tbody(
                    tags$tr(
                      tags$td("Structure"),
                      tags$td(class = "text-end",
                        sprintf("%d / 50", res$quality$structure_score))
                    ),
                    tags$tr(
                      tags$td("Threat"),
                      tags$td(class = "text-end",
                        sprintf("%d / 50", res$quality$threat_score))
                    )
                  )
                ),
                if (length(res$structure$issues) + length(res$structure$warnings) > 0) {
                  tagList(
                    hr(),
                    tags$strong("Structure Feedback"),
                    structure_feedback_ui(res$structure)
                  )
                }
              )
            ),

            # Right: threat detail
            card(
              class = "border-0",
              card_header(class = "bg-light",
                "Threat Scan",
                tags$span(class = "float-end",
                  threat_badge_ui(
                    res$threat$is_flagged,
                    threat_severity_label(res$threat$flags)
                  )
                )
              ),
              card_body(
                threat_summary_ui(res$threat)
              )
            )
          )
        )
      )
    })
  })
}
