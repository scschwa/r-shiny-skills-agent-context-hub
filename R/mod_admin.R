# mod_admin.R
# Admin panel: review queue, all-uploads table, audit log, analytics, data export.
# Only rendered when is_admin() returns TRUE.

# ---- UI ----------------------------------------------------------------------

mod_admin_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "container-fluid py-3",

      div(
        class = "d-flex align-items-center gap-2 mb-3",
        icon("shield-halved", class = "fa-lg"),
        tags$h3(class = "mb-0", "Admin Panel"),
        uiOutput(ns("admin_guard_badge"))
      ),

      navset_tab(
        id = ns("admin_tabs"),

        # ---- Review Queue ----------------------------------------------------
        nav_panel(
          tagList(icon("inbox"), " Review Queue"),
          value = "queue",
          div(
            class = "py-3",
            uiOutput(ns("pending_count_badge")),
            uiOutput(ns("pending_cards"))
          )
        ),

        # ---- All Uploads -----------------------------------------------------
        nav_panel(
          tagList(icon("table"), " All Uploads"),
          value = "all_uploads",
          div(
            class = "py-3",
            DT::dataTableOutput(ns("all_table"))
          )
        ),

        # ---- Audit Log -------------------------------------------------------
        nav_panel(
          tagList(icon("scroll"), " Audit Log"),
          value = "audit",
          div(
            class = "d-flex justify-content-end mb-2 pt-3",
            downloadButton(ns("export_audit_csv"), "Export CSV",
                           class = "btn-sm btn-outline-secondary")
          ),
          DT::dataTableOutput(ns("audit_table"))
        ),

        # ---- Analytics -------------------------------------------------------
        nav_panel(
          tagList(icon("chart-bar"), " Analytics"),
          value = "analytics",
          div(
            class = "py-3",
            layout_columns(
              col_widths = c(6, 6),
              card(
                card_header("Quality Score Distribution"),
                card_body(plotOutput(ns("score_hist"), height = "260px"))
              ),
              card(
                card_header("Flagged Threat Rules (Top 15)"),
                card_body(plotOutput(ns("threat_freq"), height = "260px"))
              )
            )
          )
        ),

        # ---- Export ----------------------------------------------------------
        nav_panel(
          tagList(icon("file-export"), " Export"),
          value = "export",
          div(
            class = "py-4",
            style = "max-width: 500px;",
            card(
              card_header("Export Data"),
              card_body(
                tags$p("Download a full archive of all records and the audit log."),
                div(
                  class = "d-flex gap-3",
                  downloadButton(ns("export_full_csv"),
                    tagList(icon("file-csv"), " Full Index (CSV)"),
                    class = "btn-outline-primary"),
                  uiOutput(ns("export_zip_btn"))
                )
              )
            )
          )
        )
      )
    )
  )
}

# ---- Server ------------------------------------------------------------------

mod_admin_server <- function(id, admin_mode, session_user, file_index, on_change) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Guard: show badge if not admin (tab should be hidden but belt-and-suspenders)
    output$admin_guard_badge <- renderUI({
      if (!admin_mode()) {
        tags$span(class = "badge bg-danger", "Access Denied")
      } else {
        tags$span(class = "badge bg-success",
          icon("check"), " Admin: ", session_user())
      }
    })

    # ---- Pending count badge -------------------------------------------------
    output$pending_count_badge <- renderUI({
      idx     <- file_index()
      pending <- if (!is.null(idx)) sum(idx$status == "pending", na.rm = TRUE) else 0L
      if (pending == 0) {
        tags$p(class = "text-muted", icon("inbox"), " No files awaiting review.")
      } else {
        tags$p(
          tags$span(class = "badge bg-warning text-dark fs-6", pending),
          tags$span(class = "ms-2",
            sprintf("file%s awaiting review", if (pending == 1) "" else "s"))
        )
      }
    })

    # ---- Review Queue cards --------------------------------------------------
    output$pending_cards <- renderUI({
      req(admin_mode())
      idx     <- file_index()
      pending <- if (!is.null(idx) && nrow(idx) > 0)
        dplyr::filter(idx, .data$status == "pending")
      else
        NULL

      if (is.null(pending) || nrow(pending) == 0) return(NULL)

      purrr::map(seq_len(nrow(pending)), function(i) {
        row <- pending[i, ]
        rid <- row$record_id
        safe_id <- gsub("[^a-zA-Z0-9]", "_", rid)

        # Decode threat details for display
        td <- tryCatch(
          jsonlite::fromJSON(row$threat_details %||% "{}", simplifyVector = FALSE),
          error = function(e) list()
        )
        tf <- tryCatch(
          jsonlite::fromJSON(row$threat_flags %||% "[]"),
          error = function(e) character(0)
        )

        card(
          class = "mb-3 border-warning",
          card_header(
            class = "d-flex justify-content-between align-items-center bg-warning-subtle",
            tags$span(
              file_type_badge_ui(row$file_type),
              tags$strong(class = "ms-2", row$name),
              tags$span(class = "ms-2 text-muted small",
                sprintf("v%s · by %s", row$version %||% "?", row$uploaded_by %||% "?"))
            ),
            quality_badge_ui(as.integer(row$quality_score %||% 0))
          ),
          card_body(
            # Threat flags accordion
            if (length(tf) > 0) {
              accordion(
                open = FALSE,
                accordion_panel(
                  tagList(
                    icon("triangle-exclamation", class = "text-warning"),
                    sprintf(" %d threat signal%s detected", length(tf), if (length(tf) > 1) "s" else "")
                  ),
                  tags$ul(
                    class = "list-unstyled small mb-0",
                    purrr::imap(td, function(detail, rule_name) {
                      sev_cls <- switch(detail$severity %||% "MEDIUM",
                        CRITICAL = "text-danger",
                        HIGH     = "text-warning",
                        "text-info"
                      )
                      tags$li(
                        class = sev_cls,
                        tags$strong(sprintf("[%s] %s", detail$severity, rule_name)),
                        tags$br(),
                        tags$span(class = "text-muted", detail$description),
                        if (nzchar(detail$snippet %||% ""))
                          tagList(tags$br(), tags$code(class = "small", detail$snippet))
                      )
                    })
                  )
                )
              )
            },

            # Approve / reject buttons
            div(
              class = "d-flex gap-2 mt-3",
              actionButton(
                ns(paste0("approve_", safe_id)),
                tagList(icon("circle-check"), " Approve"),
                class = "btn-success btn-sm"
              ),
              actionButton(
                ns(paste0("reject_", safe_id)),
                tagList(icon("circle-xmark"), " Reject"),
                class = "btn-danger btn-sm"
              )
            )
          )
        )
      }) |> tagList()
    })

    # ---- Dynamic approve/reject observers -----------------------------------
    observe({
      req(admin_mode())
      idx     <- file_index()
      pending <- if (!is.null(idx) && nrow(idx) > 0)
        dplyr::filter(idx, .data$status == "pending")
      else
        NULL
      if (is.null(pending) || nrow(pending) == 0) return()

      purrr::walk(seq_len(nrow(pending)), function(i) {
        rid     <- pending$record_id[i]
        name    <- pending$name[i]
        safe_id <- gsub("[^a-zA-Z0-9]", "_", rid)

        local({
          local_rid  <- rid
          local_name <- name

          observeEvent(input[[paste0("approve_", safe_id)]], {
            update_file(local_rid, list(status = "published"))
            append_audit_event(local_rid, local_name, "APPROVED", session_user(),
              list(reason = "Approved by admin"))
            showNotification(
              sprintf("'%s' approved and published.", local_name),
              type = "message"
            )
            on_change()
          }, ignoreInit = TRUE, once = TRUE)

          observeEvent(input[[paste0("reject_", safe_id)]], {
            update_file(local_rid, list(status = "rejected"))
            append_audit_event(local_rid, local_name, "REJECTED", session_user(),
              list(reason = "Rejected by admin"))
            showNotification(
              sprintf("'%s' rejected.", local_name),
              type = "warning"
            )
            on_change()
          }, ignoreInit = TRUE, once = TRUE)
        })
      })
    })

    # ---- All Uploads table --------------------------------------------------
    output$all_table <- DT::renderDataTable({
      req(admin_mode())
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) {
        return(DT::datatable(data.frame(message = "No records found.")))
      }

      display <- idx |>
        dplyr::select(
          Name            = "name",
          Type            = "file_type",
          Version         = "version",
          Status          = "status",
          Score           = "quality_score",
          "Structure"     = "structure_score",
          "Threat"        = "threat_score",
          Tags            = "tags",
          "Uploaded By"   = "uploaded_by",
          "Uploaded At"   = "uploaded_at",
          "Threat Flags"  = "threat_flags"
        )

      DT::datatable(
        display,
        rownames  = FALSE,
        filter    = "top",
        selection = "none",
        options   = list(
          pageLength = 15,
          order      = list(list(9, "desc")),
          scrollX    = TRUE
        )
      )
    })

    # ---- Audit log table ----------------------------------------------------
    output$audit_table <- DT::renderDataTable({
      req(admin_mode())
      log <- read_audit_log()
      if (nrow(log) == 0) {
        return(DT::datatable(data.frame(message = "Audit log is empty.")))
      }
      DT::datatable(
        log,
        rownames  = FALSE,
        filter    = "top",
        selection = "none",
        options   = list(
          pageLength = 20,
          order      = list(list(5, "desc")),
          scrollX    = TRUE
        )
      )
    })

    output$export_audit_csv <- downloadHandler(
      filename = function() {
        paste0("skills-hub-audit-", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        log <- read_audit_log()
        utils::write.csv(log, file, row.names = FALSE)
      }
    )

    # ---- Analytics ----------------------------------------------------------
    output$score_hist <- renderPlot({
      req(admin_mode())
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) return(NULL)

      scores <- as.integer(idx$quality_score %||% 0)
      scores <- scores[!is.na(scores)]

      graphics::hist(
        scores,
        breaks  = seq(0, 100, by = 10),
        col     = "#2E86AB",
        border  = "white",
        xlab    = "Quality Score",
        ylab    = "Count",
        main    = "",
        xlim    = c(0, 100)
      )
    })

    output$threat_freq <- renderPlot({
      req(admin_mode())
      idx <- file_index()
      if (is.null(idx) || nrow(idx) == 0) return(NULL)

      flagged <- dplyr::filter(idx, nzchar(.data$threat_flags %||% "") &
                                    .data$threat_flags != "[]")
      if (nrow(flagged) == 0) {
        plot.new()
        graphics::text(0.5, 0.5, "No flagged files", cex = 1.2, col = "grey50")
        return(invisible(NULL))
      }

      all_flags <- unlist(purrr::map(flagged$threat_flags, function(tf) {
        tryCatch(jsonlite::fromJSON(tf), error = function(e) character(0))
      }))
      if (length(all_flags) == 0) return(NULL)

      tbl <- sort(table(all_flags), decreasing = TRUE)
      tbl <- utils::head(tbl, 15)

      old_mar <- graphics::par(mar = c(4, 12, 1, 1))
      on.exit(graphics::par(old_mar))

      graphics::barplot(
        rev(tbl),
        horiz  = TRUE,
        las    = 1,
        col    = "#E63946",
        border = NA,
        xlab   = "Occurrences",
        main   = ""
      )
    })

    # ---- Full CSV export ----------------------------------------------------
    output$export_full_csv <- downloadHandler(
      filename = function() {
        paste0("skills-hub-export-", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        idx <- file_index()
        utils::write.csv(idx, file, row.names = FALSE)
      }
    )

    # ---- ZIP export (RDS backend only) --------------------------------------
    output$export_zip_btn <- renderUI({
      backend <- tolower(Sys.getenv("SKILLS_HUB_BACKEND", "rds"))
      if (backend != "rds") return(NULL)
      downloadButton(
        ns("export_zip"),
        tagList(icon("file-zipper"), " Full Archive (ZIP)"),
        class = "btn-outline-secondary"
      )
    })

    output$export_zip <- downloadHandler(
      filename = function() {
        paste0("skills-hub-archive-", format(Sys.Date(), "%Y%m%d"), ".zip")
      },
      content = function(file) {
        export_data(file)
      }
    )
  })
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
