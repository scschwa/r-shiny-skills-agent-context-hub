# server.R
# Top-level server: auth, dark-mode, shared state, and module wiring.

server <- function(input, output, session) {

  # ---- Authentication --------------------------------------------------------
  session_user <- reactive({
    get_session_user(session)
  })

  admin_mode <- reactive({
    is_admin(session_user())
  })

  output$user_display <- renderText({
    paste0(shiny::icon("user"), " ", display_user(session_user()))
  })

  # ---- Show/hide restricted tabs ---------------------------------------------
  observe({
    if (admin_mode()) {
      showTab("navbar", "admin_tab", select = FALSE)
    } else {
      hideTab("navbar", "admin_tab")
    }
  })

  # Hide detail tab on initial load (shown programmatically on card click)
  hideTab("navbar", "detail_tab")

  # ---- Dark mode toggle ------------------------------------------------------
  observe({
    session$setCurrentTheme(
      if (isTRUE(input$dark_mode)) skills_theme_dark else skills_theme_light
    )
  })

  # ---- Shared reactive: file index -------------------------------------------
  # Refreshed by upload, admin approve/reject, etc.
  file_index <- reactiveVal(list_files(include_all = TRUE))

  refresh_index <- function() {
    file_index(list_files(include_all = TRUE))
  }

  # ---- Selected file for detail view -----------------------------------------
  selected_record_id <- reactiveVal(NULL)

  navigate_to_detail <- function(record_id) {
    selected_record_id(record_id)
    showTab("navbar", "detail_tab")
    updateNavbarPage(session, "navbar", selected = "detail_tab")
  }

  # ---- Module wiring ---------------------------------------------------------
  mod_upload_server(
    "upload",
    session_user          = session_user,
    on_upload_complete    = refresh_index
  )

  mod_marketplace_server(
    "market",
    file_index            = file_index,
    admin_mode            = admin_mode,
    on_view_detail        = navigate_to_detail
  )

  mod_detail_server(
    "detail",
    selected_record_id    = selected_record_id,
    file_index            = file_index
  )

  mod_admin_server(
    "admin",
    admin_mode            = admin_mode,
    session_user          = session_user,
    file_index            = file_index,
    on_change             = refresh_index
  )

  mod_leaderboard_server("leader", file_index = file_index)
  mod_tag_browser_server("tags",   file_index = file_index)
  mod_activity_feed_server("feed", file_index = file_index)
}
