# ui.R
# Top-level UI assembled with bslib page_navbar.

ui <- page_navbar(
  header = tags$head(
    tags$link(rel = "stylesheet", href = "custom.css")
  ),
  title = tags$span(
    tags$img(src = "logo.svg", height = "28px", class = "me-2",
             onerror = "this.style.display='none'"),
    APP_TITLE
  ),
  id    = "navbar",
  theme = skills_theme_light,

  # ---- Browse tab (default) --------------------------------------------------
  nav_panel(
    "Browse",
    icon = icon("store"),
    layout_sidebar(
      sidebar = sidebar(
        width = 260,
        mod_tag_browser_ui("tags"),
        hr(),
        mod_leaderboard_ui("leader"),
        hr(),
        mod_activity_feed_ui("feed")
      ),
      mod_marketplace_ui("market")
    )
  ),

  # ---- Upload tab ------------------------------------------------------------
  nav_panel(
    "Upload",
    icon = icon("upload"),
    mod_upload_ui("upload")
  ),

  # ---- Detail tab (hidden; shown programmatically when a card is clicked) ----
  nav_panel(
    "Detail",
    icon  = icon("file-lines"),
    value = "detail_tab",
    mod_detail_ui("detail")
  ),

  # ---- Admin tab (hidden for non-admins) -------------------------------------
  nav_panel(
    "Admin",
    icon  = icon("shield-halved"),
    value = "admin_tab",
    mod_admin_ui("admin")
  ),

  # ---- Right-hand nav items --------------------------------------------------
  nav_spacer(),

  nav_item(
    tags$span(
      class = "navbar-text small text-muted me-2",
      textOutput("user_display", inline = TRUE)
    )
  ),

  nav_item(
    input_dark_mode(id = "dark_mode", mode = "light")
  )
)
