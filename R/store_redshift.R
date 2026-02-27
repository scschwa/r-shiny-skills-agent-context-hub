# store_redshift.R
# Redshift backend for Skills Hub.
# Uses DBI + RPostgres (or odbc). Connection established on init_storage().
# Two tables: skills_hub_index and skills_hub_audit.
#
# Required environment variables:
#   REDSHIFT_HOST, REDSHIFT_PORT (default 5439), REDSHIFT_DBNAME,
#   REDSHIFT_USER, REDSHIFT_PASSWORD

REDSHIFT_INDEX_TABLE <- "skills_hub_index"
REDSHIFT_AUDIT_TABLE <- "skills_hub_audit"

# ---- DDL (idempotent) --------------------------------------------------------

.REDSHIFT_INDEX_DDL <- "
CREATE TABLE IF NOT EXISTS skills_hub_index (
  record_id        VARCHAR(36)    PRIMARY KEY,
  name             VARCHAR(255)   NOT NULL,
  file_type        VARCHAR(20)    NOT NULL,
  version          VARCHAR(50),
  changelog        VARCHAR(2000),
  status           VARCHAR(20)    DEFAULT 'pending',
  quality_score    INTEGER,
  structure_score  INTEGER,
  threat_score     INTEGER,
  tags             VARCHAR(1000),
  repo_url         VARCHAR(1000),
  contact_email    VARCHAR(255),
  works_with       VARCHAR(1000),
  uploaded_by      VARCHAR(255),
  uploaded_at      TIMESTAMP      DEFAULT CURRENT_TIMESTAMP,
  threat_flags     VARCHAR(4000),
  threat_details   VARCHAR(16000),
  content          VARCHAR(65535),
  frontmatter_json VARCHAR(16000),
  description      VARCHAR(4000)
);
"

.REDSHIFT_AUDIT_DDL <- "
CREATE TABLE IF NOT EXISTS skills_hub_audit (
  event_id     VARCHAR(36)   PRIMARY KEY,
  record_id    VARCHAR(36),
  record_name  VARCHAR(255),
  event_type   VARCHAR(50),
  actor        VARCHAR(255),
  event_ts     TIMESTAMP     DEFAULT CURRENT_TIMESTAMP,
  detail       VARCHAR(4000)
);
"

# ---- Init -------------------------------------------------------------------

redshift_init <- function() {
  con <- .redshift_connect()
  assign("REDSHIFT_CON", con, envir = globalenv())
  DBI::dbExecute(con, .REDSHIFT_INDEX_DDL)
  DBI::dbExecute(con, .REDSHIFT_AUDIT_DDL)
  invisible(NULL)
}

# ---- CRUD -------------------------------------------------------------------

redshift_store_file <- function(record) {
  con <- .get_con()
  record$record_id   <- uuid::UUIDgenerate()
  record$uploaded_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  # Ensure all expected columns are present
  row <- .record_to_df(record)
  DBI::dbAppendTable(con, REDSHIFT_INDEX_TABLE, row)

  record$record_id
}

redshift_get_file <- function(record_id) {
  con <- .get_con()
  res <- DBI::dbGetQuery(con,
    glue::glue_sql(
      "SELECT * FROM {`REDSHIFT_INDEX_TABLE`} WHERE record_id = {record_id}",
      .con = con
    )
  )
  if (nrow(res) == 0) return(NULL)
  as.list(res[1, ])
}

redshift_list_files <- function(type = NULL, status = "published",
                                 name = NULL, tags = NULL,
                                 include_all = FALSE) {
  con    <- .get_con()
  wheres <- character(0)

  if (!include_all) {
    wheres <- c(wheres, glue::glue_sql("status = {status}", .con = con))
  }
  if (!is.null(type) && nzchar(type)) {
    wheres <- c(wheres, glue::glue_sql("file_type = {toupper(type)}", .con = con))
  }
  if (!is.null(name) && nzchar(name)) {
    wheres <- c(wheres, glue::glue_sql("name = {name}", .con = con))
  }

  where_clause <- if (length(wheres) > 0)
    paste("WHERE", paste(wheres, collapse = " AND "))
  else
    ""

  # Exclude content column for performance
  sql <- glue::glue(
    "SELECT record_id, name, file_type, version, changelog, status,
            quality_score, structure_score, threat_score, tags,
            repo_url, contact_email, works_with, uploaded_by,
            uploaded_at, threat_flags, threat_details, frontmatter_json, description
     FROM {REDSHIFT_INDEX_TABLE}
     {where_clause}
     ORDER BY uploaded_at DESC"
  )

  res <- DBI::dbGetQuery(con, sql)

  # Tag filter in R (Redshift doesn't have native array contains)
  if (!is.null(tags) && length(tags) > 0 && nrow(res) > 0) {
    res <- res[purrr::map_lgl(res$tags, function(tag_str) {
      file_tags <- trimws(strsplit(tag_str %||% "", ",", fixed = TRUE)[[1]])
      any(tags %in% file_tags)
    }), ]
  }

  tibble::as_tibble(res)
}

redshift_update_file <- function(record_id, fields) {
  con       <- .get_con()
  valid_fields <- intersect(names(fields), .index_columns())
  if (length(valid_fields) == 0) return(invisible(record_id))

  set_clauses <- purrr::map_chr(valid_fields, function(f) {
    glue::glue_sql("{`f`} = {fields[[f]]}", .con = con)
  })

  sql <- glue::glue(
    "UPDATE {REDSHIFT_INDEX_TABLE}
     SET {paste(set_clauses, collapse = ', ')}
     WHERE record_id = {glue::glue_sql('{record_id}', .con = con)}"
  )
  DBI::dbExecute(con, sql)
  invisible(record_id)
}

redshift_delete_file <- function(record_id) {
  redshift_update_file(record_id, list(status = "deleted"))
}

redshift_export_data <- function(dest_path) {
  con <- .get_con()
  idx <- DBI::dbGetQuery(con, paste("SELECT * FROM", REDSHIFT_INDEX_TABLE))
  utils::write.csv(idx, dest_path, row.names = FALSE)
  invisible(dest_path)
}

# ---- Audit log (called directly by utils_audit_log.R via redshift_ prefix) ---

redshift_append_audit <- function(event) {
  con <- .get_con()
  DBI::dbAppendTable(con, REDSHIFT_AUDIT_TABLE, event)
  invisible(NULL)
}

redshift_read_audit_log <- function() {
  con <- .get_con()
  res <- DBI::dbGetQuery(con,
    paste("SELECT * FROM", REDSHIFT_AUDIT_TABLE, "ORDER BY event_ts DESC"))
  tibble::as_tibble(res)
}

# ---- Internal helpers --------------------------------------------------------

.redshift_connect <- function() {
  host     <- Sys.getenv("REDSHIFT_HOST")
  port     <- as.integer(Sys.getenv("REDSHIFT_PORT", "5439"))
  dbname   <- Sys.getenv("REDSHIFT_DBNAME")
  user     <- Sys.getenv("REDSHIFT_USER")
  password <- Sys.getenv("REDSHIFT_PASSWORD")

  if (!nzchar(host)) stop("REDSHIFT_HOST env var not set.")

  if (requireNamespace("RPostgres", quietly = TRUE)) {
    DBI::dbConnect(
      RPostgres::Postgres(),
      host     = host,
      port     = port,
      dbname   = dbname,
      user     = user,
      password = password
    )
  } else {
    DBI::dbConnect(
      odbc::odbc(),
      Driver   = "Amazon Redshift",
      Server   = host,
      Port     = port,
      Database = dbname,
      UID      = user,
      PWD      = password
    )
  }
}

.get_con <- function() {
  con <- tryCatch(get("REDSHIFT_CON", envir = globalenv()), error = function(e) NULL)
  if (is.null(con) || !DBI::dbIsValid(con)) {
    con <- .redshift_connect()
    assign("REDSHIFT_CON", con, envir = globalenv())
  }
  con
}

.record_to_df <- function(record) {
  cols <- .index_columns()
  row  <- as.data.frame(
    lapply(cols, function(col) {
      val <- record[[col]]
      if (is.null(val)) NA_character_
      else if (inherits(val, "POSIXct")) format(val, "%Y-%m-%d %H:%M:%S")
      else as.character(val)
    }),
    stringsAsFactors = FALSE
  )
  names(row) <- cols
  row
}

.index_columns <- function() {
  c("record_id", "name", "file_type", "version", "changelog", "status",
    "quality_score", "structure_score", "threat_score", "tags",
    "repo_url", "contact_email", "works_with", "uploaded_by",
    "uploaded_at", "threat_flags", "threat_details",
    "content", "frontmatter_json", "description")
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
