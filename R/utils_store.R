# utils_store.R
# Backend-agnostic storage abstraction layer.
# Dispatches to store_rds.R or store_redshift.R based on SKILLS_HUB_BACKEND env var.
#
# Public API:
#   init_storage()
#   store_file(record)         -> record_id
#   get_file(record_id)        -> list | NULL
#   list_files(...)            -> tibble
#   update_file(record_id, fields)
#   delete_file(record_id)
#   export_data(dest_path)

# ---- Public API ---------------------------------------------------------------

#' Initialise the storage backend (call once from global.R)
init_storage <- function() {
  backend <- .get_backend()
  switch(backend,
    rds      = rds_init(),
    redshift = redshift_init(),
    stop(sprintf("Unknown SKILLS_HUB_BACKEND: '%s'. Use 'rds' or 'redshift'.", backend))
  )
  invisible(NULL)
}

#' Store a new file record
#'
#' @param record Named list matching the data model in plan.
#'   Required fields: name, file_type, version, changelog, status,
#'   quality_score, structure_score, threat_score, tags, repo_url,
#'   contact_email, works_with, uploaded_by, threat_flags,
#'   threat_details, content, frontmatter_json
#' @return record_id (character UUID)
store_file <- function(record) {
  .dispatch("store_file", record)
}

#' Retrieve a single record by record_id (returns full record including content)
get_file <- function(record_id) {
  .dispatch("get_file", record_id)
}

#' List records as a tibble (index rows — no content field for performance)
#'
#' @param type        Filter by file_type: "SKILL"|"CONTEXT"|"AGENT"|NULL (all)
#' @param status      Filter by status string; ignored if include_all=TRUE
#' @param name        Filter by exact name match (for version history lookups)
#' @param tags        Character vector; return records that include ANY of these tags
#' @param include_all If TRUE return all statuses (admin use)
list_files <- function(type = NULL, status = "published",
                       name = NULL, tags = NULL,
                       include_all = FALSE) {
  .dispatch("list_files",
    type        = type,
    status      = status,
    name        = name,
    tags        = tags,
    include_all = include_all
  )
}

#' Patch named fields on an existing record
#'
#' @param record_id Character UUID
#' @param fields    Named list of fields to overwrite
update_file <- function(record_id, fields) {
  .dispatch("update_file", record_id, fields)
}

#' Soft-delete a record (sets status = "deleted")
delete_file <- function(record_id) {
  .dispatch("delete_file", record_id)
}

#' Export all data for backup / download
#'
#' @param dest_path File path for the exported archive (ZIP for RDS, CSV for Redshift)
export_data <- function(dest_path) {
  .dispatch("export_data", dest_path)
}

# ---- Internal dispatcher ------------------------------------------------------

.get_backend <- function() {
  tolower(trimws(Sys.getenv("SKILLS_HUB_BACKEND", "rds")))
}

.dispatch <- function(fn_name, ...) {
  backend <- .get_backend()
  full_fn <- paste0(backend, "_", fn_name)
  fn <- tryCatch(
    get(full_fn, envir = globalenv(), inherits = TRUE),
    error = function(e) stop(sprintf(
      "Storage function '%s' not found for backend '%s'. Is %s.R loaded?",
      full_fn, backend, paste0("store_", backend)
    ))
  )
  fn(...)
}

# ---- Empty-index helper (used by both backends) --------------------------------

#' Build an empty tibble matching the index schema
.empty_index <- function() {
  tibble::tibble(
    record_id       = character(0),
    name            = character(0),
    file_type       = character(0),
    version         = character(0),
    changelog       = character(0),
    status          = character(0),
    quality_score   = integer(0),
    structure_score = integer(0),
    threat_score    = integer(0),
    tags            = character(0),
    repo_url        = character(0),
    contact_email   = character(0),
    works_with      = character(0),
    uploaded_by     = character(0),
    uploaded_at     = as.POSIXct(character(0)),
    threat_flags    = character(0),
    threat_details  = character(0),
    frontmatter_json = character(0)
    # NOTE: 'content' is intentionally excluded from the index for performance;
    # use get_file(record_id) to retrieve content.
  )
}

#' Extract index row from a full record (strips large content fields)
.record_to_index_row <- function(record) {
  index_fields <- c(
    "record_id", "name", "file_type", "version", "changelog", "status",
    "quality_score", "structure_score", "threat_score", "tags",
    "repo_url", "contact_email", "works_with", "uploaded_by",
    "uploaded_at", "threat_flags", "threat_details", "frontmatter_json"
  )
  row <- record[intersect(names(record), index_fields)]
  # Ensure all fields present (fill missing with NA)
  for (f in index_fields) {
    if (is.null(row[[f]])) row[[f]] <- NA_character_
  }
  tibble::as_tibble(row)
}
