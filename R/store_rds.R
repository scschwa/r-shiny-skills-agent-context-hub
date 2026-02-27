# store_rds.R
# RDS flat-file backend.
# Each record is stored as data/files/{uuid}.rds
# A master index tibble is maintained at data/index.rds
# Audit log is at data/audit_log.rds

DATA_DIR   <- "data"
FILES_DIR  <- file.path(DATA_DIR, "files")
INDEX_PATH <- file.path(DATA_DIR, "index.rds")

# ---- Init --------------------------------------------------------------------

rds_init <- function() {
  dir.create(FILES_DIR, recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(INDEX_PATH)) {
    saveRDS(.empty_index(), INDEX_PATH)
  }
  invisible(NULL)
}

# ---- CRUD --------------------------------------------------------------------

rds_store_file <- function(record) {
  record$record_id  <- uuid::UUIDgenerate()
  record$uploaded_at <- Sys.time()

  # Persist full record (includes content)
  rec_path <- file.path(FILES_DIR, paste0(record$record_id, ".rds"))
  saveRDS(record, rec_path)

  # Append index row (no content field)
  idx <- .rds_read_index()
  new_row <- .record_to_index_row(record)
  idx <- dplyr::bind_rows(idx, new_row)
  saveRDS(idx, INDEX_PATH)

  record$record_id
}

rds_get_file <- function(record_id) {
  path <- file.path(FILES_DIR, paste0(record_id, ".rds"))
  if (!file.exists(path)) return(NULL)
  readRDS(path)
}

rds_list_files <- function(type = NULL, status = "published",
                            name = NULL, tags = NULL,
                            include_all = FALSE) {
  idx <- .rds_read_index()

  if (nrow(idx) == 0) return(idx)

  # Status filter
  if (!include_all) {
    idx <- dplyr::filter(idx, .data$status == !!status)
  }

  # Type filter
  if (!is.null(type) && nzchar(type)) {
    idx <- dplyr::filter(idx, .data$file_type == !!toupper(type))
  }

  # Name filter (version history lookup)
  if (!is.null(name) && nzchar(name)) {
    idx <- dplyr::filter(idx, .data$name == !!name)
  }

  # Tag filter — match any of the supplied tags
  if (!is.null(tags) && length(tags) > 0) {
    idx <- dplyr::filter(idx, purrr::map_lgl(.data$tags, function(tag_str) {
      file_tags <- .split_tags(tag_str)
      any(tags %in% file_tags)
    }))
  }

  # Most recent first
  dplyr::arrange(idx, dplyr::desc(.data$uploaded_at))
}

rds_update_file <- function(record_id, fields) {
  # Update full record
  record <- rds_get_file(record_id)
  if (is.null(record)) stop("Record not found: ", record_id)

  for (nm in names(fields)) record[[nm]] <- fields[[nm]]
  rec_path <- file.path(FILES_DIR, paste0(record_id, ".rds"))
  saveRDS(record, rec_path)

  # Patch index row
  idx <- .rds_read_index()
  match_rows <- which(idx$record_id == record_id)
  if (length(match_rows) > 0) {
    index_fields <- intersect(names(fields), names(idx))
    for (f in index_fields) {
      idx[[f]][match_rows] <- fields[[f]]
    }
    saveRDS(idx, INDEX_PATH)
  }

  invisible(record_id)
}

rds_delete_file <- function(record_id) {
  rds_update_file(record_id, list(status = "deleted"))
}

# ---- Export ------------------------------------------------------------------

rds_export_data <- function(dest_path) {
  files_to_zip <- c(
    INDEX_PATH,
    list.files(FILES_DIR, pattern = "\\.rds$", full.names = TRUE)
  )
  files_to_zip <- files_to_zip[file.exists(files_to_zip)]
  zip::zipr(dest_path, files = files_to_zip)
  invisible(dest_path)
}

# ---- Internal helpers --------------------------------------------------------

.rds_read_index <- function() {
  if (!file.exists(INDEX_PATH)) return(.empty_index())
  idx <- readRDS(INDEX_PATH)
  if (!inherits(idx, "data.frame") || nrow(idx) == 0) return(.empty_index())
  idx
}

.split_tags <- function(tag_str) {
  if (is.null(tag_str) || is.na(tag_str) || !nzchar(trimws(tag_str))) {
    return(character(0))
  }
  trimws(strsplit(tag_str, ",", fixed = TRUE)[[1]])
}
