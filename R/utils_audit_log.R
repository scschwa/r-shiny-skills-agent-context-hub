# utils_audit_log.R
# Append-only audit log stored as data/audit_log.rds
# Records every UPLOADED / APPROVED / REJECTED / DELETED / SCAN event.

AUDIT_PATH <- file.path("data", "audit_log.rds")

# Valid event types
AUDIT_EVENTS <- c("UPLOADED", "APPROVED", "REJECTED", "DELETED", "SCAN")

#' Append an audit event
#'
#' @param record_id   Character UUID of the affected record
#' @param record_name Character name of the affected record (for readability)
#' @param event_type  One of AUDIT_EVENTS
#' @param actor       Character username performing the action
#' @param detail      Named list of additional context (will be JSON-encoded)
append_audit_event <- function(record_id, record_name = "",
                               event_type, actor,
                               detail = list()) {
  stopifnot(event_type %in% AUDIT_EVENTS)

  event <- tibble::tibble(
    event_id    = uuid::UUIDgenerate(),
    record_id   = record_id,
    record_name = record_name,
    event_type  = event_type,
    actor       = actor,
    event_ts    = Sys.time(),
    detail      = jsonlite::toJSON(detail, auto_unbox = TRUE)
  )

  log <- .read_audit_log_raw()
  log <- dplyr::bind_rows(log, event)
  saveRDS(log, AUDIT_PATH)
  invisible(NULL)
}

#' Read the audit log (newest first)
#'
#' @return tibble
read_audit_log <- function() {
  log <- .read_audit_log_raw()
  if (nrow(log) == 0) return(log)
  dplyr::arrange(log, dplyr::desc(.data$event_ts))
}

# ---- Internal helpers --------------------------------------------------------

.read_audit_log_raw <- function() {
  if (!file.exists(AUDIT_PATH)) {
    return(tibble::tibble(
      event_id    = character(0),
      record_id   = character(0),
      record_name = character(0),
      event_type  = character(0),
      actor       = character(0),
      event_ts    = as.POSIXct(character(0)),
      detail      = character(0)
    ))
  }
  readRDS(AUDIT_PATH)
}
