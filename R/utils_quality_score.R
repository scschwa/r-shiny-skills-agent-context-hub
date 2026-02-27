# utils_quality_score.R
# Combines structure and threat scores into a single 0–100 quality score.

#' Compute composite quality score
#'
#' @param structure_result  List returned by validate_structure()
#' @param threat_result     List returned by scan_threats()
#' @return Named list:
#'   - quality_score   integer 0–100
#'   - structure_score integer 0–50
#'   - threat_score    integer 0–50
#'   - grade           character "A" | "B" | "C" | "D" | "F"
#'   - grade_label     character human-readable label
compute_quality_score <- function(structure_result, threat_result) {
  s_score <- as.integer(structure_result$structure_score %||% 0L)
  t_score <- as.integer(threat_result$threat_score %||% 0L)

  # Clamp each sub-score to [0, 50]
  s_score <- max(0L, min(50L, s_score))
  t_score <- max(0L, min(50L, t_score))

  total <- s_score + t_score

  list(
    quality_score   = total,
    structure_score = s_score,
    threat_score    = t_score,
    grade           = .score_to_grade(total),
    grade_label     = .score_to_label(total)
  )
}

.score_to_grade <- function(score) {
  if (score >= 90) "A"
  else if (score >= 75) "B"
  else if (score >= 60) "C"
  else if (score >= 40) "D"
  else "F"
}

.score_to_label <- function(score) {
  if (score >= 90) "Excellent"
  else if (score >= 75) "Good"
  else if (score >= 60) "Fair"
  else if (score >= 40) "Needs Work"
  else "Poor"
}

`%||%` <- function(a, b) if (!is.null(a)) a else b
