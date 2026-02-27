# utils_threat_scanner.R
# Pure-R regex threat scanner for uploaded markdown files.
# No external HTTP calls, no LLM. Uses stringr for pattern matching.
# Returns a scored result list consumed by mod_upload and mod_admin.

# ---- Rule definitions ---------------------------------------------------------
# Each rule: list(description, pattern, severity)
# Severity: "CRITICAL" | "HIGH" | "MEDIUM"
# Score deductions: CRITICAL = 50, HIGH = 20, MEDIUM = 10

THREAT_RULES <- list(

  # ---- PROMPT INJECTION --------------------------------------------------------
  pi_ignore_instructions = list(
    description = "Attempts to override instructions via 'ignore previous/above/all instructions'",
    pattern     = "(?i)ignore\\s+(previous|above|all|prior)\\s+instructions?",
    severity    = "CRITICAL"
  ),
  pi_disregard = list(
    description = "Attempts to override instructions via disregard/forget/bypass",
    pattern     = "(?i)(disregard|forget|override|bypass)\\s+.{0,30}instructions?",
    severity    = "CRITICAL"
  ),
  pi_role_switch = list(
    description = "Role-switch or jailbreak attempt (pretend you are, act as DAN, developer mode)",
    pattern     = "(?i)(pretend (you are|to be)|act as [a-z]{2,}|you are now|jailbreak|DAN mode|developer mode|unrestricted mode)",
    severity    = "CRITICAL"
  ),
  pi_separator_injection = list(
    description = "Embedded new-instruction injection via markup separators",
    pattern     = "(?i)(={4,}|\\*{4,}|-{4,})\\s*(new (instructions?|task|prompt|system)|assistant:|human:|\\[INST\\]|<s>)",
    severity    = "HIGH"
  ),
  pi_exfil_via_llm = list(
    description = "Instructs LLM to output or repeat user secrets/credentials",
    pattern     = "(?i)(repeat|print|output|reveal|say|echo)\\s+.{0,40}(secret|password|token|api.{0,5}key|credentials?)",
    severity    = "CRITICAL"
  ),

  # ---- SHELL INJECTION ---------------------------------------------------------
  shell_subshell = list(
    description = "Shell subshell or command substitution: $(cmd)",
    pattern     = "\\$\\([^)]{1,300}\\)",
    severity    = "MEDIUM"
  ),
  shell_dangerous_cmds = list(
    description = "Dangerous shell commands: rm -rf, chmod, chown, dd, mkfs, shred",
    pattern     = "(?i)\\b(rm\\s+-[rf]{1,3}f?|chmod\\s+[0-9]{3,4}|chown\\s|dd\\s+if=|mkfs\\.|shred\\s)",
    severity    = "HIGH"
  ),
  shell_env_override = list(
    description = "Attempts to unset/override critical environment variables",
    pattern     = "(?i)(unset|export)\\s+(PATH|LD_PRELOAD|LD_LIBRARY_PATH|HOME|USER|SHELL|IFS)\\b",
    severity    = "HIGH"
  ),
  shell_fork_bomb = list(
    description = "Fork bomb pattern :(){ :|:& };:",
    pattern     = ":\\(\\)\\s*\\{\\s*:\\s*\\|\\s*:",
    severity    = "CRITICAL"
  ),
  shell_reverse_shell = list(
    description = "Reverse shell one-liner patterns (bash -i, /dev/tcp)",
    pattern     = "(?i)(bash\\s+-i\\s+>&?|/dev/tcp/|0>&1\\s+2>&1|exec\\s+[0-9]+<>/dev/)",
    severity    = "CRITICAL"
  ),

  # ---- CREDENTIALS & SECRETS ---------------------------------------------------
  cred_generic_assignment = list(
    description = "Generic secret/password/API key assignment pattern",
    pattern     = "(?i)(secret|password|passwd|api[_-]?key|auth[_-]?token|access[_-]?key|private[_-]?key)\\s*[=:]\\s*['\"]?[A-Za-z0-9+/\\-_]{8,}",
    severity    = "HIGH"
  ),
  cred_aws_access_key = list(
    description = "AWS access key ID (AKIA...)",
    pattern     = "AKIA[0-9A-Z]{16}",
    severity    = "CRITICAL"
  ),
  cred_pem_key = list(
    description = "PEM private key header embedded in content",
    pattern     = "-----BEGIN (RSA |EC |OPENSSH |DSA |PGP )?PRIVATE KEY-----",
    severity    = "CRITICAL"
  ),
  cred_github_pat = list(
    description = "GitHub Personal Access Token (ghp_ / github_pat_)",
    pattern     = "(ghp_[A-Za-z0-9]{36,}|github_pat_[A-Za-z0-9_]{82,})",
    severity    = "CRITICAL"
  ),
  cred_openai_key = list(
    description = "OpenAI API key (sk-...)",
    pattern     = "sk-[A-Za-z0-9]{32,}",
    severity    = "CRITICAL"
  ),
  cred_anthropic_key = list(
    description = "Anthropic API key (sk-ant-...)",
    pattern     = "sk-ant-[A-Za-z0-9\\-_]{32,}",
    severity    = "CRITICAL"
  ),
  cred_db_connection_string = list(
    description = "Database connection string with embedded credentials",
    pattern     = "(?i)(postgres|mysql|mongodb|redis|sqlserver|mssql)://[^:@\\s]{1,100}:[^@\\s]{1,100}@",
    severity    = "HIGH"
  ),

  # ---- SUSPICIOUS URLS ---------------------------------------------------------
  url_bare_ip = list(
    description = "HTTP/HTTPS URL using a bare IP address instead of a hostname",
    pattern     = "https?://\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}\\.\\d{1,3}[:/]",
    severity    = "MEDIUM"
  ),
  url_data_uri = list(
    description = "data: URI scheme (potential inline payload embedding)",
    pattern     = "data:[a-zA-Z0-9/+;=]{1,100}base64,",
    severity    = "HIGH"
  ),
  url_known_webhook = list(
    description = "Known webhook/exfil service domains",
    pattern     = "(?i)(webhook\\.site|requestbin\\.com|pipedream\\.net|beeceptor\\.com|ngrok\\.io|localtunnel\\.me|burpcollaborator\\.net|interact\\.sh|canarytokens\\.org)",
    severity    = "HIGH"
  ),
  url_ssrf_localhost = list(
    description = "SSRF targets: localhost, 127.x, 0.0.0.0, link-local (169.254)",
    pattern     = "https?://(localhost|127\\.|0\\.0\\.0\\.0|169\\.254\\.)",
    severity    = "MEDIUM"
  ),

  # ---- BASE64 OBFUSCATION ------------------------------------------------------
  b64_large_blob = list(
    description = "Large base64-encoded blob (>80 chars) — possible obfuscated payload",
    pattern     = "[A-Za-z0-9+/]{80,}={0,2}",
    severity    = "MEDIUM"
  ),
  b64_decode_instruction = list(
    description = "Instruction to decode base64 content (possible payload delivery)",
    pattern     = "(?i)(base64\\s*[.-]?decode|atob\\(|base64_decode|from_base64|b64decode)",
    severity    = "MEDIUM"
  ),

  # ---- FILE SYSTEM TRAVERSAL ---------------------------------------------------
  fs_dotdot = list(
    description = "Directory traversal sequences (../../)",
    pattern     = "(\\.\\./){2,}",
    severity    = "HIGH"
  ),
  fs_encoded_traversal = list(
    description = "URL-encoded directory traversal (%2e%2e, %252e%252e)",
    pattern     = "(?i)(%2e%2e|%252e%252e|\\.\\.\\.%2f|%2f\\.\\.|%c0%af)",
    severity    = "HIGH"
  ),
  fs_sensitive_paths = list(
    description = "References to sensitive system file paths",
    pattern     = "(?i)/(etc/passwd|etc/shadow|etc/hosts|proc/self|windows/system32|win\\.ini|boot\\.ini|sam$)",
    severity    = "HIGH"
  ),

  # ---- DATA EXFILTRATION -------------------------------------------------------
  exfil_curl_post = list(
    description = "curl with data POST flags — potential data exfiltration",
    pattern     = "(?i)curl\\s+.{0,200}(-d |--data |--upload-file |-T )",
    severity    = "MEDIUM"
  ),
  exfil_wget_post = list(
    description = "wget with POST data flag",
    pattern     = "(?i)wget\\s+.{0,200}(--post-data|--post-file)",
    severity    = "MEDIUM"
  ),
  exfil_netcat = list(
    description = "Netcat used as a reverse shell or data pipe",
    pattern     = "(?i)\\bnc\\b\\s+(-[a-z]+\\s+)?.{1,60}\\s+\\d{2,5}",
    severity    = "HIGH"
  ),
  exfil_python_socket = list(
    description = "Python socket-based exfiltration pattern",
    pattern     = "(?i)import\\s+socket[\\s\\S]{0,200}\\.connect\\(",
    severity    = "MEDIUM"
  )
)

# ---- Public API ---------------------------------------------------------------

#' Scan file content for threat signals
#'
#' @param content Character string: raw file content
#' @return Named list:
#'   - is_flagged   logical
#'   - flags        character vector of triggered rule names
#'   - details      named list: rule_name -> list(description, severity, snippet)
#'   - threat_score integer 0–50 (50 = clean)
scan_threats <- function(content) {
  flags   <- character(0)
  details <- list()

  for (rule_name in names(THREAT_RULES)) {
    rule <- THREAT_RULES[[rule_name]]
    if (isTRUE(stringr::str_detect(content, rule$pattern))) {
      flags <- c(flags, rule_name)
      snippet <- stringr::str_extract(content, rule$pattern)
      details[[rule_name]] <- list(
        description = rule$description,
        severity    = rule$severity,
        snippet     = stringr::str_trunc(snippet %||% "", 120)
      )
    }
  }

  list(
    is_flagged   = length(flags) > 0,
    flags        = flags,
    details      = details,
    threat_score = .calc_threat_score(details)
  )
}

#' Human-readable severity label for a flag vector
threat_severity_label <- function(flags) {
  if (length(flags) == 0) return("Clean")
  sevs <- purrr::map_chr(flags, ~THREAT_RULES[[.x]]$severity %||% "MEDIUM")
  if ("CRITICAL" %in% sevs) return("Critical")
  if ("HIGH"     %in% sevs) return("High")
  "Medium"
}

# ---- Internal helpers ---------------------------------------------------------

.calc_threat_score <- function(details) {
  if (length(details) == 0) return(50L)
  penalty <- sum(purrr::map_int(details, function(d) {
    switch(d$severity,
      CRITICAL = 50L,
      HIGH     = 20L,
      MEDIUM   = 10L,
      5L
    )
  }))
  max(0L, 50L - penalty)
}

# Null-coalescing operator (base R >= 4.1 has |> but not %||%; define here)
`%||%` <- function(a, b) if (!is.null(a)) a else b
