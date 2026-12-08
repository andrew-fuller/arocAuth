# Internal logging helpers for arocAuth (not exported).

sanitize_log_error <- function(e, max_chars = 240L) {
  msg <- if (inherits(e, "condition")) conditionMessage(e) else as.character(e)[1]
  if (is.na(msg) || !nzchar(msg)) return("unknown error")
  msg <- gsub("[\r\n\t]+", " ", msg)
  msg <- gsub("(?i)\\b(PWD|Password|UID|User\\s*Id)\\s*=\\s*[^;,'\"\\s]+", "\\1=[REDACTED]", msg, perl = TRUE)
  msg <- gsub("(?i)(@TokenToDelete\\s*=\\s*N?'?)[^'\"\\s,;]+('?)", "\\1[REDACTED]\\2", msg, perl = TRUE)
  msg <- gsub("(?i)\\b(token)\\s*=\\s*[^&\\s,'\"]+", "\\1=[REDACTED]", msg, perl = TRUE)
  msg <- trimws(gsub("\\s{2,}", " ", msg))
  if (nchar(msg) > max_chars) {
    msg <- paste0(substr(msg, 1L, max_chars), "...")
  }
  msg
}

clean_audit_field <- function(x, default = "unknown") {
  if (is.null(x) || length(x) == 0L || is.na(x[1]) || !nzchar(as.character(x[1]))) {
    return(default)
  }
  val <- gsub("[\r\n\t]+", " ", as.character(x[1]))
  trimws(gsub("\\s{2,}", " ", val))
}

format_auth_audit <- function(outcome,
                              user = NULL,
                              app = NULL,
                              role = NULL,
                              reason = NULL,
                              hospitals = NULL,
                              ts = Sys.time()) {
  parts <- c(
    "[arocAuth] AUDIT",
    paste0("ts=", format(ts, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    paste0("event=auth_", clean_audit_field(outcome)),
    paste0("app=", clean_audit_field(app)),
    paste0("user=", clean_audit_field(user))
  )
  if (!is.null(role) && nzchar(as.character(role)[1])) {
    parts <- c(parts, paste0("role=", clean_audit_field(role)))
  }
  if (!is.null(hospitals) && !is.na(hospitals[1])) {
    parts <- c(parts, paste0("hospitals=", as.integer(hospitals[1])))
  }
  if (!is.null(reason) && nzchar(as.character(reason)[1])) {
    parts <- c(parts, paste0("reason=\"", gsub("\"", "'", clean_audit_field(reason)), "\""))
  }
  paste(parts, collapse = " ")
}
