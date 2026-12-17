# Internal helpers. The rules are in spec/SPEC.md; python/src/tandemverse/_core.py
# is the reference implementation and this file follows it step for step.

.tandem_version <- "0.1.1"
.tandem_probe_keys <- c("sysvlong", "sysscpl", "encoding", "proc_python", "proc_r")

.tandem_file <- function(name) {
  system.file("extdata", name, package = utils::packageName())
}

.tandem_suite <- function() {
  df <- utils::read.csv(.tandem_file("suite.csv"), colClasses = "character",
                        encoding = "UTF-8", na.strings = "")
  df
}

.tandem_installed <- function(pkg) {
  if (!nzchar(system.file(package = pkg))) return(NA_character_)
  as.character(utils::packageVersion(pkg))
}

.tandem_lines <- function(log) {
  log <- paste(as.character(log), collapse = "\n")
  sub("\r$", "", strsplit(log, "\n", fixed = TRUE)[[1]])
}

.tandem_proc <- function(value) {
  if (is.null(value) || !grepl("^[+-]?[0-9]+$", value)) return(NA)
  as.integer(value) %in% c(0L, 4L)
}

.tandem_from_log <- function(log) {
  lines <- .tandem_lines(log)
  p <- parse_probe(lines)
  connected <- any(!vapply(p, is.null, TRUE))
  detail <- NULL
  if (!connected) {
    err <- lines[startsWith(lines, "ERROR")]
    if (length(err)) detail <- trimws(err[1])
  }
  list(probe = p, sas_connected = connected, proc_python = .tandem_proc(p$proc_python),
       proc_r = .tandem_proc(p$proc_r), detail = detail)
}

# Find a program on PATH without starting a process (Sys.which() runs `which`
# on Linux and macOS, and the report must not start anything).
.tandem_which <- function(name) {
  dirs <- strsplit(Sys.getenv("PATH"), .Platform$path.sep, fixed = TRUE)[[1]]
  dirs <- dirs[nzchar(dirs)]
  names <- if (.Platform$OS.type == "windows") paste0(name, c(".exe", ".bat", ".cmd")) else name
  for (d in dirs) {
    for (n in names) {
      p <- file.path(d, n)
      if (file.exists(p) && !dir.exists(p) && file.access(p, 1L) == 0L) return(normalizePath(p, winslash = "/"))
    }
  }
  ""
}

.tandem_routes <- function() {
  sasr <- .tandem_installed("sasr")
  exe <- .tandem_which("sas")
  list(
    list(name = "sasr", available = !is.na(sasr), detail = if (is.na(sasr)) NULL else sasr),
    list(name = "sas executable", available = nzchar(exe),
         detail = if (nzchar(exe)) gsub("\\", "/", exe, fixed = TRUE) else NULL)
  )
}

.tandem_avail <- function(v) {
  if (is.null(v) || (length(v) == 1 && is.na(v))) "unknown"
  else if (isTRUE(v)) "available" else "not available"
}

.tandem_null <- function(v) is.null(v) || (length(v) == 1 && is.na(v))

.tandem_format <- function(rep) {
  lang <- rep$language
  sas <- rep$sas
  lines <- paste0("tandem ", rep$tandem, " (", lang$name, " ", lang$version, ")")
  if (.tandem_null(rep$sas_connected)) {
    lines <- c(lines, "SAS: not checked (pass a SAS session to check)")
  } else if (isTRUE(rep$sas_connected)) {
    parts <- vapply(c("version", "platform", "encoding"), function(k) {
      v <- sas[[k]]
      if (.tandem_null(v) || !nzchar(v)) "unknown" else v
    }, character(1))
    lines <- c(lines, sprintf("SAS: connected, %s on %s (encoding %s)", parts[1], parts[2], parts[3]))
  } else {
    lines <- c(lines, paste0("SAS: not connected",
                             if (!.tandem_null(sas$detail) && nzchar(sas$detail)) paste0(" (", sas$detail, ")") else ""))
  }
  routes <- sas$routes
  if (length(routes)) {
    shown <- vapply(routes, function(r) {
      if (isTRUE(r$available)) {
        if (!.tandem_null(r$detail) && nzchar(r$detail)) paste(r$name, r$detail) else r$name
      } else if (identical(r$name, "sas executable")) {
        "sas executable not found"
      } else {
        paste(r$name, "not installed")
      }
    }, character(1))
    lines <- c(lines, paste0("  routes: ", paste(shown, collapse = "; ")))
  }
  lines <- c(lines, paste0("PROC R: ", .tandem_avail(rep$proc_r)),
             paste0("PROC PYTHON: ", .tandem_avail(rep$proc_python)), "suite:")
  for (p in rep$packages) {
    lines <- c(lines, paste0("  ", p$name, " ",
                             if (.tandem_null(p$installed)) "not installed" else p$installed))
  }
  paste0(paste(lines, collapse = "\n"), "\n")
}
