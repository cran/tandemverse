#' The tandemverse suite packages
#'
#' @return A data frame with one row per suite package: `name`, `partner`,
#'   `job`, `r_package`, `python_distribution`, `python_import`, `sas_package`
#'   and `installed` (the installed R package version, or `NA`).
#' @export
#' @examples
#' tandem_packages()[, c("name", "installed")]
tandem_packages <- function() {
  df <- .tandem_suite()
  df$installed <- vapply(df$r_package, .tandem_installed, character(1), USE.NAMES = FALSE)
  df
}

#' Situation report
#'
#' Reports the installed suite packages, the ways R could reach SAS, the SAS
#' connection, and whether SAS can run PROC R and PROC PYTHON. Without `sas`
#' nothing is started or contacted and SAS is reported as not checked.
#'
#' @param sas A function that takes SAS code (one string) and returns the log
#'   (a string or lines), for example `function(code) sasr::run_sas(code)$LOG`.
#'   When given, the probe program runs once in that session.
#' @return A `tandem_sitrep`: a list with `tandem`, `language`,
#'   `sas_connected` (`TRUE`, `FALSE`, or `NA` when not checked), `sas`,
#'   `proc_r` and `proc_python` (`TRUE`, `FALSE` or `NA` for unknown) and
#'   `packages`. Printing it shows the text report.
#' @export
#' @examples
#' tandem_sitrep()
tandem_sitrep <- function(sas = NULL) {
  pk <- tandem_packages()
  rep <- list(
    tandem = .tandem_version,
    language = list(name = "R", version = paste(R.version$major, R.version$minor, sep = ".")),
    sas_connected = NA,
    sas = list(version = NULL, platform = NULL, encoding = NULL, detail = NULL,
               routes = .tandem_routes()),
    proc_r = NA,
    proc_python = NA,
    packages = lapply(seq_len(nrow(pk)), function(i) {
      list(name = pk$name[i], installed = if (is.na(pk$installed[i])) NULL else pk$installed[i])
    })
  )
  if (!is.null(sas)) {
    if (!is.function(sas)) stop("sas must be a function taking SAS code and returning the log", call. = FALSE)
    code <- paste(readLines(.tandem_file("probe.sas"), encoding = "UTF-8"), collapse = "\n")
    got <- .tandem_from_log(sas(code))
    rep$sas_connected <- got$sas_connected
    rep$sas$version <- got$probe$sysvlong
    rep$sas$platform <- got$probe$sysscpl
    rep$sas$encoding <- got$probe$encoding
    rep$sas$detail <- got$detail
    rep$proc_r <- got$proc_r
    rep$proc_python <- got$proc_python
  }
  structure(rep, class = "tandem_sitrep")
}

#' @export
format.tandem_sitrep <- function(x, ...) .tandem_format(x)

#' @export
print.tandem_sitrep <- function(x, ...) {
  cat(.tandem_format(x))
  invisible(x)
}

#' Read the probe values from a SAS log
#'
#' @param log The log of the probe program, as one string or lines.
#' @return A list with `sysvlong`, `sysscpl`, `encoding`, `proc_python` and
#'   `proc_r` (text, or `NULL` when missing).
#' @export
parse_probe <- function(log) {
  out <- stats::setNames(vector("list", length(.tandem_probe_keys)), .tandem_probe_keys)
  for (line in .tandem_lines(log)) {
    m <- regmatches(line, regexec("^TANDEM_PROBE:\\s*([A-Za-z_][A-Za-z0-9_]*)=(.*)$", line))[[1]]
    if (length(m) == 0) next
    key <- m[2]
    value <- trimws(m[3])
    if (key %in% .tandem_probe_keys && is.null(out[[key]]) && nzchar(value)) out[[key]] <- value
  }
  out
}

#' Load the installed suite packages
#'
#' Attaches every installed suite R package; `library(tandemverse)` does this.
#'
#' @return The names of the attached packages, invisibly.
#' @export
tandem_load <- function() {
  pk <- tandem_packages()
  attached <- character(0)
  for (p in pk$r_package[!is.na(pk$installed)]) {
    if (p == utils::packageName()) next
    ok <- tryCatch({
      suppressPackageStartupMessages(attachNamespace(p))
      TRUE
    }, error = function(e) {
      if (grepl("already attached", conditionMessage(e))) TRUE else {
        packageStartupMessage("tandem: could not attach ", p, ": ", conditionMessage(e))
        FALSE
      }
    })
    if (ok) attached <- c(attached, p)
  }
  invisible(attached)
}

.onAttach <- function(libname, pkgname) {
  attached <- tandem_load()
  pk <- tandem_packages()
  missing <- pk$name[is.na(pk$installed)]
  msg <- paste0("tandem ", .tandem_version, ": attached ",
                if (length(attached)) paste(attached, collapse = ", ") else "no suite packages")
  if (length(missing)) msg <- paste0(msg, "; not installed: ", paste(missing, collapse = ", "))
  packageStartupMessage(msg)
}
