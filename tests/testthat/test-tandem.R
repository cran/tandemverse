find_fixtures <- function() {
  d <- normalizePath(testthat::test_path(), mustWork = FALSE)
  for (i in 1:6) {
    cand <- file.path(d, "spec", "fixtures")
    if (dir.exists(cand)) return(cand)
    d <- dirname(d)
  }
  ext <- system.file("extdata", "fixtures", package = utils::packageName())
  if (nzchar(ext)) ext else NULL
}
FX <- find_fixtures()
SUITE <- c("logbook", "pdv", "parity", "runrecord", "handoff", "tandemdeploy")
read_text <- function(p) {
  x <- rawToChar(readBin(p, "raw", file.info(p)$size))
  Encoding(x) <- "UTF-8"
  x
}
null_na <- function(x) if (is.null(x)) NA else x

test_that("probe logs", {
  skip_if(is.null(FX))
  for (lg in sub("[.]log$", "", list.files(FX, "[.]log$"))) {
    want <- jsonlite::fromJSON(file.path(FX, paste0(lg, ".probe.json")), simplifyVector = FALSE)
    got <- .tandem_from_log(read_text(file.path(FX, paste0(lg, ".log"))))
    expect_identical(got$probe, want$probe, label = lg)
    expect_identical(got$sas_connected, want$sas_connected, label = lg)
    expect_identical(got$proc_python, null_na(want$proc_python), label = lg)
    expect_identical(got$proc_r, null_na(want$proc_r), label = lg)
    expect_identical(got$detail, want$detail, label = lg)
  }
})

test_that("report text", {
  skip_if(is.null(FX))
  for (rp in sub("[.]sitrep[.]json$", "", list.files(FX, "[.]sitrep[.]json$"))) {
    obj <- jsonlite::fromJSON(file.path(FX, paste0(rp, ".sitrep.json")), simplifyVector = FALSE)
    expect_identical(charToRaw(enc2utf8(.tandem_format(obj))),
                     readBin(file.path(FX, paste0(rp, ".txt")), "raw", 1e5), label = rp)
  }
})

test_that("sitrep without SAS starts nothing and claims nothing", {
  local_mocked_bindings(system2 = function(...) stop("blocked"), system = function(...) stop("blocked"),
                        .package = "base")
  rep <- tandem_sitrep()
  expect_true(is.na(rep$sas_connected))
  expect_true(is.na(rep$proc_r) && is.na(rep$proc_python))
  txt <- format(rep)
  for (n in c("SAS: not checked", "PROC R: unknown", "PROC PYTHON: unknown", "suite:")) {
    expect_match(txt, n, fixed = TRUE)
  }
  expect_equal(vapply(rep$packages, `[[`, "", "name"), SUITE)
  expect_output(print(rep), "tandem 0.1.1")
})

test_that("sitrep with a session function", {
  skip_if(is.null(FX))
  seen <- NULL
  rep <- tandem_sitrep(sas = function(code) {
    seen <<- code
    readLines(file.path(FX, "sas94.log"))
  })
  expect_match(seen, "TANDEM_PROBE: sysvlong", fixed = TRUE)
  expect_true(rep$sas_connected)
  expect_false(rep$proc_r)
  expect_match(format(rep), "SAS: connected, 9.04.01M7P080520 on X64_10PRO (encoding wlatin1)", fixed = TRUE)
  rep2 <- tandem_sitrep(sas = function(code) read_text(file.path(FX, "refused.log")))
  expect_false(rep2$sas_connected)
  expect_error(tandem_sitrep(sas = 42), "function")
})

test_that("packages table", {
  pk <- tandem_packages()
  expect_equal(pk$name, SUITE)
  expect_named(pk, c("name", "partner", "job", "r_package", "python_distribution",
                     "python_import", "sas_package", "installed"))
  expect_identical(pk$sas_package[5], "handoff")
  expect_true(is.na(pk$sas_package[6]))
})

test_that("parse_probe keeps the first value and ignores echo lines", {
  p <- parse_probe(c("1  %put TANDEM_PROBE: proc_r=&syserr;", "TANDEM_PROBE: proc_r= 0 ",
                     "TANDEM_PROBE: proc_r=5"))
  expect_identical(p$proc_r, "0")
  expect_null(p$sysvlong)
})

test_that("the sas executable is found on PATH without starting a process", {
  local_mocked_bindings(Sys.which = function(...) stop("Sys.which starts a process on Linux"),
                        system = function(...) stop("blocked"), .package = "base")
  d <- tempfile("bin")
  dir.create(d)
  exe <- file.path(d, if (.Platform$OS.type == "windows") "sas.exe" else "sas")
  writeLines("", exe)
  Sys.chmod(exe, "755")
  withr_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = withr_path), add = TRUE)
  Sys.setenv(PATH = paste(d, withr_path, sep = .Platform$path.sep))
  routes <- tandem_sitrep()$sas$routes
  expect_true(routes[[2]]$available)
  expect_equal(routes[[2]]$detail, normalizePath(exe, winslash = "/"))
  Sys.setenv(PATH = "")
  expect_false(tandem_sitrep()$sas$routes[[2]]$available)
})
