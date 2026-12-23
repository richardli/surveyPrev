# Regression test for richardli/surveyPrev#6:
# Ensure clusterModel() documentation examples supply required arguments
# (including by.adm) to adminInfo() and use valid indicator names.

find_pkg_root <- function() {
  candidates <- c(".", "..", "../..")
  for (cand in candidates) {
    if (file.exists(file.path(cand, "R", "admininfo.R"))) {
      return(cand)
    }
  }
  stop("Could not locate package root containing R/admininfo.R from: ", getwd())
}

extract_roxy_examples <- function(file_path) {
  roxy_lines <- readLines(file_path, warn = FALSE)
  ex_start <- grep("^#'\\s*@examples\\b", roxy_lines)[1L]
  if (is.na(ex_start)) {
    stop("Could not locate @examples tag in ", file_path)
  }
  after_start <- seq_along(roxy_lines) > ex_start
  end_candidates <- which(after_start & (!grepl("^#'", roxy_lines) | grepl("^#'\\s*@", roxy_lines)))
  if (length(end_candidates) == 0L) {
    stop("Could not locate end of @examples block in ", file_path)
  }
  ex_end <- end_candidates[1L]
  if (ex_end <= ex_start + 1L) {
    stop("Empty @examples block in ", file_path)
  }
  lines <- sub("^#'\\s?", "", roxy_lines[(ex_start + 1L):(ex_end - 1L)])
  non_empty <- which(nzchar(trimws(lines)))
  if (length(non_empty) >= 2L &&
      grepl("^\\\\dontrun\\{$", trimws(lines[non_empty[1L]])) &&
      grepl("^\\}$", trimws(lines[non_empty[length(non_empty)]]))) {
    lines <- lines[-c(non_empty[1L], non_empty[length(non_empty)])]
  }
  lines
}

if (requireNamespace("surveyPrev", quietly = TRUE)) {
  fn_map <- list(
    adminInfo = surveyPrev::adminInfo,
    getDHSdata = surveyPrev::getDHSdata,
    getDHSindicator = surveyPrev::getDHSindicator
  )
  rd <- tools::Rd_db("surveyPrev")[["clusterModel.Rd"]]
  source_example_lines <- NULL
} else {
  pkg_root <- find_pkg_root()
  env <- new.env(parent = baseenv())
  sys.source(file.path(pkg_root, "R", "admininfo.R"), envir = env)
  sys.source(file.path(pkg_root, "R", "getDHSdata.R"), envir = env)
  sys.source(file.path(pkg_root, "R", "getDHSindicator.R"), envir = env)
  fn_map <- list(
    adminInfo = env$adminInfo,
    getDHSdata = env$getDHSdata,
    getDHSindicator = env$getDHSindicator
  )
  rd <- tools::parse_Rd(file.path(pkg_root, "man", "clusterModel.Rd"))
  source_example_lines <- extract_roxy_examples(file.path(pkg_root, "R", "clusterModel.R"))
}

extract_calls <- function(expr, fn_name) {
  found <- list()
  walk <- function(node) {
    if (is.call(node) && identical(node[[1L]], as.name(fn_name))) {
      found[[length(found) + 1L]] <<- node
    }
    if (is.recursive(node)) {
      for (i in seq_along(node)) walk(node[[i]])
    }
  }
  walk(expr)
  found
}

check_admin_info_calls <- function(exprs, origin_label) {
  admin_info_fn <- fn_map$adminInfo
  calls <- extract_calls(exprs, "adminInfo")
  if (length(calls) == 0L) {
    stop("Expected at least one adminInfo() call in ", origin_label)
  }
  fmls <- formals(admin_info_fn)
  required_args <- names(fmls)[vapply(
    fmls,
    function(val) is.symbol(val) && identical(as.character(val), ""),
    logical(1)
  )]
  for (cl in calls) {
    matched <- match.call(admin_info_fn, cl)
    missing_args <- setdiff(required_args, names(matched)[-1L])
    if (length(missing_args) > 0L) {
      stop(
        "Missing required argument(s) in adminInfo() call in ",
        origin_label, ": ", paste(missing_args, collapse = ", ")
      )
    }
    if (identical(matched$poly.adm, as.name("ZambiaAdm1")) && identical(matched$admin, 1)) {
      stopifnot(identical(matched$by.adm, "NAME_1"))
    }
  }
}

check_indicator_calls <- function(exprs, origin_label) {
  for (fn in c("getDHSdata", "getDHSindicator")) {
    fn_obj <- fn_map[[fn]]
    for (cl in extract_calls(exprs, fn)) {
      matched <- match.call(fn_obj, cl)
      ind <- matched$indicator
      if (is.character(ind) && identical(ind, "ancvisit4")) {
        stop("Invalid indicator 'ancvisit4' in ", fn, "() call in ", origin_label)
      }
    }
  }
}

rd_examples <- Filter(function(x) identical(attr(x, "Rd_tag"), "\\examples"), rd)
if (length(rd_examples) != 1L) {
  stop("Expected exactly one \\examples section in clusterModel.Rd")
}
rd_exprs <- parse(text = paste(unlist(rd_examples[[1L]]), collapse = ""))
check_admin_info_calls(rd_exprs, "man/clusterModel.Rd")
check_indicator_calls(rd_exprs, "man/clusterModel.Rd")

if (!is.null(source_example_lines)) {
  roxy_exprs <- parse(text = paste(source_example_lines, collapse = "\n"))
  check_admin_info_calls(roxy_exprs, "R/clusterModel.R")
  check_indicator_calls(roxy_exprs, "R/clusterModel.R")
}
