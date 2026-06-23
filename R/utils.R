# Internal utilities ------------------------------------------------------

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

.bm_abort <- function(...) {
  stop(paste0(..., collapse = ""), call. = FALSE)
}

.bm_warn <- function(...) {
  warning(paste0(..., collapse = ""), call. = FALSE)
}

.bm_inform <- function(...) {
  message(paste0(..., collapse = ""))
}

.bm_require <- function(package, feature = NULL) {
  if (!requireNamespace(package, quietly = TRUE)) {
    suffix <- if (is.null(feature)) "" else paste0(" for ", feature)
    .bm_abort(
      "Package '", package, "' is required", suffix,
      ". Install it with install.packages('", package, "')."
    )
  }
  invisible(TRUE)
}

.bm_scalar_character <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x)) {
    .bm_abort("'", name, "' must be one non-empty character string.")
  }
  x
}

.bm_scalar_numeric <- function(x, name, lower = -Inf, strict = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x)) {
    .bm_abort("'", name, "' must be one finite numeric value.")
  }
  valid <- if (strict) x > lower else x >= lower
  if (!valid) {
    op <- if (strict) ">" else ">="
    .bm_abort("'", name, "' must be ", op, " ", format(lower), ".")
  }
  x
}

.bm_hash_object <- function(x) {
  digest::digest(serialize(x, connection = NULL, version = 3), algo = "sha256")
}

.bm_hash_data <- function(data) {
  .bm_hash_object(data)
}

.bm_hash_file <- function(path) {
  if (!file.exists(path)) .bm_abort("File does not exist: ", path)
  digest::digest(file = path, algo = "sha256")
}

.bm_now <- function() {
  format(Sys.time(), tz = "UTC", usetz = TRUE, format = "%Y-%m-%dT%H:%M:%SZ")
}

.bm_safe_name <- function(x) {
  x <- gsub("[^A-Za-z0-9_-]+", "-", x)
  x <- gsub("-+", "-", x)
  x <- gsub("(^-|-$)", "", x)
  if (!nzchar(x)) "bayesmentor-model" else x
}

.bm_format_number <- function(x) {
  if (!is.finite(x)) .bm_abort("Stan prior parameters must be finite.")
  format(x, scientific = FALSE, trim = TRUE, digits = 16)
}

.bm_logit <- function(p) {
  p <- pmin(pmax(p, 1e-8), 1 - 1e-8)
  log(p / (1 - p))
}

.bm_inv_logit <- function(x) {
  stats::plogis(x)
}

.bm_is_binary <- function(x) {
  x <- unique(x[!is.na(x)])
  length(x) <= 2L && all(x %in% c(0, 1, FALSE, TRUE))
}

.bm_is_count <- function(x) {
  is.numeric(x) && all(is.finite(x)) && all(x >= 0) && all(abs(x - round(x)) < 1e-8)
}

.bm_capture_session <- function() {
  list(
    timestamp_utc = .bm_now(),
    R = R.version.string,
    platform = R.version$platform,
    packages = utils::sessionInfo()$otherPkgs %||% list()
  )
}

.bm_as_lines <- function(x) {
  paste(capture.output(x), collapse = "\n")
}

.bm_write_text <- function(path, lines) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(lines), con = path, useBytes = TRUE)
  normalizePath(path, winslash = "/", mustWork = FALSE)
}

.bm_check_data_frame <- function(data) {
  if (!is.data.frame(data)) .bm_abort("'data' must be a data.frame.")
  if (nrow(data) < 2L) .bm_abort("'data' must contain at least two rows.")
  invisible(TRUE)
}

.bm_make_fit_dir <- function(model_name, output_dir = NULL) {
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  path <- output_dir %||% file.path(
    getwd(), "bayesmentor-fits", paste0(.bm_safe_name(model_name), "_", stamp)
  )
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

.bm_as_json_safe <- function(x) {
  if (inherits(x, "formula")) return(paste(deparse(x), collapse = " "))
  if (is.list(x)) return(lapply(x, .bm_as_json_safe))
  x
}
