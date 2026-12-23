# One column mapper shared by every importer. A preset (YAML in
# inst/import_presets/) lists, for each column sapfluxr expects, the header
# patterns that identify it in a logger's file; a user can override any of it
# with a `col_map`. Design: knowledge_docs/function_reasoning/20261130_rebuild_04_import_history_docs.md

#' List the available presets
#'
#' Shows the file formats sapfluxr can read without column mapping
#' (`"import"`), and the probe and tree settings that can be given to
#' [sapflow()] by name. A preset's file is also a starting point for your own:
#' copy it, change the values and give its path instead of the name.
#'
#' @param type Which presets: `"import"`, `"probe"` or `"tree"`.
#' @return A tibble with `name`, `description` and `file`.
#' @seealso [sapflow()], [load_probe()], [load_tree()]
#' @export
#'
#' @examples
#' list_presets("probe")
#' list_presets("import")
list_presets <- function(type = c("import", "probe", "tree")) {
  type <- match.arg(type)

  if (type == "import") {
    dir <- system.file("import_presets", package = "sapfluxr")
    files <- if (nzchar(dir)) list.files(dir, pattern = "\\.ya?ml$", full.names = TRUE) else character()
    names_out <- sub("\\.ya?ml$", "", basename(files))
    descriptions <- vapply(files, function(f) {
      as.character(yaml::read_yaml(f)$description %||% "")
    }, character(1))
  } else {
    dir <- system.file("configurations", package = "sapfluxr")
    prefix <- paste0(type, "_")
    files <- list.files(dir, pattern = paste0("^", prefix, ".*\\.yaml$"),
                        full.names = TRUE)
    names_out <- sub("\\.yaml$", "", sub(prefix, "", basename(files), fixed = TRUE))
    descriptions <- vapply(files, function(f) {
      values <- yaml::read_yaml(f)
      values$description %||% values$probe$description %||% ""
    }, character(1))
  }

  tibble::tibble(name = names_out, description = unname(descriptions),
                 file = files)
}

#' Read and check an import preset
#'
#' @param preset Name of a preset in `inst/import_presets`, or the path of a
#'   preset YAML file.
#' @return List of class `sapfluxr_preset`.
#' @keywords internal
#' @noRd
load_import_preset <- function(preset) {
  if (!is.character(preset) || length(preset) != 1) {
    stop("`preset` must be a preset name or the path of a YAML file.",
         call. = FALSE)
  }
  path <- preset
  if (!file.exists(path)) {
    path <- system.file("import_presets", paste0(preset, ".yaml"),
                        package = "sapfluxr")
    if (!nzchar(path)) {
      available <- list_presets("import")$name
      stop("Unknown import preset '", preset, "'. Available: ",
           paste(available, collapse = ", "), ".", call. = FALSE)
    }
  }

  spec <- yaml::read_yaml(path)
  problems <- character()
  for (field in c("name", "reader", "columns")) {
    if (is.null(spec[[field]])) problems <- c(problems, paste0("missing `", field, "`"))
  }
  readers <- c("heat_pulse", "velocity", "weather", "series")
  if (!is.null(spec$reader) && !spec$reader %in% readers) {
    problems <- c(problems, paste0("`reader` must be one of ",
                                   paste(readers, collapse = ", ")))
  }
  columns <- spec$columns
  if (!is.null(columns) &&
      (!is.list(columns) || is.null(names(columns)) ||
       !all(vapply(columns, is.character, logical(1))))) {
    problems <- c(problems, "`columns` must map each target name to header patterns")
  }
  if (length(problems) > 0) {
    stop("Invalid import preset '", basename(path), "':\n", bullets(problems),
         call. = FALSE)
  }

  spec$file <- path
  structure(spec, class = "sapfluxr_preset")
}

#' Normalise column names for matching
#'
#' Trims, lower-cases, transliterates to ASCII (so a degree sign or a
#' mis-encoded character can't break a match) and collapses whitespace.
#'
#' @param x Character vector of column names.
#' @return Character vector.
#' @keywords internal
#' @noRd
normalise_header <- function(x) {
  x <- gsub("\ufeff", "", enc2utf8(x), fixed = TRUE)
  ascii <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  ascii[is.na(ascii)] <- iconv(x[is.na(ascii)], from = "latin1",
                               to = "ASCII//TRANSLIT", sub = "")
  ascii[is.na(ascii)] <- ""
  gsub("\\s+", " ", tolower(trimws(ascii)))
}

#' Find the file columns that match each expected column
#'
#' @param header The file's column names, as read.
#' @param patterns Named list: expected column name -> regular expressions
#'   matched against the normalised header.
#' @param ignore Regular expressions for columns that must never be used, for
#'   example a logger's own corrected outputs.
#' @return Named character vector: expected column -> the file's original
#'   column name, `NA` where nothing matched. Each file column is used at
#'   most once; earlier targets win.
#' @keywords internal
#' @noRd
detect_columns <- function(header, patterns, ignore = character()) {
  normalised <- normalise_header(header)
  available <- rep(TRUE, length(header))
  for (rx in ignore) {
    available <- available & !grepl(rx, normalised, perl = TRUE)
  }

  result <- rep(NA_character_, length(patterns))
  names(result) <- names(patterns)
  for (target in names(patterns)) {
    hit <- rep(FALSE, length(header))
    for (rx in patterns[[target]]) {
      hit <- hit | grepl(rx, normalised, perl = TRUE)
    }
    hit <- which(hit & available)
    if (length(hit) > 0) {
      result[[target]] <- header[hit[1]]
      available[hit[1]] <- FALSE
    }
  }
  result
}

#' Rename a file's columns to the names sapfluxr expects
#'
#' @param data Data frame as read from the file.
#' @param col_map Named character vector: expected column -> file column.
#'   `NA` entries are ignored.
#' @param required Expected columns that must be mapped.
#' @param keep_unmapped Keep file columns that were not mapped.
#' @return `data` with mapped columns renamed (in `col_map` order) and the
#'   mapping stored in attribute `column_mapping`.
#' @keywords internal
#' @noRd
map_columns <- function(data, col_map, required = character(),
                        keep_unmapped = FALSE) {
  if (!is.character(col_map) || is.null(names(col_map))) {
    stop("`col_map` must be a named character vector: expected column = ",
         "file column.", call. = FALSE)
  }
  col_map <- col_map[!is.na(col_map)]

  not_found <- setdiff(unname(col_map), names(data))
  if (length(not_found) > 0) {
    stop("Column(s) not found in the file: ", paste(not_found, collapse = ", "),
         ".", call. = FALSE)
  }
  unmapped <- setdiff(required, names(col_map))
  if (length(unmapped) > 0) {
    stop("Required column(s) not mapped: ", paste(unmapped, collapse = ", "),
         ".", call. = FALSE)
  }

  result <- data[unname(col_map)]
  names(result) <- names(col_map)
  if (keep_unmapped) {
    rest <- data[setdiff(names(data), unname(col_map))]
    result <- cbind(result, rest)
  }
  attr(result, "column_mapping") <- col_map
  result
}
