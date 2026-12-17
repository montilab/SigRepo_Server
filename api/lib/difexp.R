# RDS file lifecycle for differential-expression payloads, backing
# /store_difexp, /get_difexp, /delete_difexp.

difexp_file_path <- function(difexp_dir, signature_hashkey) {
  base::file.path(difexp_dir, base::paste0(signature_hashkey, ".RDS"))
}

save_difexp_rds <- function(difexp_dir, signature_hashkey, difexp_obj) {
  if (!base::is.data.frame(difexp_obj)) {
    return(FALSE)
  }

  base::saveRDS(difexp_obj, file = difexp_file_path(difexp_dir, signature_hashkey))
  TRUE
}

load_difexp_rds <- function(difexp_dir, signature_hashkey) {
  difexp_file <- difexp_file_path(difexp_dir, signature_hashkey)

  if (!base::file.exists(difexp_file)) {
    return(NULL)
  }

  base::readRDS(difexp_file)
}

delete_difexp_rds <- function(difexp_dir, signature_hashkey) {
  difexp_file <- difexp_file_path(difexp_dir, signature_hashkey)

  if (base::file.exists(difexp_file)) {
    base::unlink(difexp_file)
  }

  invisible(TRUE)
}

# jsonlite::toJSON() defaults to digits = 4, which rounds scores and turns
# small p-values into 0; digits = NA keeps full precision.
difexp_to_json <- function(difexp) {
  jsonlite::toJSON(difexp, pretty = TRUE, digits = NA)
}

# The formats /get_difexp answers in. "legacy" is the original response: the
# row-oriented JSON above, which plumber's default serializer then wraps as a
# JSON string literal, so clients decode it twice. Installed clients up to
# SigRepo 1.2.0 rely on that, so it stays the default. "columns" is the table
# once, column-oriented and not pretty-printed: about a third of the size and
# four times faster to parse (#174, montilab/SigRepo#261).
difexp_formats <- c("legacy", "columns")

# NA when `format` is not one of difexp_formats; a missing or empty value is
# the default, "legacy".
resolve_difexp_format <- function(format) {
  if (base::missing(format) || base::length(format) == 0 || base::is.na(format[1]) || base::trimws(format[1]) == "") {
    return("legacy")
  }
  format <- base::tolower(base::trimws(format[1]))
  if (format %in% difexp_formats) format else NA_character_
}

# Same values and precision as difexp_to_json(); only the shape and the
# whitespace differ.
difexp_to_column_json <- function(difexp) {
  jsonlite::toJSON(difexp, dataframe = "columns", digits = NA, na = "null")
}
