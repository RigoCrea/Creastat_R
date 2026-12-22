# ---------------------------------------------------------------------------
#  R/dati_io.R - The program's active data file
#
#  The file opened from FILES lives in memory as a table accompanied by a
#  dictionary of the variables:
#     name      variable name (column header)
#     type      "NUMERIC" or "TEXT"
#     width     print width in the listings
#     decimals  print decimals
#  The data are read and written in Excel, CSV and TXT (R/dati_tabelle.R).
# ---------------------------------------------------------------------------

#' Definition of a variable.
dati_var <- function(name, type = c("NUMERIC", "TEXT"), width = 6L, decimals = 0L) {
  type <- match.arg(type)
  data.frame(name = name, type = type, width = as.integer(width),
             decimals = as.integer(decimals), stringsAsFactors = FALSE)
}

#' Creates an empty file. The proposed columns are those of a variety trial.
dati_new <- function(title = tr("Nuovo file"), vars = NULL, ncase = 0L) {
  if (is.null(vars))
    vars <- do.call(rbind, list(
      dati_var(tr("Ripetizione"), "NUMERIC", 6L, 0L),
      dati_var(tr("Trattamento"), "NUMERIC", 6L, 0L),
      dati_var(tr("Parcella"), "NUMERIC", 6L, 0L),
      dati_var(tr("Genotipo"), "TEXT", 15L, 0L)))
  dfr <- as.data.frame(setNames(lapply(seq_len(nrow(vars)), function(v)
    if (vars$type[v] == "TEXT") rep(NA_character_, ncase) else rep(NA_real_, ncase)),
    make.unique(vars$name)), stringsAsFactors = FALSE, check.names = FALSE)
  structure(list(title = title, vars = vars, data = dfr,
                 flags = rep(TRUE, ncase), path = NA_character_),
            class = "dati")
}

#' Realigns dictionary, data and flags after a change.
dati_sync <- function(obj) {
  if (length(obj$flags) != nrow(obj$data)) obj$flags <- rep(TRUE, nrow(obj$data))
  names(obj$data) <- make.unique(obj$vars$name)
  obj
}

#' Adds a variable at the end.
dati_add_var <- function(obj, name, type = "NUMERIC", width = 6L, decimals = 0L,
                         values = NULL) {
  name <- trimws(as.character(name))
  if (!nzchar(name)) stop(tr("Indicare il nome della nuova variabile."))
  obj$vars <- rbind(obj$vars, dati_var(name, type, width, decimals))
  n <- nrow(obj$data)
  col <- if (type == "TEXT") rep(NA_character_, n) else rep(NA_real_, n)
  if (!is.null(values)) col[seq_along(values)] <- values
  obj$data[[ncol(obj$data) + 1L]] <- col
  dati_sync(obj)
}

#' Deletes a variable.
dati_drop_var <- function(obj, idx) {
  obj$vars <- obj$vars[-idx, , drop = FALSE]
  obj$data <- obj$data[, -idx, drop = FALSE]
  dati_sync(obj)
}

#' Adds empty cases at the end.
dati_add_cases <- function(obj, n) {
  if (n <= 0) return(obj)
  blank <- obj$data[rep(NA_integer_, n), , drop = FALSE]
  for (j in seq_along(blank))
    blank[[j]] <- if (is.character(obj$data[[j]])) NA_character_ else NA_real_
  rownames(blank) <- NULL
  obj$data <- rbind(obj$data, blank)
  obj$flags <- c(obj$flags, rep(TRUE, n))
  dati_sync(obj)
}

#' Formats a column according to the width and decimals of the variable.
dati_format_col <- function(values, var) {
  w <- max(var$width, nchar(var$name), 1L)
  if (var$type == "TEXT") {
    formatC(ifelse(is.na(values), "", values), width = -w, flag = "-")
  } else {
    txt <- ifelse(is.na(values), "", formatC(values, format = "f",
                                             digits = var$decimals))
    formatC(txt, width = w)
  }
}

#' Text summary of the file (FILES panel).
dati_info <- function(obj) {
  num <- sum(obj$vars$type == "NUMERIC")
  paste0(
    tr("Titolo       : "), obj$title, "\n",
    "File         : ", ifelse(is.na(obj$path), tr("(non salvato)"), obj$path), "\n",
    sprintf(tr("%d casi   %d variabili (%d numeriche, %d di testo)\n"),
            nrow(obj$data), nrow(obj$vars), num, nrow(obj$vars) - num))
}
