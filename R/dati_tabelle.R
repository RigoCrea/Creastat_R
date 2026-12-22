# ---------------------------------------------------------------------------
#  R/dati_tabelle.R
#    - listing of the data file ("Data file listing" page)
#    - sorting on several keys
#    - reading of Excel (.xlsx, .xls), CSV and TXT tables; for Excel files
#      with several sheets the one to read is chosen (dati_fogli,
#      dati_chiedi_foglio, dati_finestra_fogli)
#    - writing to Excel, CSV and TXT, both of the data file and of any
#      results table
# ---------------------------------------------------------------------------

# --- listing ----------------------------------------------------------------

#' Produces the listing of the data file with the formatting defined in the
#' dictionary (width and decimals of each variable), paginated.
#'
#' @param obj data object
#' @param vars indices of the variables to list
#' @param cases indices of the cases to list
#' @param page_width page width (80 or 132 columns)
#' @param lines_per_page lines per page (0 = no pagination)
dati_prlist <- function(obj, vars = seq_len(nrow(obj$vars)),
                        cases = seq_len(nrow(obj$data)),
                        page_width = 132L, lines_per_page = 60L,
                        case_numbers = TRUE) {
  if (!length(vars) || !length(cases)) return(tr("Nessun dato da elencare."))
  vd <- obj$vars[vars, , drop = FALSE]
  cols <- lapply(seq_along(vars), function(k) {
    v <- vd[k, ]
    dati_format_col(obj$data[[vars[k]]][cases], v)
  })
  w <- vapply(seq_along(vars), function(k)
    max(nchar(cols[[k]]), nchar(vd$name[k])), integer(1))
  hdr <- vapply(seq_along(vars), function(k)
    formatC(substr(vd$name[k], 1, w[k]), width = w[k]), character(1))

  # splits the variables into blocks that fit in the page width
  lead <- if (case_numbers) 7L else 0L
  blocks <- list(); cur <- integer(0); used <- lead
  for (k in seq_along(vars)) {
    need <- w[k] + 1L
    if (length(cur) && used + need > page_width) { blocks[[length(blocks)+1]] <- cur
      cur <- integer(0); used <- lead }
    cur <- c(cur, k); used <- used + need
  }
  if (length(cur)) blocks[[length(blocks)+1]] <- cur

  out <- character(0)
  page <- 0L
  for (b in blocks) {
    head_line <- paste0(if (case_numbers) formatC(tr("Caso"), width = -lead) else "",
                        paste(hdr[b], collapse = " "))
    rule <- strrep("-", nchar(head_line))
    n <- length(cases); i <- 1L
    while (i <= n) {
      page <- page + 1L
      nlin <- if (lines_per_page > 0) max(1L, min(lines_per_page - 6L, n - i + 1L))
              else n - i + 1L
      out <- c(out, "",
               sprintf(tr("LISTATO  %-60s pag. %d"), substr(obj$title, 1, 60), page),
               sprintf("File: %s", ifelse(is.na(obj$path), tr("(memoria)"),
                                          basename(obj$path))),
               "", head_line, rule)
      for (r in seq(i, i + nlin - 1L)) {
        row <- paste(vapply(b, function(k) cols[[k]][r], character(1)), collapse = " ")
        out <- c(out, paste0(if (case_numbers) formatC(cases[r], width = -lead) else "", row))
      }
      i <- i + nlin
      if (lines_per_page <= 0) break
    }
  }
  paste(out, collapse = "\n")
}

#' The listing as a table (for the export to Excel and CSV): the chosen
#' columns, preceded by the case number if requested.
dati_prlist_df <- function(obj, vars, cases, case_numbers = TRUE) {
  d <- dati_as_dataframe(obj, vars, cases)
  if (case_numbers)
    d <- cbind(stats::setNames(data.frame(cases), tr("Caso")), d, stringsAsFactors = FALSE)
  d
}

# --- sorting ----------------------------------------------------------------

#' Sorts the cases of the file on up to 8 keys.
#'
#' @param keys vector of indices (or names) of the key variables
#' @param desc logical vector of the same length: TRUE = descending
dati_sort <- function(obj, keys, desc = rep(FALSE, length(keys))) {
  if (!length(keys)) return(obj)
  args <- list()
  for (i in seq_along(keys)) {
    col <- obj$data[[keys[i]]]
    args[[i]] <- if (isTRUE(desc[i])) -xtfrm(col) else col
  }
  args$na.last <- TRUE
  ord <- do.call(order, args)
  obj$data  <- obj$data[ord, , drop = FALSE]
  obj$flags <- obj$flags[ord]
  rownames(obj$data) <- NULL
  dati_sync(obj)
}

# --- reading ----------------------------------------------------------------

DATI_ESTENSIONI <- c("xlsx", "xls", "csv", "txt")
DATI_PATTERN <- "\\.([Xx][Ll][Ss][Xx]?|[Cc][Ss][Vv]|[Tt][Xx][Tt])$"

#' Separator of a text file: among semicolon, tab and comma, the winner is
#' the one that appears the same number of times (and at least once) on all
#' the first lines. If none fits, the columns are separated by spaces.
.indovina_separatore <- function(righe) {
  righe <- utils::head(righe[nzchar(trimws(righe))], 30)
  if (!length(righe)) return(",")
  for (s in c(";", "\t", ",")) {
    n <- lengths(regmatches(righe, gregexpr(s, righe, fixed = TRUE)))
    if (all(n > 0) && length(unique(n)) == 1L) return(s)
  }
  for (s in c(";", "\t", ",")) {
    n <- lengths(regmatches(righe, gregexpr(s, righe, fixed = TRUE)))
    if (n[1] > 0 && mean(n > 0) >= 0.8) return(s)
  }
  ""
}

#' Decimal separator: the comma only if the column separator is not the
#' comma and the fields contain numbers written as 12,5.
.indovina_decimali <- function(righe, sep) {
  if (identical(sep, ",")) return(".")
  campi <- unlist(strsplit(utils::head(righe, 200),
                           if (identical(sep, "")) "[ \t]+" else sep, fixed = FALSE))
  campi <- trimws(gsub('"', "", campi))
  virgola <- sum(grepl("^-?[0-9]+,[0-9]+$", campi))
  punto   <- sum(grepl("^-?[0-9]+\\.[0-9]+$", campi))
  if (virgola > punto) "," else "."
}

#' A text column that contains only numbers becomes numeric.
.numeri_se_possibile <- function(x, dec = ".") {
  if (!is.character(x)) return(x)
  v <- trimws(x)
  v[v %in% c("", "NA", ".")] <- NA_character_
  if (all(is.na(v))) return(rep(NA_real_, length(x)))
  if (identical(dec, ",")) v <- gsub(",", ".", v, fixed = TRUE)
  n <- suppressWarnings(as.numeric(v))
  if (all(is.na(n) == is.na(v))) n else x
}

#' Reads a table from Excel, CSV or TXT and returns it as a data.frame.
#'
#' @param path path of the file
#' @param nome original name of the file (used to recognise its type when
#'   the path is the temporary one of an upload)
#' @param sep column separator, "auto" to detect it
#' @param dec decimal separator, "auto" to detect it
#' @param rnd the randomization data already read by
#'   rr_dati_randomizzazione, when the caller has them (avoids reading them
#'   again)
dati_leggi_tabella <- function(path, nome = basename(path), sep = "auto",
                               dec = "auto", foglio = 1, rnd = NULL) {
  ext <- tolower(tools::file_ext(nome))
  # the Excel file of a randomization: the trial data are in its AEX/MEX
  # sheet, not in the first sheet (rr_dati_randomizzazione, in
  # R/rand_riapri.R)
  if (is.null(rnd) && ext == "xlsx" && identical(foglio, 1) &&
      exists("rr_dati_randomizzazione", mode = "function"))
    rnd <- rr_dati_randomizzazione(path, nome)
  if (!is.null(rnd)) {
    df <- rnd$dati
  } else if (ext == "xlsx") {
    # sep.names = " " stops openxlsx from turning "variety name" into
    # "variety.name": the variable names must stay those of the file
    df <- openxlsx::read.xlsx(path, sheet = foglio, sep.names = " ")
  } else if (ext == "xls") {
    if (!requireNamespace("readxl", quietly = TRUE))
      stop(tr("Per leggere i file .xls serve il pacchetto readxl; in alternativa salvare il file come .xlsx."))
    df <- as.data.frame(readxl::read_excel(path, sheet = foglio, .name_repair = "minimal"),
                        stringsAsFactors = FALSE)
  } else if (ext %in% c("csv", "txt")) {
    righe <- readLines(path, warn = FALSE, encoding = "UTF-8")
    # the files saved by older Windows programs are not in UTF-8
    if (!all(validUTF8(righe))) righe <- iconv(righe, "latin1", "UTF-8")
    righe <- sub("^﻿", "", righe)
    if (!length(righe) || !any(nzchar(trimws(righe))))
      stop(tr("Il file e' vuoto."))
    if (identical(sep, "auto")) sep <- .indovina_separatore(righe)
    if (identical(dec, "auto")) dec <- .indovina_decimali(righe[-1], sep)
    df <- utils::read.table(text = righe, sep = sep, header = TRUE, dec = dec,
                            stringsAsFactors = FALSE, check.names = FALSE,
                            comment.char = "", quote = "\"", fill = TRUE,
                            na.strings = c("NA", ""), strip.white = TRUE,
                            blank.lines.skip = TRUE)
    for (j in seq_along(df)) df[[j]] <- .numeri_se_possibile(df[[j]], dec)
    return(df)
  } else {
    stop(sprintf(tr("Formato non gestito: .%s (usare Excel, CSV o TXT)."), ext))
  }
  if (is.null(df) || !ncol(df)) stop(tr("Il foglio non contiene dati."))
  for (j in seq_along(df)) df[[j]] <- .numeri_se_possibile(df[[j]], ".")
  df
}

# The dictionary sheet of the files saved by the program: in Italian
# (Dizionario: Nome, Tipo, Larghezza, Decimali) or in English (Dictionary:
# Name, Type, Width, Decimals). Both are read.
DIZ_FOGLI <- c("Dizionario", "Dictionary")
DIZ_COLONNE <- c(Nome = "Name", Tipo = "Type", Larghezza = "Width", Decimali = "Decimals")

#' The dictionary with the Italian headers (the English ones are renamed).
.dizionario_it <- function(dizionario) {
  if (!is.data.frame(dizionario)) return(dizionario)
  k <- match(names(dizionario), DIZ_COLONNE)
  names(dizionario)[!is.na(k)] <- names(DIZ_COLONNE)[k[!is.na(k)]]
  dizionario
}

#' Builds a data object starting from a data.frame.
#' @param dizionario optional: data.frame with Nome, Tipo, Larghezza,
#'   Decimali (the "Dizionario" sheet of the files saved by the program;
#'   also with the English headers)
dati_from_dataframe <- function(df, title = tr("File importato"), dizionario = NULL) {
  if (!ncol(df)) stop(tr("Il file non contiene colonne."))
  names(df) <- ifelse(is.na(names(df)) | !nzchar(names(df)),
                      paste0("V", seq_along(df)), names(df))
  vars <- do.call(rbind, lapply(names(df), function(nm) {
    x <- df[[nm]]
    if (is.numeric(x) || is.logical(x) && all(is.na(x))) {
      dgt <- .guess_decimals(x)
      fin <- x[is.finite(x)]
      mag <- if (length(fin)) nchar(as.character(trunc(max(abs(fin))))) else 1L
      dati_var(nm, "NUMERIC", width = max(6L, mag + dgt + 2L), decimals = dgt)
    } else {
      w <- suppressWarnings(max(c(nchar(as.character(x)), 1L), na.rm = TRUE))
      if (!is.finite(w)) w <- 1L
      dati_var(nm, "TEXT", width = min(w, 30L), decimals = 0L)
    }
  }))
  # the dictionary saved together with the data takes precedence: it keeps
  # the print decimals and the text fields that contain only digits
  dizionario <- .dizionario_it(dizionario)
  if (is.data.frame(dizionario) &&
      all(c("Nome", "Tipo", "Larghezza", "Decimali") %in% names(dizionario))) {
    k <- match(vars$name, dizionario$Nome)
    for (i in which(!is.na(k))) {
      tp <- toupper(as.character(dizionario$Tipo[k[i]]))
      if (tp %in% c("NUMERIC", "TEXT")) vars$type[i] <- tp
      w <- suppressWarnings(as.integer(dizionario$Larghezza[k[i]]))
      d <- suppressWarnings(as.integer(dizionario$Decimali[k[i]]))
      if (!is.na(w)) vars$width[i] <- max(1L, w)
      if (!is.na(d)) vars$decimals[i] <- max(0L, d)
    }
  }
  obj <- dati_new(title = title, vars = vars, ncase = 0L)
  d <- as.data.frame(lapply(seq_along(df), function(j) {
    if (vars$type[j] == "TEXT") {
      v <- df[[j]]
      if (is.numeric(v)) ifelse(is.na(v), NA_character_,
                                format(v, trim = TRUE, scientific = FALSE))
      else as.character(v)
    } else suppressWarnings(as.numeric(df[[j]]))
  }), stringsAsFactors = FALSE, check.names = FALSE)
  names(d) <- make.unique(vars$name)
  obj$data <- d
  obj$flags <- rep(TRUE, nrow(d))
  dati_sync(obj)
}

#' Opens a data file (Excel, CSV or TXT). For the Excel file of a
#' randomization the Data sheet is opened (see dati_leggi_tabella).
#'
#' @param foglio the sheet of the Excel file to read, chosen by the user
#'   when the file has more than one (see dati_chiedi_foglio); NULL for the
#'   first sheet (or the Data sheet of a randomization)
dati_leggi <- function(path, nome = basename(path), sep = "auto", dec = "auto",
                       rnd = NULL, foglio = NULL) {
  df <- dati_leggi_tabella(path, nome, sep = sep, dec = dec, rnd = rnd,
                           foglio = if (is.null(foglio)) 1 else foglio)
  diz <- NULL
  if (tolower(tools::file_ext(nome)) == "xlsx") {
    fogli <- tryCatch(openxlsx::getSheetNames(path), error = function(e) character(0))
    f <- intersect(DIZ_FOGLI, fogli)
    if (length(f))
      diz <- tryCatch(openxlsx::read.xlsx(path, sheet = f[1]),
                      error = function(e) NULL)
  }
  obj <- dati_from_dataframe(df, title = tools::file_path_sans_ext(nome),
                             dizionario = diz)
  obj
}

# --- sheets of the Excel files -----------------------------------------------
# An Excel file can have several sheets, and the data to analyse can be in
# just one of them, not necessarily the first. Before reading it the sheets
# are inspected: if there is more than one, the user is asked which one to
# open, and the one most likely to contain the data is proposed. The question
# is not asked for the program's own files, where the data are known to be:
# the Excel file of a randomization (Data sheet) and the data file saved with
# its Dictionary (first sheet).

# the names of the sheets that usually contain the data, in order of preference
DATI_FOGLI_PREFERITI <- c("Dati", "Data", "AEX", "MEX")

#' The sheets of an Excel file with the size of the table they contain: rows
#' under the header and columns (0 and 0 for an empty sheet).
#'
#' @return data.frame with foglio, righe, colonne; NULL if the file is not
#'   an Excel file or cannot be opened
dati_fogli <- function(path, nome = basename(path)) {
  ext <- tolower(tools::file_ext(nome))
  if (!ext %in% c("xlsx", "xls")) return(NULL)
  if (ext == "xls" && !requireNamespace("readxl", quietly = TRUE)) return(NULL)
  fogli <- tryCatch(suppressWarnings(
    if (ext == "xlsx") openxlsx::getSheetNames(path) else readxl::excel_sheets(path)),
    error = function(e) character(0))
  if (!length(fogli)) return(NULL)
  misura <- function(f) {
    x <- tryCatch(suppressWarnings(suppressMessages(
      if (ext == "xlsx") openxlsx::read.xlsx(path, sheet = f, colNames = FALSE)
      else as.data.frame(readxl::read_excel(path, sheet = f, col_names = FALSE,
                                            .name_repair = "minimal")))),
      error = function(e) NULL)
    if (is.null(x) || !nrow(x) || !ncol(x)) c(0L, 0L)
    else c(nrow(x) - 1L, ncol(x))
  }
  m <- vapply(fogli, misura, integer(2))
  data.frame(foglio = fogli, righe = unname(m[1, ]), colonne = unname(m[2, ]),
             stringsAsFactors = FALSE)
}

#' The sheet to propose: the one called Dati (Data, AEX, MEX) if it contains
#' a table, otherwise the one with the largest table; the first if they are
#' all empty.
dati_foglio_proposto <- function(fogli) {
  if (is.null(fogli) || !nrow(fogli)) return(NULL)
  pieni <- fogli$righe >= 1L & fogli$colonne >= 1L
  k <- match(tolower(DATI_FOGLI_PREFERITI), tolower(fogli$foglio))
  k <- k[!is.na(k)]
  k <- k[pieni[k]]
  if (length(k)) return(fogli$foglio[k[1]])
  if (any(pieni)) return(fogli$foglio[which.max(ifelse(pieni, fogli$righe * fogli$colonne, -1))])
  fogli$foglio[1]
}

#' TRUE when the user must be asked for the sheet of the file: an Excel file
#' with several sheets that is not a file of the program (see above).
#'
#' @param fogli the result of dati_fogli
dati_chiedi_foglio <- function(fogli, path, nome = basename(path)) {
  if (is.null(fogli) || nrow(fogli) < 2L) return(FALSE)
  if (any(tolower(fogli$foglio) %in% tolower(DIZ_FOGLI))) return(FALSE)
  if (exists("rr_e_randomizzazione", mode = "function") && rr_e_randomizzazione(path, nome))
    return(FALSE)
  TRUE
}

#' The files of a list for which the sheet must be asked, ready for
#' dati_finestra_fogli: for each one the position in the list, the name, the
#' sheets and the proposed one.
dati_file_da_chiedere <- function(percorsi, nomi = basename(percorsi)) {
  out <- list()
  for (i in seq_along(percorsi)) {
    f <- dati_fogli(percorsi[i], nomi[i])
    if (dati_chiedi_foglio(f, percorsi[i], nomi[i]))
      out[[length(out) + 1L]] <- list(i = i, nome = nomi[i], fogli = f,
                                      proposto = dati_foglio_proposto(f))
  }
  out
}

#' The dialog where the sheet is chosen for the Excel files that have more
#' than one: for each file the list of sheets with rows and columns, with the
#' proposed one already selected.
#'
#' @param attesa list produced by dati_file_da_chiedere
#' @param ns function of the input names (session$ns inside a module)
#' @param prefisso the choices arrive in input[[paste0(prefisso, k)]], k =
#'   1, 2, ... in the order of `attesa`
#' @param id_ok id of the confirmation button
dati_finestra_fogli <- function(attesa, ns = identity, prefisso = "foglio_",
                                id_ok = "fogli_ok") {
  scelte <- lapply(seq_along(attesa), function(k) {
    a <- attesa[[k]]
    f <- a$fogli
    etichette <- ifelse(f$righe >= 1L,
                        sprintf(tr("%s  (righe: %d, colonne: %d)"), f$foglio, f$righe, f$colonne),
                        sprintf(tr("%s  (vuoto)"), f$foglio))
    radioButtons(ns(paste0(prefisso, k)), a$nome,
                 choices = stats::setNames(f$foglio, etichette), selected = a$proposto)
  })
  modalDialog(
    title = if (length(attesa) == 1L) tr("Il file contiene piu' fogli")
            else tr("Alcuni file contengono piu' fogli"),
    p(tr("Scegliere il foglio con i dati da elaborare. E' gia' scelto quello chiamato "),
      tr("Dati o, se non c'e', quello con la tabella piu' grande.")),
    scelte,
    footer = tagList(modalButton(tr("Annulla")),
                     actionButton(ns(id_ok), tr("Apri il foglio scelto"), class = "btn-success")),
    easyClose = FALSE)
}

#' The choices made in the sheet dialog: one per file of the list, NULL for
#' those that were not asked about.
#'
#' @param n length of the list of files
#' @param attesa the list shown in the dialog
#' @param valore function(k) that returns the k-th choice (the input)
dati_fogli_scelti <- function(n, attesa, valore) {
  scelti <- rep(list(NULL), n)
  for (k in seq_along(attesa)) {
    v <- valore(k)
    # a choice that is not among the sheets of the file counts as no choice
    if (!is.character(v) || length(v) != 1L || !v %in% attesa[[k]]$fogli$foglio)
      v <- attesa[[k]]$proposto
    scelti[[attesa[[k]]$i]] <- v
  }
  scelti
}

.guess_decimals <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  x <- x[is.finite(x)]
  if (!length(x)) return(0L)
  for (d in 0:4) if (all(abs(x - round(x, d)) < 1e-9)) return(as.integer(d))
  4L
}

# --- writing ----------------------------------------------------------------

#' "Clean" data.frame for export (original variable names).
dati_as_dataframe <- function(obj, vars = seq_len(nrow(obj$vars)),
                              cases = seq_len(nrow(obj$data))) {
  d <- obj$data[cases, vars, drop = FALSE]
  names(d) <- obj$vars$name[vars]
  rownames(d) <- NULL
  d
}

#' Writes one or more tables to an Excel file, one sheet per table.
#' @param tabelle data.frame or named list of data.frames
tab_scrivi_xlsx <- function(tabelle, file) {
  if (is.data.frame(tabelle)) tabelle <- tr_nomi(list(Tabella = tabelle))
  wb <- openxlsx::createWorkbook()
  grassetto <- openxlsx::createStyle(textDecoration = "bold")
  usati <- character(0)
  for (i in seq_along(tabelle)) {
    nm <- names(tabelle)[i]
    if (is.null(nm) || !nzchar(nm)) nm <- paste(tr("Foglio"), i)
    # Excel does not accept some characters in sheet names, nor more than 31 letters
    nm <- substr(gsub("[\\[\\]:*?/\\\\]", "-", nm, perl = TRUE), 1, 31)
    while (tolower(nm) %in% tolower(usati)) nm <- paste0(substr(nm, 1, 28), "_", i)
    usati <- c(usati, nm)
    d <- as.data.frame(tabelle[[i]], check.names = FALSE, stringsAsFactors = FALSE)
    openxlsx::addWorksheet(wb, nm)
    openxlsx::writeData(wb, nm, d)
    if (ncol(d)) {
      openxlsx::addStyle(wb, nm, grassetto, rows = 1, cols = seq_len(ncol(d)),
                         gridExpand = TRUE)
      openxlsx::setColWidths(wb, nm, cols = seq_len(ncol(d)), widths = "auto")
    }
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

#' Writes a table in CSV (UTF-8).
tab_scrivi_csv <- function(df, file, sep = ",", dec = ".") {
  utils::write.table(df, file, sep = sep, dec = dec, row.names = FALSE, na = "",
                     qmethod = "double", fileEncoding = "UTF-8")
  invisible(file)
}

#' Writes a table in TXT: tab-separated columns, UTF-8, first row with the
#' names. It opens with any editor and can be imported again from FILES.
tab_scrivi_txt <- function(df, file, dec = ".") {
  utils::write.table(df, file, sep = "\t", dec = dec, row.names = FALSE, na = "",
                     quote = FALSE, fileEncoding = "UTF-8")
  invisible(file)
}

#' Several tables in the same TXT file, one below the other with their title.
tab_scrivi_txt_multi <- function(tabelle, file) {
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  for (i in seq_along(tabelle)) {
    nm <- names(tabelle)[i]
    if (i > 1) writeLines("", con)
    if (!is.null(nm) && nzchar(nm)) writeLines(c(paste0("### ", nm), ""), con)
    d <- as.data.frame(tabelle[[i]], check.names = FALSE, stringsAsFactors = FALSE)
    utils::write.table(d, con, sep = "\t", row.names = FALSE, na = "", quote = FALSE)
  }
  invisible(file)
}

#' Several tables in the same CSV file, separated by a row with the title.
tab_scrivi_csv_multi <- function(tabelle, file, sep = ",", dec = ".") {
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  for (i in seq_along(tabelle)) {
    nm <- names(tabelle)[i]
    if (i > 1) writeLines("", con)
    if (!is.null(nm) && nzchar(nm)) writeLines(nm, con)
    d <- as.data.frame(tabelle[[i]], check.names = FALSE, stringsAsFactors = FALSE)
    utils::write.table(d, con, sep = sep, dec = dec, row.names = FALSE, na = "",
                       qmethod = "double")
  }
  invisible(file)
}

#' Writes the data file in Excel: one sheet with the data, one with the
#' dictionary of the variables and one with the general information.
#' Reopened from FILES, the dictionary restores types and decimals.
dati_scrivi_xlsx <- function(obj, path, vars = seq_len(nrow(obj$vars)),
                             cases = seq_len(nrow(obj$data))) {
  dict <- tr_nomi(data.frame(
    N = vars, Nome = obj$vars$name[vars], Tipo = obj$vars$type[vars],
    Larghezza = obj$vars$width[vars], Decimali = obj$vars$decimals[vars],
    stringsAsFactors = FALSE))
  info <- tr_nomi(data.frame(
    Voce = c(tr("Titolo"), tr("Casi"), tr("Variabili"), tr("Salvato il")),
    Valore = c(obj$title, length(cases), length(vars), format(Sys.time(), "%d/%m/%Y %H:%M")),
    stringsAsFactors = FALSE))
  tab_scrivi_xlsx(tr_nomi(list(Dati = dati_as_dataframe(obj, vars, cases),
                               Dizionario = dict, Info = info)), path)
}

#' Writes the data file in CSV.
dati_scrivi_csv <- function(obj, path, vars = seq_len(nrow(obj$vars)),
                            cases = seq_len(nrow(obj$data)),
                            sep = ",", dec = ".")
  tab_scrivi_csv(dati_as_dataframe(obj, vars, cases), path, sep = sep, dec = dec)

#' Writes the data file in TXT (tab-separated).
dati_scrivi_txt <- function(obj, path, vars = seq_len(nrow(obj$vars)),
                            cases = seq_len(nrow(obj$data)), dec = ".")
  tab_scrivi_txt(dati_as_dataframe(obj, vars, cases), path, dec = dec)

#' Writes the data file in the format given by the extension.
dati_scrivi <- function(obj, path, ...) {
  switch(tolower(tools::file_ext(path)),
         xlsx = dati_scrivi_xlsx(obj, path, ...),
         csv  = dati_scrivi_csv(obj, path, ...),
         txt  = dati_scrivi_txt(obj, path, ...),
         stop(tr("Formato di salvataggio non gestito: usare .xlsx, .csv o .txt")))
}
