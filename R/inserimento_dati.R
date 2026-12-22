# ===========================================================================
#  R/inserimento_dati.R
#  DATA ENTRY page: the measurements of a randomized trial.
#
#    1. from the Excel file of the randomization only the Data sheet is taken
#       (in older files it was called AEX, or MEX in advanced mode: here it
#       becomes Dati); if the file does not have it, it is built from the
#       trial layout in the columns of the template, as the randomization
#       does;
#    2. the sheet is downloaded empty, in Excel or in CSV, to enter the data;
#    3. the same sheet is uploaded with the entered data (Excel, CSV or TXT):
#       the rows are matched by plot number, and replicate, treatment and
#       name must be those of the randomization;
#    4. the complete data are downloaded (Excel or CSV), or again the whole
#       randomization file (Info, Griglia Campo, Matrice Dati...) with the
#       Data sheet filled in.
#
#  Besides the files of the RCBD randomizations, those of the Alpha-Lattice
#  (Dati sheet with the list of plots) and the files with the Data sheet
#  alone, like the one downloaded empty from this page, are read.
#
#  It uses the functions of R/rand_riapri.R (rr_dati_randomizzazione and the
#  others).
# ===========================================================================

# the columns of the Alpha-Lattice plot list that come from the
# randomization
ID_COLONNE_ALPHA <- c("plots", "cols", "block", "replication", "trt", "trt_codes",
                      "trts", "trats", "nome", "name", "Entry_Display", "pos")

# separators and decimals of the CSV files downloaded from the page
ID_SEP_CSV <- c("punto e virgola" = ";", "virgola" = ",", "tabulazione" = "\t")
ID_DEC_CSV <- c("virgola" = ",", "punto" = ".")
# the CSV that Italian Excel opens by itself has the semicolon and the decimal
# comma; the English one the comma and the point
id_sep_proposto <- function() if (lingua_en()) "," else ";"
id_dec_proposto <- function() if (lingua_en()) "." else ","

.id_norm <- function(x) tolower(gsub("\\s+", " ", trimws(as.character(x))))
.id_num <- function(v) suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(v)), fixed = TRUE)))
.id_vuota <- function(v) is.na(v) | (is.character(v) & !nzchar(trimws(v)))
# numbers and texts as they are read: 101, not "1e+02" nor "101.0"
.id_testo <- function(x) {
  if (!is.numeric(x)) return(as.character(x))
  vapply(x, function(v) if (is.na(v)) "NA" else
    format(v, scientific = FALSE, trim = TRUE, drop0trailing = TRUE), character(1))
}

#' Two columns equal value by value: numbers as numbers, names regardless of
#' case and spaces (and with the long names truncated on the grid).
.id_uguali <- function(a, b) {
  an <- .id_num(a); bn <- .id_num(b)
  num <- !is.na(an) & !is.na(bn)
  out <- .rr_compatibili(a, b)
  out[num] <- abs(an[num] - bn[num]) < 1e-9
  out[is.na(out)] <- FALSE
  out
}

#' The sheets of an Excel file (empty if it is not an Excel file or cannot be opened).
id_fogli <- function(path, nome = basename(path)) {
  ext <- tolower(tools::file_ext(nome))
  f <- tryCatch(suppressWarnings(
    if (ext == "xlsx") openxlsx::getSheetNames(path)
    else if (ext == "xls" && requireNamespace("readxl", quietly = TRUE)) readxl::excel_sheets(path)
    else character(0)), error = function(e) character(0))
  as.character(f)
}

#' The sheet to read: the Data sheet (Dati, Data, AEX, MEX) if there is one,
#' otherwise the first.
id_foglio_proposto <- function(fogli) {
  if (!length(fogli)) return(NULL)
  s <- .rr_trova(fogli, RR_FOGLI_SCHEDA)
  if (length(s)) s[1] else fogli[1]
}

#' Reads the trial from the Excel file of the randomization.
#'
#' @param maschera the template file, for the files that do not have the Data
#'   sheet yet (NULL: the default one)
#' @return list with
#'   tipo     "rcbd" (RCBD randomization), "alpha" (Alpha-Lattice) or
#'            "scheda" (a file with the Data sheet alone);
#'   scheda   the Data sheet (data.frame);
#'   foglio   the sheet it was read from ("" if built from the layout);
#'   chiave   the plot number column;
#'   disegno  the columns that come from the randomization (replicate,
#'            treatment, plot number, name);
#'   prova    the name of the trial;
#'   completo TRUE if the file also has the field grid (everything can be
#'            downloaded again with the filled-in sheet);
#'   fogli    the sheets of the file
id_leggi_prova <- function(path, nome = basename(path), maschera = NULL) {
  if (tolower(tools::file_ext(nome)) != "xlsx")
    stop(tr("Serve il file Excel (.xlsx) della randomizzazione."))
  fogli <- id_fogli(path, nome)
  if (!length(fogli)) stop(tr("il file non si apre come cartella Excel (.xlsx)."))
  titolo <- tools::file_path_sans_ext(nome)
  nome_prova <- function(inf) {
    for (v in c(inf$prova, inf$codice)) if (length(v) && !is.na(v[1]) && nzchar(v[1])) return(v[1])
    titolo
  }

  # --- RCBD randomization -----------------------------------------------------
  r <- rr_dati_randomizzazione(path, nome, maschera)
  if (!is.null(r)) {
    sc <- r$dati
    k <- rr_colonne_disegno(names(sc))
    return(list(tipo = "rcbd", scheda = sc,
                foglio = if (isTRUE(r$dal_file)) .rr_trova(fogli, RR_FOGLI_SCHEDA)[1] else "",
                chiave = k[["plot"]], disegno = unname(k[k <= ncol(sc)]),
                prova = nome_prova(r$riapertura$info), completo = TRUE, fogli = fogli))
  }

  # --- Alpha-Lattice: the list of plots ---------------------------------------
  for (f in .rr_trova(fogli, RR_FOGLI_ALPHA)) {
    x <- tryCatch(openxlsx::read.xlsx(path, sheet = f, sep.names = " ", skipEmptyCols = FALSE),
                  error = function(e) NULL)
    if (!is.null(x) && all(c("plots", "block", "replication") %in% names(x))) {
      inf <- tryCatch(rr_info(path, fogli), error = function(e) list())
      return(list(tipo = "alpha", scheda = x, foglio = f, chiave = match("plots", names(x)),
                  disegno = which(names(x) %in% ID_COLONNE_ALPHA),
                  prova = nome_prova(inf),
                  completo = length(.rr_trova(fogli, RR_FOGLI_GRIGLIA)) > 0L, fogli = fogli))
    }
  }

  # --- a file with the Data sheet alone ---------------------------------------
  f <- id_foglio_proposto(fogli)
  x <- tryCatch(openxlsx::read.xlsx(path, sheet = f, sep.names = " ", skipEmptyCols = FALSE),
                error = function(e) NULL)
  ok <- !is.null(x) && !inherits(tryCatch(rr_schema_da_tabella(x), error = function(e) e), "error")
  if (!ok)
    stop(paste(tr("il file non e' una randomizzazione: manca la griglia di campo e non c'e' una"),
               tr("scheda Dati con ripetizione, numero di trattamento e numero di parcella.")))
  k <- rr_colonne_disegno(names(x))
  list(tipo = "scheda", scheda = x, foglio = f, chiave = k[["plot"]],
       disegno = unname(k[k <= ncol(x)]), prova = titolo, completo = FALSE, fogli = fogli)
}

#' The sheet to fill in: the columns of the randomization, with the others
#' (those of the measurements) empty.
id_scheda_vuota <- function(p) {
  d <- p$scheda
  for (j in setdiff(seq_along(d), p$disegno)) d[[j]] <- rep(NA, nrow(d))
  d
}

#' Plots, replicates, treatments and columns of the trial.
id_riepilogo <- function(p) {
  sc <- p$scheda
  col <- function(nomi, altrimenti) {
    k <- match(nomi, names(sc)); k <- k[!is.na(k)]
    if (length(k)) k[1] else altrimenti
  }
  j_rep <- if (p$tipo == "alpha") col("replication", NA_integer_) else 1L
  j_trt <- if (p$tipo == "alpha") col(c("trt", "trt_codes", "trts", "trats"), NA_integer_) else 2L
  quanti <- function(j) if (is.na(j) || j > ncol(sc)) NA_integer_
                        else length(unique(stats::na.omit(sc[[j]])))
  list(parcelle = sum(!is.na(.id_num(sc[[p$chiave]]))), ripetizioni = quanti(j_rep),
       trattamenti = quanti(j_trt), colonne = ncol(sc),
       rilievi = ncol(sc) - length(p$disegno))
}

#' Reads the filled-in sheet: an Excel file (the Data sheet, or the given
#' sheet), CSV or TXT with the given separator and decimals.
id_leggi_compilata <- function(path, nome = basename(path), sep = "auto", dec = "auto",
                               foglio = NULL) {
  ext <- tolower(tools::file_ext(nome))
  if (!ext %in% c("xlsx", "xls", "csv", "txt"))
    stop(sprintf(tr("Formato non gestito: .%s (usare Excel, CSV o TXT)."), ext))
  if (ext %in% c("xlsx", "xls")) {
    fogli <- id_fogli(path, nome)
    if (is.null(foglio) || !foglio %in% fogli) foglio <- id_foglio_proposto(fogli)
    if (is.null(foglio)) stop(tr("il file non si apre come cartella Excel (.xlsx)."))
    return(dati_leggi_tabella(path, nome, foglio = foglio))
  }
  dati_leggi_tabella(path, nome, sep = sep, dec = dec)
}

#' Puts the data of the filled-in sheet into the trial sheet. The rows are
#' matched by plot number; replicate, treatment and name stay those of the
#' randomization (the differences are reported); the columns of the
#' measurements come from the filled-in sheet, and those that the trial sheet
#' does not have are added at the end.
#'
#' @return list with dati (the complete sheet, one row per plot of the
#'   randomization), controlli (table of the checks), ok (TRUE if everything
#'   adds up), parcelle, ritrovate, valori (how many data entered),
#'   differenze
id_unisci <- function(p, comp) {
  sc <- p$scheda
  if (is.null(comp) || !ncol(comp) || !nrow(comp)) stop(tr("La scheda compilata e' vuota."))
  comp <- comp[!Reduce(`&`, lapply(comp, .id_vuota)), , drop = FALSE]
  if (!nrow(comp)) stop(tr("La scheda compilata e' vuota."))
  chiave <- names(sc)[p$chiave]
  p_sc <- .id_num(sc[[p$chiave]])

  # the plot number column: with the same name, otherwise the column whose
  # numbers are those of the plots of the trial
  adatta <- function(j) {
    v <- .id_num(comp[[j]]); v <- v[!is.na(v)]
    length(v) > 0L && mean(v %in% p_sc) >= 0.8
  }
  k0 <- match(.id_norm(chiave), .id_norm(names(comp)))
  kc <- k0
  if (is.na(kc) || !adatta(kc)) {
    cand <- unique(c(if (ncol(comp) >= p$chiave) p$chiave, seq_along(comp)))
    kc <- Filter(adatta, cand)[1]
  }
  if (is.na(kc)) {
    if (!is.na(k0))
      stop(sprintf(paste(tr("I numeri di parcella della scheda compilata (colonna %s) non sono quelli"),
                         tr("della randomizzazione: e' la scheda di un'altra prova?")), names(comp)[k0]))
    stop(sprintf(tr("Nella scheda compilata non trovo la colonna del numero di parcella (%s)."), chiave))
  }

  p_co <- .id_num(comp[[kc]])
  senza_num <- sum(is.na(p_co))
  doppi <- unique(p_co[duplicated(p_co) & !is.na(p_co)])
  k <- match(p_sc, p_co)
  estranee <- unique(p_co[!is.na(p_co) & !p_co %in% p_sc])
  assenti <- p_sc[is.na(k) & !is.na(p_sc)]

  out <- sc
  mappa <- match(.id_norm(names(comp)), .id_norm(names(sc)))
  differenze <- character(0); rilievi <- character(0); nuove <- character(0)
  valori <- 0L
  for (j in seq_along(comp)) {
    if (j == kc) next
    jj <- mappa[j]
    v <- comp[[j]][k]
    if (!is.na(jj) && jj %in% p$disegno) {
      a <- sc[[jj]]
      diversa <- !.id_vuota(v) & !.id_uguali(a, v)
      diversa[is.na(diversa)] <- FALSE
      if (any(diversa))
        differenze <- c(differenze, sprintf(tr("parcella %s, %s: %s invece di %s"),
                                            .id_testo(p_sc[diversa]), names(sc)[jj],
                                            .id_testo(v[diversa]), .id_testo(a[diversa])))
      next
    }
    nome_col <- if (is.na(jj)) names(comp)[j] else names(sc)[jj]
    if (is.na(jj)) nuove <- c(nuove, nome_col)
    out[[nome_col]] <- v
    n <- sum(!.id_vuota(v))
    valori <- valori + n
    if (n) rilievi <- c(rilievi, sprintf("%s (%d)", nome_col, n))
  }

  elenco <- function(x, max = 15L, vuoto = tr("nessuna")) {
    if (!length(x)) return(vuoto)
    s <- paste(utils::head(.id_testo(x), max), collapse = ", ")
    if (length(x) > max) s <- paste0(s, sprintf(tr(" e altre %d"), length(x) - max))
    s
  }
  controlli <- data.frame(
    Controllo = c(tr("Parcelle della randomizzazione"),
                  tr("Parcelle ritrovate nella scheda compilata"),
                  tr("Parcelle che mancano nella scheda compilata"),
                  tr("Parcelle che non sono nella randomizzazione"),
                  tr("Numeri di parcella ripetuti"),
                  tr("Righe senza numero di parcella"),
                  tr("Ripetizione, trattamento o nome diversi dalla randomizzazione"),
                  tr("Colonne con dati (quanti valori)"),
                  tr("Colonne nuove, aggiunte in fondo"),
                  tr("Valori inseriti")),
    Esito = c(length(p_sc), sum(!is.na(k)), elenco(assenti), elenco(estranee),
              elenco(doppi, vuoto = tr("nessuno")),
              senza_num,
              if (length(differenze)) sprintf("%d: %s", length(differenze), elenco(differenze, 5L))
              else tr("nessuna"),
              if (length(rilievi)) paste(rilievi, collapse = ", ") else tr("nessuna"),
              elenco(nuove), valori),
    stringsAsFactors = FALSE)
  names(controlli) <- c(tr("Controllo"), tr("Esito"))
  list(dati = out, controlli = controlli,
       ok = !length(assenti) && !length(estranee) && !length(doppi) && !senza_num &&
         !length(differenze),
       parcelle = length(p_sc), ritrovate = sum(!is.na(k)), valori = valori,
       differenze = differenze, assenti = assenti, estranee = estranee, doppi = doppi)
}

#' The sheet in an Excel file with the Data sheet alone.
id_scrivi_xlsx <- function(d, file) {
  tab_scrivi_xlsx(stats::setNames(list(d), rr_nome_scheda()), file)
}

#' The sheet in CSV, with the chosen separator and decimals.
id_scrivi_csv <- function(d, file, sep = ";", dec = ",") {
  if (identical(sep, dec)) stop(tr("Il separatore delle colonne e quello dei decimali devono essere diversi."))
  tab_scrivi_csv(d, file, sep = sep, dec = dec)
}

#' The whole randomization file with the Data sheet filled in: the other
#' sheets stay as they were, the sheet (AEX or MEX in older files) becomes
#' Dati and stays in its place.
id_scrivi_cartella <- function(origine, d, file, p = NULL) {
  wb <- openxlsx::loadWorkbook(origine)
  fogli <- names(wb)
  via <- unique(c(if (!is.null(p) && nzchar(p$foglio %||% "")) p$foglio,
                  .rr_trova(fogli, RR_FOGLI_SCHEDA)))
  via <- via[via %in% fogli]
  pos <- if (length(via)) min(match(via, fogli)) else length(fogli) + 1L
  for (f in via) openxlsx::removeWorksheet(wb, f)
  nome <- rr_nome_scheda()
  openxlsx::addWorksheet(wb, nome)
  openxlsx::writeData(wb, nome, d)
  if (ncol(d)) {
    openxlsx::addStyle(wb, nome, openxlsx::createStyle(textDecoration = "bold"),
                       rows = 1, cols = seq_len(ncol(d)), gridExpand = TRUE)
    openxlsx::setColWidths(wb, nome, cols = seq_len(ncol(d)), widths = "auto")
  }
  n <- length(names(wb))
  if (pos < n) openxlsx::worksheetOrder(wb) <- append(seq_len(n - 1L), n, after = pos - 1L)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}
