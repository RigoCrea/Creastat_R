# ===========================================================================
#  tests/collaudo_inserimento.R
#  Check of the DATA ENTRY page (R/inserimento_dati.R):
#
#    - from the Excel file of the randomization only the Data sheet is read,
#      also when it is still called MEX or AEX (it becomes Dati) and when it
#      is missing;
#    - the empty sheet is downloaded in Excel and in CSV, with the chosen
#      separator and decimals;
#    - the filled-in sheet (Excel, CSV, TXT, also inside the whole
#      randomization file and with the rows in another order) is matched
#      plot by plot;
#    - the differences from the randomization are reported;
#    - the complete data are downloaded in Excel and in CSV;
#    - the whole randomization file is downloaded again with the filled-in
#      sheet, with the other sheets identical, and reopens as before;
#    - the complete sheet becomes the active file;
#    - Alpha-Lattice and files with the sheet alone.
#
#  Usage:   Rscript tests/collaudo_inserimento.R  <program folder> [it|en]
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
LINGUA <- if (length(args) >= 2L) args[2] else "it"
suppressMessages(library(shiny))
# the chosen language, without touching the program's language file
options(creastat.lingua = LINGUA, creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-76s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
TMP <- file.path(tempdir(), "collaudo_inserimento"); dir.create(TMP, showWarnings = FALSE)
carica <- function(p, nome = basename(p))
  data.frame(name = nome, size = file.size(p), type = "", datapath = p,
             stringsAsFactors = FALSE)
S <- new.env()
SCHEDA <- e$rr_nome_scheda()
foglio <- function(file, nome)
  openxlsx::read.xlsx(file, sheet = nome, colNames = FALSE, skipEmptyRows = FALSE,
                      skipEmptyCols = FALSE)
scheda_di <- function(file, nome = SCHEDA)
  openxlsx::read.xlsx(file, sheet = nome, sep.names = " ", skipEmptyCols = FALSE)
stesso_foglio <- function(a, b, fa, fb = fa) {
  x <- foglio(a, fa); y <- foglio(b, fb)
  identical(dim(x), dim(y)) &&
    identical(unname(lapply(x, as.character)), unname(lapply(y, as.character)))
}

# --------- the starting randomization: RCBD, 12 treatments x 3 replicates ---
nomi12 <- c("ESEMPIO", "Nazionale orzo zootecnia distico", "KWS TONIC", "12345",
            "XX PROVA", "XYZ CAMPO", "SY 218-1 (ibrido)", "Atomo", "Quench",
            "Linea 17/4 selezione Fiorenzuola", "BORDO", "BORDO")
f_nomi <- file.path(TMP, "ORZO27.txt"); writeLines(nomi12, f_nomi)
X <- file.path(TMP, "Orzo 2027.xlsx")
testServer(e$server, {
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_nomi),
                    nomProva1 = "Orzo 2027", valutazione1 = "2026/27", codice1 = "ORZO27",
                    larghezza1 = 4, ripetizioni1 = 3, trattamenti1 = 12,
                    numeroIniziale1 = 101, rc_metodo = "sezioni", rc_sezioni = 0,
                    rc_inverti_macchina = FALSE, genera1 = 1)
  file.copy(output$downloadExcel1, X, overwrite = TRUE)
})
FOGLI <- openxlsx::getSheetNames(X)
prova("randomizzazione di partenza con la scheda Dati", SCHEDA %in% FOGLI)

# the columns to fill: the first three of the measurements and the last one (the notes)
vuota0 <- scheda_di(X)
DISEGNO <- unname(e$rr_colonne_disegno(names(vuota0)))
RILIEVI <- setdiff(seq_along(vuota0), c(DISEGNO, 4L))
PIENE <- c(utils::head(RILIEVI, 3L), utils::tail(RILIEVI, 1L))
riempi <- function(d) {
  set.seed(3)
  n <- nrow(d)
  d[[PIENE[1]]] <- round(runif(n, 4, 9), 2)
  d[[PIENE[2]]] <- round(runif(n, 50, 120), 1)
  d[[PIENE[3]]] <- sample(0:9, n, replace = TRUE)
  d[[PIENE[4]]] <- ifelse(seq_len(n) %% 5 == 0, "allettata", NA)
  d
}
piena <- riempi(vuota0)
ATTESI <- sum(!is.na(piena[PIENE]))
#' The values of the complete sheet are those entered, plot by plot.
stessi_valori <- function(d, rif = piena) {
  k <- match(rif[[3]], d[[3]])
  !anyNA(k) && all(vapply(PIENE, function(j) {
    a <- rif[[j]]; b <- d[[names(rif)[j]]][k]
    if (is.numeric(a)) isTRUE(all.equal(a, suppressWarnings(as.numeric(b))))
    else identical(as.character(a), as.character(b))
  }, logical(1)))
}

# --- the filled-in files ------------------------------------------------------
f_xlsx <- file.path(TMP, "compilata.xlsx")                    # rows in another order
set.seed(9); e$tab_scrivi_xlsx(stats::setNames(list(piena[sample(nrow(piena)), ]), SCHEDA), f_xlsx)
f_csv <- file.path(TMP, "compilata.csv")                      # semicolon, comma
e$tab_scrivi_csv(piena, f_csv, sep = ";", dec = ",")
f_txt <- file.path(TMP, "compilata.txt")                      # tab, point
e$tab_scrivi_txt(piena, f_txt, dec = ".")
f_tutto <- file.path(TMP, "tutto_compilato.xlsx")              # inside the whole file
wb <- openxlsx::loadWorkbook(X)
openxlsx::writeData(wb, SCHEDA, piena)
openxlsx::saveWorkbook(wb, f_tutto, overwrite = TRUE)
# errors: a changed name, two plots removed, one too many, one repeated
sbagliata <- piena
sbagliata[[DISEGNO[4]]][5] <- "NOME SBAGLIATO"
sbagliata <- sbagliata[-c(10, 11), ]
extra <- sbagliata[1, ]; extra[[3]] <- 999
sbagliata <- rbind(sbagliata, extra, sbagliata[2, ])
f_sbagliata <- file.path(TMP, "sbagliata.xlsx")
e$tab_scrivi_xlsx(stats::setNames(list(sbagliata), SCHEDA), f_sbagliata)
# another trial
altra <- piena; altra[[3]] <- altra[[3]] + 5000
f_altra <- file.path(TMP, "altra.xlsx")
e$tab_scrivi_xlsx(stats::setNames(list(altra), SCHEDA), f_altra)

# ============================================================================
testServer(e$server, {
  session$setInputs(id_rand = carica(X))
  p <- idv$prova
  prova("RCBD: letta la sola scheda Dati, 36 parcelle",
        !is.null(p) && p$tipo == "rcbd" && identical(p$foglio, SCHEDA) &&
          nrow(p$scheda) == 36L && p$completo && p$chiave == 3L)
  inf <- output$id_rand_info
  prova("riepilogo: prova, 36 parcelle, 3 ripetizioni, 12 trattamenti",
        grepl("Orzo 2027", inf) && grepl("36", inf) && grepl(" 3 ", inf) && grepl("12", inf))
  invisible(output$id_prev_vuota)

  # --- the empty sheet ---
  session$setInputs(id_v_fmt = "xlsx")
  v <- scheda_di(output$id_vuota)
  prova("scheda vuota in Excel: foglio Dati, colonne della maschera, rilievi vuoti",
        identical(openxlsx::getSheetNames(output$id_vuota), SCHEDA) &&
          identical(names(v), names(vuota0)) && nrow(v) == 36L &&
          all(vapply(RILIEVI, function(j) all(is.na(v[[j]])), logical(1))) &&
          identical(as.numeric(v[[3]]), as.numeric(vuota0[[3]])))
  session$setInputs(id_v_fmt = "csv", id_v_sep = ";", id_v_dec = ",")
  testo <- readLines(output$id_vuota, encoding = "UTF-8")
  prova("scheda vuota in CSV con il punto e virgola",
        length(testo) == 37L && grepl(";", testo[1]) && !grepl(",\"", testo[1]))
  session$setInputs(id_v_sep = "\t", id_v_dec = ".")
  testo <- readLines(output$id_vuota, encoding = "UTF-8")
  prova("scheda vuota in CSV con la tabulazione", grepl("\t", testo[1]))

  # --- the filled-in sheet ---
  for (caso in list(list("Excel, righe in un altro ordine", f_xlsx, NULL),
                    list("CSV con punto e virgola e virgola decimale", f_csv, c(";", ",")),
                    list("CSV con riconoscimento automatico", f_csv, c("auto", "auto")),
                    list("TXT con tabulazione", f_txt, c("auto", "auto")),
                    list("dentro tutto il file della randomizzazione", f_tutto, NULL))) {
    if (!is.null(caso[[3]])) session$setInputs(id_in_sep = caso[[3]][1], id_in_dec = caso[[3]][2])
    session$setInputs(id_comp = carica(caso[[2]]))
    u <- id_unito()
    prova(sprintf("compilata, %s: tutto torna", caso[[1]]),
          !inherits(u, "id_errore") && u$ok && u$ritrovate == 36L && u$valori == ATTESI &&
            stessi_valori(u$dati))
  }
  prova("compilata: tutte le parcelle, nell'ordine della randomizzazione",
        identical(as.numeric(id_unito()$dati[[3]]), as.numeric(vuota0[[3]])))
  prova("compilata: esito e controllo a video",
        grepl("36", output$id_esito) && grepl("<table", output$id_controllo) &&
          !is.null(output$id_prev_completi))

  # --- the complete data ---
  session$setInputs(id_comp = carica(f_xlsx), id_c_fmt = "xlsx")
  x <- output$id_completo
  prova("dati completi in Excel: foglio Dati con i valori inseriti",
        identical(openxlsx::getSheetNames(x), SCHEDA) && stessi_valori(scheda_di(x)))
  session$setInputs(id_c_fmt = "csv", id_c_sep = ";", id_c_dec = ",")
  x <- output$id_completo
  rilette <- e$dati_leggi_tabella(x, "completi.csv", sep = ";", dec = ",")
  prova("dati completi in CSV (punto e virgola, virgola): si rileggono uguali",
        stessi_valori(rilette) && any(grepl("[0-9],[0-9]", readLines(x, encoding = "UTF-8"))))
  session$setInputs(id_c_sep = ",", id_c_dec = ".")
  rilette <- e$dati_leggi_tabella(output$id_completo, "completi.csv", sep = ",", dec = ".")
  prova("dati completi in CSV (virgola, punto): si rileggono uguali", stessi_valori(rilette))

  # ---------- the whole randomization file ---
  S$cartella <- file.path(TMP, "cartella.xlsx")
  file.copy(output$id_cartella, S$cartella, overwrite = TRUE)

  # --- active file ---
  session$setInputs(id_attivo = 1)
  o <- rv$obj
  prova("la scheda completa diventa il file attivo",
        !is.null(o) && nrow(o$data) == 36L && stessi_valori(e$dati_as_dataframe(o)))

  # --- the differences ---
  session$setInputs(id_comp = carica(f_sbagliata))
  u <- id_unito()
  prova("differenze: due parcelle mancanti, una estranea, una ripetuta, un nome",
        !inherits(u, "id_errore") && !u$ok && length(u$assenti) == 2L &&
          identical(u$estranee, 999) && length(u$doppi) == 1L && length(u$differenze) == 1L &&
          grepl("NOME SBAGLIATO", u$differenze) && u$ritrovate == 34L)
  prova("differenze: il nome resta quello della randomizzazione",
        !"NOME SBAGLIATO" %in% u$dati[[DISEGNO[4]]])
  prova("differenze: l'esito rimanda al controllo", grepl("Controllo|Check", output$id_esito))
  session$setInputs(id_comp = carica(f_altra))
  u <- id_unito()
  prova("la scheda di un'altra prova viene rifiutata",
        inherits(u, "id_errore") && grepl(names(vuota0)[3], u$messaggio, fixed = TRUE))
})

# --- the whole file: the other sheets identical, the filled-in sheet in its place --
fc <- openxlsx::getSheetNames(S$cartella)
prova("tutto il file: stessi fogli nello stesso ordine", identical(fc, FOGLI))
prova("tutto il file: gli altri fogli sono identici",
      all(vapply(setdiff(FOGLI, SCHEDA), function(f) stesso_foglio(X, S$cartella, f), logical(1))))
prova("tutto il file: la scheda Dati ha i valori inseriti", stessi_valori(scheda_di(S$cartella)))
r <- e$rr_dati_randomizzazione(S$cartella)
prova("tutto il file: si riapre come randomizzazione, con i rilievi",
      !is.null(r) && isTRUE(r$dal_file) && stessi_valori(r$dati))

# --- older files, with the MEX or AEX sheet, and those without a sheet ----------
for (vecchio in c("MEX", "AEX")) {
  f_v <- file.path(TMP, paste0("vecchio_", vecchio, ".xlsx"))
  wb <- openxlsx::loadWorkbook(X)
  openxlsx::renameWorksheet(wb, SCHEDA, vecchio)
  openxlsx::saveWorkbook(wb, f_v, overwrite = TRUE)
  testServer(e$server, {
    session$setInputs(id_rand = carica(f_v))
    p <- idv$prova
    prova(sprintf("scheda %s: letta e chiamata %s", vecchio, SCHEDA),
          !is.null(p) && identical(p$foglio, vecchio) && nrow(p$scheda) == 36L &&
            grepl(vecchio, output$id_rand_info) && grepl(SCHEDA, output$id_rand_info))
    session$setInputs(id_comp = carica(f_csv), id_in_sep = "auto", id_in_dec = "auto")
    x <- output$id_cartella
    f <- openxlsx::getSheetNames(x)
    prova(sprintf("scheda %s: nel file riscaricato diventa %s, allo stesso posto", vecchio, SCHEDA),
          !vecchio %in% f && match(SCHEDA, f) == match(vecchio, openxlsx::getSheetNames(f_v)) &&
            stessi_valori(scheda_di(x)))
  })
}
f_senza <- file.path(TMP, "senza_scheda.xlsx")
wb <- openxlsx::loadWorkbook(X); openxlsx::removeWorksheet(wb, SCHEDA)
openxlsx::saveWorkbook(wb, f_senza, overwrite = TRUE)
testServer(e$server, {
  session$setInputs(id_rand = carica(f_senza))
  p <- idv$prova
  prova("file senza scheda: costruita dallo schema nelle colonne della maschera",
        !is.null(p) && identical(p$foglio, "") && nrow(p$scheda) == 36L &&
          identical(names(p$scheda), names(vuota0)))
  session$setInputs(id_comp = carica(f_xlsx))
  prova("file senza scheda: la compilata torna", isTRUE(id_unito()$ok))
  x <- output$id_cartella
  prova("file senza scheda: la scheda Dati si aggiunge in fondo",
        tail(openxlsx::getSheetNames(x), 1L) == SCHEDA && stessi_valori(scheda_di(x)))
})

# --- the file with the sheet alone (the one downloaded empty) -------------------
f_sola <- file.path(TMP, "sola_scheda.xlsx")
e$tab_scrivi_xlsx(stats::setNames(list(vuota0), SCHEDA), f_sola)
testServer(e$server, {
  session$setInputs(id_rand = carica(f_sola))
  p <- idv$prova
  prova("file con la sola scheda: letto, senza griglia da riscaricare",
        !is.null(p) && p$tipo == "scheda" && !p$completo && nrow(p$scheda) == 36L)
  session$setInputs(id_comp = carica(f_txt))
  prova("file con la sola scheda: la compilata torna", isTRUE(id_unito()$ok))
})

# --- Alpha-Lattice ---------------------------------------------------------------
f_al <- file.path(TMP, "entries.txt"); writeLines(sprintf("Linea %02d", 1:20), f_al)
XA <- file.path(TMP, "alpha.xlsx")
testServer(e$server, {
  invisible(capture.output(
    session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, file_txt = carica(f_al),
                      al_prova = "Alpha: orzo 2027", al_anno = "2026/27", al_codice = "AL27",
                      al_inverti_macchina = TRUE, run = 1)))
  file.copy(output$downloadData, XA, overwrite = TRUE)
})
elenco <- scheda_di(XA)
elenco$resa <- round(seq(5, 8, length.out = nrow(elenco)), 2)
f_alc <- file.path(TMP, "alpha_compilata.csv")
e$tab_scrivi_csv(elenco, f_alc, sep = ";", dec = ",")
testServer(e$server, {
  session$setInputs(id_rand = carica(XA))
  p <- idv$prova
  prova("Alpha-Lattice: letto l'elenco delle parcelle, chiave plots",
        !is.null(p) && p$tipo == "alpha" && names(p$scheda)[p$chiave] == "plots" &&
          nrow(p$scheda) == 40L)
  session$setInputs(id_comp = carica(f_alc), id_in_sep = "auto", id_in_dec = "auto")
  u <- id_unito()
  prova("Alpha-Lattice: la colonna nuova della resa si aggiunge, tutto torna",
        isTRUE(u$ok) && "resa" %in% names(u$dati) && u$valori == 40L &&
          isTRUE(all.equal(u$dati$resa[match(elenco$plots, u$dati$plots)], elenco$resa)))
  x <- output$id_cartella
  prova("Alpha-Lattice: tutto il file con l'elenco compilato, si riapre",
        identical(openxlsx::getSheetNames(x), openxlsx::getSheetNames(XA)) &&
          "resa" %in% names(scheda_di(x)) && e$al_da_excel(x)$t == 20L)
})

# --- the page in the menu ---------------------------------------------------------
ids <- vapply(e$PAGES, `[[`, character(1), "id")
prova("menu: INSERIMENTO DATI fra RANDOMIZZAZIONE e SALVA / ESPORTA",
      identical(match(c("rand", "inserimento", "export"), ids),
                match("rand", ids) + 0:2))
pagina <- paste(as.character(if (is.function(e$ui)) e$ui(NULL) else e$ui), collapse = "")
prova("menu: il pulsante nella pagina principale, al suo posto",
      grepl("go_rand.*go_inserimento.*go_export", pagina))

cat(sprintf("\nverifiche riuscite: %d   non riuscite: %d\n", riuscite, fallite))
if (fallite) quit(status = 1)
