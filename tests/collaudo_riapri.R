# ===========================================================================
#  tests/collaudo_riapri.R
#  Check of the reopening of the randomizations and of the Data sheet:
#
#    - the Excel file takes the name of the trial;
#    - on the grid sheet there is the ANNO VALUTAZIONE line;
#    - the Excel file carries the Data sheet (also in advanced mode) with the
#      trial layout in the columns of the template;
#    - reopening the Excel file brings back the same grid, the same matrix
#      and the same data, and exporting again gives the same file;
#    - an AEX/MEX file is added to a reopened trial, or rebuilds it;
#    - the template can be changed;
#    - the files of the old program (Tabella1 / Tabella2) reopen too;
#    - the same for the Alpha-Lattice.
#
#  Usage:   Rscript tests/collaudo_riapri.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
NOME <- basename(DIR)
suppressMessages(library(shiny))
# program in Italian, without touching the file of the chosen language
options(creastat.lingua = "it", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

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

TMP <- file.path(tempdir(), "collaudo_riapri"); dir.create(TMP, showWarnings = FALSE)
carica <- function(p, nome = basename(p))
  data.frame(name = nome, size = file.size(p), type = "", datapath = p,
             stringsAsFactors = FALSE)
S <- new.env()   # what passes from one session to the next

# --- comparison tools --------------------------------------------------------
CAMPI <- c("nome", "posizione", "rip", "occorrenza", "campo", "macchina", "bande",
           "nomi", "larghezza", "altezza", "ripetizioni", "trattamenti",
           "numeroIniziale", "metodo", "sezioni", "macchinaDalBasso")
#' The fields in which two randomizations differ (none = they are the same).
diversi <- function(a, b, campi = CAMPI) {
  # in advanced mode the position matrix carries with it the count of the
  # numbers that fell outside the grid: it is not part of the layout
  attr(a$posizione, "fuori") <- NULL; attr(b$posizione, "fuori") <- NULL
  d <- campi[!vapply(campi, function(k) isTRUE(all.equal(a[[k]], b[[k]])), logical(1))]
  if (length(d)) cat("   campi diversi:", paste(d, collapse = ", "), "\n")
  d
}
foglio <- function(file, nome)
  openxlsx::read.xlsx(file, sheet = nome, colNames = FALSE, skipEmptyRows = FALSE,
                      skipEmptyCols = FALSE)
#' Two Excel files with the same sheets and the same cells.
stesso_file <- function(a, b) {
  fa <- openxlsx::getSheetNames(a); fb <- openxlsx::getSheetNames(b)
  if (!identical(fa, fb)) { cat("   fogli:", fa, "/", fb, "\n"); return(FALSE) }
  ok <- vapply(fa, function(f) {
    x <- foglio(a, f); y <- foglio(b, f)
    identical(dim(x), dim(y)) &&
      identical(unname(lapply(x, as.character)), unname(lapply(y, as.character)))
  }, logical(1))
  if (!all(ok)) cat("   fogli diversi:", fa[!ok], "\n")
  all(ok)
}
# the name of the trial data sheet in the Excel file (until 10/11/2026 it
# was AEX, or MEX in advanced mode: those files must reopen all the same)
SCHEDA <- "Dati"
scheda_di <- function(file, nome = SCHEDA)
  openxlsx::read.xlsx(file, sheet = nome, sep.names = " ", skipEmptyCols = FALSE)
#' The layout written as in the .AEX / .MEX files.
scrivi_aex <- function(sch, path) {
  righe <- sprintf("%3d , %3d, %5d ,  %s", as.integer(sch$rep), as.integer(sch$trt),
                   as.integer(sch$plot), sch$name)
  con <- file(path, open = "wb"); on.exit(close(con))
  writeBin(c(charToRaw(paste0(paste(righe, collapse = "\r\n"), "\r\n")), as.raw(0x1A)), con)
}

# --- the starting files --------------------------------------------------------
# long names (on the grid of the Excel sheet they are truncated), with
# spaces, numbers only, and two entries with the same name
nomi12 <- c("ESEMPIO", "Nazionale orzo zootecnia distico", "KWS TONIC", "12345",
            "XX PROVA", "XYZ CAMPO", "SY 218-1 (ibrido)", "Atomo", "Quench",
            "Linea 17/4 selezione Fiorenzuola", "BORDO", "BORDO")
f_nomi <- file.path(TMP, "ORZO27.txt"); writeLines(nomi12, f_nomi)
set.seed(11)
f_pos <- file.path(TMP, "ORZO27_posizioni.txt")
# the positions count the plots from 1; on the grid the field numbers
# start from the starting number given in the configuration (here 101)
writeLines(as.character(sample(36)), f_pos)
PROVA <- "Naz. orzo: Zootecnia / NC *2027*"
ATTESO <- "Naz. orzo Zootecnia NC 2027"

# ============================================================================
#  Calculation functions
# ============================================================================
# When the program starts, Shiny reads by itself all the files of the R/
# folder, outside the server: only what loads by itself can be in there.
prova("i file della cartella R/ si caricano da soli, come all'avvio di Shiny", {
  amb <- new.env(parent = globalenv())
  for (f in sort(list.files(file.path(DIR, "R"), pattern = "\\.[rR]$", full.names = TRUE)))
    sys.source(f, envir = amb)
  TRUE
})
prova("nome del file: via i caratteri che Windows non accetta",
      e$rr_nome_file(PROVA) == ATTESO &&
        e$rr_nome_file("  prova.  ") == "prova" &&
        e$rr_nome_file("", "x") == "x" && e$rr_nome_file(NULL, "x") == "x" &&
        e$rr_nome_file("???", "x") == "x")
pred <- e$rr_maschera_predefinita(e$APP_DIR)
prova("maschera predefinita: Template/Template_Biomassa_Triticale.xlsx",
      normalizePath(pred, "/") ==
        normalizePath(file.path(DIR, "Template", "Template_Biomassa_Triticale.xlsx"), "/"))
maschera <- e$rr_leggi_maschera(pred)
COLONNE <- if (is.null(maschera)) e$RR_COLONNE_SCHEMA else names(maschera)
cat(sprintf("   maschera: %s (%d colonne)\n", if (nzchar(pred)) pred else "nessuna",
            length(COLONNE)))

# ============================================================================
#  RCBD, standard mode
# ============================================================================
# base 5 with 36 plots: the top row stays incomplete and the replicates do
# not fall on whole rows; base 4: three bands with their label
for (caso in list(list(base = 4L, metodo = "sezioni", inverti = TRUE),
                  list(base = 5L, metodo = "sezioni", inverti = FALSE),
                  list(base = 4L, metodo = "punteggio", inverti = FALSE),
                  list(base = 6L, metodo = "sequenziale", inverti = TRUE))) {
  et <- sprintf("RCBD %s base %d", caso$metodo, caso$base)
  testServer(e$server, {
    session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_nomi),
                      nomProva1 = PROVA, valutazione1 = "2026/27", codice1 = "ORZO27",
                      larghezza1 = caso$base, ripetizioni1 = 3, trattamenti1 = 12,
                      numeroIniziale1 = 101, rc_metodo = caso$metodo, rc_sezioni = 0,
                      rc_inverti_macchina = !caso$inverti, genera1 = 1)
    S$cap <- session$userData$rcbd_capture()
    S$schema <- aex_schema()
    S$matrice <- rc_matrice()
    S$nome_file <- rc_nome_predefinito(1)
    S$x <- file.path(TMP, "primo.xlsx")
    file.copy(output$downloadExcel1, S$x, overwrite = TRUE)
    S$scheda <- rc_scheda()
    S$tabella1 <- as.character(output$tabella1$html)
    invisible(output$rc_riapri_stato); invisible(output$rc_scheda_prev)
  })
  if (identical(caso$metodo, "sezioni") && caso$base == 4L) {
    prova("il file prende il nome della prova", S$nome_file == ATTESO)
    f <- openxlsx::getSheetNames(S$x)
    prova("Excel: fogli Info, Griglia Campo, Matrice Dati e scheda Dati in fondo",
          all(c("Info", "Griglia Campo", "Matrice Dati", SCHEDA) %in% f) &&
            f[length(f)] == SCHEDA && !any(c("AEX", "MEX") %in% f))
    g <- foglio(S$x, "Griglia Campo")[[1]]
    k <- which(g == "ANNO VALUTAZIONE: 2026/27")
    prova("Griglia Campo: ANNO VALUTAZIONE sotto la riga del codice della prova",
          length(k) == 1L && grepl("^(FILE MSTATC|CODICE PROVA)", g[k - 1L]) &&
            grepl("ORZO27", g[k - 1L], fixed = TRUE))
    sc <- scheda_di(S$x)
    prova("scheda Dati: le colonne sono quelle della maschera",
          identical(names(sc), COLONNE))
    prova("scheda Dati: ripetizione, trattamento, parcella e nome al loro posto",
          nrow(sc) == 36L && all(sc[[1]] == S$schema$rep) && all(sc[[2]] == S$schema$trt) &&
            all(sc[[3]] == S$schema$plot) && all(as.character(sc[[5]]) == S$schema$name) &&
            all(is.na(sc[[4]])))
    prova("scheda Dati: la maschera usata e' scritta nel foglio Info", {
      i <- openxlsx::read.xlsx(S$x, sheet = "Info")
      i$Valore[i$Descrizione == "Maschera"] == S$scheda$maschera &&
        i$Valore[i$Descrizione == "Numero iniziale"] == "101"
    })
    prova("Matrice Dati: titolo della prova sopra la tabella, nel file e a video", {
      md <- foglio(S$x, "Matrice Dati")
      md[1, 1] == paste("ORZO27 -", PROVA) && all(is.na(unlist(md[2, ]))) &&
        md[3, 1] == "Trattamento" && md[3, 2] == "Genotipo" &&
        identical(as.integer(md[-(1:3), 1]), S$matrice$Trattamento) &&
        grepl(paste("ORZO27 -", PROVA), S$tabella1, fixed = TRUE) &&
        grepl("table-bordered", S$tabella1, fixed = TRUE)
    })
  }
  r <- e$rc_da_excel(S$x)
  prova(paste0(et, ": riaperto, la randomizzazione e' la stessa"),
        !length(diversi(r$cap, S$cap)) && !length(r$avvisi))
  prova(paste0(et, ": riaperto, nome, anno e codice della prova"),
        r$info$prova == PROVA && r$info$anno == "2026/27" && r$info$codice == "ORZO27" &&
          !r$info$avanzata && r$cap$fileNomi == "ORZO27")
  testServer(e$server, {
    session$setInputs(rc_inverti_macchina = caso$inverti, rc_riapri = carica(S$x))
    cap <- session$userData$rcbd_capture()
    # the program fills in the configuration: here it is done by hand, as the
    # browser would do on receiving the values
    session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA,
                      valutazione1 = "2026/27", codice1 = "ORZO27",
                      larghezza1 = cap$larghezza, ripetizioni1 = cap$ripetizioni,
                      trattamenti1 = cap$trattamenti, numeroIniziale1 = cap$numeroIniziale,
                      rc_inverti_macchina = !cap$macchinaDalBasso)
    S$cap2 <- session$userData$rcbd_capture()
    S$matrice2 <- rc_matrice()
    S$griglia_ok <- !is.null(output$tabella2Display) && !is.null(output$rc_registro_ui)
    S$x2 <- file.path(TMP, "secondo.xlsx")
    file.copy(output$downloadExcel1, S$x2, overwrite = TRUE)
  })
  prova(paste0(et, ": nel programma, griglia e matrice come prima"),
        !length(diversi(S$cap2, S$cap)) && identical(S$matrice2, S$matrice) && S$griglia_ok)
  prova(paste0(et, ": riesportato, il file Excel e' identico"), stesso_file(S$x, S$x2))
}

# --- the Data sheet of the reopened file stays that of the file -----------------
# (S still carries the last case of the loop)
f_mod <- file.path(TMP, "con_rilievi.xlsx")
wb <- openxlsx::loadWorkbook(S$x)
if (length(COLONNE) >= 6L)
  openxlsx::writeData(wb, SCHEDA, 7.25, startCol = 6, startRow = 2, colNames = FALSE)
openxlsx::saveWorkbook(wb, f_mod, overwrite = TRUE)
f_senza <- file.path(TMP, "senza_scheda.xlsx")
wb <- openxlsx::loadWorkbook(S$x); openxlsx::removeWorksheet(wb, SCHEDA)
openxlsx::saveWorkbook(wb, f_senza, overwrite = TRUE)
f_aex <- file.path(TMP, "ORZO27.AEX"); scrivi_aex(S$schema, f_aex)
# the same layout, but with the treatment numbers of the two BORDO entries swapped
scambiato <- S$schema
scambiato$trt <- ifelse(S$schema$trt == 11, 12, ifelse(S$schema$trt == 12, 11, S$schema$trt))
f_mex <- file.path(TMP, "ORZO27.MEX"); scrivi_aex(scambiato, f_mex)
# the layout of another trial
altro <- data.frame(rep = rep(1:2, each = 8), trt = c(sample(8), sample(8)), plot = 1:16,
                    stringsAsFactors = FALSE)
altro$name <- sprintf("ALTRA%02d", altro$trt)
f_altro <- file.path(TMP, "ALTRA.AEX"); scrivi_aex(altro, f_altro)

prova("lettura dello schema AEX: uguale a quello scritto", {
  s <- e$rr_leggi_aex(f_aex)
  all(s$rep == S$schema$rep) && all(s$trt == S$schema$trt) &&
    all(s$plot == S$schema$plot) && all(s$name == trimws(S$schema$name))
})

if (length(COLONNE) >= 6L)
  testServer(e$server, {
    session$setInputs(rc_riapri = carica(f_mod))
    cap <- session$userData$rcbd_capture()
    session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                      codice1 = "ORZO27", rc_inverti_macchina = !cap$macchinaDalBasso)
    sc <- scheda_di(output$downloadExcel1)
    prova("scheda Dati del file riaperto: i rilievi gia' scritti restano",
          isTRUE(sc[[6]][1] == 7.25) && identical(names(sc), COLONNE))
  })

# --- the files where the sheet is still called AEX or MEX ----------------------
# made with the program until 10/11/2026: they reopen with their
# measurements, and when exported again the sheet takes the new name
if (length(COLONNE) >= 6L)
  for (vecchio in c("AEX", "MEX")) {
    f_vs <- file.path(TMP, paste0("scheda_", vecchio, ".xlsx"))
    wb <- openxlsx::loadWorkbook(f_mod)
    openxlsx::renameWorksheet(wb, SCHEDA, vecchio)
    openxlsx::saveWorkbook(wb, f_vs, overwrite = TRUE)
    r <- e$rc_da_excel(f_vs)
    prova(sprintf("file con la scheda chiamata %s: riaperto, con i rilievi", vecchio),
          vecchio %in% openxlsx::getSheetNames(f_vs) && !is.null(r$scheda) &&
            isTRUE(r$scheda$dati[[6]][1] == 7.25) && !length(diversi(r$cap, S$cap)))
    d <- e$rr_dati_randomizzazione(f_vs)
    prova(sprintf("file con la scheda %s: da FILES i dati sono quelli della scheda", vecchio),
          !is.null(d) && d$dal_file && isTRUE(d$dati[[6]][1] == 7.25))
    testServer(e$server, {
      session$setInputs(rc_riapri = carica(f_vs))
      cap <- session$userData$rcbd_capture()
      session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                        codice1 = "ORZO27", rc_inverti_macchina = !cap$macchinaDalBasso)
      x <- output$downloadExcel1
      prova(sprintf("file con la scheda %s: riesportato, la scheda si chiama Dati", vecchio),
            SCHEDA %in% openxlsx::getSheetNames(x) && !vecchio %in% openxlsx::getSheetNames(x) &&
              isTRUE(scheda_di(x)[[6]][1] == 7.25) && stesso_file(x, f_mod))
    })
  }

# ============================================================================
#  Insertion of the AEX / MEX file
# ============================================================================
testServer(e$server, {
  session$setInputs(larghezza1 = 1, larghezza2 = 1, rc_inverti_macchina = !S$cap$macchinaDalBasso,
                    rc_riapri = carica(f_senza))
  prova("Excel senza scheda: riaperto, la scheda si ricava dalla griglia",
        is.null(rv$rc_scheda) && grepl("griglia", rc_scheda()$origine))
  session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                    codice1 = "ORZO27", larghezza1 = S$cap$larghezza,
                    rc_aex_file = carica(f_aex))
  s <- rc_scheda()
  prova("AEX inserito su una prova riaperta: aggiunto, la griglia non cambia",
        identical(rv$rc_aex$nome, "ORZO27.AEX") && s$nome == SCHEDA &&
          grepl("ORZO27.AEX", s$origine, fixed = TRUE) &&
          !length(diversi(session$userData$rcbd_capture(), S$cap)))
  x <- output$downloadExcel1
  prova("AEX inserito: il file Excel ora ha la scheda, uguale a quella di prima",
        stesso_file(x, S$x))

  # the MEX file carries the same plot numbers but two treatments swapped
  session$setInputs(rc_aex_file = carica(f_mex))
  cap <- session$userData$rcbd_capture()
  k <- match(scambiato$plot, cap$campo)
  prova("MEX inserito: numeri di trattamento presi dal file, la scheda resta Dati",
        all(cap$posizione[k] == scambiato$trt) && identical(cap$campo, S$cap$campo) &&
          identical(cap$nome, S$cap$nome) && rc_scheda()$nome == SCHEDA &&
          SCHEDA %in% openxlsx::getSheetNames(output$downloadExcel1) &&
          !"MEX" %in% openxlsx::getSheetNames(output$downloadExcel1))

  # the layout of another trial is not added: confirmation is asked
  session$setInputs(rc_aex_file = carica(f_altro))
  prova("AEX di un'altra prova: la prova aperta resta, in attesa di conferma",
        !is.null(rv$rc_aex_attesa) &&
          identical(session$userData$rcbd_capture()$campo, S$cap$campo))
  session$setInputs(larghezza1 = 4, rc_aex_ricostruisci = 1)
  cap <- session$userData$rcbd_capture()
  prova("AEX di un'altra prova: dopo la conferma lo schema viene da quel file",
        is.null(rv$rc_aex_attesa) && cap$origine == "aex" && cap$larghezza == 4L &&
          cap$altezza == 4L && cap$trattamenti == 8L && cap$ripetizioni == 2L &&
          all(cap$posizione[match(altro$plot, cap$campo)] == altro$trt))
})

testServer(e$server, {
  session$setInputs(useMultipleMethods = FALSE, larghezza1 = 4, larghezza2 = 1,
                    codice1 = "", rc_inverti_macchina = TRUE, rc_aex_file = carica(f_aex))
  cap <- session$userData$rcbd_capture()
  k <- match(S$schema$plot, cap$campo)
  prova("AEX da solo: lo schema ricostruisce la prova con la base indicata",
        !is.null(cap) && cap$larghezza == 4L && cap$altezza == 9L &&
          cap$numeroIniziale == 101L && all(cap$posizione[k] == S$schema$trt) &&
          all(cap$rip[k] == S$schema$rep) && all(cap$nome[k] == trimws(S$schema$name)))
  session$setInputs(larghezza1 = 6)
  cap <- session$userData$rcbd_capture()
  prova("AEX da solo: cambiando la base la griglia si rifa'",
        cap$larghezza == 6L && cap$altezza == 6L &&
          identical(cap$campo, e$rc_numeri(6L, 6L, 101L)$campo) &&
          all(cap$posizione[match(S$schema$plot, cap$campo)] == S$schema$trt))
  s <- aex_schema()
  prova("AEX da solo: lo schema che ne esce e' quello del file",
        all(s$rep == S$schema$rep) && all(s$trt == S$schema$trt) &&
          all(s$plot == S$schema$plot) && all(s$name == trimws(S$schema$name)))
  # --- template ---
  f_m <- file.path(TMP, "maschera_mia.xlsx")
  mia <- c("rip", "tratt", "parcella", "servizio", "nome", "ALTEZZA cm", "DATA SPIGATURA")
  openxlsx::write.xlsx(as.data.frame(matrix(nrow = 0, ncol = 7, dimnames = list(NULL, mia)),
                                     check.names = FALSE), f_m)
  session$setInputs(rc_maschera_file = carica(f_m))
  sc <- scheda_di(output$downloadExcel1)
  prova("maschera cambiata: la scheda prende le nuove colonne",
        identical(names(sc), mia) && all(sc[[3]] == S$schema$plot) &&
          rc_scheda()$maschera == "maschera_mia.xlsx")
  session$setInputs(rc_maschera_file = carica(f_aex, "non_maschera.xlsx"))
  prova("maschera che non si legge: resta quella di prima",
        identical(rv$rc_maschera$nome, "maschera_mia.xlsx"))
})

# ============================================================================
#  Encoding of text files, spaces around names, template without "varie"
# ============================================================================
cp1252 <- function(x) iconv(enc2utf8(x), "UTF-8", "CP1252", toRaw = TRUE)[[1]]
scrivi_byte <- function(b, path) {
  con <- file(path, open = "wb"); on.exit(close(con)); writeBin(b, con); path
}
# a names file like those of the old programs: Windows-1252, CR LF line
# ends, a name with trailing spaces up to a fixed width, one with trailing
# non-breaking spaces, one with leading spaces
nomi_w <- c(paste0("BENTE", strrep(" ", 26)), "NS Snežana", "Nataša",
            "FANDAGA  ", "  CLARINETTE", "KÄÄs")
attesi <- c("BENTE", "NS Snežana", "Nataša", "FANDAGA", "CLARINETTE", "KÄÄs")
f_w <- scrivi_byte(cp1252(paste0(paste(nomi_w, collapse = "\r\n"), "\r\n")),
                   file.path(TMP, "N5_cp1252.txt"))
# the same in UTF-8 with the mark that Notepad puts at the start
f_u <- scrivi_byte(c(as.raw(c(0xEF, 0xBB, 0xBF)),
                     charToRaw(enc2utf8(paste(nomi_w, collapse = "\n")))),
                   file.path(TMP, "N5_utf8.txt"))
CLASSICA <- c("rep", "treatment number", "Plot number", "varie", "variety name",
              "PRODUZIONE BIOMASSA t/ha", "NOTE")
M2 <- c("CODICE RIPETIZIONE", "CODICE GENOTIPO", "NUMERO DI CAMPO", "NOME VARIETA'",
        "PRODUZIO-NE t/ha", "PRODUZIO-NE kg/parcella", "NOTE")
f_m2 <- file.path(TMP, "Maschera_2.xlsx")
openxlsx::write.xlsx(as.data.frame(matrix(nrow = 0, ncol = length(M2), dimnames = list(NULL, M2)),
                                   check.names = FALSE), f_m2)

prova("colonne del nome: quinta nella maschera classica, quarta senza 'varie'",
      identical(unname(e$rr_colonne_disegno(CLASSICA)), c(1L, 2L, 3L, 5L)) &&
        identical(unname(e$rr_colonne_disegno(M2)), c(1L, 2L, 3L, 4L)) &&
        identical(unname(e$rr_colonne_disegno(e$RR_COLONNE_SCHEMA)), c(1L, 2L, 3L, 5L)) &&
        identical(unname(e$rr_colonne_disegno(c("a", "b", "c", "d", "e"))), c(1L, 2L, 3L, 4L)))

testServer(e$server, {
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_w), nomProva1 = "Spazi",
                    valutazione1 = "", codice1 = "", larghezza1 = 3, ripetizioni1 = 2,
                    trattamenti1 = 6, numeroIniziale1 = 1, rc_metodo = "sezioni",
                    rc_sezioni = 0, rc_inverti_macchina = TRUE, genera1 = 1)
  cap <- session$userData$rcbd_capture()
  prova("nomi da un file Windows-1252 con spazi attorno: letti giusti, senza spazi",
        identical(cap$nomi, attesi))
  x <- output$downloadExcel1
  celle <- unlist(foglio(x, "Griglia Campo"))
  celle <- celle[!is.na(celle) & grepl("\n", celle, fixed = TRUE)]
  riga_nome <- vapply(strsplit(celle, "\n", fixed = TRUE), `[`, character(1), 2)
  prova("griglia Excel: BENTE centrato nella cella come gli altri nomi",
        sum(riga_nome == paste0(strrep(" ", 6), "BENTE")) == 2L &&
          !any(grepl("BENTE ", riga_nome, fixed = TRUE)))
  sc <- scheda_di(x)
  prova("scheda Dati: i nomi con le loro lettere",
        all(attesi %in% sc[[e$rr_colonne_disegno(names(sc))[["name"]]]]))
  session$setInputs(fileGen1 = carica(f_u), genera1 = 2)
  prova("lo stesso file in UTF-8, con il segno iniziale del Blocco note: stessi nomi",
        identical(session$userData$rcbd_capture()$nomi, attesi))

  # the template without the "varie" column: the name goes in the fourth column
  session$setInputs(rc_maschera_file = carica(f_m2))
  sc <- scheda_di(output$downloadExcel1)
  s <- aex_schema()
  prova("maschera senza 'varie': nome nella colonna NOME VARIETA', produzione vuota",
        identical(names(sc), M2) && all(sc[[4]] == s$name) && all(is.na(sc[[5]])) &&
          all(sc[[3]] == s$plot) && all(sc[[2]] == s$trt) && all(sc[[1]] == s$rep))
  if (exists("aex_to_frame", inherits = TRUE)) {
    fr <- aex_to_frame(f_aex, f_m2)
    prova("Crea_Stat_R, importazione AEX con la maschera senza 'varie': nome in quarta",
          identical(names(fr), M2) && all(fr[[4]] == trimws(S$schema$name)) &&
            all(is.na(fr[[5]])))
    v <- function(n) list(vars = data.frame(name = n, stringsAsFactors = FALSE))
    prova("Crea_Stat_R, unione dei rilievi: il disegno sono 5 variabili, 4 senza 'varie'",
          merge_fisse(v(CLASSICA)) == 5L && merge_fisse(v(M2)) == 4L &&
            merge_fisse(v(c("A", "B", "C", "D", "E", "F"))) == 5L)
  }
})

sch_w <- data.frame(rep = c(1, 1, 2, 2), trt = c(1, 2, 2, 1), plot = 1:4,
                    name = c("NS Snežana", "Nataša", "Nataša", "NS Snežana"),
                    stringsAsFactors = FALSE)
righe_w <- sprintf(" %d ,  %d,   %d ,    %s", sch_w$rep, sch_w$trt, sch_w$plot, sch_w$name)
f_aw <- scrivi_byte(c(cp1252(paste0(paste(righe_w, collapse = "\r\n"), "\r\n")), as.raw(0x1A)),
                    file.path(TMP, "FR_cp1252.MEX"))
f_au <- scrivi_byte(charToRaw(enc2utf8(paste0(paste(righe_w, collapse = "\r\n"), "\r\n"))),
                    file.path(TMP, "FR_utf8.MEX"))
prova("schema AEX/MEX in Windows-1252 e in UTF-8: nomi letti con le loro lettere",
      identical(e$rr_leggi_aex(f_aw)$name, sch_w$name) &&
        identical(e$rr_leggi_aex(f_au)$name, sch_w$name))
if (exists("aex_raw")) {
  a <- aex_read(f_aw)
  prova("Crea_Stat_R, AEX/MEX: letto giusto e riscritto identico al byte",
        identical(a$name, sch_w$name) &&
          identical(aex_raw(a), readBin(f_aw, "raw", file.size(f_aw))))
  prova("Crea_Stat_R, AEX/MEX: lettera che in Windows-1252 non c'e' -> la piu' vicina",
        identical(aex_testo(aex_raw(data.frame(rep = 1, trt = 1, plot = 1,
                                               name = "Čačak"))),
                  " 1 ,  1,   1 ,    Cacak\r\n"))
}

# ============================================================================
#  RCBD, advanced mode
# ============================================================================
testServer(e$server, {
  session$setInputs(useMultipleMethods = TRUE, fileGen2 = carica(f_nomi), fileGen3 = carica(f_pos),
                    nomProva2 = "", valutazione2 = "2027", codice2 = "ORZO27",
                    larghezza2 = 6, ripetizioni2 = 3, trattamenti2 = 12, numeroIniziale2 = 101,
                    rc_inverti_macchina = FALSE, genera2 = 1)
  S$cap <- session$userData$rcbd_capture()
  S$matrice <- rc_matrice()
  S$x <- file.path(TMP, "avanzata.xlsx")
  file.copy(output$downloadExcel2, S$x, overwrite = TRUE)
  prova("senza nome della prova il file prende il codice", rc_nome_predefinito(2) == "ORZO27")
  session$setInputs(codice2 = "")
  prova("senza nome e senza codice: schema_<data>",
        rc_nome_predefinito(2) == paste0("schema_", Sys.Date()))
})
f <- openxlsx::getSheetNames(S$x)
prova("avanzata: anche qui la scheda del file Excel si chiama Dati",
      SCHEDA %in% f && !any(c("AEX", "MEX") %in% f))
r <- e$rc_da_excel(S$x)
prova("avanzata: riaperto, la randomizzazione e' la stessa",
      !length(diversi(r$cap, S$cap, setdiff(CAMPI, c("metodo", "sezioni")))) &&
        !length(r$avvisi))
prova("avanzata: riaperto in modalita' avanzata, con il file delle posizioni",
      isTRUE(r$info$avanzata) && r$cap$filePosizioni == "ORZO27_posizioni.txt" &&
        r$info$prova == "" && r$info$codice == "ORZO27" && r$info$anno == "2027")
testServer(e$server, {
  session$setInputs(rc_riapri = carica(S$x))
  session$setInputs(useMultipleMethods = TRUE, nomProva2 = "", valutazione2 = "2027",
                    codice2 = "ORZO27", rc_inverti_macchina = FALSE)
  prova("avanzata: riesportato, il file Excel e' identico",
        identical(rc_matrice(), S$matrice) && stesso_file(S$x, output$downloadExcel2))
})

# ============================================================================
#  Files of the old program (Tabella1, Tabella2, Info)
# ============================================================================
# numbers with the arrow in front, machines "each column from the bottom",
# trial data in "Entry: value" lines under the grid
su <- intToUtf8(8598L); giu <- intToUtf8(8600L)
set.seed(3)
v <- e$rc_costruisci(nomi12, 4L, 3L, 12L, 1L, "sezioni", 3L, macchina_dal_basso = TRUE)
f_v <- file.path(TMP, "vecchio.xlsx")
local({
  wb <- openxlsx::createWorkbook()
  n <- length(v$nomi)
  cella <- function(g, r) which(v$posizione == g & v$occorrenza == r)[1]
  t1 <- data.frame(`Dati file` = v$nomi, check.names = FALSE, stringsAsFactors = FALSE)
  for (r in 1:3) t1[[paste("N.Macchina", r)]] <-
    paste0(su, v$macchina[vapply(seq_len(n), cella, integer(1), r = r)])
  t1[[" "]] <- NA_character_
  for (r in 1:3) t1[[paste("N.Campo", r)]] <-
    paste0(giu, v$campo[vapply(seq_len(n), cella, integer(1), r = r)])
  openxlsx::addWorksheet(wb, "Tabella1"); openxlsx::writeData(wb, "Tabella1", t1)
  g <- matrix(paste0(su, v$macchina, "\n", v$nome, "\n", giu, v$campo), v$altezza, v$larghezza)
  righe <- c("Nome prova: Prova_vecchia 05/11/2025   Anno valutazione: 2025/26",
             "Codice prova: VC1", "File selezionato: VECCHIA.NOM | File schema: VECCHIA.SCH",
             "Base Schema Sperimentale: 4", "Ripetizioni: 3", "Trattamenti: 12")
  openxlsx::addWorksheet(wb, "Tabella2")
  openxlsx::writeData(wb, "Tabella2", as.data.frame(g), colNames = FALSE)
  openxlsx::writeData(wb, "Tabella2", righe, startRow = v$altezza + 2L, colNames = FALSE)
  openxlsx::addWorksheet(wb, "Info")
  openxlsx::writeData(wb, "Info", righe, colNames = FALSE)
  openxlsx::saveWorkbook(wb, f_v, overwrite = TRUE)
})
r <- e$rc_da_excel(f_v)
prova("vecchio programma: griglia, numeri e trattamenti come nel file",
      !length(diversi(r$cap, v, setdiff(CAMPI, c("metodo", "sezioni")))))
prova("vecchio programma: nome, data, anno, codice e file della prova",
      r$info$prova == "Prova_vecchia" && r$info$anno == "2025/26" && r$info$codice == "VC1" &&
        r$cap$data == "05/11/2025" && r$cap$fileNomi == "VECCHIA.NOM" &&
        r$cap$filePosizioni == "VECCHIA.SCH" && isTRUE(r$info$avanzata))
testServer(e$server, {
  session$setInputs(rc_inverti_macchina = TRUE, rc_riapri = carica(f_v))
  session$setInputs(useMultipleMethods = TRUE, nomProva2 = "Prova_vecchia",
                    valutazione2 = "2025/26", codice2 = "VC1", rc_inverti_macchina = FALSE)
  x <- output$downloadExcel2
  f <- openxlsx::getSheetNames(x)
  prova("vecchio programma: riesportato nel formato nuovo, con la scheda Dati",
        all(c("Info", "Griglia Campo", "Matrice Dati", SCHEDA) %in% f) &&
          !length(diversi(e$rc_da_excel(x)$cap, v, setdiff(CAMPI, c("metodo", "sezioni")))))
})
prova("un file che non e' una randomizzazione viene rifiutato con un messaggio",
      inherits(tryCatch(e$rc_da_excel(pred), error = function(x) x), "error") &&
        inherits(tryCatch(e$rc_da_excel(f_aex), error = function(x) x), "error"))

# ============================================================================
#  Alpha-Lattice
# ============================================================================
f_al <- file.path(TMP, "entries.txt"); writeLines(sprintf("Linea %02d", 1:20), f_al)
confronta_alpha <- function(a, b) {
  a <- a[order(a$replication, a$block, a$pos), ]; b <- b[order(b$replication, b$block, b$pos), ]
  nrow(a) == nrow(b) && all(as.character(a$trt) == as.character(b$trt)) &&
    all(a$plots == b$plots) && all(a$block == b$block) && all(a$nome == b$nome) &&
    all(a$pos == b$pos)
}
testServer(e$server, {
  # agricolae writes the design summary to the console: not needed here
  invisible(capture.output(
    session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, file_txt = carica(f_al),
                      al_prova = "Alpha: orzo 2027", al_anno = "2026/27", al_codice = "AL27",
                      al_inverti_macchina = TRUE, run = 1)))
  S$al <- alpha_mappa()
  S$al_blocco <- alpha_blocco(S$al, 2)
  S$xa <- file.path(TMP, "alpha.xlsx")
  file.copy(output$downloadData, S$xa, overwrite = TRUE)
  prova("Alpha: disegno generato, 40 parcelle con i loro nomi",
        nrow(S$al) == 40L && all(S$al$nome == sprintf("Linea %02d", as.integer(S$al$trt))) &&
          !is.null(output$table_output))
  prova("Alpha: il file prende il nome della prova",
        al_nome_predefinito() == "Alpha orzo 2027")
  session$setInputs(al_prova = "")
  prova("Alpha: senza nome della prova resta il nome di prima",
        al_nome_predefinito() == paste0("Alpha_Lattice_Design_", Sys.Date()))
  session$setInputs(n_trt = 21, run = 2)
  prova("Alpha: valori che non tornano non toccano il disegno fatto e i suoi nomi",
        confronta_alpha(alpha_mappa(), S$al))
})
f <- openxlsx::getSheetNames(S$xa)
g <- foglio(S$xa, "Griglia Campo")[[1]]
prova("Alpha: Excel con Info, Dati e Griglia Campo; nome, codice e anno in testa",
      identical(f, c("Info", "Dati", "Griglia Campo")) &&
        any(g == "PROVA:  Alpha: orzo 2027", na.rm = TRUE) &&
        any(g == "ANNO VALUTAZIONE: 2026/27", na.rm = TRUE) &&
        any(grepl("AL27", g, fixed = TRUE)))
r <- e$al_da_excel(S$xa)
prova("Alpha: riaperto, misure e dati della prova",
      r$t == 20L && r$k == 4L && r$r == 2L && identical(r$dal_basso, FALSE) &&
        r$info$prova == "Alpha: orzo 2027" && r$info$anno == "2026/27" &&
        r$info$codice == "AL27" && r$info$file == "entries")
testServer(e$server, {
  session$setInputs(al_inverti_macchina = FALSE, al_riapri = carica(S$xa))
  session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, al_prova = "Alpha: orzo 2027",
                    al_anno = "2026/27", al_codice = "AL27", al_inverti_macchina = TRUE)
  df <- alpha_mappa()
  b <- alpha_blocco(df, 2)
  prova("Alpha: riaperto nel programma, stesso disegno e stessa mappa",
        confronta_alpha(df, S$al) && identical(b$nome, S$al_blocco$nome) &&
          identical(b$mac, S$al_blocco$mac) && identical(b$cam, S$al_blocco$cam) &&
          !is.null(output$table_output) && !is.null(output$preview_maps))
  prova("Alpha: riesportato, griglia e dati della prova identici", {
    x <- output$downloadData
    identical(foglio(x, "Griglia Campo"), foglio(S$xa, "Griglia Campo")) &&
      identical(foglio(x, "Info"), foglio(S$xa, "Info"))
  })
})
prova("un RCBD non si riapre come Alpha-Lattice, e viceversa",
      inherits(tryCatch(e$al_da_excel(S$x), error = function(x) x), "error") &&
        inherits(tryCatch(e$rc_da_excel(S$xa), error = function(x) x), "error"))

# ============================================================================
#  Matrice Dati sheet with all borders
# ============================================================================
local({
  wb <- openxlsx::createWorkbook()
  m <- data.frame(Trattamento = 1:3, Genotipo = c("A", "B", "C"),
                  Rip_1_Macchina = c(3L, 2L, 1L), Rip_1_Campo = c(1L, NA, 3L))
  e$xl_matrice(wb, m, "Prova bordi")
  sottile <- function(s) all(vapply(c("borderTop", "borderBottom", "borderLeft", "borderRight"),
                                    function(k) identical(s$style[[k]], "thin"), logical(1)))
  st <- Filter(function(s) identical(s$sheet, "Matrice Dati") && sottile(s), wb$styleObjects)
  celle <- unique(do.call(rbind, lapply(st, function(s) cbind(s$rows, s$cols))))
  prova("Matrice Dati: tabella e intestazione con tutti i bordi, titolo senza",
        !is.null(celle) && nrow(celle) == 4L * 4L && all(celle[, 1] %in% 3:6) &&
          all(celle[, 2] %in% 1:4))
})

# ============================================================================
#  The Excel file of the randomization opened from FILES as a data file
# ============================================================================
# the Data sheet of the advanced mode file, with one column of measurements
sc0 <- scheda_di(S$x)
prod <- round(seq(5, 8, length.out = nrow(sc0)), 2)
f_ril <- file.path(TMP, "con_produzione.xlsx")
local({
  wb <- openxlsx::loadWorkbook(S$x)
  openxlsx::writeData(wb, SCHEDA, prod, startCol = 6, startRow = 2, colNames = FALSE)
  openxlsx::saveWorkbook(wb, f_ril, overwrite = TRUE)
})
f_dati <- file.path(TMP, "dati_qualunque.xlsx")
openxlsx::write.xlsx(data.frame(parcella = 1:3, resa = c(5.1, 6.2, 7.3)), f_dati)

prova("dati dal file della randomizzazione: la scheda Dati, con i rilievi",
      {
        r <- e$rr_dati_randomizzazione(f_ril)
        !is.null(r) && r$nome == SCHEDA && r$dal_file && identical(names(r$dati), names(sc0)) &&
          isTRUE(all.equal(as.numeric(r$dati[[6]]), prod))
      })
prova("dati da un Excel qualunque o da un Alpha-Lattice: nessuna randomizzazione",
      is.null(e$rr_dati_randomizzazione(f_dati)) && is.null(e$rr_dati_randomizzazione(S$xa)))
prova("dati da un file senza scheda: lo schema nelle colonne della maschera", {
  r <- e$rr_dati_randomizzazione(f_senza)
  !is.null(r) && !r$dal_file && r$nome == SCHEDA && identical(names(r$dati), COLONNE) &&
    nrow(r$dati) == 36L
})
if (exists("dati_leggi", envir = e, inherits = FALSE)) {
  o <- e$dati_leggi(f_ril)
  t <- e$dati_leggi_tabella(f_ril)
  prova("Res, lettura di un Excel come file dati (Analisi Prove, piu' anni): scheda Dati",
        nrow(o$data) == nrow(sc0) && identical(o$vars$name, names(sc0)) &&
          o$vars$type[6] == "NUMERIC" && identical(names(t), names(sc0)) &&
          identical(e$dati_leggi(f_dati)$vars$name, c("parcella", "resa")))
}

testServer(e$server, {
  session$setInputs(f_upload = carica(f_ril))
  o <- rv$obj
  prova("FILES: il file della randomizzazione diventa il file attivo, con i rilievi",
        !is.null(o) && nrow(o$data) == nrow(sc0) && identical(o$vars$name, names(sc0)) &&
          isTRUE(all.equal(as.numeric(o$data[[6]]), prod, tolerance = 1e-5)) &&
          o$vars$type[6] == "NUMERIC" && grepl("con_produzione", output$filebar, fixed = TRUE))
  cap <- session$userData$rcbd_capture()
  prova("FILES: la prova si apre anche in RAND RCBD, con la sua scheda",
        !is.null(cap) && !length(diversi(cap, S$cap, setdiff(CAMPI, c("metodo", "sezioni")))) &&
          identical(rc_scheda()$nome, SCHEDA) && grepl("riaperta", output$rc_riapri_stato))
  session$setInputs(ip_add_mem = 1)
  prova("Analisi Prove: il file attivo entra nell'elenco delle prove",
        length(rv$int_raw) == 1L && nrow(rv$int_raw[[1]]$d) == nrow(sc0))
  if (exists("elab_df", inherits = TRUE))
    prova("Elaborazione dati: lavora sul file attivo", nrow(elab_df()) == nrow(sc0))
  if (exists("excel_dati", inherits = TRUE))
    prova("Crea_Stat_R, importazione e unione dei rilievi da Excel: scheda Dati",
          identical(names(excel_dati(f_ril, "con_produzione.xlsx")), names(sc0)) &&
            identical(names(excel_dati(f_dati, "dati_qualunque.xlsx")), c("parcella", "resa")))

  session$setInputs(file_chiudi = 1); session$setInputs(file_chiudi_ok = 1)
  prova("Chiudi il file: il file attivo si chiude, la prova in RAND RCBD resta",
        is.null(rv$obj) && !is.null(session$userData$rcbd_capture()))

  session$setInputs(rc_svuota = 1)
  prova("Svuota la prova: prima chiede conferma", !is.null(session$userData$rcbd_capture()))
  session$setInputs(rc_svuota_ok = 1)
  prova("Svuota la prova: pagina RAND RCBD vuota",
        is.null(session$userData$rcbd_capture()) && is.null(rv$rc_scheda) &&
          is.null(aex_schema()) && startsWith(output$rc_riapri_stato, "Nessuna randomizzazione"))
  session$setInputs(rc_riapri = carica(f_ril, "di_nuovo.xlsx"))
  prova("dopo averla svuotata la prova si riapre",
        !is.null(session$userData$rcbd_capture()) && identical(rc_scheda()$nome, SCHEDA))

  session$setInputs(rc_svuota = 2, rc_svuota_ok = 2)
  session$setInputs(f_dir = TMP, f_file = "dati_qualunque.xlsx", f_open = 1)
  prova("FILES: un Excel qualunque si apre come prima e non tocca RAND RCBD",
        identical(rv$obj$vars$name, c("parcella", "resa")) &&
          is.null(session$userData$rcbd_capture()))
  session$setInputs(f_file = "con_produzione.xlsx", f_open = 2)
  prova("FILES da cartella: file attivo e prova in RAND RCBD",
        nrow(rv$obj$data) == nrow(sc0) && !is.null(session$userData$rcbd_capture()))
})

cat(sprintf("\n%s: %d prove, %d non riuscite\n", NOME, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
