# ===========================================================================
#  tests/collaudo_riapri.R
#  Check of the reopening of the randomizations and of the Data sheet:
#
#    - the Excel file takes the trial name;
#    - on the grid sheet there is the EVALUATION YEAR line;
#    - the Excel file carries the Data sheet (in advanced mode too) with the
#      trial layout in the template columns;
#    - reopening the Excel file gives back the same grid, the same matrix and
#      the same data, and exporting again gives the same file;
#    - an AEX/MEX file is added to a reopened trial, or rebuilds it;
#    - the template can be changed;
#    - the files of the old program (Tabella1 / Tabella2) are reopened too;
#    - the same for the Alpha-Lattice;
#    - the Excel files made in Italian are reopened too.
#
#  The program runs in English (option creastat.lingua = "en").
#
#  Usage:   Rscript tests/collaudo_riapri.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
NOME <- basename(DIR)
suppressMessages(library(shiny))
# program in English, without touching the saved-language file
options(creastat.lingua = "en", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   error:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-76s %s\n", descr, if (r) "ok" else "FAILED"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))

TMP <- file.path(tempdir(), "test_reopen"); dir.create(TMP, showWarnings = FALSE)
carica <- function(p, nome = basename(p))
  data.frame(name = nome, size = file.size(p), type = "", datapath = p,
             stringsAsFactors = FALSE)
S <- new.env()   # what passes from one session to another

# --- comparison tools --------------------------------------------------------
CAMPI <- c("nome", "posizione", "rip", "occorrenza", "campo", "macchina", "bande",
           "nomi", "larghezza", "altezza", "ripetizioni", "trattamenti",
           "numeroIniziale", "metodo", "sezioni", "macchinaDalBasso")
#' The fields in which two randomizations differ (none = they are the same).
diversi <- function(a, b, campi = CAMPI) {
  # in advanced mode the matrix of the positions carries the count of the
  # numbers that fell outside the grid: it is not part of the layout
  attr(a$posizione, "fuori") <- NULL; attr(b$posizione, "fuori") <- NULL
  d <- campi[!vapply(campi, function(k) isTRUE(all.equal(a[[k]], b[[k]])), logical(1))]
  if (length(d)) cat("   different fields:", paste(d, collapse = ", "), "\n")
  d
}
foglio <- function(file, nome)
  openxlsx::read.xlsx(file, sheet = nome, colNames = FALSE, skipEmptyRows = FALSE,
                      skipEmptyCols = FALSE)
#' Two Excel files with the same sheets and the same cells.
stesso_file <- function(a, b) {
  fa <- openxlsx::getSheetNames(a); fb <- openxlsx::getSheetNames(b)
  if (!identical(fa, fb)) { cat("   sheets:", fa, "/", fb, "\n"); return(FALSE) }
  ok <- vapply(fa, function(f) {
    x <- foglio(a, f); y <- foglio(b, f)
    identical(dim(x), dim(y)) &&
      identical(unname(lapply(x, as.character)), unname(lapply(y, as.character)))
  }, logical(1))
  if (!all(ok)) cat("   different sheets:", fa[!ok], "\n")
  all(ok)
}
# the name of the sheet with the trial data in the Excel file (until 10/11/2026
# it was AEX, or MEX in advanced mode: those files must still be reopened)
SCHEDA <- "Data"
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
# spaces, digits only, and two items with the same name
nomi12 <- c("EXAMPLE", "National forage barley two-row", "KWS TONIC", "12345",
            "XX TRIAL", "XYZ FIELD", "SY 218-1 (hybrid)", "Atomo", "Quench",
            "Line 17/4 Fiorenzuola selection", "BORDER", "BORDER")
f_nomi <- file.path(TMP, "BARLEY27.txt"); writeLines(nomi12, f_nomi)
set.seed(11)
f_pos <- file.path(TMP, "BARLEY27_positions.txt")
# the positions count the plots from 1; on the grid the field numbers start
# from the starting number given in the configuration (here 101)
writeLines(as.character(sample(36)), f_pos)
PROVA <- "Nat. barley: Forage / NC *2027*"
ATTESO <- "Nat. barley Forage NC 2027"

# ============================================================================
#  Calculation functions
# ============================================================================
# When the program starts, Shiny reads by itself all the files of the R/
# folder, outside the server: only what loads by itself can be there.
prova("the files of the R/ folder load by themselves, as at Shiny start-up", {
  amb <- new.env(parent = globalenv())
  for (f in sort(list.files(file.path(DIR, "R"), pattern = "\\.[rR]$", full.names = TRUE)))
    sys.source(f, envir = amb)
  TRUE
})
prova("file name: the characters Windows does not accept are removed",
      e$rr_nome_file(PROVA) == ATTESO &&
        e$rr_nome_file("  trial.  ") == "trial" &&
        e$rr_nome_file("", "x") == "x" && e$rr_nome_file(NULL, "x") == "x" &&
        e$rr_nome_file("???", "x") == "x")
pred <- e$rr_maschera_predefinita(e$APP_DIR)
prova("default template: Template/Template_Triticum_Biomass.xlsx",
      normalizePath(pred, "/") ==
        normalizePath(file.path(DIR, "Template", "Template_Triticum_Biomass.xlsx"), "/"))
maschera <- e$rr_leggi_maschera(pred)
COLONNE <- if (is.null(maschera)) e$RR_COLONNE_SCHEMA else names(maschera)
cat(sprintf("   template: %s (%d columns)\n", if (nzchar(pred)) pred else "none",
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
                      nomProva1 = PROVA, valutazione1 = "2026/27", codice1 = "BARLEY27",
                      larghezza1 = caso$base, ripetizioni1 = 3, trattamenti1 = 12,
                      numeroIniziale1 = 101, rc_metodo = caso$metodo, rc_sezioni = 0,
                      rc_inverti_macchina = !caso$inverti, genera1 = 1)
    S$cap <- session$userData$rcbd_capture()
    S$schema <- aex_schema()
    S$matrice <- rc_matrice()
    S$nome_file <- rc_nome_predefinito(1)
    S$x <- file.path(TMP, "first.xlsx")
    file.copy(output$downloadExcel1, S$x, overwrite = TRUE)
    S$scheda <- rc_scheda()
    S$tabella1 <- as.character(output$tabella1$html)
    invisible(output$rc_riapri_stato); invisible(output$rc_scheda_prev)
  })
  if (identical(caso$metodo, "sezioni") && caso$base == 4L) {
    prova("the file takes the trial name", S$nome_file == ATTESO)
    f <- openxlsx::getSheetNames(S$x)
    prova("Excel: sheets Info, Field Grid, Data Matrix and Data sheet at the end",
          all(c("Info", "Field Grid", "Data Matrix", SCHEDA) %in% f) &&
            f[length(f)] == SCHEDA && !any(c("AEX", "MEX") %in% f))
    g <- foglio(S$x, "Field Grid")[[1]]
    k <- which(g == "EVALUATION YEAR: 2026/27")
    prova("Field Grid: EVALUATION YEAR below the trial code line",
          length(k) == 1L && grepl("^TRIAL CODE", g[k - 1L]) &&
            grepl("BARLEY27", g[k - 1L], fixed = TRUE))
    sc <- scheda_di(S$x)
    prova("Data sheet: the columns are those of the template",
          identical(names(sc), COLONNE))
    prova("Data sheet: replicate, treatment, plot and name in their place",
          nrow(sc) == 36L && all(sc[[1]] == S$schema$rep) && all(sc[[2]] == S$schema$trt) &&
            all(sc[[3]] == S$schema$plot) && all(as.character(sc[[5]]) == S$schema$name) &&
            all(is.na(sc[[4]])))
    prova("Data sheet: the template used is written in the Info sheet", {
      i <- openxlsx::read.xlsx(S$x, sheet = "Info")
      i$Value[i$Description == "Template"] == S$scheda$maschera &&
        i$Value[i$Description == "Starting number"] == "101" &&
        i$Value[i$Description == "Method"] == "sections"
    })
    prova("Data Matrix: trial title above the table, in the file and on screen", {
      md <- foglio(S$x, "Data Matrix")
      md[1, 1] == paste("BARLEY27 -", PROVA) && all(is.na(unlist(md[2, ]))) &&
        md[3, 1] == "Treatment" && md[3, 2] == "Genotype" &&
        identical(as.integer(md[-(1:3), 1]), S$matrice$Treatment) &&
        grepl(paste("BARLEY27 -", PROVA), S$tabella1, fixed = TRUE) &&
        grepl("table-bordered", S$tabella1, fixed = TRUE)
    })
  }
  r <- e$rc_da_excel(S$x)
  prova(paste0(et, ": reopened, the randomization is the same"),
        !length(diversi(r$cap, S$cap)) && !length(r$avvisi))
  prova(paste0(et, ": reopened, trial name, year and code"),
        r$info$prova == PROVA && r$info$anno == "2026/27" && r$info$codice == "BARLEY27" &&
          !r$info$avanzata && r$cap$fileNomi == "BARLEY27")
  testServer(e$server, {
    session$setInputs(rc_inverti_macchina = caso$inverti, rc_riapri = carica(S$x))
    cap <- session$userData$rcbd_capture()
    # the program fills in the configuration: here it is done by hand, as the
    # browser would do receiving the values
    session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA,
                      valutazione1 = "2026/27", codice1 = "BARLEY27",
                      larghezza1 = cap$larghezza, ripetizioni1 = cap$ripetizioni,
                      trattamenti1 = cap$trattamenti, numeroIniziale1 = cap$numeroIniziale,
                      rc_inverti_macchina = !cap$macchinaDalBasso)
    S$cap2 <- session$userData$rcbd_capture()
    S$matrice2 <- rc_matrice()
    S$griglia_ok <- !is.null(output$tabella2Display) && !is.null(output$rc_registro_ui)
    S$x2 <- file.path(TMP, "second.xlsx")
    file.copy(output$downloadExcel1, S$x2, overwrite = TRUE)
  })
  prova(paste0(et, ": in the program, grid and matrix as before"),
        !length(diversi(S$cap2, S$cap)) && identical(S$matrice2, S$matrice) && S$griglia_ok)
  prova(paste0(et, ": exported again, the Excel file is identical"), stesso_file(S$x, S$x2))
}

# --- the Data sheet of the reopened file stays that of the file -------------------
# (S still carries the last case of the loop)
f_mod <- file.path(TMP, "with_measurements.xlsx")
wb <- openxlsx::loadWorkbook(S$x)
if (length(COLONNE) >= 6L)
  openxlsx::writeData(wb, SCHEDA, 7.25, startCol = 6, startRow = 2, colNames = FALSE)
openxlsx::saveWorkbook(wb, f_mod, overwrite = TRUE)
f_senza <- file.path(TMP, "without_sheet.xlsx")
wb <- openxlsx::loadWorkbook(S$x); openxlsx::removeWorksheet(wb, SCHEDA)
openxlsx::saveWorkbook(wb, f_senza, overwrite = TRUE)
f_aex <- file.path(TMP, "BARLEY27.AEX"); scrivi_aex(S$schema, f_aex)
# the same layout, but with the treatment numbers of the two BORDER items swapped
scambiato <- S$schema
scambiato$trt <- ifelse(S$schema$trt == 11, 12, ifelse(S$schema$trt == 12, 11, S$schema$trt))
f_mex <- file.path(TMP, "BARLEY27.MEX"); scrivi_aex(scambiato, f_mex)
# the layout of another trial
altro <- data.frame(rep = rep(1:2, each = 8), trt = c(sample(8), sample(8)), plot = 1:16,
                    stringsAsFactors = FALSE)
altro$name <- sprintf("OTHER%02d", altro$trt)
f_altro <- file.path(TMP, "OTHER.AEX"); scrivi_aex(altro, f_altro)

prova("reading the AEX layout: the same as written", {
  s <- e$rr_leggi_aex(f_aex)
  all(s$rep == S$schema$rep) && all(s$trt == S$schema$trt) &&
    all(s$plot == S$schema$plot) && all(s$name == trimws(S$schema$name))
})

if (length(COLONNE) >= 6L)
  testServer(e$server, {
    session$setInputs(rc_riapri = carica(f_mod))
    cap <- session$userData$rcbd_capture()
    session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                      codice1 = "BARLEY27", rc_inverti_macchina = !cap$macchinaDalBasso)
    sc <- scheda_di(output$downloadExcel1)
    prova("Data sheet of the reopened file: the measurements already written stay",
          isTRUE(sc[[6]][1] == 7.25) && identical(names(sc), COLONNE))
  })

# --- the files where the sheet is still called AEX or MEX -------------------------
# made with the program until 10/11/2026: they are reopened with their
# measurements, and when exported again the sheet takes the new name
if (length(COLONNE) >= 6L)
  for (vecchio in c("AEX", "MEX")) {
    f_vs <- file.path(TMP, paste0("sheet_", vecchio, ".xlsx"))
    wb <- openxlsx::loadWorkbook(f_mod)
    openxlsx::renameWorksheet(wb, SCHEDA, vecchio)
    openxlsx::saveWorkbook(wb, f_vs, overwrite = TRUE)
    r <- e$rc_da_excel(f_vs)
    prova(sprintf("file with the sheet called %s: reopened, with the measurements", vecchio),
          vecchio %in% openxlsx::getSheetNames(f_vs) && !is.null(r$scheda) &&
            isTRUE(r$scheda$dati[[6]][1] == 7.25) && !length(diversi(r$cap, S$cap)))
    d <- e$rr_dati_randomizzazione(f_vs)
    prova(sprintf("file with the %s sheet: from FILES the data are those of the sheet", vecchio),
          !is.null(d) && d$dal_file && isTRUE(d$dati[[6]][1] == 7.25))
    testServer(e$server, {
      session$setInputs(rc_riapri = carica(f_vs))
      cap <- session$userData$rcbd_capture()
      session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                        codice1 = "BARLEY27", rc_inverti_macchina = !cap$macchinaDalBasso)
      x <- output$downloadExcel1
      prova(sprintf("file with the %s sheet: exported again, the sheet is called Data", vecchio),
            SCHEDA %in% openxlsx::getSheetNames(x) && !vecchio %in% openxlsx::getSheetNames(x) &&
              isTRUE(scheda_di(x)[[6]][1] == 7.25) && stesso_file(x, f_mod))
    })
  }

# ============================================================================
#  Inserting the AEX / MEX file
# ============================================================================
testServer(e$server, {
  session$setInputs(larghezza1 = 1, larghezza2 = 1, rc_inverti_macchina = !S$cap$macchinaDalBasso,
                    rc_riapri = carica(f_senza))
  prova("Excel without sheet: reopened, the sheet is derived from the grid",
        is.null(rv$rc_scheda) && grepl("grid", e$tr_testo(rc_scheda()$origine)))
  session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                    codice1 = "BARLEY27", larghezza1 = S$cap$larghezza,
                    rc_aex_file = carica(f_aex))
  s <- rc_scheda()
  prova("AEX inserted on a reopened trial: added, the grid does not change",
        identical(rv$rc_aex$nome, "BARLEY27.AEX") && s$nome == SCHEDA &&
          grepl("BARLEY27.AEX", s$origine, fixed = TRUE) &&
          !length(diversi(session$userData$rcbd_capture(), S$cap)))
  x <- output$downloadExcel1
  prova("AEX inserted: the Excel file now has the sheet, the same as before",
        stesso_file(x, S$x))

  # the MEX file carries the same plot numbers but two treatments swapped
  session$setInputs(rc_aex_file = carica(f_mex))
  cap <- session$userData$rcbd_capture()
  k <- match(scambiato$plot, cap$campo)
  prova("MEX inserted: treatment numbers taken from the file, the sheet stays Data",
        all(cap$posizione[k] == scambiato$trt) && identical(cap$campo, S$cap$campo) &&
          identical(cap$nome, S$cap$nome) && rc_scheda()$nome == SCHEDA &&
          SCHEDA %in% openxlsx::getSheetNames(output$downloadExcel1) &&
          !"MEX" %in% openxlsx::getSheetNames(output$downloadExcel1))

  # the layout of another trial is not added: confirmation is asked
  session$setInputs(rc_aex_file = carica(f_altro))
  prova("AEX of another trial: the open trial stays, waiting for confirmation",
        !is.null(rv$rc_aex_attesa) &&
          identical(session$userData$rcbd_capture()$campo, S$cap$campo))
  session$setInputs(larghezza1 = 4, rc_aex_ricostruisci = 1)
  cap <- session$userData$rcbd_capture()
  prova("AEX of another trial: after confirmation the layout comes from that file",
        is.null(rv$rc_aex_attesa) && cap$origine == "aex" && cap$larghezza == 4L &&
          cap$altezza == 4L && cap$trattamenti == 8L && cap$ripetizioni == 2L &&
          all(cap$posizione[match(altro$plot, cap$campo)] == altro$trt))
})

testServer(e$server, {
  session$setInputs(useMultipleMethods = FALSE, larghezza1 = 4, larghezza2 = 1,
                    codice1 = "", rc_inverti_macchina = TRUE, rc_aex_file = carica(f_aex))
  cap <- session$userData$rcbd_capture()
  k <- match(S$schema$plot, cap$campo)
  prova("AEX alone: the layout rebuilds the trial with the given base",
        !is.null(cap) && cap$larghezza == 4L && cap$altezza == 9L &&
          cap$numeroIniziale == 101L && all(cap$posizione[k] == S$schema$trt) &&
          all(cap$rip[k] == S$schema$rep) && all(cap$nome[k] == trimws(S$schema$name)))
  session$setInputs(larghezza1 = 6)
  cap <- session$userData$rcbd_capture()
  prova("AEX alone: changing the base the grid is redone",
        cap$larghezza == 6L && cap$altezza == 6L &&
          identical(cap$campo, e$rc_numeri(6L, 6L, 101L)$campo) &&
          all(cap$posizione[match(S$schema$plot, cap$campo)] == S$schema$trt))
  s <- aex_schema()
  prova("AEX alone: the resulting layout is the one of the file",
        all(s$rep == S$schema$rep) && all(s$trt == S$schema$trt) &&
          all(s$plot == S$schema$plot) && all(s$name == trimws(S$schema$name)))
  # --- template ---
  f_m <- file.path(TMP, "my_template.xlsx")
  mia <- c("rep", "trt", "plot", "service", "name", "HEIGHT cm", "HEADING DATE")
  openxlsx::write.xlsx(as.data.frame(matrix(nrow = 0, ncol = 7, dimnames = list(NULL, mia)),
                                     check.names = FALSE), f_m)
  session$setInputs(rc_maschera_file = carica(f_m))
  sc <- scheda_di(output$downloadExcel1)
  prova("template changed: the sheet takes the new columns",
        identical(names(sc), mia) && all(sc[[3]] == S$schema$plot) &&
          rc_scheda()$maschera == "my_template.xlsx")
  session$setInputs(rc_maschera_file = carica(f_aex, "not_a_template.xlsx"))
  prova("template that cannot be read: the previous one stays",
        identical(rv$rc_maschera$nome, "my_template.xlsx"))
})

# ============================================================================
#  Encoding of the text files, spaces around the names, template without "misc"
# ============================================================================
cp1252 <- function(x) iconv(enc2utf8(x), "UTF-8", "CP1252", toRaw = TRUE)[[1]]
scrivi_byte <- function(b, path) {
  con <- file(path, open = "wb"); on.exit(close(con)); writeBin(b, con); path
}
# a names file like those of the old programs: Windows-1252, CR LF line
# ends, a name padded with trailing spaces to a fixed width, one with
# trailing non-breaking spaces, one with leading spaces
nomi_w <- c(paste0("BENTE", strrep(" ", 26)), "NS Snežana", "Nataša",
            "FANDAGA  ", "  CLARINETTE", "KÄÄs")
attesi <- c("BENTE", "NS Snežana", "Nataša", "FANDAGA", "CLARINETTE", "KÄÄs")
f_w <- scrivi_byte(cp1252(paste0(paste(nomi_w, collapse = "\r\n"), "\r\n")),
                   file.path(TMP, "N5_cp1252.txt"))
# the same in UTF-8 with the mark Notepad puts at the start
f_u <- scrivi_byte(c(as.raw(c(0xEF, 0xBB, 0xBF)),
                     charToRaw(enc2utf8(paste(nomi_w, collapse = "\n")))),
                   file.path(TMP, "N5_utf8.txt"))
# the two templates of Crea_Stat_R (Italian) and their English copies
CLASSICA <- c("rep", "treatment number", "Plot number", "varie", "variety name",
              "PRODUZIONE BIOMASSA t/ha", "NOTE")
M2 <- c("CODICE RIPETIZIONE", "CODICE GENOTIPO", "NUMERO DI CAMPO", "NOME VARIETA'",
        "PRODUZIO-NE t/ha", "PRODUZIO-NE kg/parcella", "NOTE")
CLASSIC_EN <- c("rep", "treatment number", "Plot number", "misc", "variety name",
                "BIOMASS YIELD t/ha", "NOTES")
M2_EN <- c("REPLICATE CODE", "GENOTYPE CODE", "FIELD NUMBER", "VARIETY NAME",
           "YIELD t/ha", "YIELD kg/plot", "NOTES")
f_m2 <- file.path(TMP, "template_2.xlsx")
openxlsx::write.xlsx(as.data.frame(matrix(nrow = 0, ncol = length(M2_EN), dimnames = list(NULL, M2_EN)),
                                   check.names = FALSE), f_m2)

prova("name column: fifth in the classic template, fourth without 'misc'",
      identical(unname(e$rr_colonne_disegno(CLASSICA)), c(1L, 2L, 3L, 5L)) &&
        identical(unname(e$rr_colonne_disegno(M2)), c(1L, 2L, 3L, 4L)) &&
        identical(unname(e$rr_colonne_disegno(CLASSIC_EN)), c(1L, 2L, 3L, 5L)) &&
        identical(unname(e$rr_colonne_disegno(M2_EN)), c(1L, 2L, 3L, 4L)) &&
        identical(unname(e$rr_colonne_disegno(e$RR_COLONNE_SCHEMA)), c(1L, 2L, 3L, 5L)) &&
        identical(unname(e$rr_colonne_disegno(c("a", "b", "c", "d", "e"))), c(1L, 2L, 3L, 4L)) &&
        identical(unname(e$rr_colonne_disegno(c("a", "b", "c", "misc", "e"))), c(1L, 2L, 3L, 5L)))
prova("the two English templates of the program: name in the right column", {
  t1 <- names(e$rr_leggi_maschera(file.path(DIR, "Template", "Template_Triticum_Biomass.xlsx")))
  t2 <- names(e$rr_leggi_maschera(file.path(DIR, "Template", "Template_Barley.xlsx")))
  e$rr_colonne_disegno(t1)[["name"]] == 5L && e$rr_colonne_disegno(t2)[["name"]] == 4L &&
    !any(grepl("PRODUZIONE|RIPETIZIONE|VARIETA", c(t1, t2)))
})

testServer(e$server, {
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_w), nomProva1 = "Spaces",
                    valutazione1 = "", codice1 = "", larghezza1 = 3, ripetizioni1 = 2,
                    trattamenti1 = 6, numeroIniziale1 = 1, rc_metodo = "sezioni",
                    rc_sezioni = 0, rc_inverti_macchina = TRUE, genera1 = 1)
  cap <- session$userData$rcbd_capture()
  prova("names from a Windows-1252 file with spaces around: read right, no spaces",
        identical(cap$nomi, attesi))
  x <- output$downloadExcel1
  celle <- unlist(foglio(x, "Field Grid"))
  celle <- celle[!is.na(celle) & grepl("\n", celle, fixed = TRUE)]
  riga_nome <- vapply(strsplit(celle, "\n", fixed = TRUE), `[`, character(1), 2)
  prova("Excel grid: BENTE centred in the cell like the other names",
        sum(riga_nome == paste0(strrep(" ", 6), "BENTE")) == 2L &&
          !any(grepl("BENTE ", riga_nome, fixed = TRUE)))
  sc <- scheda_di(x)
  prova("Data sheet: the names with their letters",
        all(attesi %in% sc[[e$rr_colonne_disegno(names(sc))[["name"]]]]))
  session$setInputs(fileGen1 = carica(f_u), genera1 = 2)
  prova("the same file in UTF-8, with the Notepad mark at the start: same names",
        identical(session$userData$rcbd_capture()$nomi, attesi))

  # the template without the "misc" column: the name goes in the fourth column
  session$setInputs(rc_maschera_file = carica(f_m2))
  sc <- scheda_di(output$downloadExcel1)
  s <- aex_schema()
  prova("template without 'misc': name in the VARIETY NAME column, yield empty",
        identical(names(sc), M2_EN) && all(sc[[4]] == s$name) && all(is.na(sc[[5]])) &&
          all(sc[[3]] == s$plot) && all(sc[[2]] == s$trt) && all(sc[[1]] == s$rep))
})

sch_w <- data.frame(rep = c(1, 1, 2, 2), trt = c(1, 2, 2, 1), plot = 1:4,
                    name = c("NS Snežana", "Nataša", "Nataša", "NS Snežana"),
                    stringsAsFactors = FALSE)
righe_w <- sprintf(" %d ,  %d,   %d ,    %s", sch_w$rep, sch_w$trt, sch_w$plot, sch_w$name)
f_aw <- scrivi_byte(c(cp1252(paste0(paste(righe_w, collapse = "\r\n"), "\r\n")), as.raw(0x1A)),
                    file.path(TMP, "FR_cp1252.MEX"))
f_au <- scrivi_byte(charToRaw(enc2utf8(paste0(paste(righe_w, collapse = "\r\n"), "\r\n"))),
                    file.path(TMP, "FR_utf8.MEX"))
prova("AEX/MEX layout in Windows-1252 and in UTF-8: names read with their letters",
      identical(e$rr_leggi_aex(f_aw)$name, sch_w$name) &&
        identical(e$rr_leggi_aex(f_au)$name, sch_w$name))

# ============================================================================
#  RCBD, advanced mode
# ============================================================================
testServer(e$server, {
  session$setInputs(useMultipleMethods = TRUE, fileGen2 = carica(f_nomi), fileGen3 = carica(f_pos),
                    nomProva2 = "", valutazione2 = "2027", codice2 = "BARLEY27",
                    larghezza2 = 6, ripetizioni2 = 3, trattamenti2 = 12, numeroIniziale2 = 101,
                    rc_inverti_macchina = FALSE, genera2 = 1)
  S$cap <- session$userData$rcbd_capture()
  S$matrice <- rc_matrice()
  S$x <- file.path(TMP, "advanced.xlsx")
  file.copy(output$downloadExcel2, S$x, overwrite = TRUE)
  prova("without a trial name the file takes the code", rc_nome_predefinito(2) == "BARLEY27")
  session$setInputs(codice2 = "")
  prova("without name and code: layout_<date>",
        rc_nome_predefinito(2) == paste0("layout_", Sys.Date()))
})
f <- openxlsx::getSheetNames(S$x)
prova("advanced: here too the sheet of the Excel file is called Data",
      SCHEDA %in% f && !any(c("AEX", "MEX") %in% f))
r <- e$rc_da_excel(S$x)
prova("advanced: reopened, the randomization is the same",
      !length(diversi(r$cap, S$cap, setdiff(CAMPI, c("metodo", "sezioni")))) &&
        !length(r$avvisi))
prova("advanced: reopened in advanced mode, with the positions file",
      isTRUE(r$info$avanzata) && r$cap$filePosizioni == "BARLEY27_positions.txt" &&
        r$info$prova == "" && r$info$codice == "BARLEY27" && r$info$anno == "2027")
testServer(e$server, {
  session$setInputs(rc_riapri = carica(S$x))
  session$setInputs(useMultipleMethods = TRUE, nomProva2 = "", valutazione2 = "2027",
                    codice2 = "BARLEY27", rc_inverti_macchina = FALSE)
  prova("advanced: exported again, the Excel file is identical",
        identical(rc_matrice(), S$matrice) && stesso_file(S$x, output$downloadExcel2))
})

# ============================================================================
#  Files of the old program (Tabella1, Tabella2, Info)
# ============================================================================
# numbers with an arrow in front, machines "every column from the bottom",
# trial data in "Item: value" lines below the grid. The old program was
# Italian: the labels stay Italian, as in its files.
su <- intToUtf8(8598L); giu <- intToUtf8(8600L)
set.seed(3)
v <- e$rc_costruisci(nomi12, 4L, 3L, 12L, 1L, "sezioni", 3L, macchina_dal_basso = TRUE)
f_v <- file.path(TMP, "old.xlsx")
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
prova("old program: grid, numbers and treatments as in the file",
      !length(diversi(r$cap, v, setdiff(CAMPI, c("metodo", "sezioni")))))
prova("old program: name, date, year, code and files of the trial",
      r$info$prova == "Prova_vecchia" && r$info$anno == "2025/26" && r$info$codice == "VC1" &&
        r$cap$data == "05/11/2025" && r$cap$fileNomi == "VECCHIA.NOM" &&
        r$cap$filePosizioni == "VECCHIA.SCH" && isTRUE(r$info$avanzata))
testServer(e$server, {
  session$setInputs(rc_inverti_macchina = TRUE, rc_riapri = carica(f_v))
  session$setInputs(useMultipleMethods = TRUE, nomProva2 = "Prova_vecchia",
                    valutazione2 = "2025/26", codice2 = "VC1", rc_inverti_macchina = FALSE)
  x <- output$downloadExcel2
  f <- openxlsx::getSheetNames(x)
  prova("old program: exported again in the new format, with the Data sheet",
        all(c("Info", "Field Grid", "Data Matrix", SCHEDA) %in% f) &&
          !length(diversi(e$rc_da_excel(x)$cap, v, setdiff(CAMPI, c("metodo", "sezioni")))))
})
prova("a file that is not a randomization is refused with a message",
      inherits(tryCatch(e$rc_da_excel(pred), error = function(x) x), "error") &&
        inherits(tryCatch(e$rc_da_excel(f_aex), error = function(x) x), "error"))

# ============================================================================
#  Alpha-Lattice
# ============================================================================
f_al <- file.path(TMP, "entries.txt"); writeLines(sprintf("Line %02d", 1:20), f_al)
confronta_alpha <- function(a, b) {
  a <- a[order(a$replication, a$block, a$pos), ]; b <- b[order(b$replication, b$block, b$pos), ]
  nrow(a) == nrow(b) && all(as.character(a$trt) == as.character(b$trt)) &&
    all(a$plots == b$plots) && all(a$block == b$block) && all(a$nome == b$nome) &&
    all(a$pos == b$pos)
}
testServer(e$server, {
  # agricolae writes the summary of the design to the console: not needed here
  invisible(capture.output(
    session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, file_txt = carica(f_al),
                      al_prova = "Alpha: barley 2027", al_anno = "2026/27", al_codice = "AL27",
                      al_inverti_macchina = TRUE, run = 1)))
  S$al <- alpha_mappa()
  S$al_blocco <- alpha_blocco(S$al, 2)
  S$xa <- file.path(TMP, "alpha.xlsx")
  file.copy(output$downloadData, S$xa, overwrite = TRUE)
  prova("Alpha: design generated, 40 plots with their names",
        nrow(S$al) == 40L && all(S$al$nome == sprintf("Line %02d", as.integer(S$al$trt))) &&
          !is.null(output$table_output))
  prova("Alpha: the file takes the trial name",
        al_nome_predefinito() == "Alpha barley 2027")
  session$setInputs(al_prova = "")
  prova("Alpha: without a trial name the previous name stays",
        al_nome_predefinito() == paste0("Alpha_Lattice_Design_", Sys.Date()))
  session$setInputs(n_trt = 21, run = 2)
  prova("Alpha: values that do not fit do not touch the design made and its names",
        confronta_alpha(alpha_mappa(), S$al))
})
f <- openxlsx::getSheetNames(S$xa)
g <- foglio(S$xa, "Field Grid")[[1]]
prova("Alpha: Excel with Info, Data and Field Grid; name, code and year at the top",
      identical(f, c("Info", "Data", "Field Grid")) &&
        any(g == "TRIAL:  Alpha: barley 2027", na.rm = TRUE) &&
        any(g == "EVALUATION YEAR: 2026/27", na.rm = TRUE) &&
        any(grepl("AL27", g, fixed = TRUE)))
r <- e$al_da_excel(S$xa)
prova("Alpha: reopened, sizes and trial data",
      r$t == 20L && r$k == 4L && r$r == 2L && identical(r$dal_basso, FALSE) &&
        r$info$prova == "Alpha: barley 2027" && r$info$anno == "2026/27" &&
        r$info$codice == "AL27" && r$info$file == "entries")
testServer(e$server, {
  session$setInputs(al_inverti_macchina = FALSE, al_riapri = carica(S$xa))
  session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, al_prova = "Alpha: barley 2027",
                    al_anno = "2026/27", al_codice = "AL27", al_inverti_macchina = TRUE)
  df <- alpha_mappa()
  b <- alpha_blocco(df, 2)
  prova("Alpha: reopened in the program, same design and same map",
        confronta_alpha(df, S$al) && identical(b$nome, S$al_blocco$nome) &&
          identical(b$mac, S$al_blocco$mac) && identical(b$cam, S$al_blocco$cam) &&
          !is.null(output$table_output) && !is.null(output$preview_maps))
  prova("Alpha: exported again, grid and trial data identical", {
    x <- output$downloadData
    identical(foglio(x, "Field Grid"), foglio(S$xa, "Field Grid")) &&
      identical(foglio(x, "Info"), foglio(S$xa, "Info"))
  })
})
prova("an RCBD is not reopened as Alpha-Lattice, and vice versa",
      inherits(tryCatch(e$al_da_excel(S$x), error = function(x) x), "error") &&
        inherits(tryCatch(e$rc_da_excel(S$xa), error = function(x) x), "error"))

# ============================================================================
#  Data Matrix sheet with all the borders
# ============================================================================
local({
  wb <- openxlsx::createWorkbook()
  m <- data.frame(Treatment = 1:3, Genotype = c("A", "B", "C"),
                  Rep_1_Machine = c(3L, 2L, 1L), Rep_1_Field = c(1L, NA, 3L))
  e$xl_matrice(wb, m, "Borders trial")
  sottile <- function(s) all(vapply(c("borderTop", "borderBottom", "borderLeft", "borderRight"),
                                    function(k) identical(s$style[[k]], "thin"), logical(1)))
  st <- Filter(function(s) identical(s$sheet, "Data Matrix") && sottile(s), wb$styleObjects)
  celle <- unique(do.call(rbind, lapply(st, function(s) cbind(s$rows, s$cols))))
  prova("Data Matrix: table and header with all the borders, title without",
        !is.null(celle) && nrow(celle) == 4L * 4L && all(celle[, 1] %in% 3:6) &&
          all(celle[, 2] %in% 1:4))
})

# ============================================================================
#  The Excel file of the randomization opened from FILES as a data file
# ============================================================================
# the Data sheet of the advanced mode file, with a column of measurements
sc0 <- scheda_di(S$x)
prod <- round(seq(5, 8, length.out = nrow(sc0)), 2)
f_ril <- file.path(TMP, "with_yield.xlsx")
local({
  wb <- openxlsx::loadWorkbook(S$x)
  openxlsx::writeData(wb, SCHEDA, prod, startCol = 6, startRow = 2, colNames = FALSE)
  openxlsx::saveWorkbook(wb, f_ril, overwrite = TRUE)
})
f_dati <- file.path(TMP, "any_data.xlsx")
openxlsx::write.xlsx(data.frame(plot = 1:3, yield = c(5.1, 6.2, 7.3)), f_dati)

prova("data from the randomization file: the Data sheet, with the measurements",
      {
        r <- e$rr_dati_randomizzazione(f_ril)
        !is.null(r) && r$nome == SCHEDA && r$dal_file && identical(names(r$dati), names(sc0)) &&
          isTRUE(all.equal(as.numeric(r$dati[[6]]), prod))
      })
prova("data from any Excel file or from an Alpha-Lattice: no randomization",
      is.null(e$rr_dati_randomizzazione(f_dati)) && is.null(e$rr_dati_randomizzazione(S$xa)))
prova("data from a file without sheet: the layout in the template columns", {
  r <- e$rr_dati_randomizzazione(f_senza)
  !is.null(r) && !r$dal_file && r$nome == SCHEDA && identical(names(r$dati), COLONNE) &&
    nrow(r$dati) == 36L
})
prova("reading an Excel file as a data file (Trial Analysis, several years): Data sheet", {
  o <- e$dati_leggi(f_ril)
  t <- e$dati_leggi_tabella(f_ril)
  nrow(o$data) == nrow(sc0) && identical(o$vars$name, names(sc0)) &&
    o$vars$type[6] == "NUMERIC" && identical(names(t), names(sc0)) &&
    identical(e$dati_leggi(f_dati)$vars$name, c("plot", "yield"))
})

testServer(e$server, {
  session$setInputs(f_upload = carica(f_ril))
  o <- rv$obj
  prova("FILES: the randomization file becomes the active file, with the measurements",
        !is.null(o) && nrow(o$data) == nrow(sc0) && identical(o$vars$name, names(sc0)) &&
          isTRUE(all.equal(as.numeric(o$data[[6]]), prod, tolerance = 1e-5)) &&
          o$vars$type[6] == "NUMERIC" && grepl("with_yield", output$filebar, fixed = TRUE))
  cap <- session$userData$rcbd_capture()
  prova("FILES: the trial opens in RAND RCBD too, with its sheet",
        !is.null(cap) && !length(diversi(cap, S$cap, setdiff(CAMPI, c("metodo", "sezioni")))) &&
          identical(rc_scheda()$nome, SCHEDA) && grepl("reopened", output$rc_riapri_stato))
  session$setInputs(ip_add_mem = 1)
  prova("Trial Analysis: the active file enters the list of trials",
        length(rv$int_raw) == 1L && nrow(rv$int_raw[[1]]$d) == nrow(sc0))
  prova("Data analysis: it works on the active file", nrow(elab_df()) == nrow(sc0))

  session$setInputs(file_chiudi = 1); session$setInputs(file_chiudi_ok = 1)
  prova("Close the file: the active file closes, the trial in RAND RCBD stays",
        is.null(rv$obj) && !is.null(session$userData$rcbd_capture()))

  session$setInputs(rc_svuota = 1)
  prova("Clear the trial: confirmation is asked first", !is.null(session$userData$rcbd_capture()))
  session$setInputs(rc_svuota_ok = 1)
  prova("Clear the trial: RAND RCBD page empty",
        is.null(session$userData$rcbd_capture()) && is.null(rv$rc_scheda) &&
          is.null(aex_schema()) && startsWith(output$rc_riapri_stato, "No randomization"))
  session$setInputs(rc_riapri = carica(f_ril, "again.xlsx"))
  prova("after clearing it the trial reopens",
        !is.null(session$userData$rcbd_capture()) && identical(rc_scheda()$nome, SCHEDA))

  session$setInputs(rc_svuota = 2, rc_svuota_ok = 2)
  session$setInputs(f_dir = TMP, f_file = "any_data.xlsx", f_open = 1)
  prova("FILES: any Excel file opens as before and does not touch RAND RCBD",
        identical(rv$obj$vars$name, c("plot", "yield")) &&
          is.null(session$userData$rcbd_capture()))
  session$setInputs(f_file = "with_yield.xlsx", f_open = 2)
  prova("FILES from folder: active file and trial in RAND RCBD",
        nrow(rv$obj$data) == nrow(sc0) && !is.null(session$userData$rcbd_capture()))
})

# ============================================================================
#  Files made in Italian
# ============================================================================
# In Italian the program writes the same files with Italian sheets and items
# (Griglia Campo, Matrice Dati, Descrizione / Valore, Dizionario, Dati): in
# English it must reopen them as they are. The files are made by the same
# program switched to Italian for a moment.
{
  e_it <- e
  options(creastat.lingua = "it")
  IT <- new.env()
  testServer(e_it$server, {
    session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_nomi),
                      nomProva1 = PROVA, valutazione1 = "2026/27", codice1 = "BARLEY27",
                      larghezza1 = 5, ripetizioni1 = 3, trattamenti1 = 12,
                      numeroIniziale1 = 101, rc_metodo = "punteggio", rc_sezioni = 0,
                      rc_inverti_macchina = FALSE, genera1 = 1)
    IT$cap <- session$userData$rcbd_capture()
    IT$x <- file.path(TMP, "italian_rcbd.xlsx")
    file.copy(output$downloadExcel1, IT$x, overwrite = TRUE)
    invisible(capture.output(
      session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, file_txt = carica(f_al),
                        al_prova = "Alfa", al_anno = "2026/27", al_codice = "AL27",
                        al_inverti_macchina = TRUE, run = 1)))
    IT$al <- alpha_mappa()
    IT$xa <- file.path(TMP, "italian_alpha.xlsx")
    file.copy(output$downloadData, IT$xa, overwrite = TRUE)
  })
  options(creastat.lingua = "en")
  prova("Italian RCBD file: the sheets are the Italian ones",
        all(c("Info", "Griglia Campo", "Matrice Dati", "Dati") %in% openxlsx::getSheetNames(IT$x)))
  r <- e$rc_da_excel(IT$x)
  prova("Italian RCBD file: reopened, same randomization, method and machine direction",
        !length(diversi(r$cap, IT$cap)) && !length(r$avvisi) && r$cap$metodo == "punteggio" &&
          isTRUE(r$cap$macchinaDalBasso) && r$info$prova == PROVA &&
          r$info$anno == "2026/27" && r$info$codice == "BARLEY27")
  prova("Italian RCBD file: its Dati sheet is the data file", {
    d <- e$rr_dati_randomizzazione(IT$x)
    !is.null(d) && d$dal_file && d$nome == SCHEDA && nrow(d$dati) == 36L
  })
  testServer(e$server, {
    session$setInputs(rc_riapri = carica(IT$x))
    cap <- session$userData$rcbd_capture()
    session$setInputs(useMultipleMethods = FALSE, nomProva1 = PROVA, valutazione1 = "2026/27",
                      codice1 = "BARLEY27", rc_inverti_macchina = !cap$macchinaDalBasso)
    x <- output$downloadExcel1
    prova("Italian RCBD file: exported again by the English version in English",
          all(c("Field Grid", "Data Matrix", SCHEDA) %in% openxlsx::getSheetNames(x)) &&
            !length(diversi(e$rc_da_excel(x)$cap, IT$cap)))
  })
  ra <- e$al_da_excel(IT$xa)
  prova("Italian Alpha-Lattice file: reopened with names, sizes and trial data",
        ra$t == 20L && ra$k == 4L && ra$r == 2L && identical(ra$dal_basso, FALSE) &&
          ra$info$prova == "Alfa" && ra$info$codice == "AL27" &&
          identical(unname(ra$nomi[as.character(1:20)]), sprintf("Line %02d", 1:20)))
  prova("Italian data file (Dati / Dizionario sheets): types and decimals kept", {
    f_it <- file.path(TMP, "italian_data.xlsx")
    o <- e_it$dati_from_dataframe(data.frame(code = c("12", "13"), yield = c(5.25, 6.5),
                                             stringsAsFactors = FALSE))
    o$vars$decimals[2] <- 3L
    options(creastat.lingua = "it")
    e_it$dati_scrivi_xlsx(o, f_it)
    options(creastat.lingua = "en")
    o2 <- e$dati_leggi(f_it)
    "Dizionario" %in% openxlsx::getSheetNames(f_it) && o2$vars$type[1] == "TEXT" &&
      identical(o2$data$code, c("12", "13")) && o2$vars$decimals[2] == 3L
  })
  options(creastat.lingua = "en")
}

cat(sprintf("\n%s: %d checks, %d failed\n", NOME, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
