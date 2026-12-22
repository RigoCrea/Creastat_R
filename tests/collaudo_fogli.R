# ===========================================================================
#  tests/collaudo_fogli.R
#  Test of the changes of 23/11/2026:
#
#    - Excel files with several sheets: the sheet to read is chosen in FILES
#      (from Browse and from the folder), in TRIALS TO ANALYSE, in the
#      analysis across years and locations and for the layout of the RCBD
#      randomization; the Data sheet or the one with the largest table is
#      already selected; files with a single sheet and the program's own
#      files open without asking;
#    - the layout of the RCBD randomization from an Excel, CSV or TXT file;
#    - the order of each sorting key chosen from a menu.
#
#  Usage:   Rscript tests/collaudo_fogli.R  <program folder>  [it | en]
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
LINGUA <- if (length(args) >= 2L) args[2] else "it"
NOME <- basename(DIR)
suppressMessages(library(shiny))
# without touching the file of the chosen language
options(creastat.lingua = LINGUA, creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-78s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))

TMP <- file.path(tempdir(), "collaudo_fogli"); dir.create(TMP, showWarnings = FALSE)
carica <- function(p, nome = basename(p))
  data.frame(name = nome, size = file.size(p), type = "", datapath = p,
             stringsAsFactors = FALSE)

# --- test files ----------------------------------------------------------------
set.seed(3)
G <- 6; R <- 2
dati <- data.frame(Ripetizione = rep(1:R, each = G), Genotipo = rep(sprintf("G%d", 1:G), R),
                   Resa = round(rnorm(G * R, 60, 5), 1), Altezza = round(rnorm(G * R, 90, 4), 1))
note <- data.frame(Nota = c("prova di collaudo", "i dati sono nel foglio Dati"))
altro <- data.frame(Codice = 1:3, Valore = c(10, 20, 30))
# three sheets, the data in the second one, which is called Dati
f_tre <- file.path(TMP, "tre_fogli.xlsx")
openxlsx::write.xlsx(list(Note = note, Dati = dati, Altro = altro), f_tre)
# the first sheet empty, the data in the second, without a recognisable name
f_vuoto <- file.path(TMP, "foglio_vuoto.xlsx")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "Foglio1"); openxlsx::addWorksheet(wb, "Foglio2")
openxlsx::writeData(wb, "Foglio2", dati)
openxlsx::saveWorkbook(wb, f_vuoto, overwrite = TRUE)
# a single sheet; the file saved by the program (Dati, Dizionario, Info); a CSV
f_uno <- file.path(TMP, "un_foglio.xlsx"); openxlsx::write.xlsx(dati, f_uno)
f_prog <- file.path(TMP, "salvato_dal_programma.xlsx")
e$dati_scrivi_xlsx(e$dati_from_dataframe(dati), f_prog)
f_csv <- file.path(TMP, "dati.csv"); utils::write.csv(dati, f_csv, row.names = FALSE)
# the layout of a randomization in the columns of the Data sheet
trt <- c(1:6, 4, 2, 6, 1, 5, 3)
sch <- data.frame(rep = rep(1:2, each = 6), `treatment number` = trt, `Plot number` = 1:12,
                  varie = NA, `variety name` = sprintf("V%d", trt), check.names = FALSE)
f_sch <- file.path(TMP, "schema.xlsx")
openxlsx::write.xlsx(list(Note = note, Dati = sch), f_sch)
f_sch_csv <- file.path(TMP, "schema.csv")
utils::write.csv(sch, f_sch_csv, row.names = FALSE, na = "")
f_sch_txt <- file.path(TMP, "schema_aex.txt")
writeLines(sprintf("%d,%d,%d,%s", sch$rep, sch$`treatment number`, sch$`Plot number`,
                   sch$`variety name`), f_sch_txt)
f_nomi <- file.path(TMP, "nomi.txt"); writeLines(sprintf("G%d", 1:G), f_nomi)

# --- the sheets of a file --------------------------------------------------------
fo <- e$dati_fogli(f_tre)
prova("dati_fogli: i tre fogli con righe e colonne",
      identical(fo$foglio, c("Note", "Dati", "Altro")) && identical(fo$righe, c(2L, 12L, 3L)) &&
        identical(fo$colonne, c(1L, 4L, 2L)))
prova("foglio proposto: quello chiamato Dati, anche se non e' il primo",
      identical(e$dati_foglio_proposto(fo), "Dati"))
fv <- e$dati_fogli(f_vuoto)
prova("foglio vuoto riconosciuto; proposto quello con la tabella",
      fv$righe[1] == 0L && fv$colonne[1] == 0L && identical(e$dati_foglio_proposto(fv), "Foglio2"))
prova("si chiede il foglio per i file Excel con piu' fogli",
      e$dati_chiedi_foglio(fo, f_tre) && e$dati_chiedi_foglio(fv, f_vuoto))
prova("non si chiede per un foglio solo, un CSV, il file salvato dal programma",
      !e$dati_chiedi_foglio(e$dati_fogli(f_uno), f_uno) && is.null(e$dati_fogli(f_csv)) &&
        !e$dati_chiedi_foglio(e$dati_fogli(f_csv), f_csv) &&
        !e$dati_chiedi_foglio(e$dati_fogli(f_prog), f_prog))
prova("dati_leggi: il foglio scelto",
      { o <- e$dati_leggi(f_tre, foglio = "Altro")
        nrow(o$data) == 3L && identical(o$vars$name, c("Codice", "Valore")) })
prova("dati_leggi senza foglio: il primo, come prima",
      identical(e$dati_leggi(f_tre)$vars$name, "Nota"))
prova("scelta non valida (foglio che il file non ha): vale il proposto",
      identical(e$dati_fogli_scelti(1L, e$dati_file_da_chiedere(f_tre), function(k) "Inesistente"),
                list("Dati")))
prova("finestra della scelta: un elenco per file, gia' scelto il proposto", {
  h <- as.character(e$dati_finestra_fogli(e$dati_file_da_chiedere(c(f_tre, f_vuoto)),
                                          prefisso = "x_", id_ok = "x_ok"))
  grepl('id="x_1"', h, fixed = TRUE) && grepl('id="x_2"', h, fixed = TRUE) &&
    grepl('value="Dati" checked', h, fixed = TRUE) && grepl('value="Foglio2" checked', h, fixed = TRUE) &&
    grepl(sprintf(e$tr("%s  (righe: %d, colonne: %d)"), "Dati", 12L, 4L), h, fixed = TRUE) &&
    grepl(sprintf(e$tr("%s  (vuoto)"), "Foglio1"), h, fixed = TRUE) && grepl('id="x_ok"', h, fixed = TRUE)
})

# --- randomization layout from a table --------------------------------------------
prova("schema da Excel, CSV e TXT (formato AEX): lo stesso schema", {
  a <- e$rr_leggi_schema(f_sch, foglio = "Dati")
  b <- e$rr_leggi_schema(f_sch_csv)
  c <- e$rr_leggi_schema(f_sch_txt)
  identical(a$plot, 1:12) && identical(a$trt, as.integer(trt)) && identical(a$name, sprintf("V%d", trt)) &&
    isTRUE(all.equal(a, b)) && isTRUE(all.equal(a, c, check.attributes = FALSE))
})
prova("schema: errore chiaro per un file senza le colonne dello schema",
      inherits(tryCatch(e$rr_leggi_schema(f_csv), error = function(err) err), "error"))

# --- the program -------------------------------------------------------------------
testServer(e$server, {
  # ---- FILES from Browse -------------------------------------------------------
  session$setInputs(f_csv_sep = "auto", f_csv_dec = "auto", f_upload = carica(f_tre))
  prova("FILES: Excel con tre fogli, prima si sceglie il foglio",
        is.null(rv$obj) && !is.null(rv$f_attesa) && nrow(rv$f_attesa$attesa[[1]]$fogli) == 3L)
  session$setInputs(f_foglio_1 = "Dati", f_fogli_ok = 1)
  prova("FILES: aperto il foglio scelto",
        !is.null(rv$obj) && is.null(rv$f_attesa) && nrow(rv$obj$data) == G * R &&
          identical(rv$obj$vars$name, names(dati)))
  session$setInputs(f_upload = carica(f_tre, "tre_fogli_bis.xlsx"))
  session$setInputs(f_foglio_1 = "Altro", f_fogli_ok = 2)
  prova("FILES: un altro foglio dello stesso file", nrow(rv$obj$data) == 3L)

  # ---- FILES from the folder, choice left as it is --------------------------------
  session$setInputs(f_dir = TMP, f_go = 1, f_file = basename(f_vuoto), f_open = 1)
  prova("FILES dalla cartella: Excel con un foglio vuoto, chiede il foglio",
        !is.null(rv$f_attesa) && nrow(rv$obj$data) == 3L)
  session$setInputs(f_fogli_ok = 3)
  prova("FILES dalla cartella: si apre il foglio proposto, con il percorso del file",
        nrow(rv$obj$data) == G * R &&
          identical(normalizePath(rv$obj$path, "/"), normalizePath(f_vuoto, "/")))

  # ---- a single sheet and the program's file: no question --------------------------
  session$setInputs(f_upload = carica(f_uno))
  prova("FILES: un Excel con un foglio solo si apre subito",
        is.null(rv$f_attesa) && nrow(rv$obj$data) == G * R && ncol(rv$obj$data) == 4L)
  session$setInputs(f_upload = carica(f_prog))
  prova("FILES: il file salvato dal programma si apre subito",
        is.null(rv$f_attesa) && nrow(rv$obj$data) == G * R)

  # ---- TRIALS TO ANALYSE ------------------------------------------------------------
  session$setInputs(ip_upload = carica(c(f_csv, f_tre)))
  prova("Prove da analizzare: chiede il foglio del file Excel, nessuna prova ancora",
        !is.null(rv$ip_attesa) && length(rv$int_raw) == 0L &&
          length(rv$ip_attesa$attesa) == 1L && rv$ip_attesa$attesa[[1]]$i == 2L)
  session$setInputs(ip_foglio_1 = "Dati", ip_fogli_ok = 1)
  prova("Prove da analizzare: le due prove, quella Excel dal foglio scelto",
        is.null(rv$ip_attesa) && length(rv$int_raw) == 2L && nrow(rv$int_raw[[2]]$d) == G * R &&
          identical(rv$int_raw[[2]]$foglio, "Dati") &&
          identical(rv$int_raw[[2]]$origine, sprintf(e$tr("file, foglio %s"), "Dati")) &&
          identical(rv$int_raw[[1]]$origine, "file"))

  # ---- analysis across years and locations (page): the dialog uses the module names ----
  session$setInputs(`pl1-upload` = carica(f_tre))
  session$setInputs(`pl1-foglio_1` = "Dati", `pl1-fogli_ok` = 1)
  prova("Piu' anni e localita' nella pagina: scelta del foglio e prova aggiunta",
        grepl("tre_fogli", as.character(output$`pl1-quadro`$html), fixed = TRUE))

  # ---- RCBD randomization: layout from an Excel file with several sheets ---------------
  session$setInputs(useMultipleMethods = FALSE, larghezza1 = 4, larghezza2 = 1, codice1 = "",
                    rc_aex_file = carica(f_sch))
  prova("RCBD: schema da un Excel con piu' fogli, prima si sceglie il foglio",
        !is.null(rv$rc_aex_fogli) && is.null(session$userData$rcbd_capture()))
  session$setInputs(rc_aex_foglio_1 = "Dati", rc_aex_fogli_ok = 1)
  cap <- session$userData$rcbd_capture()
  prova("RCBD: schema ricostruito dal foglio scelto",
        !is.null(cap) && is.null(rv$rc_aex_fogli) && cap$origine == "aex" &&
          sum(!is.na(cap$posizione)) == 12L && cap$trattamenti == 6L && cap$ripetizioni == 2L &&
          cap$larghezza == 4L && all(cap$posizione[match(sch$`Plot number`, cap$campo)] == trt))
  session$setInputs(rc_aex_file = carica(f_sch_csv))
  prova("RCBD: schema da CSV con le colonne della scheda Dati, aggiunto alla prova",
        identical(rv$rc_aex$nome, "schema.csv") && is.null(rv$rc_aex_attesa))
  session$setInputs(rc_aex_file = carica(f_sch_txt))
  prova("RCBD: TXT scritto come un AEX, letto come AEX",
        identical(rv$rc_aex$nome, "schema_aex.txt") && is.null(rv$rc_aex_attesa))
  session$setInputs(rc_aex_file = carica(f_csv))
  prova("RCBD: un file senza le colonne dello schema non cambia la prova",
        identical(rv$rc_aex$nome, "schema_aex.txt"))

  # ---- the Excel file of a randomization asks no questions --------------------------
  session$setInputs(fileGen1 = carica(f_nomi), nomProva1 = "Prova", valutazione1 = "2026",
                    codice1 = "T1", larghezza1 = 4, ripetizioni1 = 2, trattamenti1 = G,
                    numeroIniziale1 = 1, rc_metodo = "sezioni", rc_sezioni = 0, genera1 = 1)
  x <- output$downloadExcel1
  prova("l'Excel di una randomizzazione: si sa dove sono i dati, non si chiede",
        nrow(e$dati_fogli(x, "rand.xlsx")) >= 3L &&
          !e$dati_chiedi_foglio(e$dati_fogli(x, "rand.xlsx"), x, "rand.xlsx"))

  # ---- sorting -------------------------------------------------------------------------
  session$setInputs(f_upload = carica(f_uno))
  h <- as.character(output$so_keys$html)
  prova("Ordinamento: per ogni chiave il menu dell'ordine, senza casella",
        grepl('id="so_d1"', h, fixed = TRUE) && grepl('id="so_d8"', h, fixed = TRUE) &&
          grepl('value="crescente"', h, fixed = TRUE) && grepl('value="decrescente"', h, fixed = TRUE) &&
          grepl(e$tr("Decrescente (dal maggiore al minore)"), h, fixed = TRUE) &&
          !grepl('type="checkbox"', h, fixed = TRUE))
  session$setInputs(so_k1 = "2", so_d1 = "decrescente", so_run = 1)
  prova("Ordinamento: 'decrescente' su un testo va dalla Z alla A",
        identical(rv$obj$data$Genotipo[1], "G6") && identical(rv$obj$data$Genotipo[2 * G], "G1"))
  session$setInputs(so_k1 = "1", so_d1 = "crescente", so_k2 = "3", so_d2 = "decrescente", so_run = 2)
  prova("Ordinamento su due chiavi: ripetizione crescente, resa decrescente", {
    d <- rv$obj$data
    all(diff(d$Ripetizione) >= 0) &&
      all(vapply(split(d$Resa, d$Ripetizione), function(v) all(diff(v) <= 0), logical(1)))
  })
})

# --- the analysis across years and locations, the module alone -----------------------
testServer(e$plServer, args = list(attivo = shiny::reactive(NULL)), {
  session$setInputs(upload = carica(c(f_tre, f_uno)))
  prova("Piu' anni e localita': prima si sceglie il foglio, nessuna prova ancora",
        !is.null(rv$attesa) && !length(rv$prove) && length(rv$attesa$attesa) == 1L &&
          rv$attesa$attesa[[1]]$i == 1L)
  session$setInputs(foglio_1 = "Dati", fogli_ok = 1)
  t <- tab_prove()
  prova("Piu' anni e localita': le due prove, con il foglio nella colonna File",
        is.null(rv$attesa) && length(rv$prove) == 2L && identical(rv$prove[[1]]$foglio, "Dati") &&
          nrow(rv$prove[[1]]$d) == G * R && is.null(rv$prove[[2]]$foglio) &&
          identical(t[[e$tr("File")]][1], sprintf(e$tr("%s, foglio %s"), "tre_fogli.xlsx", "Dati")) &&
          identical(t[[e$tr("File")]][2], "un_foglio.xlsx"))
  session$setInputs(dir = TMP, dir_agg = 1, dir_file = basename(f_vuoto), dir_add = 1)
  prova("Piu' anni e localita' dalla cartella: chiede il foglio",
        !is.null(rv$attesa) && length(rv$prove) == 2L)
  session$setInputs(fogli_ok = 2)
  prova("Piu' anni e localita' dalla cartella: senza scelta il foglio proposto",
        length(rv$prove) == 3L && identical(rv$prove[[3]]$foglio, "Foglio2") &&
          nrow(rv$prove[[3]]$d) == G * R)
})

cat(sprintf("\n%s (%s): %d prove, %d non riuscite\n", NOME, LINGUA, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
