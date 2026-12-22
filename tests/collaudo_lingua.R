# ===========================================================================
#  tests/collaudo_lingua.R
#  Check of the IT / ENG language button:
#
#    - with no saved choice the program starts in Italian;
#    - the chosen language goes into the lingua.txt file and when reopened
#      the program starts with it; a damaged file counts as Italian;
#    - pressing ENG the page reloads in English and takes back the active
#      file, the randomization, the configuration fields and the page;
#    - with analysis results already computed the program asks for
#      confirmation before changing language;
#    - pressing the language already active does nothing;
#    - an old language change is not taken back.
#
#  The language file is moved to a temporary folder: the test does not
#  touch the choice saved in the program folder.
#
#  Usage:   Rscript tests/collaudo_lingua.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
NOME <- basename(DIR)
suppressMessages(library(shiny))
F_LINGUA <- file.path(tempdir(), "lingua_collaudo.txt")
unlink(F_LINGUA)
options(creastat.lingua = NULL, creastat.file_lingua = F_LINGUA)

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-76s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}
carica_programma <- function() {
  e <- new.env()
  invisible(capture.output(suppressMessages(suppressWarnings(
    source(file.path(DIR, "CreaStat.R"), local = e)))))
  e
}
salvata <- function() if (file.exists(F_LINGUA)) trimws(readLines(F_LINGUA, warn = FALSE)[1]) else ""
attivo <- function(html, etichetta)
  grepl(sprintf("btn-primary active[^>]*>%s<", etichetta), html)

# --- test data --------------------------------------------------------------
TMP <- file.path(tempdir(), "collaudo_lingua"); dir.create(TMP, showWarnings = FALSE)
caricati <- function(p) data.frame(name = basename(p), size = file.size(p), type = "",
                                   datapath = p, stringsAsFactors = FALSE)
G <- 12L
f_nomi <- file.path(TMP, "nomi.txt")
writeLines(sprintf("Linea %02d", seq_len(G)), f_nomi)
f_csv <- file.path(TMP, "PROVA_LINGUA.csv")
set.seed(3)
utils::write.csv(data.frame(Ripetizione = rep(1:2, each = G), Genotipo = rep(seq_len(G), 2),
                            Resa = round(runif(2 * G, 5, 9), 2)),
                 f_csv, row.names = FALSE)

# --- start with no saved choice ----------------------------------------------
e <- carica_programma()
prova("senza scelta salvata il programma parte in italiano",
      e$lingua() == "it" && attivo(htmltools::renderTags(e$ui_crea())$html, "IT"))
prova("all'avvio il file della lingua non viene scritto", !file.exists(F_LINGUA))

# --- change to English without results: immediate -----------------------------
PAGINA <- e$PAGES[[3]]$id
prima <- new.env()
testServer(e$server, {
  session$setInputs(f_upload = caricati(f_csv))
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = caricati(f_nomi),
                    nomProva1 = "Prova lingua", valutazione1 = "2026/27", codice1 = "ORZO27",
                    larghezza1 = 4, ripetizioni1 = 2, trattamenti1 = G,
                    numeroIniziale1 = 101, rc_metodo = "punteggio", rc_sezioni = 0,
                    rc_inverti_macchina = TRUE, genera1 = 1)
  # the open tabs in the analysis and randomization pages
  session$setInputs(elab_modo = "anni_lat", rand_modo = "alpha")
  do.call(session$setInputs, stats::setNames(list(1), paste0("go_", PAGINA)))
  prima$obj <- rv$obj
  prima$cap <- session$userData$rcbd_capture()
  prima$pagina <- rv$page
  session$setInputs(lingua_scegli = "it")
  prova("premendo IT, gia' attivo, non succede niente",
        is.null(e$PARCHEGGIO$stato) && e$lingua() == "it" && !file.exists(F_LINGUA))
  session$setInputs(lingua_scegli = "en")
})
prova("premendo ENG: il programma passa all'inglese", e$lingua() == "en")
prova("premendo ENG: la scelta e' scritta nel file della lingua", salvata() == "en")
s <- e$PARCHEGGIO$stato
prova("premendo ENG: file attivo, randomizzazione e pagina messi da parte",
      !is.null(s) && identical(s$obj$title, prima$obj$title) && identical(s$rcbd, prima$cap) &&
        identical(s$page, prima$pagina) && !is.null(prima$cap))
prova("premendo ENG: messi da parte anche i campi della configurazione",
      identical(s$campi$testo$nomProva1, "Prova lingua") &&
        identical(s$campi$testo$codice1, "ORZO27") &&
        identical(s$campi$numero$larghezza1, 4) &&
        identical(s$campi$casella$rc_inverti_macchina, TRUE) &&
        identical(s$campi$scelta$rc_metodo, "punteggio"))
prova("premendo ENG: messe da parte le schede aperte (elaborazione e randomizzazione)",
      identical(s$campi$scheda$elab_modo, "anni_lat") &&
        identical(s$campi$scheda$rand_modo, "alpha"))

# --- the reloaded page, in English -----------------------------------------------
html <- htmltools::renderTags(e$ui_crea())$html
prova("pagina ricaricata: interfaccia in inglese, ENG evidenziato",
      attivo(html, "ENG") && !attivo(html, "IT") &&
        grepl(sprintf(">%s<", e$tr("Sottoprogrammi")), html, fixed = TRUE) &&
        !grepl(">Sottoprogrammi<", html, fixed = TRUE))
testServer(e$server, {
  # the first round draws the page and then takes back the work; the second
  # redraws what has changed (in the real program Shiny does it by itself)
  session$flushReact(); session$flushReact()
  prova("pagina ricaricata: riprende il file attivo",
        !is.null(rv$obj) && identical(rv$obj$data, prima$obj$data))
  barra <- output$filebar
  prova("pagina ricaricata: la barra del file attivo e' in inglese",
        grepl("PROVA_LINGUA", barra, fixed = TRUE) &&
          startsWith(barra, sub(":.*", ":", e$tr("File attivo: %s | %s | %d casi, %d variabili%s"))) &&
          !startsWith(barra, "File attivo"))
  if (!grepl("PROVA_LINGUA", barra, fixed = TRUE)) cat("   barra:", barra, "\n")
  prova("pagina ricaricata: riprende la randomizzazione e la pagina",
        identical(session$userData$rcbd_capture(), prima$cap) && identical(rv$page, prima$pagina))
  prova("pagina ricaricata: la randomizzazione si mostra in inglese", {
    el <- rc_elenco()
    e$tr("Parcella") != "Parcella" && e$tr("Parcella") %in% names(el) && nrow(el) == 2L * G
  })
  session$setInputs(useMultipleMethods = FALSE, nomProva1 = "Prova lingua",
                    valutazione1 = "2026/27", codice1 = "ORZO27",
                    rc_inverti_macchina = !prima$cap$macchinaDalBasso)
  prova("pagina ricaricata: l'Excel della randomizzazione esce in inglese", {
    x <- output$downloadExcel1
    r <- e$rc_da_excel(x)
    all(c("Field Grid", "Data Matrix") %in% openxlsx::getSheetNames(x)) &&
      all(vapply(c("nome", "posizione", "rip", "campo", "macchina", "larghezza", "ripetizioni",
                   "trattamenti", "numeroIniziale", "metodo", "macchinaDalBasso"),
                 function(k) isTRUE(all.equal(r$cap[[k]], prima$cap[[k]])), logical(1))) &&
      r$info$codice == "ORZO27"
  })
  prova("pagina ricaricata: il deposito del cambio di lingua e' vuoto",
        is.null(e$PARCHEGGIO$stato))

  # --- with results already computed: confirmation is asked first ----------------
  rv$elab1 <- list(finto = TRUE)
  session$setInputs(lingua_scegli = "it")
  prova("con risultati calcolati: chiede conferma, la lingua non cambia ancora",
        e$lingua() == "en" && salvata() == "en" && identical(rv$lingua_attesa, "it") &&
          is.null(e$PARCHEGGIO$stato))
  session$setInputs(lingua_ok = 1)
  prova("confermato: il programma torna all'italiano e lo scrive nel file",
        e$lingua() == "it" && salvata() == "it" && !is.null(e$PARCHEGGIO$stato))
})

# --- an old language change is not taken back ----------------------------------
e$PARCHEGGIO$stato$ora <- Sys.time() - 600
testServer(e$server, {
  session$flushReact()
  prova("cambio di lingua di dieci minuti prima: non viene ripreso",
        is.null(rv$obj) && is.null(session$userData$rcbd_capture()) &&
          is.null(e$PARCHEGGIO$stato))
})

# --- reopening the program ------------------------------------------------------
e$lingua_imposta("en")
e2 <- carica_programma()
prova("riaprendo il programma riparte con la lingua salvata (inglese)",
      e2$lingua() == "en" && attivo(htmltools::renderTags(e2$ui_crea())$html, "ENG"))
e2$lingua_imposta("it")
e3 <- carica_programma()
prova("riaprendo il programma riparte con la lingua salvata (italiano)",
      e3$lingua() == "it" && attivo(htmltools::renderTags(e3$ui_crea())$html, "IT"))
writeLines("klingon", F_LINGUA)
prova("file della lingua rovinato: il programma parte in italiano",
      e3$lingua_carica(DIR) == "it" && e3$lingua() == "it")
prova("una lingua che non esiste non viene accettata",
      !e3$lingua_imposta("fr") && e3$lingua() == "it")
unlink(F_LINGUA)

cat(sprintf("\n%s: %d prove, %d non riuscite\n", NOME, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
