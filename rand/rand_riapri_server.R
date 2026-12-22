# ===========================================================================
#  rand/rand_riapri_server.R
#  The part of the randomization server that is the same in Crea_Stat_R:
#  reopening from Excel, AEX/MEX layout, template, and generation of the
#  Alpha-Lattice.
#
#  It is read inside the server function with source(..., local = TRUE): so
#  it sees input, output, session, rv and everything the server defines
#  (rc_ferma, aex_schema, alpha_mappa, ...). The calculation functions are in
#  R/rand_riapri.R.
#
#  It is not in the R/ folder on purpose: Shiny loads all the files of that
#  folder by itself at start-up, and this one cannot run outside the server.
# ===========================================================================

# ---- state --------------------------------------------------------------
rv$rc_scheda     <- NULL   # Data sheet (AEX/MEX in older files) taken from the reopened Excel file
rv$rc_aex        <- NULL   # layout loaded from an .AEX/.MEX file
rv$rc_maschera   <- NULL   # template chosen instead of the default one
rv$rc_aex_attesa <- NULL   # layout waiting for confirmation to replace the open trial
rv$rc_aex_fogli  <- NULL   # Excel file of the layout with several sheets: waiting for the sheet choice

#' The data that go with a newly generated randomization: the names of the
#' files it comes from and the date. They are stored with the layout, so they
#' stay right even if another file is then loaded in the configuration.
rc_dati_prova <- function(cap, f_nomi, f_posizioni = NULL) {
  nome_di <- function(f) if (is.null(f)) "" else basename(f$name[[1]])
  cap$avanzata      <- !is.null(f_posizioni)
  cap$fileNomi      <- sub("\\.[^.]*$", "", nome_di(f_nomi))
  cap$filePosizioni <- nome_di(f_posizioni)
  cap$data          <- as.character(Sys.Date())
  cap$origine       <- "generata"
  # a new randomization does not inherit the sheet or the layout of the previous one
  rv$rc_scheda <- NULL; rv$rc_aex <- NULL
  cap
}

#' Name proposed for the randomization files: the trial name, failing that
#' the code.
rc_nome_predefinito <- function(k = if (isTRUE(input$useMultipleMethods)) 2 else 1) {
  rr_nome_file(input[[paste0("nomProva", k)]],
               rr_nome_file(input[[paste0("codice", k)]], paste0(tr("schema_"), Sys.Date())))
}

# ---- template and AEX/MEX sheet -------------------------------------------
rc_maschera <- reactive({
  m <- rv$rc_maschera
  if (!is.null(m)) return(m)
  p <- rr_maschera_predefinita(APP_DIR)
  if (nzchar(p)) list(path = p, nome = p, predefinita = TRUE) else NULL
})

observeEvent(input$rc_maschera_file, {
  f <- input$rc_maschera_file; req(f)
  m <- rr_leggi_maschera(f$datapath[[1]])
  if (is.null(m))
    return(rc_ferma(sprintf(paste(
      tr("%s non si legge come maschera: serve un file Excel (.xlsx) con le"),
      tr("intestazioni delle colonne nella prima riga del primo foglio.")), f$name[[1]])))
  rv$rc_maschera <- list(path = f$datapath[[1]], nome = f$name[[1]], predefinita = FALSE)
  if (!is.null(rv$rc_scheda)) {
    rv$rc_scheda <- NULL
    showNotification(paste(
      tr("La scheda Dati viene rifatta con la nuova maschera: quello che era"),
      tr("scritto nella scheda del file riaperto non viene ripreso.")),
      type = "warning", duration = 15)
  }
  showNotification(sprintf(tr("Maschera %s: %d colonne."), f$name[[1]], ncol(m)),
                   type = "message")
})

# The sheet that goes into the Excel file. In order of precedence: the one of
# the reopened file, the layout of the loaded .AEX/.MEX file, the layout
# derived from the field grid.
rc_scheda <- reactive({
  cap <- session$userData$rcbd_capture()
  if (is.null(cap)) return(NULL)
  if (!is.null(rv$rc_scheda)) return(rv$rc_scheda)
  a <- rv$rc_aex
  sch <- if (is.null(a)) aex_schema() else a$sch
  if (is.null(sch)) return(NULL)
  m <- rc_maschera()
  # template and origin stay written in Italian (the sheet moves from one
  # language to the other with the trial): they are translated when shown
  list(dati = rr_scheda(sch, if (is.null(m)) NULL else rr_leggi_maschera(m$path)),
       nome = rr_nome_scheda(),
       maschera = if (is.null(m)) "nessuna" else basename(m$nome),
       origine = if (is.null(a)) "ricavata dalla griglia di campo"
                 else sprintf("dal file %s", a$nome))
})

output$rc_riapri_stato <- renderText({
  cap <- session$userData$rcbd_capture()
  m <- rc_maschera()
  riga_m <- if (is.null(m))
    tr("Maschera       : nessuna (la scheda avra' le sole 5 colonne dello schema)")
  else sprintf(tr("Maschera       : %s%s"), m$nome, if (isTRUE(m$predefinita)) tr("  (predefinita)") else "")
  if (is.null(cap)) return(paste0(tr("Nessuna randomizzazione aperta.\n"), riga_m))
  s <- rc_scheda()
  paste0(
    sprintf(tr("Randomizzazione: %s, %d parcelle\n"),
            switch(cap$origine %||% "generata",
                   excel = tr("riaperta da un file Excel"),
                   aex = tr("ricostruita da uno schema AEX/MEX"), tr("generata adesso")),
            sum(!is.na(cap$posizione))),
    if (is.null(s)) "" else sprintf(tr("Scheda %-8s: %d righe, %d colonne, %s\n"),
                                    rr_nome_scheda(), nrow(s$dati), ncol(s$dati), tr_testo(s$origine)),
    riga_m)
})

output$rc_scheda_prev <- DT::renderDT({
  s <- rc_scheda()
  if (is.null(s))
    return(avviso_df(tr("Generare o riaprire prima una randomizzazione.")))
  s$dati
}, selection = "none", rownames = FALSE,
options = list(pageLength = 8, scrollX = TRUE, dom = "tip"))

# ---- reopening from the Excel file -----------------------------------------
#' Brings the data of the reopened trial back into the configuration. The
#' fields of both modes are filled in, so they stay right even when
#' switching from one to the other.
rc_compila_campi <- function(cap, prova = NULL, anno = NULL, codice = NULL,
                             avanzata = isTRUE(cap$avanzata)) {
  updateCheckboxInput(session, "useMultipleMethods", value = isTRUE(avanzata))
  for (k in c("1", "2")) {
    if (!is.null(prova))  updateTextInput(session, paste0("nomProva", k), value = prova)
    if (!is.null(anno))   updateTextInput(session, paste0("valutazione", k), value = anno)
    if (!is.null(codice)) updateTextInput(session, paste0("codice", k), value = codice)
    updateNumericInput(session, paste0("larghezza", k), value = cap$larghezza)
    updateNumericInput(session, paste0("ripetizioni", k), value = cap$ripetizioni)
    updateNumericInput(session, paste0("trattamenti", k), value = cap$trattamenti)
    updateNumericInput(session, paste0("numeroIniziale", k), value = cap$numeroIniziale)
  }
  if (!isTRUE(avanzata) && !identical(cap$origine, "aex")) {
    updateSelectInput(session, "rc_metodo", selected = cap$metodo %||% "sezioni")
    updateNumericInput(session, "rc_sezioni", value = cap$sezioni %||% 0L)
  }
  # the ticked box means serpentine (see casella_dal_basso)
  if (isTRUE(cap$macchinaDalBasso) || isFALSE(cap$macchinaDalBasso))
    updateCheckboxInput(session, "rc_inverti_macchina", value = !cap$macchinaDalBasso)
}

#' Puts the trial read by rc_da_excel into the page.
#' @param da_files TRUE when the file was opened from FILES
rc_riapri_risultato <- function(r, nome, da_files = FALSE) {
  prima <- !is.null(session$userData$rcbd_capture())
  session$userData$rcbd_capture(r$cap)
  rv$rc_scheda <- r$scheda; rv$rc_aex <- NULL; rv$rc_aex_attesa <- NULL
  rc_compila_campi(r$cap, r$info$prova, r$info$anno, r$info$codice, r$info$avanzata)
  # opened from FILES: going to RANDOMIZATION the RCBD tab is already there
  if (da_files) updateTabsetPanel(session, "rand_modo", selected = "rcbd")
  for (a in r$avvisi) showNotification(a, type = "warning", duration = 20)
  showNotification(sprintf(
    tr("%s %s: %d parcelle, %d ripetizioni, %d trattamenti%s%s."),
    nome, if (da_files) tr("riaperto anche in RAND RCBD") else tr("riaperto"),
    sum(!is.na(r$cap$posizione)), r$cap$ripetizioni, r$cap$trattamenti,
    if (is.null(r$scheda)) tr("; il file non ha ancora la scheda Dati") else "",
    if (da_files && prima) tr(" (al posto della prova che c'era)") else ""),
    type = "message", duration = 8)
}

observeEvent(input$rc_riapri, {
  f <- input$rc_riapri; req(f)
  r <- tryCatch(rc_da_excel(f$datapath[[1]]), error = function(e) {
    rc_ferma(sprintf(tr("Non riesco a riaprire %s: %s"), f$name[[1]], conditionMessage(e)))
  })
  if (is.null(r)) return()
  rc_riapri_risultato(r, f$name[[1]])
})

#' The data of a randomization opened from FILES (rr_dati_randomizzazione):
#' the AEX/MEX sheet of the file or, if there is none, the layout in the
#' columns of the template in use. NULL if the file is not the randomization
#' of an RCBD.
rc_dati_da_excel <- function(path, nome) {
  m <- isolate(rc_maschera())
  rr_dati_randomizzazione(path, nome, if (is.null(m)) "" else m$path)
}

# ---- clear the trial --------------------------------------------------------
# Removes the open trial from the page (reopened from Excel, rebuilt from an
# AEX/MEX or generated) and brings the configuration back to its initial
# values. The file on disk is not touched, nor is the active file, which is
# closed with "Chiudi il file" (Close the file).
observeEvent(input$rc_svuota, {
  if (is.null(session$userData$rcbd_capture())) {
    showNotification(tr("In RAND RCBD non c'e' nessuna prova aperta."), type = "warning")
    return()
  }
  showModal(modalDialog(
    title = tr("Svuotare la prova?"),
    p(tr("Dalla scheda RAND RCBD vengono tolti la randomizzazione aperta, la scheda Dati e i dati della configurazione (nome, anno, codice, base, ripetizioni, trattamenti, numero iniziale).")),
    p(class = "text-muted",
      tr("Il file Excel su disco resta com'e'. Il file attivo aperto da FILES resta "),
      tr("anch'esso: si chiude con 'Chiudi il file'.")),
    footer = tagList(modalButton(tr("Annulla")),
                     actionButton("rc_svuota_ok", tr("Svuota la prova"), class = "btn-danger"))))
})

observeEvent(input$rc_svuota_ok, {
  removeModal()
  session$userData$rcbd_capture(NULL)
  rv$rc_scheda <- NULL; rv$rc_aex <- NULL; rv$rc_aex_attesa <- NULL
  updateCheckboxInput(session, "useMultipleMethods", value = FALSE)
  for (k in c("1", "2")) {
    for (id in c("nomProva", "valutazione", "codice"))
      updateTextInput(session, paste0(id, k), value = "")
    for (id in c("larghezza", "ripetizioni", "trattamenti", "numeroIniziale"))
      updateNumericInput(session, paste0(id, k), value = 1)
  }
  updateSelectInput(session, "rc_metodo", selected = "sezioni")
  updateNumericInput(session, "rc_sezioni", value = 0)
  updateCheckboxInput(session, "rc_inverti_macchina", value = FALSE)
  session$sendCustomMessage("rr_azzera_file", list("rc_riapri", "rc_aex_file"))
  showNotification(tr("Prova svuotata."), type = "message")
})

# ---- AEX / MEX layout --------------------------------------------------------
# Three cases. The layout matches the open trial: it is added to it, and its
# treatment numbers and replicates are taken. There is no open trial: the
# layout rebuilds it. The open trial is a different one: confirmation is
# asked before replacing it.
rc_aggiungi_schema <- function(nuovo, confronto) {
  r <- rc_adotta_schema(session$userData$rcbd_capture(), nuovo$sch)
  session$userData$rcbd_capture(r$cap)
  rv$rc_aex <- nuovo; rv$rc_scheda <- NULL
  if (confronto$nomi_diversi)
    showNotification(sprintf(
      tr("%d parcelle hanno nel file un nome diverso da quello della griglia (%s): resta quello della griglia."),
      confronto$nomi_diversi, paste(confronto$esempi, collapse = "; ")),
      type = "warning", duration = 20)
  showNotification(sprintf(
    tr("%s aggiunto alla prova: %d parcelle. %s"),
    nuovo$nome, nrow(nuovo$sch),
    if (r$trattamenti || r$ripetizioni)
      sprintf(tr("Presi dal file %d numeri di trattamento e %d ripetizioni che la griglia riportava diversi."),
              r$trattamenti, r$ripetizioni)
    else tr("Trattamenti e ripetizioni coincidono con quelli della griglia.")),
    type = "message", duration = 10)
}

rc_da_file_schema <- function(nuovo, sostituisce = FALSE) {
  avanzata <- identical(nuovo$ext, "MEX")
  b <- suppressWarnings(as.integer(c(input$larghezza1 %||% 1L, input$larghezza2 %||% 1L)))
  b[is.na(b) | b < 1L] <- 1L
  base <- if (b[1L + avanzata] > 1L) b[1L + avanzata] else max(b)
  cap <- tryCatch(rc_da_schema(nuovo$sch, base, casella_dal_basso(input$rc_inverti_macchina)),
                  error = function(e) rc_ferma(conditionMessage(e)))
  if (is.null(cap)) return()
  cap$avanzata <- avanzata
  cap$data <- as.character(Sys.Date())
  session$userData$rcbd_capture(cap)
  rv$rc_aex <- nuovo; rv$rc_scheda <- NULL
  k <- if (avanzata) "2" else "1"
  del_file <- sub("\\.[^.]*$", "", nuovo$nome)
  # When the layout takes the place of another trial, the name and code written
  # in the configuration belong to that one: the name is removed and the code
  # becomes that of the file, so the Excel file does not come out with the name
  # of the previous trial.
  if (sostituisce) rc_compila_campi(cap, prova = "", codice = del_file, avanzata = avanzata)
  else rc_compila_campi(
    cap, avanzata = avanzata,
    codice = if (nzchar(trimws(input[[paste0("codice", k)]] %||% ""))) NULL else del_file)
  showNotification(sprintf(paste(
    tr("Schema ricostruito da %s: %d parcelle, %d ripetizioni, %d trattamenti, base %d."),
    tr("Se la base e' un'altra basta cambiarla nella configurazione: la griglia si rifa' da sola.%s")),
    nuovo$nome, nrow(nuovo$sch), cap$ripetizioni, cap$trattamenti, cap$larghezza,
    if (sostituisce) paste0(tr(" Il nome della prova di prima e' stato tolto e il codice e' ora "),
                            del_file, tr(": riscrivere il nome se serve.")) else ""),
    type = "message", duration = 15)
}

# The layout comes from an .AEX/.MEX file or from an Excel, CSV or TXT file
# with the columns of the Data sheet (rr_leggi_schema). For an Excel file
# with several sheets the sheet with the layout is chosen first.
observeEvent(input$rc_aex_file, {
  f <- input$rc_aex_file; req(f)
  path <- f$datapath[[1]]; nome <- f$name[[1]]
  fogli <- tryCatch(dati_fogli(path, nome), error = function(e) NULL)
  if (!is.null(fogli) && nrow(fogli) > 1L) {
    attesa <- list(list(i = 1L, nome = nome, fogli = fogli, proposto = dati_foglio_proposto(fogli)))
    rv$rc_aex_fogli <- list(path = path, nome = nome, attesa = attesa)
    showModal(dati_finestra_fogli(attesa, prefisso = "rc_aex_foglio_", id_ok = "rc_aex_fogli_ok"))
    return()
  }
  rc_schema_da_file(path, nome)
})

observeEvent(input$rc_aex_fogli_ok, {
  a <- rv$rc_aex_fogli; req(a)
  removeModal(); rv$rc_aex_fogli <- NULL
  rc_schema_da_file(a$path, a$nome,
                    dati_fogli_scelti(1L, a$attesa, function(k) input[[paste0("rc_aex_foglio_", k)]])[[1]])
})

#' Reads the layout and adds it to the open trial, or rebuilds the trial, or
#' asks whether to replace the open one (see above).
#' @param foglio the chosen sheet, for Excel files with several sheets
rc_schema_da_file <- function(path, nome, foglio = NULL) {
  sch <- tryCatch(rr_leggi_schema(path, nome, foglio), error = function(e) {
    rc_ferma(sprintf("%s: %s", nome, conditionMessage(e)))
  })
  if (is.null(sch)) return()
  # MEX (advanced mode) if the extension or the sheet name says so; for an
  # Excel, CSV or TXT file without indications the chosen mode applies
  ext <- tolower(tools::file_ext(nome))
  mex <- if (ext %in% c("aex", "mex")) ext == "mex"
         else if (grepl("^(aex|mex)$", foglio %||% "", ignore.case = TRUE)) grepl("^mex$", foglio, ignore.case = TRUE)
         else isTRUE(input$useMultipleMethods)
  nuovo <- list(sch = sch, nome = if (is.null(foglio)) nome else sprintf(tr("%s, foglio %s"), nome, foglio),
                ext = if (mex) "MEX" else "AEX")
  cap <- session$userData$rcbd_capture()
  if (is.null(cap)) return(rc_da_file_schema(nuovo))
  cf <- rr_confronta_schema(sch, cap)
  if (cf$uguale && cf$nomi_diversi <= 0.1 * nrow(sch)) return(rc_aggiungi_schema(nuovo, cf))
  rv$rc_aex_attesa <- nuovo
  showModal(modalDialog(
    title = tr("Il file non corrisponde alla prova aperta"),
    p(sprintf(tr("%s ha %d parcelle, la prova aperta ne ha %d; quelle con lo stesso numero di campo sono %d%s."),
              nuovo$nome, cf$file, cf$griglia, cf$comuni,
              if (cf$nomi_diversi) sprintf(tr(", e in %d il nome e' diverso"), cf$nomi_diversi) else "")),
    if (length(cf$esempi)) tags$ul(lapply(cf$esempi, tags$li)),
    p(tr("Si puo' ricostruire lo schema da questo file al posto della prova aperta, "),
      tr("con la base sperimentale scritta nella configurazione.")),
    footer = tagList(modalButton(tr("Annulla")),
                     actionButton("rc_aex_ricostruisci", tr("Ricostruisci dal file"),
                                  class = "btn-warning"))))
}

observeEvent(input$rc_aex_ricostruisci, {
  removeModal()
  nuovo <- rv$rc_aex_attesa
  rv$rc_aex_attesa <- NULL
  if (!is.null(nuovo)) rc_da_file_schema(nuovo, sostituisce = TRUE)
})

# A layout rebuilt from the AEX/MEX file alone does not know the base (number
# of columns): changing it in the configuration redraws the grid.
observeEvent(list(input$larghezza1, input$larghezza2), {
  cap <- session$userData$rcbd_capture()
  a <- rv$rc_aex
  if (is.null(cap) || is.null(a) || !identical(cap$origine, "aex")) return()
  base <- suppressWarnings(as.integer(
    if (isTRUE(input$useMultipleMethods)) input$larghezza2 else input$larghezza1))
  if (!length(base) || is.na(base) || base < 1L || base == cap$larghezza) return()
  nuovo <- tryCatch(rc_da_schema(a$sch, base, isTRUE(cap$macchinaDalBasso)),
                    error = function(e) NULL)
  if (is.null(nuovo)) return()
  nuovo$avanzata <- cap$avanzata; nuovo$data <- cap$data
  session$userData$rcbd_capture(nuovo)
}, ignoreInit = TRUE)

# ===========================================================================
#  Alpha-Lattice
# ===========================================================================
al_ferma <- function(msg) {
  showNotification(msg, type = "error", duration = 12)
  NULL
}

# The design is generated by agricolae with the same arguments as the
# original generator (series 2). Table, map, field book and Excel all read
# from the same store, which is also filled when an Excel file is reopened.
observeEvent(input$run, {
  n <- suppressWarnings(as.integer(input$n_trt))
  k <- suppressWarnings(as.integer(input$k_size))
  r <- suppressWarnings(as.integer(input$n_rep))
  if (!length(n) || !length(k) || !length(r) || anyNA(c(n, k, r)) || n < 1L || k < 1L || r < 1L)
    return(al_ferma(tr("Indicare numero di entries, dimensione del blocco e replicazioni.")))
  if (n %% k != 0L) return(al_ferma(tr("Il numero di entries deve essere multiplo di k!")))
  # the names loaded at the time of generation stay with the design, as in the
  # table of the original generator; if the names file is not there yet the
  # map takes them when it is loaded
  nomi <- NULL; f <- input$file_txt
  if (!is.null(f)) {
    righe <- tryCatch(trimws(rr_righe(f$datapath[[1]]), whitespace = "[\\h\\v]"),
                      error = function(e) character(0))
    if (length(righe) < n) return(al_ferma(tr("Nomi insufficienti nel file.")))
    nomi <- stats::setNames(righe[seq_len(n)], seq_len(n))
  }
  trt_codes <- seq_len(n)
  res <- tryCatch(agricolae::design.alpha(trt_codes, k = k, r = r, serie = 2),
                  error = function(e) NULL)
  if (!is.list(res) || !is.data.frame(res$book))
    return(al_ferma(paste(tr("Con questi valori di entries, blocco e replicazioni non si"),
                          tr("ottiene un alpha-lattice."))))
  session$userData$alpha_capture(list(
    book = res$book, nomi = nomi, ora = Sys.time(), data = as.character(Sys.Date()),
    fileNomi = if (is.null(f)) NULL else sub("\\.[^.]*$", "", basename(f$name[[1]])),
    origine = "generata"))
})

observeEvent(input$al_riapri, {
  f <- input$al_riapri; req(f)
  r <- tryCatch(al_da_excel(f$datapath[[1]]), error = function(e) {
    al_ferma(sprintf(tr("Non riesco a riaprire %s: %s"), f$name[[1]], conditionMessage(e)))
  })
  if (is.null(r)) return()
  session$userData$alpha_capture(list(
    book = r$book, nomi = r$nomi, ora = Sys.time(), data = r$info$data,
    fileNomi = r$info$file, origine = "excel"))
  updateNumericInput(session, "n_trt", value = r$t)
  updateNumericInput(session, "k_size", value = r$k)
  updateNumericInput(session, "n_rep", value = r$r)
  updateTextInput(session, "al_prova", value = r$info$prova)
  updateTextInput(session, "al_anno", value = r$info$anno)
  updateTextInput(session, "al_codice", value = r$info$codice)
  if (!is.na(r$dal_basso))
    updateCheckboxInput(session, "al_inverti_macchina", value = !r$dal_basso)
  showNotification(sprintf(tr("%s riaperto: %d entries, blocchi da %d, %d replicazioni."),
                           f$name[[1]], r$t, r$k, r$r), type = "message", duration = 8)
})

#' Trial data and measures of the design, for the header and for the file.
al_info <- reactive({
  cap <- session$userData$alpha_capture()
  df <- alpha_mappa()
  if (is.null(cap) || is.null(df)) return(NULL)
  f <- input$file_txt
  list(prova  = trimws(input$al_prova %||% ""),
       anno   = trimws(input$al_anno %||% ""),
       codice = trimws(input$al_codice %||% ""),
       file   = if (!is.null(cap$fileNomi)) cap$fileNomi
                else if (is.null(f)) "" else sub("\\.[^.]*$", "", basename(f$name[[1]])),
       data   = cap$data %||% as.character(Sys.Date()),
       t = length(unique(df$trt)), k = max(df$pos), r = length(unique(df$replication)))
})

#' Name proposed for the Alpha-Lattice files: the trial name.
al_nome_predefinito <- function()
  rr_nome_file(input$al_prova, paste0("Alpha_Lattice_Design_", Sys.Date()))

# The list of plots, with the same columns as the table of the original
# generator.
output$table_output <- DT::renderDataTable({
  df <- alpha_mappa()
  validate(need(!is.null(df),
                tr("Premere 'Genera Disegno' oppure riaprire un file Excel.")))
  data.frame(trt = df$trt, plots = df$plots, cols = df$cols, block = df$block,
             replication = df$replication, Entry_Display = df$nome,
             plot_in_block = df$pos, stringsAsFactors = FALSE)
})
