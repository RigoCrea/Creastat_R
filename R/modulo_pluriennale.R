# ===========================================================================
#  R/modulo_pluriennale.R
#  Interface of the combined analysis of several trials, inserted as a tab in
#  both analysis pages:
#    1. choice of the trials (active file, files from disk, folder)
#    2. visual overview of the trials by year (and by location)
#    3. columns, traits and model
#    4. results, charts and export to Excel, CSV and TXT
#  The calculations are in R/analisi_pluriennale.R.
# ===========================================================================

# This version analyses the trials over several years and several locations.
PL_LOCALITA <- TRUE

PL_TITOLO <- if (PL_LOCALITA) "Analisi su piu' anni e localita'" else "Analisi su piu' anni"

# column names recognised automatically (in lower case; in Italian and in
# English, for the files made with the program in either language)
PL_COL_GEN <- c("^genotipo$", "^genotype$", "^variety name$", "^nome variet",
                "^variet", "^entry$", "^cultivar", "^id$", "^gen$")
PL_COL_REP <- c("^rep$", "^ripetizione$", "^replicate$", "^replication$", "^replica",
                "^rip$", "^rep", "^ripetiz")
PL_COL_BLOCCO <- c("^block1?$", "^blocco1?$", "^sub.?block", "^blocco inc",
                   "^iblock", "^block", "^blocco")
PL_COL_ANNO <- c("^anno$", "^year$", "^anno.?valutazione", "^evaluation.?year",
                 "^annata", "^season$")
PL_COL_LOC <- c("^localit", "^location$", "^loc$", "^sito$", "^site$", "^ambiente$",
                "^environment$")
# columns that are not traits to analyse
PL_NON_CARATTERI <- paste0(
  "^(plot|parcella|campo|field|n\\.? ?campo|n\\.? ?parcella|trattamento|treatment|",
  "codice|code|cod\\.?|entry|rep|ripetizione|replicate|replication|replica|block|blocco|",
  "anno|year|localit\\S*|location|loc|riga|colonna|row|col|column|macchina|machine|",
  "x|y|plots|cols|trt|id)( |$|[0-9_.])")

.pl_trova <- function(cols, modelli, altrimenti = "") {
  n <- tolower(trimws(cols))
  for (m in modelli) {
    i <- grep(m, n, perl = TRUE)
    if (length(i)) return(cols[i[1]])
  }
  altrimenti
}

#' Single value of a recognised column, if there is one.
.pl_valore_unico <- function(d, modelli) {
  if (is.null(d)) return("")
  cc <- .pl_trova(names(d), modelli)
  if (!nzchar(cc)) return("")
  v <- unique(.pl_chr(d[[cc]]))
  v <- v[!is.na(v)]
  if (length(v) == 1L) v else ""
}

#' Year of a trial: from the year column if it has a single value, otherwise
#' from the first four-digit number in the file name (N36_2024_25 -> 2024).
.pl_indovina_anno <- function(nome, d = NULL) {
  v <- .pl_valore_unico(d, PL_COL_ANNO)
  if (nzchar(v)) return(v)
  m <- regmatches(nome, regexpr("(19|20)[0-9]{2}", nome))
  if (length(m)) m else ""
}

.pl_dt <- function(df, pagina = 15L, avviso = tr("Eseguire prima l'analisi.")) {
  if (is.null(df) || !nrow(df))
    return(DT::datatable(avviso_df(avviso), rownames = FALSE,
                         selection = "none", options = list(dom = "t")))
  DT::datatable(df, rownames = FALSE, selection = "none",
                options = list(pageLength = pagina, scrollX = TRUE, dom = "ftip"))
}

# --- charts -----------------------------------------------------------------
# The charts follow the page theme: light background and text on dark
# when the dark theme is active.
.pl_colori <- function(scuro) {
  if (isTRUE(scuro)) list(bg = "#1f252c", fg = "#e6e9ec", tenue = "#56606b",
                          linea = "#8fb8e6", barre = "#4f7fae")
  else list(bg = "#ffffff", fg = "#222222", tenue = "#d0d4d9",
            linea = "#1b3a5c", barre = "#8fb3d9")
}

.pl_par <- function(scuro, ...) {
  k <- .pl_colori(scuro)
  graphics::par(bg = k$bg, fg = k$fg, col.axis = k$fg, col.lab = k$fg,
                col.main = k$fg, col.sub = k$fg, ...)
  k
}

.pl_vuoto <- function(testo) {
  graphics::plot.new()
  graphics::text(0.5, 0.5, testo, cex = 1.1)
}

pl_grafico_matrice <- function(m, titolo, scuro = FALSE) {
  # the title is centred on the whole figure: above the map panel alone,
  # narrowed by the labels, it would be cut off
  .pl_par(scuro, mar = c(9, 9, 1, 1), oma = c(0, 0, 3.5, 0))
  if (is.null(m) || nrow(m) < 2L) return(.pl_vuoto(tr("Servono almeno due unita' da confrontare")))
  n <- nrow(m)
  pal <- grDevices::colorRampPalette(c("#2166ac", "#f7f7f7", "#b2182b"))(41)
  z <- t(m[n:1, , drop = FALSE])
  graphics::image(seq_len(n), seq_len(n), z, zlim = c(-1, 1), col = pal,
                  axes = FALSE, xlab = "", ylab = "")
  graphics::title(main = titolo, outer = TRUE, line = 0.8)
  graphics::axis(1, seq_len(n), colnames(m), las = 2, cex.axis = 0.8)
  graphics::axis(2, seq_len(n), rev(rownames(m)), las = 1, cex.axis = 0.8)
  cex <- if (n > 12L) 0.55 else 0.8
  for (i in seq_len(n)) for (j in seq_len(n))
    if (!is.na(z[i, j]))
      graphics::text(i, j, sprintf("%.2f", z[i, j]), cex = cex,
                     col = if (abs(z[i, j]) > 0.6) "white" else "black")
  graphics::box()
}

pl_grafico_biplot <- function(b, titolo, scuro = FALSE) {
  k <- .pl_par(scuro, mar = c(4.5, 4.5, 4, 1))
  if (is.null(b)) return(.pl_vuoto(tr("Servono almeno tre unita' con correlazioni genetiche complete")))
  lim <- max(abs(c(b$PC1, b$PC2)), 0.1) * 1.3
  graphics::plot(0, 0, type = "n", xlim = c(-lim, lim), ylim = c(-lim, lim), asp = 1,
                 xlab = sprintf("PC1 (%.1f%%)", b$var1[1]),
                 ylab = sprintf("PC2 (%.1f%%)", b$var2[1]), main = titolo)
  graphics::abline(h = 0, v = 0, col = k$tenue, lty = 2)
  graphics::arrows(0, 0, b$PC1, b$PC2, length = 0.08, col = k$linea, lwd = 2)
  graphics::text(b$PC1, b$PC2, b[[tr("Unita")]], pos = ifelse(b$PC1 >= 0, 4, 2),
                 cex = 0.85, xpd = TRUE)
}

# ===========================================================================
#  Interface
# ===========================================================================

plUI <- function(id, lattice = FALSE) {
  ns <- NS(id)
  cond <- function(nome, valore) sprintf("input['%s'] == '%s'", ns(nome), valore)
  tagList(
    div(class = "panel-box",
        h5(paste0("1. ", tr(PL_TITOLO), tr(": le prove da mettere insieme"))),
        p(class = "text-muted",
          tr("Ogni file e' una prova (una tabella con una riga per parcella). "),
          if (PL_LOCALITA)
            tr("A ogni prova si assegnano l'anno e la localita': ogni combinazione anno - localita' e' un ambiente. ")
          else
            tr("A ogni prova si assegna l'anno: ogni anno e' un ambiente. "),
          tr("L'anno viene proposto dal nome del file o dalla colonna dell'anno; "),
          tr("si corregge con doppio clic sulla cella, oppure selezionando le righe e usando "),
          tr("i campi sotto la tabella.")),
        fluidRow(
          column(4,
                 div(class = "pl-sorgenti",
                     actionButton(ns("add_attivo"), tr("Aggiungi il file attivo"),
                                  class = "btn-sm btn-primary", width = "100%"),
                     hr(),
                     fileInput(ns("upload"), tr("Carica prove (Excel, CSV, TXT)"),
                               multiple = TRUE, buttonLabel = tr("Sfoglia"),
                               placeholder = tr("nessun file"),
                               accept = c(".xlsx", ".xls", ".csv", ".txt")),
                     hr(),
                     textInput(ns("dir"), tr("Oppure scegli da una cartella"),
                               value = path.expand("~")),
                     fluidRow(
                       column(6, actionButton(ns("dir_agg"), tr("Aggiorna"), class = "btn-xs")),
                       column(6, actionButton(ns("dir_su"), tr("Cartella superiore"), class = "btn-xs"))),
                     br(),
                     fluidRow(
                       column(8, selectInput(ns("dir_sub"), NULL, choices = character(0))),
                       column(4, actionButton(ns("dir_entra"), tr("Entra"), class = "btn-xs"))),
                     selectInput(ns("dir_file"), tr("File presenti"), choices = character(0),
                                 multiple = TRUE, selectize = FALSE, size = 7),
                     actionButton(ns("dir_add"), tr("Aggiungi i file scelti"),
                                  class = "btn-sm btn-success"))),
          column(8,
                 DT::DTOutput(ns("prove_tab")),
                 br(),
                 fluidRow(
                   column(3, textInput(ns("set_anno"), tr("Anno"), "")),
                   column(3, textInput(ns("set_loc"), tr("Localita'"), "")),
                   column(6, br(),
                          actionButton(ns("assegna"), tr("Assegna alle prove selezionate"),
                                       class = "btn-sm btn-primary"))),
                 fluidRow(
                   column(6, actionButton(ns("togli"), tr("Togli le prove selezionate"),
                                          class = "btn-sm btn-warning")),
                   column(6, actionButton(ns("svuota"), tr("Svuota l'elenco"),
                                          class = "btn-sm btn-danger")))))),
    div(class = "panel-box",
        h5(if (PL_LOCALITA) tr("2. Quadro delle prove per anno e localita'")
           else tr("2. Quadro delle prove per anno")),
        p(class = "text-muted",
          if (PL_LOCALITA)
            paste(tr("Ogni casella e' un ambiente: dentro ci sono le prove che lo compongono,"),
                  tr("con il numero di genotipi. Le caselle vuote sono combinazioni anno -"),
                  tr("localita' senza prove."))
          else
            paste(tr("Ogni riquadro e' un anno, con le prove che lo compongono e il numero"),
                  tr("di genotipi. Piu' prove nello stesso anno vengono analizzate insieme,"),
                  tr("come ripetizioni di quell'anno."))),
        uiOutput(ns("quadro")),
        br(),
        h6(strong(tr("Genotipi in comune fra gli ambienti"))),
        p(class = "text-muted",
          tr("Le correlazioni fra due ambienti si calcolano sui genotipi che hanno in comune: "),
          tr("con meno di tre genotipi comuni non si calcolano.")),
        uiOutput(ns("comuni"))),
    div(class = "panel-box",
        h5(tr("3. Colonne e modello")),
        fluidRow(
          column(3, selectInput(ns("col_gen"), tr("Colonna del genotipo"), choices = character(0))),
          column(3, selectInput(ns("col_rep"), tr("Colonna della ripetizione"), choices = character(0))),
          if (lattice)
            column(3, radioButtons(ns("disegno"), tr("Disegno"),
                                   c("RCBD" = "RCBD", "Alpha-Lattice" = "Lattice"),
                                   inline = TRUE)),
          if (lattice)
            column(3, conditionalPanel(cond("disegno", "Lattice"),
                                       selectInput(ns("col_blocco"), tr("Colonna del blocco incompleto"),
                                                   choices = character(0))))),
        checkboxInput(ns("da_colonne"),
                      if (PL_LOCALITA)
                        tr("Anno e localita' si leggono da colonne dei file (file che contengono piu' ambienti)")
                      else tr("L'anno si legge da una colonna dei file (file che contengono piu' anni)"),
                      FALSE),
        conditionalPanel(sprintf("input['%s']", ns("da_colonne")),
                         fluidRow(
                           column(3, selectInput(ns("col_anno"), tr("Colonna dell'anno"),
                                                 choices = character(0))),
                           column(3, selectInput(ns("col_loc"), tr("Colonna della localita'"),
                                                 choices = character(0))),
                           column(6, helpText(tr("I valori della colonna prendono il posto di quelli "),
                                              tr("assegnati nella tabella delle prove."))))),
        hr(),
        p(strong(tr("Caratteri da analizzare")),
          span(class = "text-muted", tr(" (fra parentesi il numero di valori presenti)"))),
        checkboxGroupInput(ns("tratti"), NULL, choices = character(0), inline = TRUE),
        actionButton(ns("tratti_tutti"), tr("Tutti"), class = "btn-xs"),
        actionButton(ns("tratti_nessuno"), tr("Nessuno"), class = "btn-xs"),
        hr(),
        fluidRow(
          column(4, selectizeInput(ns("covariata"), tr("Covariata (facoltativa)"),
                                   choices = character(0), multiple = TRUE,
                                   options = list(placeholder = tr("nessuna")))),
          column(8, conditionalPanel(
            sprintf("input['%s'] && input['%s'].length > 0", ns("covariata"), ns("covariata")),
            checkboxGroupInput(ns("cov_tratti"), tr("Caratteri da correggere con la covariata"),
                               choices = character(0), inline = TRUE)))),
        hr(),
        fluidRow(
          column(3, radioButtons(ns("anni"), tr("Effetto dell'anno"),
                                 tr_nomi(c("casuale" = "casuali", "fisso" = "fissi")), inline = TRUE)),
          column(3, radioButtons(ns("loc"), tr("Effetto della localita'"),
                                 tr_nomi(c("casuale" = "casuali", "fisso" = "fisse")), inline = TRUE)),
          column(2, numericInput(ns("soglia"), tr("Soglia di H2"), value = 0, min = 0,
                                 max = 0.95, step = 0.05)),
          column(2, selectInput(ns("alfa"), tr("Livello della LSD"),
                                c("5%" = 0.05, "1%" = 0.01))),
          column(2, checkboxInput(ns("cor_car"),
                                  tr("Correlazioni e covarianze genetiche fra caratteri, anche in ogni ambiente (piu' lento)"),
                                  FALSE))),
        checkboxInput(ns("gruppi"),
                      tr("Analisi combinata di ogni anno e di ogni localita', con le correlazioni fra anni e fra localita'"),
                      TRUE),
        actionButton(ns("esegui"), toupper(paste(tr("Esegui l'"), tr(PL_TITOLO), sep = "")),
                     class = "btn-success btn-lg")),
    div(class = "panel-box",
        h5(tr("4. Risultati")),
        verbatimTextOutput(ns("riepilogo")),
        fluidRow(
          column(3, selectInput(ns("r_tratto"), tr("Carattere"), choices = character(0))),
          column(4, selectInput(ns("dl_tab"), tr("Tabella da esportare"),
                                choices = tr_nomi(c("Tutte le tabelle" = "__tutte__")))),
          column(5, br(),
                 downloadButton(ns("dl_xlsx"), "Excel", class = "btn-success"),
                 downloadButton(ns("dl_csv"), "CSV", class = "btn-primary"),
                 downloadButton(ns("dl_txt"), "TXT", class = "btn-info"),
                 downloadButton(ns("dl_pdf"), tr("Grafici in PDF"), class = "btn-warning",
                                title = tr("Mappe delle correlazioni, dendrogrammi e biplot di tutti i caratteri")))),
        bottone_stampa(ns("st"), paste0("#", ns("risultati")), tr("Stampa la scheda aperta")),
        div(id = ns("risultati"),
            tabsetPanel(
              tabPanel(tr("BLUE e BLUP"), br(),
                       p(class = "text-muted",
                         tr("Valori combinati su tutti gli ambienti inclusi. Accanto a ogni "),
                         tr("carattere il numero di ambienti in cui il genotipo compare; in "),
                         tr("fondo media, LSD, CV ed ereditabilita'.")),
                       DT::DTOutput(ns("t_genotipi"))),
              tabPanel(tr("Singoli ambienti"), br(),
                       p(class = "text-muted",
                         tr("Analisi di ogni ambiente e motivo dell'eventuale esclusione.")),
                       DT::DTOutput(ns("t_ambienti"))),
              tabPanel(tr("Varianze ed ereditabilita'"), br(),
                       DT::DTOutput(ns("t_stat")), br(),
                       fluidRow(
                         column(6, DT::DTOutput(ns("t_var"))),
                         column(6, plotOutput(ns("g_var"), height = "340px")))),
              if (PL_LOCALITA)
                tabPanel(tr("Per anno e per localita'"), br(),
                         radioButtons(ns("g_livello"), tr("Analisi combinata di"),
                                      tr_nomi(c("ogni anno" = "anni", "ogni localita'" = "loc")),
                                      inline = TRUE),
                         p(class = "text-muted",
                           tr("Ogni anno analizzato sulle sue localita' e ogni localita' sui suoi anni, "),
                           tr("con il modello dell'analisi combinata ristretto al fattore che resta (in "),
                           tr("META-R e' l'analisi 'Combined by Management'). Var_GxE e' l'interazione "),
                           tr("del genotipo con quel fattore. Si calcolano con la casella della sezione 3.")),
                         DT::DTOutput(ns("t_gruppi")), br(),
                         h6(strong(tr("BLUE e BLUP di ogni genotipo"))),
                         DT::DTOutput(ns("t_gruppi_gen"))),
              tabPanel(tr("Correlazioni"), br(),
                       fluidRow(
                         column(5, radioButtons(ns("r_livello"), tr("Correlazioni fra"),
                                                tr_nomi(c("ambienti" = "amb", "anni" = "anni",
                                                  "localita'" = "loc")), inline = TRUE)),
                         column(4, radioButtons(ns("r_tipo"), tr("Tipo"),
                                                tr_nomi(c("genetiche" = "rG", "fenotipiche" = "rP")),
                                                inline = TRUE))),
                       p(class = "text-muted",
                         tr("Correlazione genetica = correlazione fra i BLUE divisa per la radice "),
                         tr("del prodotto delle ereditabilita'. Unita' molto correlate classificano "),
                         tr("i genotipi allo stesso modo.")),
                       DT::DTOutput(ns("t_corr")), br(),
                       fluidRow(
                         column(6, plotOutput(ns("g_corr"), height = "430px")),
                         column(6, plotOutput(ns("g_dendro"), height = "430px"))),
                       fluidRow(
                         column(6, plotOutput(ns("g_biplot"), height = "430px")),
                         column(6, DT::DTOutput(ns("t_coppie")))),
                       br(),
                       h6(strong(tr("Componenti principali della matrice delle correlazioni genetiche"))),
                       p(class = "text-muted",
                         tr("Coordinate di ogni unita' sugli assi (autovettore per la radice "),
                         tr("dell'autovalore) e quota di variabilita' spiegata da ogni asse: le prime "),
                         tr("due sono quelle del biplot.")),
                       fluidRow(
                         column(7, DT::DTOutput(ns("t_pca"))),
                         column(5, DT::DTOutput(ns("t_autovalori"))))),
              tabPanel(tr("Stabilita' e adattabilita'"), br(),
                       selectizeInput(ns("r_geno"), tr("Genotipi da evidenziare nel grafico"),
                                      choices = NULL, multiple = TRUE, width = "100%"),
                       plotOutput(ns("g_gxe"), height = "470px"), br(),
                       p(class = "text-muted",
                         tr("Sui genotipi presenti in tutti gli ambienti inclusi: ecovalenza di "),
                         tr("Wricke (W, piu' bassa = piu' stabile), varianza di Shukla, "),
                         tr("coefficiente di regressione di Finlay e Wilkinson (b > 1 genotipo "),
                         tr("che sfrutta gli ambienti favorevoli, b < 1 genotipo adatto agli "),
                         tr("ambienti difficili), deviazioni dalla regressione (s2d) e R2.")),
                       DT::DTOutput(ns("t_stab"))),
              tabPanel(tr("Distribuzione dei dati"), br(),
                       plotOutput(ns("g_box"), height = "440px")),
              tabPanel(tr("Correlazioni fra caratteri"), br(),
                       p(class = "text-muted",
                         tr("Si calcolano spuntando la casella nella sezione 3: nell'analisi combinata "),
                         tr("e dentro ogni ambiente. Accanto alle correlazioni le covarianze genetiche, "),
                         tr("nelle unita' dei caratteri e sui dati standardizzati (come le scrive META-R).")),
                       selectInput(ns("c_ambito"), tr("Correlazioni"),
                                   tr_nomi(c("dell'analisi combinata" = "__comb__"))),
                       DT::DTOutput(ns("t_carat")), br(),
                       fluidRow(
                         column(6, plotOutput(ns("g_dendro_car"), height = "400px")),
                         column(6, plotOutput(ns("g_biplot_car"), height = "400px")))),
              tabPanel(tr("BLUE per ambiente"), br(),
                       DT::DTOutput(ns("t_lungo"))))))
  )
}

# ===========================================================================
#  Server
# ===========================================================================

#' @param attivo reactive with the program's active file: list(nome, file, d)
#'   or NULL
#' @param lattice TRUE in the page with the incomplete blocks
#' @param scuro reactive: TRUE when the dark theme is active
plServer <- function(id, attivo, lattice = FALSE, scuro = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(prove = list(), res = NULL, d = NULL)

    # ---- list of the trials ------------------------------------------------
    #' @param foglio the sheet read, for Excel files with several sheets
    aggiungi <- function(d, nome, file, foglio = NULL) {
      if (is.null(d) || !nrow(d)) {
        showNotification(sprintf(tr("%s: nessun dato."), nome), type = "warning")
        return(invisible(FALSE))
      }
      gia <- vapply(rv$prove, `[[`, character(1), "nome")
      nome <- make.unique(c(gia, nome), sep = "_")[length(gia) + 1L]
      p <- list(nome = nome, file = file, foglio = foglio, d = d,
                anno = .pl_indovina_anno(paste(nome, basename(file), foglio %||% ""), d),
                loc = if (PL_LOCALITA) .pl_valore_unico(d, PL_COL_LOC) else "")
      rv$prove <- c(rv$prove, list(p))
      rv$res <- NULL
      invisible(TRUE)
    }
    leggi <- function(path, nome, foglio = NULL)
      tryCatch(dati_leggi_tabella(path, nome, foglio = if (is.null(foglio)) 1 else foglio),
               error = function(e) {
        showNotification(sprintf("%s: %s", nome, conditionMessage(e)),
                         type = "error", duration = 12)
        NULL
      })
    # Reads the files and adds them to the list. For Excel files with several
    # sheets the sheet is chosen first (dati_chiedi_foglio, in R/dati_tabelle.R).
    #' @param file as it appears in the File column: the uploaded name or the path
    aggiungi_file <- function(percorsi, nomi, file, fogli = NULL) {
      if (is.null(fogli)) {
        attesa <- tryCatch(dati_file_da_chiedere(percorsi, nomi), error = function(e) list())
        if (length(attesa)) {
          rv$attesa <- list(percorsi = percorsi, nomi = nomi, file = file, attesa = attesa)
          showModal(dati_finestra_fogli(attesa, ns = session$ns))
          return(invisible())
        }
        fogli <- rep(list(NULL), length(percorsi))
      }
      n <- 0L
      for (i in seq_along(percorsi)) {
        d <- leggi(percorsi[i], nomi[i], fogli[[i]])
        if (!is.null(d) && aggiungi(d, tools::file_path_sans_ext(nomi[i]), file[i], fogli[[i]]))
          n <- n + 1L
      }
      if (n) showNotification(sprintf(tr("%d prove aggiunte."), n), type = "message")
    }
    observeEvent(input$fogli_ok, {
      a <- rv$attesa; req(a)
      removeModal(); rv$attesa <- NULL
      aggiungi_file(a$percorsi, a$nomi, a$file,
                    dati_fogli_scelti(length(a$percorsi), a$attesa,
                                      function(k) input[[paste0("foglio_", k)]]))
    })

    observeEvent(input$add_attivo, {
      a <- attivo()
      if (is.null(a)) {
        showNotification(tr("Nessun file attivo: aprirne uno da FILES."), type = "warning")
        return()
      }
      if (aggiungi(a$d, a$nome, a$file))
        showNotification(sprintf(tr("Prova %s aggiunta."), a$nome), type = "message")
    })
    observeEvent(input$upload, {
      f <- input$upload; req(f)
      aggiungi_file(f$datapath, f$name, f$name)
    })

    observe({
      input$dir_agg
      d <- input$dir
      if (is.null(d) || !dir.exists(d)) return()
      updateSelectInput(session, "dir_sub",
                        choices = list.dirs(d, recursive = FALSE, full.names = FALSE))
      updateSelectInput(session, "dir_file", choices = list.files(d, pattern = DATI_PATTERN))
    })
    observeEvent(input$dir_su,
                 updateTextInput(session, "dir",
                                 value = dirname(normalizePath(input$dir, "/", FALSE))))
    observeEvent(input$dir_entra, {
      req(nzchar(input$dir_sub %||% ""))
      updateTextInput(session, "dir",
                      value = file.path(normalizePath(input$dir, "/", FALSE), input$dir_sub))
    })
    observeEvent(input$dir_add, {
      f <- input$dir_file
      if (!length(f)) {
        showNotification(tr("Selezionare almeno un file."), type = "warning"); return()
      }
      base <- normalizePath(input$dir, "/", FALSE)
      aggiungi_file(file.path(base, f), f, file.path(base, f))
    })

    observeEvent(input$togli, {
      s <- input$prove_tab_rows_selected
      if (!length(s)) {
        showNotification(tr("Selezionare nella tabella le prove da togliere."), type = "warning")
        return()
      }
      rv$prove <- rv$prove[-s]; rv$res <- NULL
    })
    observeEvent(input$svuota, { rv$prove <- list(); rv$res <- NULL; rv$d <- NULL })

    observeEvent(input$assegna, {
      s <- input$prove_tab_rows_selected
      if (!length(s)) {
        showNotification(tr("Selezionare nella tabella le prove a cui assegnare i valori."),
                         type = "warning")
        return()
      }
      P <- rv$prove
      a <- trimws(input$set_anno %||% "")
      l <- trimws(input$set_loc %||% "")
      for (i in s) {
        if (nzchar(a)) P[[i]]$anno <- a
        if (PL_LOCALITA && nzchar(l)) P[[i]]$loc <- l
      }
      rv$prove <- P; rv$res <- NULL
    })

    tab_prove <- reactive({
      P <- rv$prove
      if (!length(P)) return(NULL)
      g <- input$col_gen %||% ""
      t <- data.frame(
        Prova = vapply(P, `[[`, character(1), "nome"),
        Anno = vapply(P, function(p) p$anno %||% "", character(1)),
        stringsAsFactors = FALSE)
      if (PL_LOCALITA) t$Localita <- vapply(P, function(p) p$loc %||% "", character(1))
      t$File <- vapply(P, function(p)
        if (is.null(p$foglio)) basename(p$file)
        else sprintf(tr("%s, foglio %s"), basename(p$file), p$foglio), character(1))
      t$Righe <- vapply(P, function(p) nrow(p$d), integer(1))
      t$Genotipi <- vapply(P, function(p)
        if (nzchar(g) && g %in% names(p$d)) length(unique(stats::na.omit(.pl_chr(p$d[[g]]))))
        else NA_integer_, integer(1))
      tr_nomi(t)
    })

    output$prove_tab <- DT::renderDT({
      t <- tab_prove()
      if (is.null(t))
        return(DT::datatable(avviso_df(tr("Nessuna prova in elenco.")),
                             rownames = FALSE, selection = "none", options = list(dom = "t")))
      modif <- which(names(t) %in% c(tr("Anno"), tr("Localita"))) - 1L
      DT::datatable(t, rownames = FALSE, selection = "multiple",
                    editable = list(target = "cell",
                                    disable = list(columns = setdiff(seq_along(t) - 1L, modif))),
                    options = list(dom = "tp", pageLength = 12, ordering = FALSE,
                                   scrollX = TRUE))
    })

    observeEvent(input$prove_tab_cell_edit, {
      e <- input$prove_tab_cell_edit
      t <- tab_prove(); req(t)
      col <- names(t)[e$col + 1L]
      P <- rv$prove
      if (e$row < 1L || e$row > length(P)) return()
      v <- trimws(as.character(e$value))
      if (identical(col, tr("Anno"))) P[[e$row]]$anno <- v
      if (identical(col, tr("Localita"))) P[[e$row]]$loc <- v
      rv$prove <- P; rv$res <- NULL
    })

    # ---- environments: those assigned or read from the columns --------------
    da_colonne <- reactive(isTRUE(input$da_colonne))

    ambienti <- reactive({
      P <- rv$prove
      if (!length(P)) return(NULL)
      g <- input$col_gen %||% ""
      ca <- if (da_colonne()) input$col_anno %||% "" else ""
      cl <- if (PL_LOCALITA && da_colonne()) input$col_loc %||% "" else ""
      righe <- list(); geni <- list()
      for (p in P) {
        n <- nrow(p$d)
        a <- if (nzchar(ca) && ca %in% names(p$d)) .pl_chr(p$d[[ca]]) else rep(.pl_chr(p$anno), n)
        l <- if (!PL_LOCALITA) rep("-", n)
             else if (nzchar(cl) && cl %in% names(p$d)) .pl_chr(p$d[[cl]])
             else rep(.pl_chr(p$loc), n)
        gen <- if (nzchar(g) && g %in% names(p$d)) .pl_chr(p$d[[g]]) else rep(NA_character_, n)
        a[is.na(a)] <- "?"; l[is.na(l)] <- "?"
        gruppi <- split(seq_len(n), paste(a, l, sep = "\r"))
        for (i in gruppi) {
          amb <- if (PL_LOCALITA) paste(a[i[1]], l[i[1]], sep = " - ") else a[i[1]]
          gg <- unique(stats::na.omit(gen[i]))
          righe[[length(righe) + 1L]] <- data.frame(
            Prova = p$nome, Anno = a[i[1]], Loc = l[i[1]], Amb = amb,
            Righe = length(i), Genotipi = length(gg), stringsAsFactors = FALSE)
          geni[[amb]] <- union(geni[[amb]], gg)
        }
      }
      list(tab = do.call(rbind, righe), geni = geni)
    })

    chip <- function(r)
      span(class = "pl-chip", title = sprintf(tr("%s: %d righe"), r$Prova, r$Righe),
           r$Prova, span(class = "pl-chip-n", sprintf("%d gen.", r$Genotipi)))

    output$quadro <- renderUI({
      a <- ambienti()
      if (is.null(a))
        return(p(class = "text-muted", tr("Aggiungere le prove: qui compare il quadro.")))
      tab <- a$tab
      anni <- sort(unique(tab$Anno))
      if (!PL_LOCALITA) {
        schede <- lapply(anni, function(y) {
          r <- tab[tab$Anno == y, , drop = FALSE]
          div(class = paste("pl-anno", if (y == "?") "pl-manca"),
              div(class = "pl-anno-tit", if (y == "?") tr("Anno da indicare") else y),
              lapply(seq_len(nrow(r)), function(i) chip(r[i, ])),
              div(class = "pl-anno-piede",
                  sprintf(tr("%d %s, %d genotipi"), nrow(r),
                          if (nrow(r) == 1L) tr("prova") else tr("prove"),
                          length(a$geni[[y]]))))
        })
        avviso <- if (any(tab$Anno == "?"))
          p(class = "text-danger", tr("Ci sono prove senza anno: assegnarlo prima di eseguire l'analisi."))
        else if (length(anni) < 2L)
          p(class = "text-warning", tr("Serve almeno due anni diversi per l'analisi pluriennale."))
        else if (any(table(tab$Anno) > 1L))
          p(class = "text-muted",
            tr("In alcuni anni ci sono piu' prove: vengono analizzate insieme, con le "),
            tr("ripetizioni di ogni prova tenute distinte."))
        return(tagList(div(class = "pl-anni", schede), avviso))
      }
      locs <- sort(unique(tab$Loc))
      testa <- tags$tr(tags$th(HTML(tr("Localit&agrave; \\ Anno"))), lapply(anni, tags$th),
                       tags$th(tr("Prove")))
      corpo <- lapply(locs, function(l) tags$tr(
        tags$th(if (l == "?") tr("(da indicare)") else l),
        lapply(anni, function(y) {
          r <- tab[tab$Anno == y & tab$Loc == l, , drop = FALSE]
          if (!nrow(r)) tags$td(class = "pl-vuota", HTML("&mdash;"))
          else tags$td(class = "pl-piena", lapply(seq_len(nrow(r)), function(i) chip(r[i, ])))
        }),
        tags$td(class = "pl-tot", sum(tab$Loc == l))))
      piede <- tags$tr(tags$th(tr("Prove")),
                       lapply(anni, function(y) tags$td(class = "pl-tot", sum(tab$Anno == y))),
                       tags$td(class = "pl-tot", nrow(tab)))
      la <- tapply(tab$Anno, tab$Loc, function(v) length(unique(v)))
      al <- tapply(tab$Loc, tab$Anno, function(v) length(unique(v)))
      struttura <- if (any(tab$Anno == "?") || any(tab$Loc == "?"))
        p(class = "text-danger", tr("Ci sono prove senza anno o senza localita': completarle prima di eseguire l'analisi."))
      else if (length(unique(tab$Amb)) < 2L)
        p(class = "text-warning", tr("Serve almeno due ambienti diversi."))
      else if (length(anni) == 1L)
        p(class = "text-info", tr("Un solo anno: si confrontano le localita' (interazione genotipo x localita')."))
      else if (length(locs) == 1L)
        p(class = "text-info", tr("Una sola localita': si confrontano gli anni (interazione genotipo x anno)."))
      else if (any(la > 1L) && any(al > 1L))
        p(class = "text-info",
          tr("Anni e localita' incrociati: il modello separa le interazioni genotipo x anno, "),
          tr("genotipo x localita' e genotipo x anno x localita'."))
      else
        p(class = "text-info",
          tr("Localita' diverse in ogni anno: il modello e' gerarchico (genotipo x anno e "),
          tr("genotipo x localita' entro anno)."))
      tagList(div(style = "overflow-x:auto",
                  tags$table(class = "pl-griglia", testa, corpo, piede)),
              struttura)
    })

    output$comuni <- renderUI({
      a <- ambienti()
      if (is.null(a) || length(a$geni) < 2L || !nzchar(input$col_gen %||% ""))
        return(p(class = "text-muted", tr("Servono almeno due ambienti e la colonna del genotipo.")))
      g <- a$geni[order(names(a$geni))]
      n <- length(g)
      m <- matrix(0L, n, n)
      for (i in seq_len(n)) for (j in seq_len(n)) m[i, j] <- length(intersect(g[[i]], g[[j]]))
      mx <- max(m, 1L)
      tutti <- length(Reduce(intersect, g))
      tagList(
        div(style = "overflow-x:auto",
            tags$table(class = "pl-comuni",
                       tags$tr(tags$th(""), lapply(names(g), tags$th)),
                       lapply(seq_len(n), function(i) tags$tr(
                         tags$th(names(g)[i]),
                         lapply(seq_len(n), function(j) tags$td(
                           style = sprintf("background:rgba(70,130,200,%.2f)",
                                           0.08 + 0.55 * m[i, j] / mx),
                           class = if (i != j && m[i, j] < 3L) "pl-poche",
                           m[i, j])))))),
        p(class = "text-muted", style = "margin-top:6px",
          sprintf(tr("Genotipi presenti in tutti i %d ambienti: %d."), n, tutti)))
    })

    # ---- columns and traits -------------------------------------------------
    colonne <- reactive({
      P <- rv$prove
      if (!length(P)) return(character(0))
      Reduce(intersect, lapply(P, function(p) names(p$d)))
    })

    observeEvent(colonne(), {
      cols <- colonne()
      tieni <- function(attuale, proposta) if (isTRUE(attuale %in% cols)) attuale else proposta
      updateSelectInput(session, "col_gen", choices = cols,
                        selected = tieni(input$col_gen, .pl_trova(cols, PL_COL_GEN, cols[1])))
      updateSelectInput(session, "col_rep", choices = cols,
                        selected = tieni(input$col_rep, .pl_trova(cols, PL_COL_REP, cols[1])))
      if (lattice)
        updateSelectInput(session, "col_blocco", choices = cols,
                          selected = tieni(input$col_blocco, .pl_trova(cols, PL_COL_BLOCCO, cols[1])))
      updateSelectInput(session, "col_anno", choices = tr_nomi(c("(nessuna)" = "", cols)),
                        selected = tieni(input$col_anno, .pl_trova(cols, PL_COL_ANNO)))
      if (PL_LOCALITA)
        updateSelectInput(session, "col_loc", choices = tr_nomi(c("(nessuna)" = "", cols)),
                          selected = tieni(input$col_loc, .pl_trova(cols, PL_COL_LOC)))
    }, ignoreNULL = FALSE)

    blocco_attivo <- reactive(lattice && identical(input$disegno, "Lattice"))

    candidati <- reactive({
      cols <- colonne(); P <- rv$prove
      if (!length(cols)) return(list(nomi = character(0), n = integer(0)))
      usate <- c(input$col_gen, input$col_rep,
                 if (blocco_attivo()) input$col_blocco,
                 if (da_colonne()) c(input$col_anno, input$col_loc))
      numerica <- vapply(cols, function(cc) all(vapply(P, function(p) {
        x <- p$d[[cc]]
        is.numeric(x) || all(is.na(x))
      }, logical(1))), logical(1))
      k <- cols[numerica & !cols %in% usate &
                  !grepl(PL_NON_CARATTERI, tolower(trimws(cols)), perl = TRUE)]
      n <- vapply(k, function(cc)
        sum(vapply(P, function(p) sum(!is.na(p$d[[cc]])), integer(1))), integer(1))
      list(nomi = k[n > 0], n = n[n > 0])
    })

    observe({
      k <- candidati()
      scelti <- intersect(isolate(input$tratti), k$nomi)
      updateCheckboxGroupInput(session, "tratti",
                               choices = if (length(k$nomi))
                                 stats::setNames(k$nomi, sprintf("%s (%d)", k$nomi, k$n))
                               else character(0),
                               selected = scelti, inline = TRUE)
    })
    observeEvent(input$tratti_tutti, {
      k <- candidati()
      updateCheckboxGroupInput(session, "tratti", selected = k$nomi)
    })
    observeEvent(input$tratti_nessuno,
                 updateCheckboxGroupInput(session, "tratti", selected = character(0)))

    # ---- covariates ---------------------------------------------------------
    # the covariates are chosen among the numeric columns; the traits to adjust
    # are the chosen ones, all except those the user removes
    observe({
      k <- candidati()$nomi
      updateSelectizeInput(session, "covariata", choices = k,
                           selected = intersect(isolate(input$covariata), k))
    })
    cov_scelte <- character(0)
    observe({
      tt <- setdiff(input$tratti %||% character(0), input$covariata %||% character(0))
      prima <- isolate(input$cov_tratti) %||% character(0)
      sel <- union(intersect(prima, tt), setdiff(tt, cov_scelte))
      cov_scelte <<- tt
      updateCheckboxGroupInput(session, "cov_tratti", choices = if (length(tt)) tt else character(0),
                               selected = sel, inline = TRUE)
    })

    # ---- run ----------------------------------------------------------------
    observeEvent(input$esegui, {
      P <- rv$prove
      if (!length(P)) {
        showNotification(tr("Aggiungere prima le prove."), type = "warning"); return()
      }
      tratti <- input$tratti
      if (!length(tratti)) {
        showNotification(tr("Selezionare almeno un carattere."), type = "warning"); return()
      }
      gen <- input$col_gen %||% ""; rep <- input$col_rep %||% ""
      if (!nzchar(gen) || !nzchar(rep) || identical(gen, rep)) {
        showNotification(tr("Indicare due colonne diverse per genotipo e ripetizione."),
                         type = "error"); return()
      }
      blocco <- if (blocco_attivo()) input$col_blocco else NULL
      if (!is.null(blocco) && blocco %in% c(gen, rep)) {
        showNotification(tr("La colonna del blocco deve essere diversa da genotipo e ripetizione."),
                         type = "error"); return()
      }
      col_anno <- if (da_colonne() && nzchar(input$col_anno %||% "")) input$col_anno else NULL
      col_loc <- if (PL_LOCALITA && da_colonne() && nzchar(input$col_loc %||% ""))
        input$col_loc else NULL
      prove <- lapply(P, function(p)
        list(nome = p$nome, d = p$d, anno = .pl_chr(p$anno), loc = .pl_chr(p$loc)))
      covariata <- intersect(input$covariata %||% character(0), colonne())
      d <- tryCatch(pl_prepara(prove, gen, rep, tratti, blocco, col_anno, col_loc,
                               usa_loc = PL_LOCALITA, covariate = covariata),
                    error = function(e) {
                      showNotification(conditionMessage(e), type = "error", duration = 15)
                      NULL
                    })
      if (is.null(d)) return()
      if (length(unique(d$Amb)) < 2L) {
        showNotification(if (PL_LOCALITA) tr("Serve almeno due ambienti (anni o localita' diversi).")
                         else tr("Serve almeno due anni diversi."),
                         type = "error", duration = 12)
        return()
      }
      fattori <- if (PL_LOCALITA) c("Anno", "Loc") else "Anno"
      fissi <- c(Anno = identical(input$anni, "fissi"),
                 Loc = PL_LOCALITA && identical(input$loc, "fisse"))
      soglia <- suppressWarnings(as.numeric(input$soglia))
      if (!is.finite(soglia)) soglia <- 0
      res <- NULL
      withProgress(message = tr(PL_TITOLO), value = 0, {
        res <- tryCatch(
          pl_esegui(d, tratti, fattori = fattori, fissi = fissi,
                    blocchi = !is.null(blocco), soglia_h2 = soglia,
                    alfa = as.numeric(input$alfa %||% 0.05),
                    cor_caratteri = isTRUE(input$cor_car),
                    gruppi = !isFALSE(input$gruppi),
                    covariate = pl_covariate(covariata),
                    cov_tratti = intersect(input$cov_tratti %||% character(0), tratti),
                    avanzamento = function(v, t) setProgress(min(v, 1), detail = t)),
          error = function(e) {
            showNotification(conditionMessage(e), type = "error", duration = 15)
            NULL
          })
      })
      if (is.null(res)) return()
      rv$res <- res; rv$d <- d
      updateSelectInput(session, "r_tratto", choices = tratti, selected = tratti[1])
      nc <- sum(vapply(res$combinata, function(x) !is.null(x$stat), logical(1)))
      showNotification(sprintf(tr("Analisi terminata: %d ambienti, %d caratteri combinati su %d."),
                               length(res$ambienti), nc, length(tratti)),
                       type = if (nc) "message" else "warning", duration = 8)
    })

    # ---- results ------------------------------------------------------------
    output$riepilogo <- renderText({
      res <- rv$res
      if (is.null(res)) return(tr("Nessuna analisi eseguita."))
      righe <- c(
        sprintf(tr("Ambienti: %d  (%s)"), length(res$ambienti), paste(res$ambienti, collapse = ", ")),
        sprintf(tr("Genotipi: %d   Parcelle: %d"), length(unique(rv$d$Entry)), nrow(rv$d)),
        sprintf(tr("Effetti fissi dell'ambiente: %s"),
                if (any(unlist(res$fissi))) paste(PL_ETICHETTA[names(res$fissi)[unlist(res$fissi)]],
                                                  collapse = ", ") else tr("nessuno (tutti casuali)")),
        if (length(res$covariate))
          sprintf(tr("Covariate: %s   caratteri corretti: %s"), paste(res$covariate, collapse = ", "),
                  if (length(res$cov_tratti)) paste(res$cov_tratti, collapse = ", ") else tr("nessuno")),
        "")
      for (t in res$tratti) {
        cb <- res$combinata[[t]]
        us <- res$per_amb[[t]]$usati
        righe <- c(righe, sprintf(tr("%s: %d ambienti inclusi su %d"), t, length(us),
                                  length(res$ambienti)))
        if (!is.null(cb$stat)) {
          righe <- c(righe, sprintf(tr("   modello: %s"), cb$stat[[tr("Modello")]]),
                     sprintf(tr("   media %s   H2 %s   LSD dei BLUE %s   LSD dei BLUP %s   CV %s%%"),
                             format(signif(cb$stat[[tr("Media")]], 5)), format(signif(cb$stat$H2, 3)),
                             format(signif(cb$stat$LSD_BLUE, 4)),
                             format(signif(cb$stat$LSD_BLUP %||% NA_real_, 4)),
                             format(signif(cb$stat$CV, 3))))
          for (nm in res$covariate) {
            b <- cb$stat[[paste0("b_", nm)]]
            if (!is.null(b) && is.finite(b))
              righe <- c(righe, sprintf(tr("   covariata %s: coefficiente %s, p %s (BLUE) e %s (BLUP)"),
                                        nm, format(signif(b, 4)),
                                        format(signif(cb$stat[[paste0("p_", nm, "_BLUE")]], 3)),
                                        format(signif(cb$stat[[paste0("p_", nm, "_BLUP")]], 3))))
          }
        } else righe <- c(righe, sprintf(tr("   analisi combinata non eseguita: %s"), cb$motivo))
      }
      if (length(res$log)) righe <- c(righe, "", tr("Avvisi:"), paste("  -", res$log))
      paste(righe, collapse = "\n")
    })

    output$t_genotipi <- DT::renderDT({
      req(rv$res)
      .pl_dt(pl_arrotonda(pl_tab_genotipi(rv$res)), 25L,
             tr("Nessun carattere e' stato combinato: vedere la scheda Singoli ambienti."))
    })

    output$t_ambienti <- DT::renderDT({
      req(rv$res)
      d <- pl_arrotonda(rv$res$per_ambiente)
      if (!PL_LOCALITA) d[[tr("Localita")]] <- NULL
      dt <- .pl_dt(d, 25L)
      if (!is.null(d) && tr("Esito") %in% names(d))
        dt <- DT::formatStyle(dt, tr("Esito"), target = "row",
                              fontStyle = DT::styleEqual(tr("incluso"), "normal", default = "italic"),
                              color = DT::styleEqual(tr("incluso"), "inherit", default = "#c0392b"))
      dt
    })

    output$t_stat <- DT::renderDT({
      req(rv$res)
      .pl_dt(pl_arrotonda(pl_tab_statistiche(rv$res)))
    })
    output$t_var <- DT::renderDT({
      req(rv$res)
      v <- pl_tab_varianze(rv$res)
      if (!is.null(v) && nzchar(input$r_tratto %||% "")) v <- v[v[[tr("Carattere")]] == input$r_tratto, ]
      .pl_dt(pl_arrotonda(v), 12L, tr("Nessuna componente di varianza."))
    })
    output$g_var <- renderPlot({
      res <- rv$res; t <- input$r_tratto
      req(res, nzchar(t %||% ""))
      k <- .pl_par(scuro(), mar = c(4.5, 15, 4, 1))
      v <- res$combinata[[t]]$vcomp
      if (is.null(v)) return(.pl_vuoto(tr("Analisi combinata non disponibile")))
      pc <- 100 * v[[tr("Varianza")]] / sum(v[[tr("Varianza")]], na.rm = TRUE)
      graphics::barplot(rev(pc), names.arg = rev(v[[tr("Componente")]]), horiz = TRUE, las = 1,
                        col = k$barre, border = NA, xlab = tr("% della varianza totale"),
                        main = sprintf(tr("Componenti di varianza\n%s"), t), cex.names = 0.85)
    })

    corr_sel <- reactive({
      res <- rv$res; t <- input$r_tratto
      req(res, nzchar(t %||% ""))
      switch(input$r_livello %||% "amb",
             anni = res$corr_anni[[t]]$correlazioni,
             loc  = res$corr_loc[[t]]$correlazioni,
             res$correlazioni[[t]])
    })
    livello_nome <- reactive(switch(input$r_livello %||% "amb",
                                    anni = tr("anni"), loc = tr("localita'"), tr("ambienti")))

    output$t_corr <- DT::renderDT({
      cr <- corr_sel()
      if (is.null(cr)) return(.pl_dt(NULL, avviso = tr("Correlazioni non disponibili per questa scelta.")))
      tipo <- input$r_tipo %||% "rG"
      # four decimals: the genetic correlations above 1 are capped at 0.9999,
      # and with three decimals they would look equal to 1
      m <- round(cr[[tipo]], 4)
      df <- tr_colonne(data.frame(Unita = rownames(m), m, check.names = FALSE, row.names = NULL), "Unita")
      DT::formatStyle(
        DT::datatable(df, rownames = FALSE, selection = "none",
                      options = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = FALSE)),
        colnames(m),
        backgroundColor = DT::styleInterval(c(-0.5, -0.2, 0.2, 0.5),
                                            c("rgba(33,102,172,.45)", "rgba(33,102,172,.18)",
                                              "transparent", "rgba(178,24,43,.18)",
                                              "rgba(178,24,43,.45)")))
    })
    output$g_corr <- renderPlot({
      cr <- corr_sel()
      tipo <- input$r_tipo %||% "rG"
      pl_grafico_matrice(if (is.null(cr)) NULL else cr[[tipo]],
                         sprintf(tr("Correlazioni %s fra %s\n%s"),
                                 if (tipo == "rG") tr("genetiche", "titolo") else tr("fenotipiche", "titolo"),
                                 livello_nome(), input$r_tratto),
                         scuro())
    })
    output$g_dendro <- renderPlot({
      cr <- corr_sel()
      .pl_par(scuro(), mar = c(8, 4, 4, 1))
      if (is.null(cr)) return(.pl_vuoto(tr("Correlazioni non disponibili")))
      pl_dendrogramma(cr$rG, sprintf(tr("Dendrogramma: %s\n%s"), livello_nome(), input$r_tratto))
    })
    output$g_biplot <- renderPlot({
      cr <- corr_sel()
      pl_grafico_biplot(if (is.null(cr)) NULL else pl_biplot_dati(cr$rG),
                        sprintf(tr("Biplot: %s\n%s"), livello_nome(), input$r_tratto),
                        scuro())
    })
    output$t_coppie <- DT::renderDT({
      cr <- corr_sel()
      .pl_dt(pl_arrotonda(pl_tab_coppie(cr, input$r_tratto, livello_nome())), 10L,
             tr("Correlazioni non disponibili per questa scelta."))
    })
    # principal components of the choice made above (trait and level)
    pca_sel <- reactive({
      cr <- corr_sel()
      if (is.null(cr)) NULL else pl_componenti(cr$rG)
    })
    output$t_pca <- DT::renderDT({
      pc <- pca_sel()
      if (is.null(pc))
        return(.pl_dt(NULL, avviso = tr("Servono almeno tre unita' con correlazioni genetiche complete")))
      df <- cbind(tr_nomi(data.frame(Unita = rownames(pc$coord), stringsAsFactors = FALSE)),
                  as.data.frame(round(pc$coord, 4)))
      DT::datatable(df, rownames = FALSE, selection = "none",
                    options = list(dom = "t", paging = FALSE, scrollX = TRUE, ordering = FALSE))
    })
    output$t_autovalori <- DT::renderDT({
      pc <- pca_sel()
      if (is.null(pc)) return(.pl_dt(NULL, avviso = ""))
      df <- tr_nomi(data.frame(Componente = colnames(pc$coord), Autovalore = round(pc$autovalori, 4),
                               Varianza_percento = round(pc$percento, 2),
                               Cumulata_percento = round(pc$cumulata, 2), stringsAsFactors = FALSE))
      DT::datatable(df, rownames = FALSE, selection = "none",
                    options = list(dom = "t", paging = FALSE, ordering = FALSE))
    })

    # ---- analysis of each year and each location --------------------------------
    gruppi_sel <- function(tab) {
      if (is.null(tab)) return(NULL)
      liv <- if (identical(input$g_livello, "loc")) tr("Localita'") else tr("Anno")
      t <- input$r_tratto
      tab[tab[[tr("Livello")]] == liv & (!nzchar(t %||% "") | tab[[tr("Carattere")]] == t), , drop = FALSE]
    }
    output$t_gruppi <- DT::renderDT({
      req(rv$res)
      .pl_dt(pl_arrotonda(gruppi_sel(pl_tab_gruppi(rv$res))), 15L,
             tr("Analisi per anno e per localita' non disponibile: servono anni e localita' incrociati e la casella della sezione 3."))
    })
    output$t_gruppi_gen <- DT::renderDT({
      req(rv$res)
      .pl_dt(pl_arrotonda(gruppi_sel(pl_tab_gruppi_genotipi(rv$res))), 15L,
             tr("Analisi per anno e per localita' non disponibile: servono anni e localita' incrociati e la casella della sezione 3."))
    })

    # genotypes to highlight: the best six by combined BLUE
    observeEvent(list(rv$res, input$r_tratto), {
      res <- rv$res; t <- input$r_tratto
      if (is.null(res) || !nzchar(t %||% "")) return()
      b <- res$combinata[[t]]$blue
      tutti <- rownames(res$per_amb[[t]]$blue)
      scelti <- if (length(b)) utils::head(names(sort(b, decreasing = TRUE)), 6) else utils::head(tutti, 6)
      updateSelectizeInput(session, "r_geno", choices = tutti, selected = scelti, server = TRUE)
    })

    output$g_gxe <- renderPlot({
      res <- rv$res; t <- input$r_tratto
      req(res, nzchar(t %||% ""))
      k <- .pl_par(scuro(), mar = c(8, 4.5, 3, 11))
      pa <- res$per_amb[[t]]
      m <- pa$blue[, pa$usati, drop = FALSE]
      if (ncol(m) < 2L) return(.pl_vuoto(tr("Servono almeno due ambienti inclusi")))
      med <- colMeans(m, na.rm = TRUE)
      o <- order(med); m <- m[, o, drop = FALSE]; med <- med[o]
      graphics::plot(range(med), range(m, na.rm = TRUE), type = "n",
                     xlab = "", ylab = sprintf(tr("BLUE di %s"), t),
                     main = tr("Adattabilita' dei genotipi (Finlay e Wilkinson)"))
      graphics::mtext(tr("Media dell'ambiente"), side = 1, line = 6.5)
      graphics::axis(1, at = med, labels = names(med), las = 2, cex.axis = 0.75, tick = FALSE,
                     line = 1.2)
      for (g in rownames(m)) graphics::lines(med, m[g, ], col = k$tenue)
      graphics::abline(0, 1, lty = 2, col = k$fg)
      sel <- intersect(input$r_geno, rownames(m))
      if (length(sel)) {
        cols <- grDevices::hcl.colors(max(3L, length(sel)), "Dark 3")[seq_along(sel)]
        for (i in seq_along(sel)) {
          y <- m[sel[i], ]
          graphics::points(med, y, col = cols[i], pch = 19)
          ok <- !is.na(y)
          if (sum(ok) >= 2L) graphics::abline(stats::lm(y[ok] ~ med[ok]), col = cols[i], lwd = 2)
        }
        u <- graphics::par("usr")
        graphics::legend(u[2], u[4], sel, col = cols, lwd = 2, pch = 19, bty = "n",
                         xpd = TRUE, cex = 0.85, text.col = k$fg)
      }
    })
    output$t_stab <- DT::renderDT({
      res <- rv$res; t <- input$r_tratto
      req(res, nzchar(t %||% ""))
      s <- res$stabilita[[t]]
      .pl_dt(pl_arrotonda(s$tabella), 15L,
             paste(tr("Indici non calcolabili:"), s$motivo %||% tr("analisi non disponibile")))
    })

    output$g_box <- renderPlot({
      d <- rv$d; t <- input$r_tratto
      req(d, nzchar(t %||% ""), t %in% names(d))
      k <- .pl_par(scuro(), mar = c(9, 4.5, 3, 1))
      if (all(is.na(d[[t]]))) return(.pl_vuoto(tr("Nessun dato")))
      f <- factor(d$Amb)
      anno_di <- tapply(d$Anno, f, function(v) v[1])
      pal <- grDevices::hcl.colors(max(3L, length(unique(anno_di))), "Set 2")
      col <- pal[match(anno_di, sort(unique(anno_di)))]
      graphics::boxplot(d[[t]] ~ f, las = 2, xlab = "", ylab = t, col = col,
                        border = k$fg, main = sprintf(tr("%s per ambiente"), t))
      graphics::points(seq_along(levels(f)), tapply(d[[t]], f, mean, na.rm = TRUE),
                       pch = 18, cex = 1.4, col = "#b03a2e")
    })

    # correlations between traits: of the combined analysis or of one environment
    observeEvent(rv$res, {
      scelte <- tr_nomi(c("dell'analisi combinata" = "__comb__"))
      # without the box of the correlations between traits there are no environments
      amb <- names(rv$res$cor_caratteri_amb)
      if (length(amb))
        scelte <- c(scelte, stats::setNames(amb, sprintf(tr("dell'ambiente %s"), amb)))
      updateSelectInput(session, "c_ambito", choices = scelte, selected = "__comb__")
    })
    car_sel <- reactive({
      res <- rv$res; req(res)
      a <- input$c_ambito %||% "__comb__"
      if (identical(a, "__comb__")) list(cc = res$cor_caratteri, nome = tr("analisi combinata"))
      else list(cc = res$cor_caratteri_amb[[a]], nome = a)
    })
    output$t_carat <- DT::renderDT({
      s <- car_sel()
      .pl_dt(pl_arrotonda(.pl_tab_coppie_car(s$cc)), 15L,
             tr("Correlazioni fra caratteri non calcolate (servono almeno due caratteri e la casella spuntata)."))
    })
    output$g_dendro_car <- renderPlot({
      s <- car_sel()
      .pl_par(scuro(), mar = c(8, 4, 4, 1))
      if (is.null(s$cc)) return(.pl_vuoto(tr("Correlazioni non disponibili")))
      pl_dendrogramma(s$cc$rG, sprintf(tr("Dendrogramma: %s\n%s"), tr("caratteri"), s$nome))
    })
    output$g_biplot_car <- renderPlot({
      s <- car_sel()
      pl_grafico_biplot(if (is.null(s$cc)) NULL else pl_biplot_dati(s$cc$rG),
                        sprintf(tr("Biplot: %s\n%s"), tr("caratteri"), s$nome), scuro())
    })
    output$t_lungo <- DT::renderDT({
      req(rv$res)
      d <- rv$res$lungo
      if (!is.null(d) && nzchar(input$r_tratto %||% "")) d <- d[d[[tr("Carattere")]] == input$r_tratto, ]
      .pl_dt(pl_arrotonda(d), 25L)
    })

    # ---- export -------------------------------------------------------------
    tabelle <- reactive({
      req(rv$res)
      pl_tabelle(rv$res)
    })
    observe({
      nomi <- names(tabelle())
      updateSelectInput(session, "dl_tab",
                        choices = tr_nomi(c("Tutte le tabelle" = "__tutte__", stats::setNames(nomi, nomi))),
                        selected = if (isTRUE(isolate(input$dl_tab) %in% nomi)) isolate(input$dl_tab)
                                   else "__tutte__")
    })
    scelte <- function() {
      tb <- tabelle()
      q <- input$dl_tab %||% "__tutte__"
      if (identical(q, "__tutte__") || !q %in% names(tb)) tb else tb[q]
    }
    nome_file <- function(ext) {
      q <- input$dl_tab %||% "__tutte__"
      parte <- if (identical(q, "__tutte__")) "" else paste0("_", gsub("[^A-Za-z0-9]+", "_", q))
      paste0(if (PL_LOCALITA) tr("Analisi_anni_localita") else tr("Analisi_anni"), parte, "_",
             Sys.Date(), ext)
    }
    output$dl_xlsx <- downloadHandler(
      filename = function() nome_file(".xlsx"),
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      content = function(file) tab_scrivi_xlsx(scelte(), file))
    output$dl_csv <- downloadHandler(
      filename = function() nome_file(".csv"),
      content = function(file) {
        tb <- lapply(scelte(), pl_arrotonda, cifre = 8L)
        if (length(tb) == 1L) tab_scrivi_csv(tb[[1]], file) else tab_scrivi_csv_multi(tb, file)
      })
    output$dl_txt <- downloadHandler(
      filename = function() nome_file(".txt"),
      content = function(file) {
        tb <- lapply(scelte(), pl_arrotonda, cifre = 8L)
        if (length(tb) == 1L) tab_scrivi_txt(tb[[1]], file) else tab_scrivi_txt_multi(tb, file)
      })
    output$dl_pdf <- downloadHandler(
      filename = function()
        paste0(if (PL_LOCALITA) tr("Analisi_anni_localita") else tr("Analisi_anni"),
               tr("_grafici_"), Sys.Date(), ".pdf"),
      contentType = "application/pdf",
      content = function(file) {
        req(rv$res)
        pl_scrivi_pdf(rv$res, file)
      })
  })
}

#' All the correlation charts in a PDF (A4 landscape), like META-R's
#' "Dendograms&Biplots" folders: for each trait and each level
#' (environments, years, locations) one page with the map of the genetic
#' correlations and one with dendrogram and biplot; at the end the same two
#' pages for the correlations between traits.
pl_scrivi_pdf <- function(res, file) {
  if (isTRUE(capabilities("cairo")))
    grDevices::cairo_pdf(file, width = 11.69, height = 8.27, onefile = TRUE)
  else grDevices::pdf(file, width = 11.69, height = 8.27, onefile = TRUE)
  on.exit(grDevices::dev.off())
  pagine <- 0L
  disegna <- function(cr, livello, titolo) {
    if (is.null(cr) || is.null(cr$rG) || nrow(cr$rG) < 2L) return(invisible())
    graphics::par(mfrow = c(1, 1), oma = c(0, 0, 0, 0))
    pl_grafico_matrice(cr$rG, sprintf(tr("Correlazioni %s fra %s\n%s"), tr("genetiche", "titolo"),
                                      livello, titolo), FALSE)
    graphics::par(mfrow = c(1, 2), oma = c(0, 0, 0, 0))
    .pl_par(FALSE, mar = c(8, 4, 4, 1))
    pl_dendrogramma(cr$rG, sprintf(tr("Dendrogramma: %s\n%s"), livello, titolo))
    pl_grafico_biplot(pl_biplot_dati(cr$rG), sprintf(tr("Biplot: %s\n%s"), livello, titolo), FALSE)
    pagine <<- pagine + 2L
  }
  for (t in res$tratti) {
    disegna(res$correlazioni[[t]], tr("ambienti"), t)
    disegna(res$corr_anni[[t]]$correlazioni, tr("anni"), t)
    disegna(res$corr_loc[[t]]$correlazioni, tr("localita'"), t)
  }
  disegna(res$cor_caratteri, tr("caratteri"), tr("analisi combinata"))
  if (!pagine) {
    graphics::par(mfrow = c(1, 1))
    .pl_vuoto(tr("Nessun grafico: servono almeno due unita' con correlazioni."))
  }
  invisible(file)
}
