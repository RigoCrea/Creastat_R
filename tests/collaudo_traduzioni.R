# ===========================================================================
#  tests/collaudo_traduzioni.R
#  Check of the English translations (R/lingua_en.R):
#
#    - every text written inside tr() in the code has its translation;
#    - so do the headers passed to tr_nomi() and tr_colonne() and the texts
#      of the constants translated when they are used (pages, help texts,
#      labels);
#    - the interface built in English contains no Italian words;
#    - at the end, as a reminder, the texts of the code that look Italian but
#      do not go through tr(): they should be looked at, they are not
#      necessarily errors (column names of the files, internal values, search
#      patterns).
#
#  To be run after every change of the texts in the code: the missing
#  translations must be added to R/lingua_en.R.
#
#  Usage:   Rscript tests/collaudo_traduzioni.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
suppressMessages(library(shiny))
options(creastat.lingua = "en", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr, dettagli = character(0)) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-72s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (!r && length(dettagli)) cat(paste0("      ", utils::head(dettagli, 40), "\n"), sep = "")
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
DIZ <- names(e$DIZ_EN)

file_prog <- c(file.path(DIR, "CreaStat.R"),
               list.files(file.path(DIR, "R"), pattern = "\\.R$", full.names = TRUE),
               file.path(DIR, "rand", "rand_riapri_server.R"))
file_prog <- file_prog[!basename(file_prog) %in% c("lingua_en.R")]
valore <- function(s) tryCatch(eval(parse(text = s)[[1]]), error = function(e) NA_character_)

# --- the texts inside tr(), tr_nomi(), tr_colonne() -------------------------
mancano <- character(0); nomi_non_tradotti <- character(0)
for (p in file_prog) {
  pd <- utils::getParseData(parse(p, keep.source = TRUE))
  testo <- function(id) utils::getParseText(pd, id)
  figli <- function(id) { f <- pd[pd$parent == id, ]; f[order(f$line1, f$col1), ] }
  chiamate <- pd[pd$token == "SYMBOL_FUNCTION_CALL" & pd$text %in% c("tr", "tr_nomi", "tr_colonne"), ]
  for (i in seq_len(nrow(chiamate))) {
    # no tags$tr(): that is the row of an HTML table
    e_nome <- pd$parent[pd$id == chiamate$id[i]]
    prec <- pd[pd$parent == pd$parent[pd$id == e_nome], ]
    if (any(prec$token == "'$'")) next
    ch <- figli(pd$parent[pd$id == e_nome])
    arg <- ch[ch$token == "expr", ][-1, ]          # the arguments
    if (!nrow(arg)) next
    dove <- sprintf("%s:%d", basename(p), chiamate$line1[i])
    a1 <- figli(arg$id[1])
    if (chiamate$text[i] == "tr") {
      if (nrow(a1) == 1L && a1$token == "STR_CONST") {
        k <- valore(testo(a1$id))
        if (nrow(arg) >= 2L) {
          a2 <- figli(arg$id[2])
          if (nrow(a2) == 1L && a2$token == "STR_CONST") k <- paste0(valore(testo(a2$id)), "|", k)
        }
        if (!k %in% DIZ) mancano <- c(mancano, sprintf("%s  %s", dove, k))
      }
    } else if (chiamate$text[i] == "tr_colonne") {
      if (nrow(arg) >= 2L) {
        a2 <- figli(arg$id[2])
        if (nrow(a2) == 1L && a2$token == "STR_CONST") {
          k <- valore(testo(a2$id))
          if (!k %in% DIZ) mancano <- c(mancano, sprintf("%s  %s", dove, k))
        }
      }
    } else {
      # tr_nomi(c(...)) / tr_nomi(list(...)) / tr_nomi(data.frame(...))
      n <- a1[a1$token %in% c("SYMBOL_SUB", "STR_CONST") &
                c(a1$token[-1], "") == "EQ_SUB", ]
      for (j in seq_len(nrow(n))) {
        k <- if (n$token[j] == "STR_CONST") valore(n$text[j]) else gsub("^`|`$", "", n$text[j])
        if (!k %in% DIZ) nomi_non_tradotti <- c(nomi_non_tradotti, sprintf("%s  %s", dove, k))
      }
    }
  }
}
prova("ogni testo dentro tr() e tr_colonne() ha la traduzione inglese",
      !length(mancano), unique(mancano))
# names equal in the two languages: no translations needed
uguali <- c("N", "MSE", "H2", "CV", "LSD_BLUE", "LSD_BLUP", "MSE_BLUE", "p_LRT", "BLUE", "SE",
            "BLUP", "PC1", "PC2", "var1", "var2", "Lambda", "b_Finlay_Wilkinson", "s2d", "R2",
            "File", "ANOVA", "Info", "C.V. %", "trt", "plots", "cols", "block", "replication",
            "Entry_Display", "plot_in_block", "stringsAsFactors", "check.names", "row.names")
nn <- nomi_non_tradotti[!sub("^\\S+\\s+", "", nomi_non_tradotti) %in% uguali]
prova("ogni nome passato a tr_nomi() ha la traduzione (o e' uguale in inglese)",
      !length(nn), unique(nn))

# --- the long texts split into several consecutive tr() ------------------------
# Each piece has its translation, but the whole sentence counts: in English it
# must end as in Italian (same final mark, same space to join the text that
# follows). A truncated or shifted English sentence shows up here.
frasi_rotte <- character(0)
for (p in file_prog) {
  pd <- utils::getParseData(parse(p, keep.source = TRUE))
  figli <- function(id) { f <- pd[pd$parent == id, ]; f[order(f$line1, f$col1), ] }
  lett <- function(id) {
    f <- figli(id)
    if (nrow(f) < 4 || f$token[1] != "expr") return(NA_character_)
    fn <- figli(f$id[1])
    if (nrow(fn) != 1 || fn$token != "SYMBOL_FUNCTION_CALL" || fn$text != "tr") return(NA_character_)
    a <- f[f$token == "expr", ][-1, ]
    if (nrow(a) != 1) return(NA_character_)
    s <- figli(a$id[1])
    if (nrow(s) == 1 && s$token == "STR_CONST") valore(utils::getParseText(pd, s$id)) else NA_character_
  }
  for (cid in unique(pd$parent[pd$token == "'('"])) {
    arg <- figli(cid); arg <- arg[arg$token == "expr", ][-1, , drop = FALSE]
    if (nrow(arg) < 2) next
    t <- vapply(arg$id, lett, "")
    r <- rle(!is.na(t)); fine <- cumsum(r$lengths); inizio <- fine - r$lengths + 1
    for (k in which(r$values & r$lengths >= 2)) {
      pezzi <- t[inizio[k]:fine[k]]
      if (!all(pezzi %in% DIZ)) next          # missing translations: the first check reports them
      it <- paste(pezzi, collapse = ""); en <- paste(e$DIZ_EN[pezzi], collapse = "")
      segno <- function(s) { s <- sub("\\s+$", "", s); if (grepl("[.:;!?)]$", s)) substring(s, nchar(s)) else "" }
      if (segno(it) != segno(en) || grepl(" $", it) != grepl(" $", en))
        frasi_rotte <- c(frasi_rotte, sprintf("%s:%d  ...%s  ->  ...%s", basename(p),
                                              arg$line1[inizio[k]], substring(it, nchar(it) - 40),
                                              substring(en, nchar(en) - 40)))
    }
  }
}
prova("testi spezzati su piu' righe: la frase inglese finisce come l'italiana",
      !length(frasi_rotte), frasi_rotte)

# --- the constants translated when they are used ------------------------------
costanti <- c(unlist(lapply(e$PAGES, `[[`, "name")), unlist(lapply(e$PAGES, `[[`, "desc")),
              e$GRAFICI_TIPI$nome, e$GRAFICI_TIPI$aiuto, names(e$GRAFICI_PALETTE),
              e$FACTOR_DESIGNS$desc, unname(e$FACTOR_ROLE_LABEL), e$PL_TITOLO,
              unname(e$PL_ETICHETTA), unlist(e$PROVE_ETICHETTA), e$RR_COLONNE_SCHEMA[4])
uguali_c <- c("", "FILES", "RAND ALPHA-LATTICE", "RAND RCBD", "SCOTT-KNOTT", "Excel, CSV, TXT")
mc <- costanti[!costanti %in% c(DIZ, uguali_c)]
prova("pagine, aiuti, disegni dell'ANOVA ed etichette: tutti tradotti", !length(mc), mc)

# --- the interface built in English --------------------------------------------
html <- htmltools::renderTags(e$ui_crea())$html
testo_ui <- gsub("<[^>]+>", " ", html)
spie <- c("\\bdella\\b", "\\bdelle\\b", "\\bdegli\\b", "\\bche\\b", "\\bviene\\b", "\\bogni\\b",
          "\\bnella\\b", "\\bsono\\b", "\\bprova\\b", "\\bprove\\b", "Ripetizion", "Trattament",
          "\\bgenotip", "Carattere", "Elaborazione", "\\bRiapri", "\\bSvuota", "Maschera",
          "\\bScarica", "\\bSalva\\b", "\\bCartella", "\\bNessun", "\\bvariet[a\u00e0]",
          "\\blocalit[a\u00e0]", "\\bTutt[ei]\\b", "\\boppure\\b")
trovate <- unlist(lapply(spie, function(s) {
  m <- gregexpr(s, testo_ui, perl = TRUE)[[1]]
  if (m[1] < 0) return(character(0))
  vapply(m, function(k) gsub("\\s+", " ", substr(testo_ui, max(1, k - 40), k + 40)), "")
}))
prova("interfaccia in inglese: nessuna parola italiana", !length(trovate), trovate)
options(creastat.lingua = "it")
html_it <- htmltools::renderTags(e$ui_crea())$html
prova("interfaccia in italiano: i testi originali",
      grepl(">Sottoprogrammi<", html_it, fixed = TRUE) && grepl("Riapri da Excel", html_it, fixed = TRUE))
options(creastat.lingua = "en")

# --- reminder: Italian texts outside tr() ---------------------------------------
parole <- c("il", "gli", "della", "delle", "dei", "degli", "che", "non", "con", "una", "sono",
            "questo", "questa", "nel", "nella", "sul", "dal", "dalla", "alla", "viene", "ogni",
            "prova", "prove", "carattere", "caratteri", "ripetizione", "ripetizioni", "parcelle",
            "genotipi", "nessun", "nessuna", "selezionare", "aprire", "premere", "eseguire")
fuori <- character(0)
for (p in file_prog) {
  pd <- utils::getParseData(parse(p, keep.source = TRUE))
  s <- pd[pd$token == "STR_CONST", ]
  for (i in seq_len(nrow(s))) {
    v <- valore(utils::getParseText(pd, s$id[i]))
    if (!is.character(v) || is.na(v) || nchar(v) > 300) next
    w <- tolower(unlist(strsplit(gsub("[^A-Za-z' ]", " ", v), "[ ']+")))
    if (!any(w %in% parole)) next
    # inside tr()?
    id <- s$parent[i]; dentro <- FALSE
    for (liv in 1:3) {
      f <- pd[pd$parent == pd$parent[pd$id == id] & pd$token == "expr", ]
      fn <- pd$text[pd$parent %in% f$id & pd$token == "SYMBOL_FUNCTION_CALL"]
      if (any(fn %in% c("tr", "tr_nomi", "tr_colonne", "sprintf"))) { dentro <- TRUE; break }
      id <- pd$parent[pd$id == id]; if (!length(id) || id <= 0) break
    }
    if (!dentro && !v %in% DIZ)
      fuori <- c(fuori, sprintf("%s:%d  %s", basename(p), s$line1[i], substr(v, 1, 70)))
  }
}
if (length(fuori)) {
  cat("\nTesti che sembrano italiani e non passano da tr() (da guardare):\n")
  cat(paste0("   ", fuori, "\n"), sep = "")
}

cat(sprintf("\nTraduzioni: %d prove, %d non riuscite\n", riuscite + fallite, fallite))
if (fallite) quit(status = 1)
