# ===========================================================================
#  tests/collaudo_licenza.R
#  The "License, copyright and authorship" section at the bottom of the main
#  menu and the LICENSE file (MIT license, since 17/12/2026):
#
#    1-2. LICENSE exists, it is the MIT license and the copyright line has the
#         year, author and e-mail written in the program (APP_ANNO,
#         APP_AUTORE, APP_EMAIL in CreaStat.R): if one changes, the other
#         must change too;
#    3-4. the main menu, in Italian and in English, shows at the bottom the
#         version, copyright, author with e-mail, the summary of the license,
#         the citation and the full text of the LICENSE file; the line about
#         META-R is no longer there (removed on 17/12/2026, Andrea's choice);
#    5.   in English the section has no Italian words;
#    6.   without the LICENSE file the section is still there, with the
#         copyright.
#
#  Usage:   Rscript tests/collaudo_licenza.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
suppressMessages(library(shiny))
options(creastat.lingua = "it", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-72s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
esc <- function(x) htmltools::htmlEscape(x)

# --- 1-2. the LICENSE file -----------------------------------------------------
f <- file.path(DIR, "LICENSE")
lic <- if (file.exists(f)) readLines(f, warn = FALSE) else character(0)
prova("1. il file LICENSE c'e' ed e' la licenza MIT",
      length(lic) > 0 && lic[1] == "MIT License" &&
        any(grepl("Permission is hereby granted, free of charge", lic, fixed = TRUE)) &&
        any(grepl("THE SOFTWARE IS PROVIDED \"AS IS\"", lic, fixed = TRUE)))
prova("2. copyright del file LICENSE = anno, autore e posta del programma",
      any(lic == sprintf("Copyright (c) %s %s <%s>", e$APP_ANNO, e$APP_AUTORE, e$APP_EMAIL)))

# --- 3-5. the section in the main menu -------------------------------------------
sezione <- list()
for (lingua in c("it", "en")) {
  options(creastat.lingua = lingua)
  h <- htmltools::renderTags(e$ui_crea())$html
  tr <- e$tr
  titolo <- esc(tr("Licenza, copyright e diritti d'autore"))
  attesi <- c(titolo,
              esc(sprintf(tr("CreaStat, versione %s"), e$APP_VERSIONE)),
              paste("Copyright", intToUtf8(169L), e$APP_ANNO, e$APP_AUTORE),
              esc(tr("Autore: ")),
              sprintf("href=\"mailto:%s\"", e$APP_EMAIL),
              esc(tr("CreaStat e' software libero e open source, distribuito con la licenza MIT: chiunque puo', ")),
              esc(tr("Se usi CreaStat per analisi pubblicate, per favore citalo: ")),
              esc(sprintf(tr("%s (%s). CreaStat: gestione e analisi statistica delle prove varietali. Versione %s."),
                          "Rigato A.", e$APP_ANNO, e$APP_VERSIONE)),
              esc(paste(lic, collapse = "\n")))
  manca <- attesi[!vapply(attesi, grepl, NA, x = h, fixed = TRUE)]
  if (length(manca)) cat(paste0("      manca: ", substr(manca, 1, 70), "\n"), sep = "")
  # at the bottom of the menu page: after the last button (SCOTT-KNOTT), before
  # the FILES page
  p_tit <- regexpr(titolo, h, fixed = TRUE)
  p_skt <- regexpr("go_intskt", h, fixed = TRUE)
  p_files <- regexpr("output.page == (&#39;|')files", h, perl = TRUE)
  fine <- regexpr("</pre>", substring(h, p_tit), fixed = TRUE)
  sezione[[lingua]] <- substr(h, p_tit, p_tit + fine)
  meta_r <- grepl("META-R", sezione[[lingua]], fixed = TRUE)
  if (meta_r) cat("      c'e' ancora la riga su META-R\n")
  prova(sprintf("%d. menu principale (%s): versione, copyright, autore, licenza, citazione",
                if (lingua == "it") 3L else 4L, lingua),
        !length(manca) && p_tit > p_skt && p_tit < p_files && !meta_r)
}
testo_en <- gsub("<[^>]+>", " ", sezione$en)
spie <- c("\\blicenza\\b", "\\bautore\\b", "\\bpacchetti\\b", "\\bcodice\\b", "\\bprogramma\\b",
          "\\bdella\\b", "\\bche\\b", "\\bpiu'", "\\bgratuitamente\\b", "\\bversione\\b")
trovate <- spie[vapply(spie, grepl, NA, x = testo_en, perl = TRUE)]
if (length(trovate)) cat(paste0("      trovata: ", trovate, "\n"), sep = "")
prova("5. sezione in inglese: nessuna parola italiana", nzchar(testo_en) && !length(trovate))

# --- 6. without the LICENSE file ---------------------------------------------------
options(creastat.lingua = "it")
cartella <- e$APP_DIR
e$APP_DIR <- file.path(tempdir(), "senza_licenza")
dir.create(e$APP_DIR, showWarnings = FALSE)
h <- tryCatch(htmltools::renderTags(e$licenza_ui())$html, error = function(err) "")
e$APP_DIR <- cartella
prova("6. senza il file LICENSE: la sezione c'e', con la riga del copyright",
      grepl(esc(sprintf("Copyright (c) %s %s <%s>", e$APP_ANNO, e$APP_AUTORE, e$APP_EMAIL)), h, fixed = TRUE))

cat(sprintf("\nLicenza: %d prove, %d non riuscite\n", riuscite + fallite, fallite))
if (fallite) quit(status = 1)
