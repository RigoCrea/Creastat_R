# ===========================================================================
#  tests/collaudo_numeri_macchina.R
#  Check of the "Reverse machine number position" box in the two
#  randomization generators.
#
#  Unticked (the default) every column starts from the bottom; ticked, the
#  machine numbers go in a serpentine. Until 10/11/2026 it was the other way
#  round.
#
#  The test case is that of a real field book: base 3, 3 replicates of 70
#  treatments, 210 plots (70 rows). From the bottom the second column starts
#  from 71 at the bottom and goes up to 140 at the top; in a serpentine it
#  starts from 71 at the top and goes down to 140 at the bottom, while the
#  first and the third column stay as they are.
#
#  Usage:   Rscript tests/collaudo_numeri_macchina.R  <program folder>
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
  cat(sprintf("%-72s %s\n", descr, if (r) "ok" else "FAILED"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))

# --- the two numberings written out in full, as they were before -----------
serpentina <- function(alt, larg) {          # RCBD
  m <- matrix(0L, alt, larg); v <- 1L
  for (cc in seq_len(larg)) {
    righe <- if (cc %% 2L == 1L) rev(seq_len(alt)) else seq_len(alt)
    for (r in righe) { m[r, cc] <- v; v <- v + 1L }
  }
  m
}
dal_basso <- function(alt, larg) {           # Alpha-Lattice
  m <- matrix(0L, alt, larg); v <- 1L
  for (cc in seq_len(larg)) for (rb in seq_len(alt)) { m[alt - rb + 1L, cc] <- v; v <- v + 1L }
  m
}
misure <- list(c(70, 3), c(15, 6), c(1, 5), c(7, 1), c(4, 4))

prova("serpentine numbers: the first column goes up, the second goes down",
      all(vapply(misure, function(s)
        identical(e$numeri_macchina(s[1], s[2], FALSE), serpentina(s[1], s[2])), logical(1))))
prova("numbers from the bottom: every column goes up from the bottom",
      all(vapply(misure, function(s)
        identical(e$numeri_macchina(s[1], s[2], TRUE), dal_basso(s[1], s[2])), logical(1))))
m <- e$numeri_macchina(70, 3, TRUE)
prova("from the bottom: column 2 from 71 at the bottom to 140 at the top", m[70, 2] == 71 && m[1, 2] == 140)
prova("from the bottom: columns 1 and 3 as in the serpentine",
      identical(m[, c(1, 3)], serpentina(70, 3)[, c(1, 3)]))
prova("from the bottom: every column goes up by 1 at a time from the bottom",
      all(apply(m, 2, function(x) all(diff(rev(x)) == 1L))))
prova("box: unticked from the bottom, ticked serpentine",
      e$casella_dal_basso(FALSE) && e$casella_dal_basso(NULL) && !e$casella_dal_basso(TRUE))
html <- htmltools::renderTags(e$ui_crea())$html
prova("the two boxes start unticked",
      grepl('id="rc_inverti_macchina"', html, fixed = TRUE) &&
        grepl('id="al_inverti_macchina"', html, fixed = TRUE) &&
        !grepl('id="(rc|al)_inverti_macchina"[^>]*checked', html))

# --- the program -------------------------------------------------------------
TMP <- file.path(tempdir(), "test_machine"); dir.create(TMP, showWarnings = FALSE)
f_nomi <- file.path(TMP, "names.txt"); writeLines(sprintf("G%02d", 1:70), f_nomi)
set.seed(4)
f_pos <- file.path(TMP, "positions.txt"); writeLines(as.character(sample(210)), f_pos)
carica <- function(p) data.frame(name = basename(p), size = file.size(p), type = "text/plain",
                                 datapath = p, stringsAsFactors = FALSE)

# machine numbers of the bottom row of the printed field book
riga_bassa_registro <- function(html) {
  righe <- regmatches(html, gregexpr("(?s)<tr>.*?</tr>", html, perl = TRUE))[[1]]
  righe <- righe[grepl("reg-mac", righe, fixed = TRUE)]
  ultima <- utils::tail(righe, 1)
  as.integer(sub(".*>", "", regmatches(ultima,
    gregexpr("class=\"reg-mac\">[0-9]+", ultima))[[1]]))
}
# cells of the bottom row of the Excel sheet of the grid (the one with
# machine 1 in the first column)
riga_bassa_excel <- function(file) {
  g <- openxlsx::read.xlsx(file, sheet = "Field Grid", colNames = FALSE,
                           skipEmptyRows = FALSE)
  k <- which(grepl("^1\n", g[[1]]))
  celle <- unlist(g[k[length(k)], ])
  as.integer(sub("(?s)\n.*", "", celle[!is.na(celle)], perl = TRUE))
}

testServer(e$server, {
  # ---- RCBD, standard mode -------------------------------------------------
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_nomi),
                    nomProva1 = "Trial_BYDV", valutazione1 = "2026", codice1 = "T1",
                    larghezza1 = 3, ripetizioni1 = 3, trattamenti1 = 70,
                    numeroIniziale1 = 1, rc_metodo = "sezioni", rc_sezioni = 0,
                    genera1 = 1)
  # the box is not touched: the default applies
  cap0 <- session$userData$rcbd_capture()
  m0 <- rc_matrice()
  prova("RCBD default: 71 at the bottom and 140 at the top in column 2",
        isTRUE(cap0$macchinaDalBasso) && cap0$macchina[70, 2] == 71 && cap0$macchina[1, 2] == 140)
  prova("RCBD default: field book with 1, 71, 141 in the bottom row",
        identical(riga_bassa_registro(as.character(output$rc_registro_ui$html)),
                  c(1L, 71L, 141L)))
  x <- output$downloadExcel1
  prova("RCBD default: Excel, grid and Info sheet (each column from the bottom)",
        identical(riga_bassa_excel(x), c(1L, 71L, 141L)) &&
          "each column from the bottom" %in% openxlsx::read.xlsx(x, sheet = "Info")$Value)

  session$setInputs(rc_inverti_macchina = TRUE)
  cap1 <- session$userData$rcbd_capture()
  m1 <- rc_matrice()
  prova("RCBD ticked on a layout already made: serpentine, 71 at the top",
        isFALSE(cap1$macchinaDalBasso) && cap1$macchina[1, 2] == 71 &&
          cap1$macchina[70, 2] == 140 && identical(cap1$macchina, serpentina(70, 3)))
  prova("RCBD: positions, names and field numbers do not change",
        identical(cap1$posizione, cap0$posizione) && identical(cap1$nome, cap0$nome) &&
          identical(cap1$campo, cap0$campo))
  prova("RCBD: the data matrix changes only in the machine columns", {
    mc <- grep("Machine", names(m1)); ca <- grep("Field", names(m1))
    !identical(m1[mc], m0[mc]) && identical(m1[ca], m0[ca])
  })
  prova("RCBD: data matrix consistent with the grid", {
    all(vapply(1:3, function(r) {
      k <- match(m1[[paste0("Rep_", r, "_Field")]], cap1$campo)
      all(cap1$macchina[k] == m1[[paste0("Rep_", r, "_Machine")]])
    }, logical(1)))
  })
  prova("RCBD: printed field book updated (1, 140, 141 at the bottom)",
        identical(riga_bassa_registro(as.character(output$rc_registro_ui$html)),
                  c(1L, 140L, 141L)))
  x <- output$downloadExcel1
  prova("RCBD: Excel, grid updated (1, 140, 141 at the bottom)",
        identical(riga_bassa_excel(x), c(1L, 140L, 141L)))
  prova("RCBD: Excel, the choice is written in the Info sheet",
        "serpentine" %in% openxlsx::read.xlsx(x, sheet = "Info")$Value)
  if (exists("rc_elenco", inherits = TRUE))
    prova("RCBD: plot list updated", {
      el <- rc_elenco()
      all(el$Machine == cap1$macchina[match(el$Plot, cap1$campo)])
    })

  session$setInputs(rc_inverti_macchina = FALSE)
  prova("RCBD: untick and every column starts from the bottom again",
        identical(session$userData$rcbd_capture()$macchina, cap0$macchina))

  session$setInputs(rc_inverti_macchina = TRUE, genera1 = 2)
  cap2 <- session$userData$rcbd_capture()
  prova("RCBD: layout generated with the box already ticked (serpentine)",
        isFALSE(cap2$macchinaDalBasso) && cap2$macchina[1, 2] == 71)

  # ---- RCBD, advanced mode ---------------------------------------------------
  session$setInputs(useMultipleMethods = TRUE, fileGen2 = carica(f_nomi),
                    fileGen3 = carica(f_pos), nomProva2 = "Trial", valutazione2 = "2026",
                    codice2 = "T2", larghezza2 = 3, ripetizioni2 = 3, trattamenti2 = 70,
                    numeroIniziale2 = 1, genera2 = 1)
  cap3 <- session$userData$rcbd_capture()
  prova("Advanced RCBD: serpentine when ticked",
        cap3$macchina[1, 2] == 71 && cap3$macchina[70, 2] == 140)
  session$setInputs(rc_inverti_macchina = FALSE)
  cap4 <- session$userData$rcbd_capture()
  prova("Advanced RCBD: the box changes only the machines",
        cap4$macchina[70, 2] == 71 && identical(cap4$posizione, cap3$posizione))

  # ---- Alpha-Lattice ----------------------------------------------------------
  # the design is generated by the embedded generator, as by pressing the button
  session$setInputs(n_trt = 20, k_size = 4, n_rep = 2, run = 1)
  invisible(capture.output(output$table_output))
  df <- alpha_mappa()
  b <- alpha_blocco(df, 1)
  prova("Alpha: at start every column from the bottom",
        identical(b$mac, dal_basso(b$nr, b$nc)))
  session$setInputs(al_inverti_macchina = FALSE)
  prova("Alpha: unticked it stays the same",
        identical(alpha_blocco(df, 1)$mac, dal_basso(b$nr, b$nc)))
  session$setInputs(al_inverti_macchina = TRUE)
  b2 <- alpha_blocco(df, 2)
  prova("Alpha: ticked serpentine, in every replication",
        identical(b2$mac, serpentina(b2$nr, b2$nc)) &&
          identical(alpha_blocco(df, 1)$cam, b$cam))
  prova("Alpha: printed field book updated", {
    h <- as.character(output$al_registro_ui$html)
    identical(riga_bassa_registro(h), as.integer(serpentina(b2$nr, b2$nc)[b2$nr, ]))
  })
  prova("Alpha: Excel, the choice is written in the Info sheet",
        "serpentine" %in% openxlsx::read.xlsx(output$downloadData, sheet = "Info")$Value)
})

cat(sprintf("\n%s: %d checks, %d failed\n", NOME, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
