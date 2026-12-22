# ===========================================================================
#  tests/collaudo_ripetizioni.R
#  Check of the "sections" method of the RCBD randomization: with as many
#  sections as replicates (the default choice) each genotype must appear
#  only once in each replicate, even when the replicate ends halfway along a
#  row (for example 22 treatments on base 6, as in the national
#  forage-barley trials), and the plots must have consecutive field numbers,
#  without gaps.
#
#  The replicate of a plot is that of its field number: the first T plots
#  are replicate 1, the following ones replicate 2, and so on (rc_banda), as
#  in the AEX/MEX sheet and in the data matrix.
#
#  Usage:   Rscript tests/collaudo_ripetizioni.R  <program folder>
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

#' Checks a randomization: each replicate with each genotype once, all the
#' plots placed, consecutive field numbers.
controlla <- function(cap) {
  k <- which(!is.na(cap$posizione))
  N <- cap$trattamenti * cap$ripetizioni
  t <- table(factor(cap$posizione[k], levels = seq_len(cap$trattamenti)),
             factor(cap$rip[k], levels = seq_len(cap$ripetizioni)))
  list(una_volta = all(t == 1L), tutte = length(k) == N,
       di_seguito = identical(sort(as.integer(cap$campo[k])),
                              as.integer(cap$numeroIniziale) + seq_len(N) - 1L))
}

nomi <- function(n) sprintf("G%03d", seq_len(n))
casi <- list(
  # treatments, base, replicates, starting number
  c(22, 6, 3, 1),   # the national forage-barley trials (11 rows x 6)
  c(30, 6, 3, 1),   # Fiorenzuola: replicates on whole rows
  c(25, 5, 3, 1), c(25, 5, 2, 1),
  c(25, 6, 3, 1),   # the top row stays incomplete
  c(7, 3, 4, 101), c(13, 4, 3, 1), c(10, 7, 5, 1),
  c(120, 6, 1, 1), c(1126, 12, 1, 1), c(1020, 12, 1, 1127))

for (cs in casi) {
  tr <- cs[1]; b <- cs[2]; rp <- cs[3]; n0 <- cs[4]
  esiti <- lapply(1:25, function(s) {
    set.seed(s)
    controlla(e$rc_costruisci(nomi(tr), b, rp, tr, n0, "sezioni", sezioni = 0))
  })
  ok <- vapply(c("una_volta", "tutte", "di_seguito"), function(v)
    all(vapply(esiti, `[[`, logical(1), v)), logical(1))
  prova(sprintf("%4d trattamenti, base %2d, %d rip.: ogni genotipo una volta per ripetizione",
                tr, b, rp), ok[["una_volta"]])
  prova(sprintf("%4d trattamenti, base %2d, %d rip.: parcelle tutte, numeri di campo di seguito",
                tr, b, rp), ok[["tutte"]] && ok[["di_seguito"]])
}

# a single section for all the replicates: the shuffles start from plot 1
# and fall on the replicates anyway
prova("una sezione sola: ogni genotipo una volta per ripetizione", all(vapply(1:25, function(s) {
  set.seed(s); controlla(e$rc_costruisci(nomi(22), 6, 3, 22, 1, "sezioni", sezioni = 1))$una_volta
}, logical(1))))
# a number of sections that does not match the replicates: no gaps
prova("sezioni diverse dalle ripetizioni: nessuna parcella vuota in mezzo", all(vapply(1:25, function(s) {
  set.seed(s); r <- controlla(e$rc_costruisci(nomi(22), 6, 3, 22, 1, "sezioni", sezioni = 2))
  r$tutte && r$di_seguito
}, logical(1))))

# the bands follow the field numbers: replicate 1 is numbers 1-22
set.seed(7)
cap <- e$rc_costruisci(nomi(22), 6, 3, 22, 1, "sezioni", sezioni = 0)
prova("ripetizione 1 = numeri di campo 1-22, 2 = 23-44, 3 = 45-66",
      all(cap$rip[cap$campo <= 22] == 1L) && all(cap$rip[cap$campo > 22 & cap$campo <= 44] == 2L) &&
        all(cap$rip[cap$campo > 44] == 3L))

# from the program, as when pressing "Genera Tabelle" (Generate Tables)
TMP <- file.path(tempdir(), "collaudo_ripetizioni"); dir.create(TMP, showWarnings = FALSE)
f_nomi <- file.path(TMP, "orzo.txt"); writeLines(nomi(22), f_nomi)
carica <- function(p) data.frame(name = basename(p), size = file.size(p), type = "",
                                 datapath = p, stringsAsFactors = FALSE)
testServer(e$server, {
  ok <- TRUE
  for (k in 1:10) {
    session$setInputs(useMultipleMethods = FALSE, fileGen1 = carica(f_nomi), nomProva1 = "orzo",
                      larghezza1 = 6, ripetizioni1 = 3, trattamenti1 = 22, numeroIniziale1 = 1,
                      rc_metodo = "sezioni", rc_sezioni = 0, rc_inverti_macchina = TRUE, genera1 = k)
    m <- rc_matrice()
    campi <- m[grep("Campo$", names(m))]
    ok <- ok && ncol(campi) == 3L && !anyNA(campi) &&
      all(vapply(1:3, function(r) all(campi[[r]] > 22 * (r - 1) & campi[[r]] <= 22 * r), logical(1)))
  }
  prova("Genera Tabelle (22 x 3, base 6): matrice dati con ogni genotipo in ogni ripetizione", ok)
})

cat(sprintf("\n%s: %d prove, %d non riuscite\n", NOME, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
