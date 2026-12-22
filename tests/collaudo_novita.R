# ===========================================================================
#  tests/collaudo_novita.R
#  Test of the additions of 09/12/2026:
#
#    1. analysis across years and locations:
#       - LSD of the BLUPs in the combined analysis (META-R formula redone
#         here);
#       - combined analysis of each year and each location (equal to the one
#         done separately on the group);
#       - correlations and covariances between traits within each
#         environment (variance of the sum redone here with lme4);
#       - principal components; Excel sheets; PDF of the charts;
#    2. Charts: the 17 types in PDF and PNG, the clear errors;
#    3. the pages: charts (in place of the Transformations) and the new tabs
#       of the analysis across years and locations;
#    4. (10/12/2026) the R code of the charts: the downloaded script draws
#       the same image as the program, byte by byte, for all the types, also
#       in a new R session without the program;
#    8. (15/12/2026) factorial ANOVA: what each design is for and when to use
#       it, under the choice of the design and in the table of the 35 designs.
#  DATA ENTRY and the covariates have their own tests
#  (collaudo_inserimento.R, collaudo_covariate.R).
#  The values were also compared with META-R on the same data (see the
#  README): here the check is that the program stays as it was.
#
#  Usage:   Rscript tests/collaudo_novita.R  <program folder>  [it | en]
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
LINGUA <- if (length(args) >= 2L) args[2] else "it"
NOME <- basename(DIR)
suppressMessages(library(shiny))
options(creastat.lingua = LINGUA, creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-78s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}
uguale <- function(a, b, tol = 1e-6) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))
leggi <- function(f) readBin(f, "raw", file.size(f))
# the PNG drawn by a "Scarica il codice R" script, like grafici_png()
png_da_codice <- function(cod, f) {
  grDevices::png(f, width = 11.69, height = 8.27, units = "in", res = 200,
                 type = if (isTRUE(capabilities("cairo"))) "cairo" else "windows")
  on.exit(grDevices::dev.off())
  eval(parse(text = cod, keep.source = FALSE), envir = new.env(parent = globalenv()))
}

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
tr <- e$tr
TMP <- file.path(tempdir(), "collaudo_novita"); dir.create(TMP, showWarnings = FALSE)
carica <- function(p, nome = basename(p))
  data.frame(name = nome, size = file.size(p), type = "", datapath = p, stringsAsFactors = FALSE)

# --- data: crossed years and locations, two traits ------------------------------
set.seed(5)
G <- 20; Y <- 3; L <- 4; R <- 2
geno <- sprintf("V%02d", 1:G); anni <- c("2022", "2023", "2024"); locs <- c("FI", "BO", "CR", "LO")
s5 <- expand.grid(Entry = geno, Anno = anni, Loc = locs, Rep = 1:R, stringsAsFactors = FALSE)
eg <- setNames(rnorm(G, 0, sqrt(3)), geno)
egy <- rnorm(G * Y, 0, 1); names(egy) <- paste(rep(geno, Y), rep(anni, each = G))
egl <- rnorm(G * L, 0, sqrt(1.5)); names(egl) <- paste(rep(geno, L), rep(locs, each = G))
eamb <- setNames(rnorm(Y * L, 0, 3), paste(rep(anni, L), rep(locs, each = Y)))
s5$resa <- 60 + eg[s5$Entry] + egy[paste(s5$Entry, s5$Anno)] + egl[paste(s5$Entry, s5$Loc)] +
  eamb[paste(s5$Anno, s5$Loc)] + rnorm(nrow(s5), 0, sqrt(2))
s5$alt <- 90 + 0.8 * eg[s5$Entry] + rnorm(nrow(s5), 0, 2)
prove5 <- lapply(split(s5, paste(s5$Anno, s5$Loc)), function(x)
  list(nome = paste0(x$Loc[1], x$Anno[1]), d = x, anno = x$Anno[1], loc = x$Loc[1]))
d5 <- e$pl_prepara(prove5, "Entry", "Rep", c("resa", "alt"), usa_loc = TRUE)
res <- suppressWarnings(e$pl_esegui(d5, c("resa", "alt"), fattori = c("Anno", "Loc"),
                                    fissi = c(Anno = TRUE, Loc = TRUE), cor_caratteri = TRUE))

# --- 1. LSD of the BLUPs ----------------------------------------------------------
cb <- res$combinata$resa
prova("1. LSD dei BLUP nella combinata: c'e' ed e' positiva",
      is.finite(cb$stat$LSD_BLUP) && cb$stat$LSD_BLUP > 0)
prova("1. LSD dei BLUP = t x media delle radici di (pv_i + pv_j), come META-R", {
  x <- d5; x$y <- x$resa
  for (f in c("Entry", "RepU", "Anno", "Loc", "Amb")) x[[f]] <- factor(x[[f]])
  m <- suppressWarnings(lme4::lmer(y ~ Anno + Loc + Anno:Loc + (1 | Entry) + (1 | RepU) +
                                     (1 | Entry:Anno) + (1 | Entry:Loc) + (1 | Entry:Anno:Loc), data = x))
  pv <- as.vector(attr(lme4::ranef(m, condVar = TRUE)$Entry, "postVar"))
  sed <- mean(sqrt(outer(pv, pv, "+"))[lower.tri(diag(length(pv)))])
  uguale(cb$stat$LSD_BLUP, stats::qt(0.975, (G - 1) * (Y * L - 1)) * sed, 1e-4)
})
prova("1. tabella dei genotipi: riga LSD con la LSD dei BLUE e quella dei BLUP", {
  t <- e$pl_tab_genotipi(res)
  r <- t[t[[tr("Genotipo")]] == "LSD", ]
  uguale(r$resa_BLUE, cb$stat$LSD_BLUE) && uguale(r$resa_BLUP, cb$stat$LSD_BLUP)
})

# --- 2. analysis of each year and each location ------------------------------------
tg <- e$pl_tab_gruppi(res)
prova("2. una riga per carattere e per anno o localita'", nrow(tg) == 2L * (Y + L))
prova("2. l'anno 2023 come la combinata fatta a parte sulle sue localita'", {
  x <- d5[d5$Anno == "2023", ]; x$y <- x$resa
  a <- suppressWarnings(e$pl_combinata(x, "Loc", c(Anno = TRUE, Loc = TRUE)))
  r <- tg[tg[[tr("Carattere")]] == "resa" & tg[[tr("Gruppo")]] == "2023", ]
  uguale(r[[tr("Var_genetica")]], a$stat[[tr("Var_genetica")]], 1e-6) &&
    uguale(r$LSD_BLUE, a$stat$LSD_BLUE, 1e-6) && uguale(r$LSD_BLUP, a$stat$LSD_BLUP, 1e-6) &&
    r[[tr("Ambienti")]] == L
})
prova("2. BLUE e BLUP di ogni genotipo per gruppo", {
  gg <- e$pl_tab_gruppi_genotipi(res)
  nrow(gg) == 2L * (Y + L) * G && all(is.finite(gg$BLUE)) && all(is.finite(gg$BLUP))
})
prova("2. il BLUE di un anno e' la media del genotipo in quell'anno (dati bilanciati)", {
  gg <- e$pl_tab_gruppi_genotipi(res)
  r <- gg[gg[[tr("Carattere")]] == "resa" & gg[[tr("Gruppo")]] == "2022", ]
  m <- tapply(s5$resa[s5$Anno == "2022"], s5$Entry[s5$Anno == "2022"], mean)
  uguale(r$BLUE, m[r[[tr("Genotipo")]]], 1e-6)
})

# --- 3. correlations and covariances between traits in each environment -------------
cc <- res$cor_caratteri_amb
prova("3. correlazioni fra caratteri per ognuno dei 12 ambienti", length(cc) == Y * L)
prova("3. r genetica di un ambiente = varianza della somma rifatta con lme4", {
  a <- names(cc)[1]
  x <- d5[d5$Amb == a, ]; x$Entry <- factor(x$Entry); x$RepU <- factor(x$RepU)
  x$V1 <- as.numeric(scale(x$resa)); x$V2 <- as.numeric(scale(x$alt)); x$V3 <- x$V1 + x$V2
  vg <- function(col) {
    m <- suppressWarnings(suppressMessages(lme4::lmer(stats::as.formula(paste(col, "~ RepU + (1 | Entry)")), data = x)))
    as.numeric(lme4::VarCorr(m)$Entry)
  }
  v1 <- vg("V1"); v2 <- vg("V2"); v3 <- vg("V3")
  r <- max(-0.9999, min(0.9999, (v3 - v1 - v2) / 2 / sqrt(v1 * v2)))
  uguale(cc[[a]]$rG["resa", "alt"], r, 1e-4) &&
    uguale(cc[[a]]$cov_std["resa", "alt"], (v3 - v1 - v2) / 2, 1e-4)
})
prova("3. covarianza nelle unita' dei caratteri: r = cov / radice(var1 var2)", {
  k <- res$cor_caratteri
  uguale(k$cov["resa", "alt"] / sqrt(k$cov["resa", "resa"] * k$cov["alt", "alt"]),
         k$rG["resa", "alt"], 1e-6)
})
prova("3. tabelle: combinata con le covarianze, per ambiente una riga per ambiente", {
  t1 <- e$pl_tab_cor_caratteri(res); t2 <- e$pl_tab_cor_caratteri_amb(res)
  nrow(t1) == 1L && all(c(tr("Cov_genetica"), tr("Cov_genetica_std"), tr("Var_genetica_1")) %in% names(t1)) &&
    nrow(t2) == Y * L && tr("Ambiente") %in% names(t2)
})

# --- 4. principal components, Excel sheets, PDF of the charts ------------------------
prova("4. componenti principali di una matrice di correlazione: la ricostruiscono", {
  Rm <- stats::cor(matrix(stats::rnorm(200), 40, 5)); dimnames(Rm) <- list(letters[1:5], letters[1:5])
  pc <- e$pl_componenti(Rm)
  uguale(pc$coord %*% t(pc$coord), Rm, 1e-10) && uguale(sum(pc$autovalori), 5, 1e-10) &&
    uguale(utils::tail(pc$cumulata, 1), 100, 1e-10)
})
prova("4. il biplot usa le prime due componenti", {
  b <- e$pl_biplot_dati(res$correlazioni$resa$rG)
  pc <- e$pl_componenti(res$correlazioni$resa$rG)
  uguale(b$PC1, pc$coord[, 1], 1e-12) && uguale(b$PC2, pc$coord[, 2], 1e-12)
})
tb <- e$pl_tabelle(res)
nuovi <- tr(c("Combinata per localita' e anno", "BLUE BLUP per localita' e anno",
              "Componenti principali", "Autovalori", "Corr caratteri per ambiente"))
prova("4. i fogli nuovi nel file Excel, con nomi validi per Excel", {
  f <- file.path(TMP, "analisi.xlsx"); e$tab_scrivi_xlsx(tb, f)
  fogli <- openxlsx::getSheetNames(f)
  all(nuovi %in% names(tb)) && all(nuovi %in% fogli) && all(nchar(fogli) <= 31L) &&
    !any(grepl("'$", fogli))
})
prova("4. PDF dei grafici delle correlazioni", {
  f <- file.path(TMP, "grafici.pdf")
  e$pl_scrivi_pdf(res, f)
  testa <- readBin(f, "raw", 4L)
  identical(testa, charToRaw("%PDF")) && file.size(f) > 20000
})

# --- 5. Charts: the 17 types ---------------------------------------------------------
dd <- data.frame(Anno = s5$Anno, Localita = s5$Loc, Genotipo = s5$Entry, Resa = s5$resa,
                 Altezza = s5$alt, Peso = round(s5$resa * 10 + stats::rnorm(nrow(s5)), 1),
                 stringsAsFactors = FALSE)
casi <- list(
  istogramma = list(y = c("Resa", "Altezza"), gruppo = "Anno"),
  densita = list(y = "Resa", gruppo = "Localita"),
  boxplot = list(y = c("Resa", "Altezza"), gruppo = "Anno"),
  violino = list(y = "Resa"),
  punti = list(y = c("Resa", "Altezza")),
  barre_medie = list(y = "Resa", gruppo = "Localita", barre = "ic", valori = TRUE),
  medie_errore = list(y = c("Resa", "Altezza"), gruppo = "Anno", barre = "sd"),
  classifica = list(y = "Resa", gruppo = "Genotipo", valori = TRUE),
  linee = list(y = "Resa", x = "Anno", gruppo = "Localita"),
  dispersione = list(y = c("Resa", "Altezza"), x = "Peso", retta = TRUE),
  matrice_dispersione = list(y = c("Resa", "Altezza", "Peso"), gruppo = "Anno"),
  correlazioni = list(y = c("Resa", "Altezza", "Peso")),
  qq = list(y = c("Resa", "Altezza")),
  interazione = list(y = "Resa", x = "Anno", gruppo = "Localita"),
  frequenze = list(y = "Localita", gruppo = "Anno"),
  torta = list(y = "Localita"),
  pca = list(y = c("Resa", "Altezza", "Peso"), gruppo = "Localita"))
prova("5. un caso di prova per ognuno dei 17 tipi", setequal(names(casi), e$GRAFICI_TIPI$id))
fatti <- vapply(names(casi), function(tipo) tryCatch({
  g <- e$grafici_crea(dd, c(list(tipo = tipo), casi[[tipo]]))
  f <- file.path(TMP, paste0(tipo, ".pdf")); e$grafici_pdf(g, f)
  p <- file.path(TMP, paste0(tipo, ".png")); e$grafici_png(e$grafici_crea(dd, c(list(tipo = tipo), casi[[tipo]]), scuro = TRUE), p)
  identical(readBin(f, "raw", 4L), charToRaw("%PDF")) && file.size(p) > 5000
}, error = function(err) { cat("   ", tipo, ":", conditionMessage(err), "\n"); FALSE }), logical(1))
prova(sprintf("5. tutti i tipi in PDF e PNG (%d su %d)", sum(fatti), length(fatti)), all(fatti))
prova("5. dispersione: la nota riporta la retta di regressione", {
  g <- e$grafici_crea(dd, list(tipo = "dispersione", y = "Resa", x = "Peso", retta = TRUE))
  k <- stats::coef(stats::lm(Resa ~ Peso, data = dd))
  grepl(format(signif(k[2], 4)), g$nota, fixed = TRUE)
})
prova("5. Q-Q: il test di Shapiro-Wilk nella nota", {
  g <- e$grafici_crea(dd, list(tipo = "qq", y = "Resa"))
  grepl(sprintf("%.4f", stats::shapiro.test(dd$Resa)$statistic), g$nota, fixed = TRUE)
})
prova("5. errori chiari quando manca qualcosa", {
  msg <- function(o) tryCatch({ e$grafici_crea(dd, o); "" }, error = function(err) conditionMessage(err))
  identical(msg(list(tipo = "dispersione", y = "Resa")), tr("Questo grafico richiede la colonna dell'asse X.")) &&
    identical(msg(list(tipo = "classifica", y = "Resa")), tr("Questo grafico richiede la colonna per il raggruppamento.")) &&
    identical(msg(list(tipo = "correlazioni", y = "Resa")), tr("Questo grafico richiede almeno due colonne numeriche.")) &&
    nzchar(msg(list(tipo = "boxplot", y = "Genotipo"))) && nzchar(msg(list(tipo = "boxplot", y = character(0))))
})

# --- 6. the pages ----------------------------------------------------------------------
f_dati <- file.path(TMP, "dati.csv"); utils::write.csv(dd, f_dati, row.names = FALSE)
html <- htmltools::renderTags(e$ui_crea())$html
prova("6. menu: Creazione grafici al posto delle Trasformazioni matematiche",
      grepl('id="go_grafici"', html, fixed = TRUE) && !grepl('id="go_calc"', html, fixed = TRUE) &&
        grepl(tr("Creazione grafici"), html, fixed = TRUE) && !grepl("ca_formula", html, fixed = TRUE))
prova("6. grafici: pulsante per scaricare il codice R",
      grepl('id="gr_codice"', html, fixed = TRUE) && grepl(tr("Scarica il codice R"), html, fixed = TRUE))
testServer(e$server, {
  session$setInputs(f_csv_sep = "auto", f_csv_dec = "auto", f_upload = carica(f_dati))
  session$setInputs(gr_tipo = "classifica", gr_y = "4", gr_x = "", gr_gruppo = "3",
                    gr_valori = TRUE, gr_barre = "se", gr_palette = "okabe", gr_crea = 1)
  prova("6. grafici: classifica delle varieta' a video, con la nota",
        !is.null(rv$gr) && !is.null(output$gr_plot) && grepl("V01", output$gr_nota, fixed = TRUE))
  session$setInputs(gr_formato = "a4v")
  prova("6. grafici: PDF A4 verticale e PNG", {
    f <- output$gr_pdf
    identical(readBin(f, "raw", 4L), charToRaw("%PDF")) && file.size(output$gr_png) > 5000
  })
  prova("6. grafici: il codice R si scarica, si rilegge e fa lo stesso grafico", {
    testo <- readLines(output$gr_codice, encoding = "UTF-8", warn = FALSE)
    cod <- paste(testo, collapse = "\n")
    p1 <- file.path(TMP, "server_prog.png"); p2 <- file.path(TMP, "server_codice.png")
    e$grafici_png(e$grafici_crea(rv$gr$d, rv$gr$opz), p1)
    png_da_codice(cod, p2)
    grepl("library(ggplot2)", cod, fixed = TRUE) && any(testo == paste("#", tr("Il grafico"))) &&
      any(grepl("ggsave(", testo, fixed = TRUE)) && identical(leggi(p1), leggi(p2))
  })
  session$setInputs(gr_tipo = "dispersione", gr_y = "4", gr_x = "", gr_crea = 2)
  prova("6. grafici: con una scelta incompleta resta il grafico di prima", identical(rv$gr$opz$tipo, "classifica"))
})
testServer(e$plServer, args = list(attivo = shiny::reactive(NULL)), {
  f <- vapply(seq_along(prove5), function(i) {
    p <- file.path(TMP, paste0(names(prove5)[i], ".csv"))
    utils::write.csv(prove5[[i]]$d, p, row.names = FALSE); p }, "")
  session$setInputs(upload = carica(f))
  session$setInputs(col_gen = "Entry", col_rep = "Rep", da_colonne = TRUE, col_anno = "Anno",
                    col_loc = "Loc", tratti = c("resa", "alt"), anni = "fissi", loc = "fisse",
                    soglia = 0, alfa = "0.05", cor_car = TRUE, gruppi = TRUE, esegui = 1)
  prova("6. analisi su piu' anni e localita' eseguita", !is.null(rv$res))
  session$setInputs(r_tratto = "resa", r_livello = "amb", r_tipo = "rG", g_livello = "anni",
                    c_ambito = "__comb__")
  prova("6. riepilogo con la LSD dei BLUP",
        grepl(sprintf("%s", format(signif(rv$res$combinata$resa$stat$LSD_BLUP, 4))),
              output$riepilogo, fixed = TRUE))
  prova("6. schede nuove: per anno e localita', componenti principali, caratteri", {
    for (o in c("t_gruppi", "t_gruppi_gen", "t_pca", "t_autovalori", "t_carat", "g_dendro_car",
                "g_biplot_car")) output[[o]]
    TRUE
  })
  session$setInputs(c_ambito = names(rv$res$cor_caratteri_amb)[1], g_livello = "loc")
  prova("6. correlazioni fra caratteri di un ambiente e analisi per localita'",
        { output$t_carat; output$t_gruppi; TRUE })
  prova("6. PDF dei grafici delle correlazioni", {
    p <- output$dl_pdf
    identical(readBin(p, "raw", 4L), charToRaw("%PDF")) && file.size(p) > 20000
  })
  # without the box of the correlations between traits (the default case)
  session$setInputs(cor_car = FALSE, esegui = 2)
  prova("6. senza le correlazioni fra caratteri: analisi e schede senza errori", {
    output$t_carat; output$t_gruppi; output$riepilogo
    !is.null(rv$res) && is.null(rv$res$cor_caratteri_amb)
  })
})

# --- 7. R code of the charts (since 10/12/2026) ---------------------------------------
# The "Scarica il codice R" script must draw the same chart as the program:
# the same PNG image, byte by byte, for the 17 types and for variants of the
# choices (groups, bars, values, order, colours, titles with quotes, numbers
# written with the comma, column names with spaces).
dc <- dd
dc$Resa[3] <- NA
dc$Umidita <- sub(".", ",", sprintf("%.1f", 12 + (seq_len(nrow(dc)) %% 17) / 10), fixed = TRUE)
dc[["Peso ettolitrico"]] <- round(76 + (seq_len(nrow(dc)) %% 23) / 7, 1)
varianti <- list(
  list(tipo = "istogramma", y = "Resa"),
  list(tipo = "densita", y = c("Resa", "Altezza")),
  list(tipo = "boxplot", y = "Umidita", gruppo = "Genotipo", palette = "okabe",
       titolo = "Titolo con \"virgolette\", % e \\ barra", xlab = "Asse X", ylab = "Asse Y"),
  list(tipo = "violino", y = "Peso ettolitrico", gruppo = "Anno", palette = "viridis"),
  list(tipo = "punti", y = "Resa", gruppo = "Localita"),
  list(tipo = "barre_medie", y = c("Resa", "Altezza"), gruppo = "Anno", barre = "se", valori = TRUE,
       ordina = TRUE),
  list(tipo = "barre_medie", y = "Resa", barre = "no", palette = "grigi"),
  list(tipo = "medie_errore", y = "Resa", gruppo = "Genotipo", barre = "ic", valori = TRUE),
  list(tipo = "classifica", y = c("Resa", "Altezza"), gruppo = "Localita", barre = "sd"),
  list(tipo = "linee", y = c("Resa", "Altezza"), x = "Anno", valori = TRUE),
  list(tipo = "dispersione", y = "Resa", x = "Umidita", gruppo = "Anno", retta = TRUE),
  list(tipo = "dispersione", y = "Resa", x = "Peso", retta = FALSE),
  list(tipo = "matrice_dispersione", y = c("Resa", "Altezza", "Peso ettolitrico")),
  list(tipo = "qq", y = "Resa", gruppo = "Localita", palette = "vivace"),
  list(tipo = "frequenze", y = "Genotipo", valori = TRUE, ordina = TRUE),
  list(tipo = "frequenze", y = "Localita"),
  list(tipo = "pca", y = c("Resa", "Altezza", "Peso")))
tutti <- c(lapply(names(casi), function(t) c(list(tipo = t), casi[[t]])), varianti)
uguali <- vapply(seq_along(tutti), function(i) tryCatch({
  o <- tutti[[i]]
  f1 <- file.path(TMP, sprintf("programma_%02d.png", i)); f2 <- file.path(TMP, sprintf("codice_%02d.png", i))
  e$grafici_png(e$grafici_crea(dc, o), f1)
  png_da_codice(e$grafici_codice(dc, o, origine = "dati.csv"), f2)
  identical(leggi(f1), leggi(f2))
}, error = function(err) { cat("   ", tutti[[i]]$tipo, ":", conditionMessage(err), "\n"); FALSE }), logical(1))
if (!all(uguali)) cat("   diversi:", vapply(tutti[!uguali], `[[`, "", "tipo"), "\n")
prova(sprintf("7. codice R: la stessa immagine del programma, byte per byte (%d casi su %d)",
              sum(uguali), length(uguali)),
      all(uguali) && setequal(vapply(tutti, `[[`, "", "tipo"), e$GRAFICI_TIPI$id))
prova("7. codice R: gira in un R nuovo, senza il programma, e fa la stessa immagine", {
  o <- varianti[[6]]
  fs <- normalizePath(file.path(TMP, "grafico.R"), "/", FALSE)
  f1 <- file.path(TMP, "programma_solo.png"); f2 <- normalizePath(file.path(TMP, "codice_solo.png"), "/", FALSE)
  con <- file(fs, open = "w", encoding = "UTF-8"); writeLines(e$grafici_codice(dc, o), con); close(con)
  e$grafici_png(e$grafici_crea(dc, o), f1)
  if (file.exists(f2)) file.remove(f2)
  espr <- sprintf(paste("png(%s, width = 11.69, height = 8.27, units = 'in', res = 200, type = 'cairo');",
                        "source(%s, encoding = 'UTF-8'); invisible(dev.off())"), deparse(f2), deparse(fs))
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  system2(rscript, c("--vanilla", "-e", shQuote(espr)), stdout = FALSE, stderr = FALSE)
  file.exists(f2) && identical(leggi(f1), leggi(f2))
})

# --- 8. factorial ANOVA: what each design is for and when to use it ------------
FD <- e$FACTOR_DESIGNS
prova("8. ANOVA: ognuno dei 35 disegni ha il suo uso, diverso dagli altri",
      nrow(FD) == 35L && all(nzchar(FD$uso)) && !anyNA(FD$uso) && !anyDuplicated(FD$uso))
prova("8. ANOVA: gli usi sono tradotti (in inglese diversi dall'italiano)",
      LINGUA == "it" || all(vapply(FD$uso, function(u) !identical(e$tr(u), u), logical(1))))
pagina <- htmltools::renderTags(e$ui_crea())$html
prova("8. ANOVA: tabella dei 35 disegni nella pagina, con descrizione e uso",
      grepl("fa-tabella", pagina, fixed = TRUE) &&
        all(vapply(c(1, 9, 18, 31, 35), function(i)
          grepl(htmltools::htmlEscape(e$tr(FD$uso[i])), pagina, fixed = TRUE), logical(1))))
testServer(e$server, {
  for (id in c(7, 13, 31)) {
    session$setInputs(fa_design = as.character(id))
    h <- as.character(output$fa_uso$html)
    if (!grepl(htmltools::htmlEscape(e$tr(FD$uso[FD$id == id])), h, fixed = TRUE)) stop("uso ", id)
  }
  prova("8. ANOVA: sotto la scelta del disegno il suo uso", TRUE)
})

cat(sprintf("\n%s (%s): %d prove, %d non riuscite\n", NOME, LINGUA, riuscite + fallite, fallite))
if (fallite) quit(status = 1)
