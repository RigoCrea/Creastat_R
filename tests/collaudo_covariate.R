# ===========================================================================
#  tests/collaudo_covariate.R
#  Check of the covariates in the analysis across years and locations
#  (R/analisi_pluriennale.R, R/modulo_pluriennale.R):
#
#    1. on the META-R example data (yield adjusted with heading date) the
#       same numbers as META-R: single environment and combined analysis with
#       random and fixed locations. The reference values are those computed
#       by META-R; the covariate test is compared on F, because the degrees
#       of freedom are chosen in a different way;
#    2. the classical analysis of covariance: BLUE = adjusted means, test of
#       the covariate and of the adjusted genotype, error degrees of freedom;
#    3. edge cases: missing covariate, constant, confounded with the
#       genotype, two covariates with incomplete blocks, only some traits
#       adjusted;
#    4. the page: choice of the covariate and of the traits to adjust,
#       summary and tables.
#
#  Usage:   Rscript tests/collaudo_covariate.R  <program folder> [it|en]
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
LINGUA <- if (length(args) >= 2L) args[2] else "it"
suppressMessages({ library(shiny); library(lme4); library(emmeans) })
options(creastat.lingua = LINGUA, creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

riuscite <- 0L; fallite <- 0L
prova <- function(descr, espr) {
  r <- tryCatch(isTRUE(espr), error = function(e) {
    cat("   errore:", conditionMessage(e), "\n"); FALSE })
  cat(sprintf("%-76s %s\n", descr, if (r) "ok" else "NON RIUSCITO"))
  if (r) riuscite <<- riuscite + 1L else fallite <<- fallite + 1L
}
uguale <- function(a, b, tol = 1e-6) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
tr <- e$tr
col <- function(d, nome) d[[tr(nome)]]

# --- 1. against META-R ----------------------------------------------------------
META <- "C:/META-R/Examples/00 Sample RCBD data.csv"
if (file.exists(META)) {
  m <- read.csv(META, stringsAsFactors = FALSE)
  prove <- lapply(split(m, m$Location), function(x)
    list(nome = x$Location[1], d = x, anno = "2020", loc = x$Location[1]))
  d <- e$pl_prepara(prove, "Genotype", "Rep", "YLD", usa_loc = TRUE, covariate = "Heading")
  cv <- e$pl_covariate("Heading")
  d$y <- d$YLD
  # single environment: Beijin
  x <- d[d$Loc == "Beijin", ]
  r <- e$pl_ambiente(x, cov = cv)
  s <- r$stat
  ng <- length(unique(x$Entry[!is.na(x$y) & !is.na(x$COVARIATA_1)]))
  prova("META-R, Beijin: varianze, ereditabilita', media, CV come META-R",
        uguale(col(s, "Var_genetica"), 0.0980106590915397) &&
          uguale(col(s, "Var_errore"), 0.364309889061696) &&
          uguale(s$MSE_BLUE, 0.353457925780591) && uguale(col(s, "h2_classica"), 0.349831163512992) &&
          uguale(col(s, "Media"), 5.40493055558334) && uguale(s$CV, 10.9996468955327) &&
          uguale(col(s, "p_genotipo_BLUP"), 0.105250595880083))
  prova("META-R, Beijin: test della covariata nel modello dei BLUE",
        uguale(s$p_Heading_BLUE, 0.416817138060731))
  prova("META-R, Beijin: stessa F della covariata nel modello dei BLUP",
        uguale(qf(s$p_Heading_BLUP, 1, col(s, "GdL_errore"), lower.tail = FALSE),
               qf(0.0863002981589633, 1, ng - 1, lower.tail = FALSE)))
  # combined with random and fixed locations
  N <- sum(!is.na(d$y) & !is.na(d$COVARIATA_1)); ng <- length(unique(d$Entry)); nl <- 18
  for (caso in list(list(fisse = FALSE, h2 = 0.653010053042175, vg = 0.043290572503358,
                         vgl = 0.198787185491427, ve = 0.430544831657939, media = 4.8742642370167,
                         lsd = 0.345377253237667, cv = 13.4617066137326,
                         pb = 0.474201782151129, pr = 0.544685345227126),
                    list(fisse = TRUE, h2 = 0.652645460474447, vg = 0.0431671842181266,
                         vgl = 0.19810927758752, ve = 0.430869747697493, media = 4.87426423704469,
                         lsd = 0.340081260980932, cv = 13.4667851782774,
                         pb = 0.985978691111132, pr = 0.915310071925512))) {
    cb <- e$pl_combinata(d, c("Anno", "Loc"), c(Anno = FALSE, Loc = caso$fisse), cov = cv)
    s <- cb$stat
    et <- if (caso$fisse) "fisse" else "casuali"
    vc <- setNames(col(cb$vcomp, "Varianza"), col(cb$vcomp, "Componente"))
    prova(sprintf("META-R, combinata con localita' %s: componenti, h2, media, LSD, CV", et),
          uguale(col(s, "Var_genetica"), caso$vg, 1e-4) &&
            uguale(vc[[tr("Genotipo x Localita'")]], caso$vgl, 1e-4) &&
            uguale(col(s, "Var_errore"), caso$ve, 1e-4) && uguale(col(s, "h2_classica"), caso$h2, 1e-4) &&
            uguale(col(s, "Media"), caso$media) && uguale(s$LSD_BLUP, caso$lsd, 1e-4) &&
            uguale(s$CV, caso$cv, 1e-4))
    xx <- d[!is.na(d$y) & !is.na(d$COVARIATA_1), ]
    xx$Entry <- factor(xx$Entry); xx$Loc <- factor(xx$Loc); xx$RepU <- factor(xx$RepU)
    gdl <- df.residual(lm(y ~ Entry + Loc + RepU + Entry:Loc + COVARIATA_1, data = xx))
    df_metar <- N - (ng - 1) - (if (caso$fisse) nl - 1 else 0) - 1
    prova(sprintf("META-R, combinata con localita' %s: stessa F della covariata", et),
          uguale(qf(s$p_Heading_BLUE, 1, gdl, lower.tail = FALSE),
                 qf(caso$pb, 1, df_metar, lower.tail = FALSE), 1e-4) &&
            uguale(qf(s$p_Heading_BLUP, 1, gdl, lower.tail = FALSE),
                   qf(caso$pr, 1, (ng - 1) * (nl - 1), lower.tail = FALSE), 1e-4))
  }
} else cat("1. dati di esempio di META-R non trovati in C:/META-R: confronto saltato\n")

# --- 2. classical analysis of covariance ----------------------------------------
set.seed(7)
G <- 15; Y <- 3; L <- 3; R <- 3
geno <- sprintf("V%02d", 1:G); anni <- c("2022", "2023", "2024"); locs <- c("FI", "BO", "CR")
s7 <- expand.grid(Entry = geno, Anno = anni, Loc = locs, Rep = 1:R, stringsAsFactors = FALSE)
eg <- setNames(rnorm(G, 0, 2), geno)
s7$piante <- round(rnorm(nrow(s7), 200, 25))
s7$spiga <- 120 + as.numeric(factor(s7$Entry)) %% 5 + rnorm(nrow(s7), 0, 1)
s7$resa <- 50 + eg[s7$Entry] + 0.05 * (s7$piante - 200) + rnorm(nrow(s7), 0, 1.5) +
  2 * as.numeric(factor(s7$Loc)) + as.numeric(factor(s7$Anno))
s7$alt <- 90 + 0.8 * eg[s7$Entry] + 0.02 * (s7$piante - 200) + rnorm(nrow(s7), 0, 2)
s7$piante[sample(nrow(s7), 12)] <- NA
s7$costante <- 10; s7$costante[s7$Loc == "BO"] <- 10 + rnorm(sum(s7$Loc == "BO"))
s7$pergen <- as.numeric(factor(s7$Entry)) * 3
s7$Blk <- ((as.numeric(factor(s7$Entry)) - 1) %/% 5) + 1
prove7 <- lapply(split(s7, paste(s7$Anno, s7$Loc)), function(x)
  list(nome = paste0(x$Loc[1], x$Anno[1]), d = x, anno = x$Anno[1], loc = x$Loc[1]))
cv <- e$pl_covariate("piante")
d <- e$pl_prepara(prove7, "Entry", "Rep", c("resa", "alt"), usa_loc = TRUE, covariate = "piante")
x <- d[d$Amb == d$Amb[1], ]; x$y <- x$resa
r1 <- e$pl_ambiente(x, cov = cv)
xx <- x[!is.na(x$COVARIATA_1), ]
xx$RepU <- factor(xx$RepU); xx$Entry <- factor(xx$Entry)
fm <- lm(y ~ Entry + RepU + COVARIATA_1, data = xx)
em <- summary(emmeans(fm, "Entry"))
prova("BLUE = medie corrette dell'analisi della covarianza",
      uguale(r1$blue[as.character(em$Entry)], em$emmean, 1e-10))
prova("test della covariata = ANCOVA, coefficiente nelle unita' della covariata",
      uguale(r1$stat$p_piante_BLUE, anova(fm)["COVARIATA_1", "Pr(>F)"], 1e-10) &&
        uguale(r1$stat$b_piante, coef(fm)[["COVARIATA_1"]], 1e-10))
prova("test del genotipo aggiustato per la covariata",
      uguale(col(r1$stat, "p_genotipo_BLUE"),
             anova(lm(y ~ RepU + COVARIATA_1 + Entry, data = xx))["Entry", "Pr(>F)"], 1e-10))
prova("gradi di liberta' dell'errore diminuiti di uno per la covariata",
      col(r1$stat, "GdL_errore") == df.residual(fm))

# --- 3. edge cases and complete analysis ---------------------------------------
res <- suppressWarnings(e$pl_esegui(d, c("resa", "alt"), fattori = c("Anno", "Loc"),
                                    fissi = c(Anno = FALSE, Loc = FALSE), cor_caratteri = TRUE,
                                    gruppi = TRUE, covariate = cv, cov_tratti = "resa"))
pa <- res$per_ambiente
car <- col(pa, "Carattere")
prova("solo il carattere scelto e' corretto",
      all(is.na(pa$b_piante[car == "alt"])) && all(is.finite(pa$b_piante[car == "resa"])) &&
        !grepl("piante", col(res$combinata$alt$stat, "Modello")))
prova("coefficiente vicino al vero (0,05 per pianta)",
      abs(median(pa$b_piante[car == "resa"]) - 0.05) < 0.02)
prova("parcelle senza la covariata: escluse, con la nota",
      any(grepl(sub("%d ", "", tr("%d parcelle senza il valore della covariata: escluse"), fixed = TRUE),
                col(pa, "Note"), fixed = TRUE)))
s <- res$combinata$resa$stat
prova("combinata: modello con la covariata, covariata significativa",
      grepl("piante", col(s, "Modello")) && s$p_piante_BLUE < 0.001 && s$p_piante_BLUP < 0.001)
prova("combinata di ogni anno e di ogni localita' con la covariata",
      length(res$corr_anni$resa$ris) == 3L && !is.null(res$corr_loc$resa$ris$FI$stat$b_piante))
prova("correlazioni fra caratteri calcolate", is.finite(res$cor_caratteri$rG["resa", "alt"]))
tb <- e$pl_tabelle(res)
info <- tb[[tr("Info")]]
prova("foglio Info: covariate e caratteri corretti",
      any(col(info, "Voce") == tr("Covariate")) &&
        col(info, "Valore")[col(info, "Voce") == tr("Caratteri corretti con le covariate")] == "resa")
d2 <- e$pl_prepara(prove7, "Entry", "Rep", "resa", usa_loc = TRUE, covariate = "costante")
r2 <- suppressWarnings(e$pl_esegui(d2, "resa", fattori = c("Anno", "Loc"),
                                   fissi = c(Anno = FALSE, Loc = FALSE),
                                   covariate = e$pl_covariate("costante")))
l2 <- col(r2$per_ambiente, "Localita")
prova("covariata costante in un ambiente: non usata li', usata dove varia",
      all(is.na(r2$per_ambiente$b_costante[l2 != "BO"])) &&
        all(is.finite(r2$per_ambiente$b_costante[l2 == "BO"])))
d3 <- e$pl_prepara(prove7, "Entry", "Rep", "resa", usa_loc = TRUE, covariate = "pergen")
r3 <- suppressWarnings(e$pl_esegui(d3, "resa", fattori = c("Anno", "Loc"),
                                   fissi = c(Anno = FALSE, Loc = FALSE),
                                   covariate = e$pl_covariate("pergen")))
prova("covariata confusa con il genotipo: tolta, con la nota, l'analisi va avanti",
      all(is.na(r3$per_ambiente$b_pergen)) && !is.null(r3$combinata$resa$stat))
d4 <- e$pl_prepara(prove7, "Entry", "Rep", c("resa", "alt"), col_blocco = "Blk", usa_loc = TRUE,
                   covariate = c("piante", "spiga"))
r4 <- suppressWarnings(e$pl_esegui(d4, c("resa", "alt"), fattori = c("Anno", "Loc"),
                                   fissi = c(Anno = TRUE, Loc = FALSE), blocchi = TRUE,
                                   cor_caratteri = TRUE,
                                   covariate = e$pl_covariate(c("piante", "spiga"))))
prova("due covariate con i blocchi incompleti: colonne e modello di tutte e due",
      all(c("b_piante", "b_spiga", "p_spiga_BLUP") %in% names(r4$combinata$resa$stat)) &&
        grepl("spiga", col(r4$combinata$resa$stat, "Modello")))
d5 <- e$pl_prepara(prove7, "Entry", "Rep", c("resa", "piante"), usa_loc = TRUE, covariate = "piante")
r5 <- suppressWarnings(e$pl_esegui(d5, c("resa", "piante"), fattori = c("Anno", "Loc"),
                                   fissi = c(Anno = FALSE, Loc = FALSE),
                                   covariate = e$pl_covariate("piante")))
prova("un carattere che e' anche covariata non si corregge con se stesso",
      identical(r5$cov_tratti, "resa"))
r0 <- suppressWarnings(e$pl_esegui(e$pl_prepara(prove7, "Entry", "Rep", "resa", usa_loc = TRUE),
                                   "resa", fattori = c("Anno", "Loc"),
                                   fissi = c(Anno = FALSE, Loc = FALSE)))
prova("senza covariata: nessuna colonna e nessuna voce in piu'",
      !any(grepl("^b_", names(r0$per_ambiente))) && !length(r0$covariate) &&
        !any(col(e$pl_tabelle(r0)[[tr("Info")]], "Voce") == tr("Covariate")))

# --- 4. the page ------------------------------------------------------------------
TMP <- file.path(tempdir(), "collaudo_covariate"); dir.create(TMP, showWarnings = FALSE)
caricati <- function(p) data.frame(name = basename(p), size = file.size(p), type = "",
                                   datapath = p, stringsAsFactors = FALSE)
file_prove <- vapply(anni, function(a) {
  x <- s7[s7$Loc == "FI" & s7$Anno == a, c("Entry", "Rep", "resa", "alt", "piante")]
  names(x) <- c("Genotipo", "Ripetizione", "Resa", "Altezza", "Piante")
  f <- file.path(TMP, sprintf("PROVA_%s.csv", a))
  utils::write.csv(x, f, row.names = FALSE)
  f
}, character(1))
testServer(e$server, {
  session$setInputs(`pl1-upload` = caricati(file_prove))
  session$setInputs(`pl1-col_gen` = "Genotipo", `pl1-col_rep` = "Ripetizione",
                    `pl1-da_colonne` = FALSE, `pl1-tratti` = c("Resa", "Altezza"),
                    `pl1-anni` = "casuali", `pl1-loc` = "casuali", `pl1-gruppi` = FALSE,
                    `pl1-soglia` = 0, `pl1-alfa` = "0.05", `pl1-cor_car` = FALSE)
  session$setInputs(`pl1-prove_tab_rows_selected` = 1:3, `pl1-set_anno` = "",
                    `pl1-set_loc` = "FI", `pl1-assegna` = 1)
  session$setInputs(`pl1-covariata` = "Piante")
  session$flushReact()
  session$setInputs(`pl1-cov_tratti` = "Resa", `pl1-esegui` = 1)
  rr <- session$getReturned
  testo <- output$`pl1-riepilogo`
  prova("pagina: riepilogo con la covariata e il suo coefficiente",
        grepl("Piante", testo, fixed = TRUE) &&
          grepl(sub("%s.*$", "", tr("   covariata %s: coefficiente %s, p %s (BLUE) e %s (BLUP)")),
                testo, fixed = TRUE))
  prova("pagina: tabelle con le colonne della covariata",
        grepl("b_Piante", paste(as.character(output$`pl1-t_ambienti`), collapse = ""), fixed = TRUE))
  session$setInputs(`pl1-covariata` = character(0), `pl1-esegui` = 2)
  prova("pagina: tolta la covariata, l'analisi torna senza",
        !grepl("b_Piante", paste(as.character(output$`pl1-t_ambienti`), collapse = ""), fixed = TRUE))
})

cat(sprintf("\nverifiche riuscite: %d   non riuscite: %d\n", riuscite, fallite))
if (fallite) quit(status = 1)
