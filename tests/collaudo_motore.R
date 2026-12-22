# ===========================================================================
#  tests/collaudo_motore.R
#  Check of the engine of the analysis across several years
#  (R/analisi_pluriennale.R):
#    1. analysis of one environment against the results of META-R (if
#       installed in C:/META-R, with its example files);
#    2. several years with balanced data: the REML variance components must
#       coincide with those of the classical ANOVA, and so must the
#       heritability;
#    3. unbalanced data;
#    4. crossed years and locations, comparison with the ANOVA;
#    5. different locations every year (hierarchical model);
#    6. tables and Excel.
#
#  Usage:   Rscript tests/collaudo_motore.R  <program folder>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
suppressMessages({ library(lme4); library(emmeans); library(openxlsx) })
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
# program in Italian, without touching the file of the chosen language
options(creastat.lingua = "it", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))
source(file.path(DIR, "R", "lingua.R"))
source(file.path(DIR, "R", "lingua_en.R"))
source(file.path(DIR, "R", "dati_tabelle.R"))
source(file.path(DIR, "R", "analisi_pluriennale.R"))
uguale <- function(a, b, tol = 1e-6) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))
esiti <- c()
verifica <- function(descr, ok) {
  esiti[descr] <<- isTRUE(ok)
  cat(sprintf("%-66s %s\n", descr, if (isTRUE(ok)) "ok" else "NON RIUSCITO"))
}

# --- 1. one environment against META-R -------------------------------------
META <- "C:/META-R/Examples"
if (file.exists(file.path(META, "00 Sample RCBD data.csv"))) {
  m <- read.csv(file.path(META, "00 Sample RCBD data.csv"))
  prove <- lapply(split(m, m$Location), function(x)
    list(nome = x$Location[1], d = x, anno = "2020", loc = x$Location[1]))
  d <- pl_prepara(prove, "Genotype", "Rep", "YLD", usa_loc = TRUE)
  cartella <- file.path(META, "Output_META-R", "Analysis1")
  st <- read.csv(file.path(cartella, "Statistics_Individual_OVERALL_withoutCov_RCB.csv"),
                 stringsAsFactors = FALSE)
  st <- st[nzchar(st$Environment), ]
  bb <- read.csv(file.path(cartella, "BLUE_and_BLUP_Individual_OVERALL_withoutCov_RCB.csv"),
                 stringsAsFactors = FALSE)
  bb <- bb[nzchar(bb$Environment), ]
  voci <- c(Heritability = "h2_classica", `Genotype Variance` = "Var_genetica",
            `Residual Variance` = "Var_errore", `Grand Mean` = "Media",
            `Genotype significance` = "p_genotipo_BLUP")
  ok <- 0; tot <- 0; test_g <- TRUE
  for (l in unique(d$Loc)) {
    x <- d[d$Loc == l, ]; x$y <- x$YLD
    r <- pl_ambiente(x)
    s <- st[st$Environment == l, ]
    if (!nrow(s)) next
    for (v in names(voci)) {
      tot <- tot + 1
      ok <- ok + uguale(r$stat[[voci[[v]]]], s$BLUP_YLD[s$Statistic == v], 1e-5)
    }
    tot <- tot + 4
    ok <- ok + uguale(r$stat$MSE_BLUE, s$BLUE_YLD[s$Statistic == "Residual Variance"], 1e-5) +
      uguale(r$stat$CV, s$BLUE_YLD[s$Statistic == "CV"], 1e-5) +
      uguale(r$stat$LSD_BLUE, s$BLUE_YLD[s$Statistic == "LSD"], 1e-5) +
      uguale(r$stat$LSD_BLUP, s$BLUP_YLD[s$Statistic == "LSD"], 1e-5)
    z <- data.frame(y = x$y, Entry = factor(x$Entry), RepU = factor(x$RepU))
    test_g <- test_g &&
      uguale(anova(lm(y ~ Entry + RepU, z))["Entry", 5],
             s$BLUE_YLD[s$Statistic == "Genotype significance"], 1e-5) &&
      uguale(r$stat$p_genotipo_BLUE, anova(lm(y ~ RepU + Entry, z))["Entry", 5], 1e-5)
    b <- bb[bb$Environment == l, ]
    g <- as.character(b$Genotype)
    tot <- tot + 2
    ok <- ok + uguale(r$blue[g], b$BLUE_YLD, 1e-6) + uguale(r$blup[g], b$BLUP_YLD, 1e-6)
  }
  cat(sprintf("valori confrontati con META-R: %d, uguali: %d\n", tot, ok))
  verifica("1. singolo ambiente identico a META-R", tot > 0 && ok == tot)
  verifica("1. test del genotipo aggiustato per le ripetizioni (META-R: no)", tot > 0 && test_g)
} else cat("1. META-R non trovato in C:/META-R: confronto saltato\n")

# --- 2. several years, balanced data ----------------------------------------
set.seed(11)
G <- 30; Y <- 5; R <- 3
geno <- sprintf("G%02d", 1:G); anni <- as.character(2019:(2019 + Y - 1))
eff_g <- setNames(rnorm(G, 0, 2), geno)
eff_y <- setNames(rnorm(Y, 0, 3), anni)
sim <- expand.grid(Entry = geno, Anno = anni, Rep = 1:R, stringsAsFactors = FALSE)
gy <- rnorm(G * Y, 0, sqrt(2)); names(gy) <- paste(rep(geno, Y), rep(anni, each = G))
ry <- rnorm(Y * R, 0, 1); names(ry) <- paste(rep(anni, R), rep(1:R, each = Y))
sim$resa <- 50 + eff_g[sim$Entry] + eff_y[sim$Anno] + gy[paste(sim$Entry, sim$Anno)] +
  ry[paste(sim$Anno, sim$Rep)] + rnorm(nrow(sim), 0, sqrt(3))
prove2 <- lapply(split(sim, sim$Anno), function(x)
  list(nome = paste0("PROVA_", x$Anno[1]), d = x, anno = x$Anno[1]))
d2 <- pl_prepara(prove2, "Entry", "Rep", "resa")
res <- pl_esegui(d2, "resa", fattori = "Anno", fissi = c(Anno = FALSE))
cb <- res$combinata$resa
a <- aov(resa ~ Anno + Anno:factor(Rep) + Entry + Entry:Anno, data = sim)
ms <- summary(a)[[1]][, "Mean Sq"]; names(ms) <- trimws(rownames(summary(a)[[1]]))
s2e <- ms[["Residuals"]]; s2gy <- (ms[["Anno:Entry"]] - s2e) / R
s2g <- (ms[["Entry"]] - ms[["Anno:Entry"]]) / (R * Y)
verifica("2. REML = ANOVA (genotipo, genotipo x anno, errore)",
         uguale(cb$vcomp$Varianza[1], s2g, 1e-4) && uguale(cb$vcomp$Varianza[2], s2gy, 1e-4) &&
           uguale(tail(cb$vcomp$Varianza, 1), s2e, 1e-4))
h2_anova <- s2g / (s2g + s2gy / Y + s2e / (R * Y))
verifica("2. ereditabilita' classica e di Piepho-Moehring = ANOVA",
         uguale(cb$stat$h2_classica, h2_anova, 1e-4) && uguale(cb$stat$H2, h2_anova, 1e-4))
verifica("2. BLUE combinato = media del genotipo",
         uguale(cb$blue[geno], tapply(sim$resa, sim$Entry, mean)[geno], 1e-6))
verifica("2. test F del genotipo contro l'interazione",
         uguale(cb$stat$p_genotipo_BLUE,
                pf(ms[["Entry"]] / ms[["Anno:Entry"]], G - 1, (G - 1) * (Y - 1),
                   lower.tail = FALSE), 1e-4))
res_f <- pl_esegui(d2, "resa", fattori = "Anno", fissi = c(Anno = TRUE))
verifica("2. BLUE uguali con anni fissi o casuali",
         uguale(res_f$combinata$resa$blue, cb$blue, 1e-6))
verifica("2. stabilita' calcolata su tutti i genotipi",
         nrow(res$stabilita$resa$tabella) == G &&
           uguale(sum(res$stabilita$resa$tabella$W_percento), 100))

# --- 3. unbalanced data -----------------------------------------------------
set.seed(3)
sb <- sim
togli <- sample(geno, 10)
sb <- sb[!(sb$Entry %in% togli[1:5] & sb$Anno == anni[1]) &
         !(sb$Entry %in% togli[6:10] & sb$Anno %in% anni[4:5]), ]
sb <- sb[-sample(nrow(sb), 20), ]
prove3 <- lapply(split(sb, sb$Anno), function(x)
  list(nome = paste0("PROVA_", x$Anno[1]), d = x, anno = x$Anno[1]))
res3 <- pl_esegui(pl_prepara(prove3, "Entry", "Rep", "resa"), "resa")
s3 <- res3$combinata$resa$stat
verifica("3. dati sbilanciati: analisi completa con H2 fra 0 e 1",
         nrow(s3) == 1 && s3$Genotipi == G && s3$H2 > 0 && s3$H2 < 1)

# --- 4. crossed years and locations -----------------------------------------
set.seed(5)
G <- 20; Y <- 3; L <- 4; R <- 2
geno <- sprintf("V%02d", 1:G); anni <- c("2022", "2023", "2024"); locs <- c("FI", "BO", "CR", "LO")
s5 <- expand.grid(Entry = geno, Anno = anni, Loc = locs, Rep = 1:R, stringsAsFactors = FALSE)
eg <- setNames(rnorm(G, 0, sqrt(3)), geno)
egy <- rnorm(G * Y, 0, 1); names(egy) <- paste(rep(geno, Y), rep(anni, each = G))
egl <- rnorm(G * L, 0, sqrt(1.5)); names(egl) <- paste(rep(geno, L), rep(locs, each = G))
egyl <- rnorm(G * Y * L, 0, sqrt(0.8))
names(egyl) <- paste(rep(geno, Y * L), rep(rep(anni, each = G), L), rep(locs, each = G * Y))
eamb <- setNames(rnorm(Y * L, 0, 3), paste(rep(anni, L), rep(locs, each = Y)))
s5$resa <- 60 + eg[s5$Entry] + egy[paste(s5$Entry, s5$Anno)] + egl[paste(s5$Entry, s5$Loc)] +
  egyl[paste(s5$Entry, s5$Anno, s5$Loc)] + eamb[paste(s5$Anno, s5$Loc)] +
  rnorm(nrow(s5), 0, sqrt(2))
s5$alt <- 90 + 0.8 * eg[s5$Entry] + rnorm(nrow(s5), 0, 2)
prove5 <- lapply(split(s5, paste(s5$Anno, s5$Loc)), function(x)
  list(nome = paste0(x$Loc[1], x$Anno[1]), d = x, anno = x$Anno[1], loc = x$Loc[1]))
d5 <- pl_prepara(prove5, "Entry", "Rep", c("resa", "alt"), usa_loc = TRUE)
res5 <- pl_esegui(d5, c("resa", "alt"), fattori = c("Anno", "Loc"),
                  fissi = c(Anno = FALSE, Loc = FALSE), cor_caratteri = TRUE)
cb5 <- res5$combinata$resa
verifica("4. struttura riconosciuta: incrociata", identical(cb5$struttura$tipo, "incrociato"))
a5 <- aov(resa ~ Anno * Loc + Anno:Loc:factor(Rep) + Entry + Entry:Anno + Entry:Loc +
            Entry:Anno:Loc, data = s5)
ms <- summary(a5)[[1]][, "Mean Sq"]; names(ms) <- trimws(rownames(summary(a5)[[1]]))
s2e <- ms[["Residuals"]]
s2gyl <- (ms[["Anno:Loc:Entry"]] - s2e) / R
s2gl <- (ms[["Loc:Entry"]] - ms[["Anno:Loc:Entry"]]) / (R * Y)
s2gy <- (ms[["Anno:Entry"]] - ms[["Anno:Loc:Entry"]]) / (R * L)
s2g <- (ms[["Entry"]] - ms[["Anno:Entry"]] - ms[["Loc:Entry"]] + ms[["Anno:Loc:Entry"]]) / (R * Y * L)
v <- setNames(cb5$vcomp$Varianza, cb5$vcomp$Componente)
verifica("4. REML = ANOVA (G, GxA, GxL, GxAxL, errore)",
         uguale(v[["Genotipo"]], s2g, 1e-3) && uguale(v[["Genotipo x Anno"]], s2gy, 1e-3) &&
           uguale(v[["Genotipo x Localita'"]], s2gl, 1e-3) &&
           uguale(v[["Genotipo x Anno x Localita'"]], s2gyl, 1e-3) && uguale(v[["Errore"]], s2e, 1e-3))
h2 <- s2g / (s2g + s2gy / Y + s2gl / L + s2gyl / (Y * L) + s2e / (Y * L * R))
verifica("4. ereditabilita' = ANOVA", uguale(cb5$stat$h2_classica, h2, 1e-3))
verifica("4. correlazioni fra anni e fra localita'",
         nrow(res5$corr_anni$resa$correlazioni$rG) == Y &&
           nrow(res5$corr_loc$resa$correlazioni$rG) == L)
verifica("4. correlazione genetica resa/altezza positiva",
         isTRUE(res5$cor_caratteri$rG[1, 2] > 0.5))

# --- 4b. a single file with year and location in the columns --------------------
# The blocks of each environment have their own effect. The replicates must
# stay distinct from one environment to another even when all the
# environments are in the same file: the results must be those obtained with
# one file per environment, and the variance of the replicates that of the
# ANOVA.
set.seed(8)
erep <- rnorm(Y * L * R, 0, 1.5)
names(erep) <- paste(rep(anni, L * R), rep(rep(locs, each = Y), R), rep(1:R, each = Y * L))
s7 <- s5
s7$resa <- s5$resa + erep[paste(s7$Anno, s7$Loc, s7$Rep)]
prove7 <- lapply(split(s7, paste(s7$Anno, s7$Loc)), function(x)
  list(nome = paste0(x$Loc[1], x$Anno[1]), d = x, anno = x$Anno[1], loc = x$Loc[1]))
esegui7 <- function(prove, ...)
  pl_esegui(pl_prepara(prove, "Entry", "Rep", "resa", usa_loc = TRUE, ...), "resa",
            fattori = c("Anno", "Loc"), fissi = c(Anno = FALSE, Loc = FALSE))
r_file <- esegui7(prove7)
r_uno  <- esegui7(list(list(nome = "TUTTO", d = s7, anno = NA, loc = NA)),
                  col_anno = "Anno", col_loc = "Loc")
d_uno <- pl_prepara(list(list(nome = "TUTTO", d = s7, anno = NA, loc = NA)), "Entry", "Rep",
                    "resa", col_anno = "Anno", col_loc = "Loc", usa_loc = TRUE)
verifica("4b. un file solo: le ripetizioni restano distinte per ambiente",
         length(unique(d_uno$RepU)) == Y * L * R)
c_file <- r_file$combinata$resa; c_uno <- r_uno$combinata$resa
verifica("4b. un file solo: stesse varianze, BLUE e BLUP di un file per ambiente",
         # it is the same model fitted twice: the REML estimates coincide up to
         # the tolerance of the optimizer
         uguale(c_uno$vcomp$Varianza, c_file$vcomp$Varianza, 2e-3) &&
           uguale(c_uno$blue[geno], c_file$blue[geno], 1e-8) &&
           uguale(c_uno$blup[geno], c_file$blup[geno], 1e-4) &&
           uguale(c_uno$stat$H2, c_file$stat$H2, 1e-3) &&
           uguale(c_uno$stat$LSD_BLUE, c_file$stat$LSD_BLUE, 1e-4))
verifica("4b. un file solo: stesse correlazioni fra anni e fra localita'",
         uguale(r_uno$corr_anni$resa$correlazioni$rG, r_file$corr_anni$resa$correlazioni$rG, 1e-6) &&
           uguale(r_uno$corr_loc$resa$correlazioni$rG, r_file$corr_loc$resa$correlazioni$rG, 1e-6))
a7 <- aov(resa ~ Anno * Loc + Anno:Loc:factor(Rep) + Entry + Entry:Anno + Entry:Loc +
            Entry:Anno:Loc, data = s7)
ms7 <- summary(a7)[[1]][, "Mean Sq"]; names(ms7) <- trimws(rownames(summary(a7)[[1]]))
v7 <- setNames(c_uno$vcomp$Varianza, c_uno$vcomp$Componente)
verifica("4b. un file solo: varianza delle ripetizioni e dell'errore = ANOVA",
         uguale(v7[["Ripetizione (entro prova)"]],
                (ms7[["Anno:Loc:factor(Rep)"]] - ms7[["Residuals"]]) / G, 1e-3) &&
           uguale(v7[["Errore"]], ms7[["Residuals"]], 1e-3))

# --- 5. different locations every year ----------------------------------------
s6 <- s5
s6$Loc <- paste0(s6$Loc, "_", s6$Anno)
prove6 <- lapply(split(s6, paste(s6$Anno, s6$Loc)), function(x)
  list(nome = x$Loc[1], d = x, anno = x$Anno[1], loc = x$Loc[1]))
res6 <- pl_esegui(pl_prepara(prove6, "Entry", "Rep", "resa", usa_loc = TRUE), "resa",
                  fattori = c("Anno", "Loc"), fissi = c(Anno = FALSE, Loc = FALSE))
verifica("5. struttura riconosciuta: gerarchica",
         identical(res6$combinata$resa$struttura$tipo, "gerarchico"))

# --- 6. tables and Excel ------------------------------------------------------
tb <- pl_tabelle(res5)
f <- file.path(tempdir(), "pluriennale.xlsx")
tab_scrivi_xlsx(tb, f)
verifica("6. tutte le tabelle nel file Excel",
         setequal(getSheetNames(f), substr(names(tb), 1, 31)))
verifica("6. BLUE e BLUP combinati con le righe di riepilogo",
         nrow(pl_tab_genotipi(res5)) == G + 4)

cat(sprintf("\n%d verifiche, %d non riuscite\n", length(esiti), sum(!esiti)))
if (any(!esiti)) quit(status = 1)
