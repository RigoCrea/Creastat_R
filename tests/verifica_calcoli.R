# ===========================================================================
#  Check of the calculations of the analysis across years and locations with
#  the CSV merge_anni_localita.csv.
#
#  On one side the program's engine (R/analisi_pluriennale.R), called as the
#  page calls it: a single file, year and location read from its columns. On
#  the other side the same values recomputed independently:
#    - classical ANOVA written by hand (sums of squares and expected mean
#      squares), which with balanced data gives the same estimates as REML;
#    - mgcv (REML, random effects) for the combined analysis;
#    - nlme for the likelihood ratio test of each environment;
#    - lm() for the Finlay and Wilkinson regression.
#  None of the engine's functions is used in the recomputation.
#
#  It is written for that file: three years by three locations, 30 genotypes,
#  two replicates, balanced data, year and location in the first two
#  columns; the traits checked are Produzione t/ha, Peso Ettolitrico,
#  Altezza, Giorni and Perc Umidita'. It is not part of the everyday tests:
#  mgcv is slow, it takes about twenty minutes.
#
#  Usage: Rscript tests/verifica_calcoli.R <program folder> <csv>
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- args[1]; CSV <- args[2]
suppressMessages({ library(lme4); library(emmeans); library(openxlsx); library(mgcv) })
`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
options(creastat.lingua = "it", creastat.file_lingua = file.path(tempdir(), "lingua.txt"), width = 150)
for (f in c("lingua.R", "lingua_en.R", "dati_tabelle.R", "analisi_pluriennale.R"))
  source(file.path(DIR, "R", f))

d0 <- dati_leggi_tabella(CSV)
C_ANNO <- names(d0)[1]; C_LOC <- names(d0)[2]
TRATTI <- c("Produzione t/ha", "Peso Ettolitrico", "Altezza", "Giorni", names(d0)[6])
ALFA <- 0.05

# --- the engine, as the page calls it -----------------------------------------
prove <- list(list(nome = "merge_anni_localita", d = d0, anno = NA, loc = NA))
d <- pl_prepara(prove, "Genotipo", "Ripetizione", TRATTI, NULL, C_ANNO, C_LOC, usa_loc = TRUE)
res <- suppressWarnings(pl_esegui(d, TRATTI, fattori = c("Anno", "Loc"),
                                  fissi = c(Anno = FALSE, Loc = FALSE), blocchi = FALSE,
                                  soglia_h2 = 0, alfa = ALFA, cor_caratteri = TRUE, gruppi = TRUE))
cat("Ripetizioni distinte viste dal motore nell'analisi combinata:", length(unique(d$RepU)),
    " (ambienti:", length(unique(d$Amb)), " x 2 ripetizioni = 18 attese)\n\n")

# --- the data for the recomputation, taken from the file ------------------------
G <- factor(d0$Genotipo); A <- factor(d0[[C_ANNO]]); L <- factor(d0[[C_LOC]])
R <- factor(d0$Ripetizione)
AMB <- paste(d0[[C_ANNO]], d0[[C_LOC]], sep = " - ")
g <- nlevels(G); a <- nlevels(A); l <- nlevels(L); r <- nlevels(R)

righe <- list()
conf <- function(tratto, cosa, motore, indip, tol = 1e-6) {
  motore <- as.numeric(motore); indip <- as.numeric(indip)
  dif <- max(abs(motore - indip), na.rm = TRUE)
  scala <- max(abs(indip), na.rm = TRUE)
  rel <- if (scala > 0) dif / scala else dif
  righe[[length(righe) + 1L]] <<- data.frame(
    Carattere = tratto, Controllo = cosa, n = length(indip), diff_max = dif, diff_rel = rel,
    Esito = if (!is.finite(rel) || anyNA(motore) != anyNA(indip)) "DA GUARDARE"
            else if (rel <= tol) "uguale" else "DIVERSO", stringsAsFactors = FALSE)
}
m_di <- function(y, ...) ave(y, ..., FUN = mean)

# ANOVA by hand of genotypes x environments (one environmental factor E),
# replicates within environment; returns the estimates of the components
# with the expected mean squares
anova_ge <- function(y, G, E, RU) {
  g <- nlevels(G); e <- nlevels(E); r <- length(y) / (g * e); gm <- mean(y)
  yg <- m_di(y, G); ye <- m_di(y, E); yge <- m_di(y, G, E); yru <- m_di(y, RU)
  SS <- c(G = sum((yg - gm)^2), GE = sum((yge - yg - ye + gm)^2), R = sum((yru - ye)^2),
          Env = sum((ye - gm)^2))
  SS["E"] <- sum((y - gm)^2) - sum(SS)
  df <- c(G = g - 1, GE = (g - 1) * (e - 1), R = e * (r - 1), Env = e - 1, E = e * (g - 1) * (r - 1))
  MS <- SS / df
  list(MS = MS, df = df, r = r, e = e,
       s2 = c(E = MS[["E"]], GE = (MS[["GE"]] - MS[["E"]]) / r, G = (MS[["G"]] - MS[["GE"]]) / (r * e)))
}

for (t in TRATTI) {
  y <- as.numeric(d0[[t]])
  pa <- res$per_ambiente[res$per_ambiente$Carattere == t, ]
  lu <- res$lungo[res$lungo$Carattere == t, ]

  # ================= 1. each environment, by hand =============================
  amb <- sort(unique(AMB))
  ind <- do.call(rbind, lapply(amb, function(e) {
    k <- AMB == e; ye <- y[k]; Ge <- droplevels(G[k]); Re <- droplevels(R[k])
    gm <- mean(ye); mg <- tapply(ye, Ge, mean); mr <- tapply(ye, Re, mean)
    SSg <- r * sum((mg - gm)^2); SSr <- g * sum((mr - gm)^2)
    SSe <- sum((ye - gm)^2) - SSg - SSr
    dfe <- (g - 1) * (r - 1); MSg <- SSg / (g - 1); MSE <- SSe / dfe
    s2g <- (MSg - MSE) / r; s2e <- MSE
    if (s2g < 0) { s2g <- 0; s2e <- (SSg + SSe) / (g - 1 + dfe) }   # REML at the boundary
    h2 <- s2g / (s2g + s2e / r)
    # likelihood ratio with nlme
    dd <- data.frame(y = ye, G = Ge, R = Re)
    l1 <- as.numeric(logLik(nlme::lme(y ~ R, random = ~ 1 | G, data = dd, method = "REML")))
    l0 <- as.numeric(logLik(nlme::gls(y ~ R, data = dd, method = "REML")))
    data.frame(Ambiente = e, Media = gm, MSE = MSE, GdL = dfe, s2g = s2g, s2e = s2e, h2 = h2,
               H2 = s2g / (s2g + MSE / r),
               LSD = qt(1 - ALFA / 2, dfe) * sqrt(2 * MSE / r),
               LSD_BLUP = qt(1 - ALFA / 2, dfe) * sqrt(2 * s2g * (1 - h2)),
               CV = 100 * sqrt(MSE) / gm, pF = pf(MSg / MSE, g - 1, dfe, lower.tail = FALSE),
               pLRT = pchisq(max(0, 2 * (l1 - l0)), 1, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
  pa <- pa[match(ind$Ambiente, pa$Ambiente), ]
  conf(t, "ambienti: media", pa$Media, ind$Media)
  conf(t, "ambienti: varianza d'errore dell'ANOVA (MSE)", pa$MSE_BLUE, ind$MSE)
  conf(t, "ambienti: gradi di liberta' dell'errore", pa$GdL_errore, ind$GdL)
  conf(t, "ambienti: varianza genetica (REML = ANOVA)", pa$Var_genetica, ind$s2g, 1e-4)
  conf(t, "ambienti: varianza d'errore del modello casuale", pa$Var_errore, ind$s2e, 1e-4)
  conf(t, "ambienti: ereditabilita' classica", pa$h2_classica, ind$h2, 1e-4)
  conf(t, "ambienti: ereditabilita' H2 (Piepho-Moehring)", pa$H2, ind$H2, 1e-4)
  conf(t, "ambienti: LSD dei BLUE", pa$LSD_BLUE, ind$LSD)
  conf(t, "ambienti: LSD dei BLUP", pa$LSD_BLUP, ind$LSD_BLUP, 1e-4)
  conf(t, "ambienti: CV %", pa$CV, ind$CV)
  conf(t, "ambienti: p del genotipo (F)", pa$p_genotipo_BLUE, ind$pF, 1e-6)
  conf(t, "ambienti: p del genotipo (rapporto di verosimiglianza)", pa$p_genotipo_BLUP, ind$pLRT, 1e-3)
  # BLUE and BLUP of each genotype in each environment
  cella <- tapply(y, list(as.character(G), AMB), mean)
  blue_ind <- cella[cbind(lu$Genotipo, lu$Ambiente)]
  conf(t, "ambienti: BLUE di ogni genotipo (270 valori)", lu$BLUE, blue_ind)
  hh <- ind$h2[match(lu$Ambiente, ind$Ambiente)]; mm <- ind$Media[match(lu$Ambiente, ind$Ambiente)]
  conf(t, "ambienti: BLUP di ogni genotipo (270 valori)", lu$BLUP, mm + hh * (blue_ind - mm), 1e-4)
  conf(t, "ambienti: errore standard dei BLUE", lu$SE,
       sqrt(ind$MSE[match(lu$Ambiente, ind$Ambiente)] / r))

  # ================= 2. combined analysis ======================================
  cb <- res$combinata[[t]]
  gm <- mean(y)
  yg <- m_di(y, G); ya <- m_di(y, A); yl <- m_di(y, L); yal <- m_di(y, A, L)
  yga <- m_di(y, G, A); ygl <- m_di(y, G, L); ygal <- m_di(y, G, A, L); yalr <- m_di(y, A, L, R)
  SS <- c(G = sum((yg - gm)^2), A = sum((ya - gm)^2), L = sum((yl - gm)^2),
          AL = sum((yal - ya - yl + gm)^2), R = sum((yalr - yal)^2),
          GA = sum((yga - yg - ya + gm)^2), GL = sum((ygl - yg - yl + gm)^2),
          GAL = sum((ygal - yga - ygl - yal + yg + ya + yl - gm)^2))
  SS["E"] <- sum((y - gm)^2) - sum(SS)
  df <- c(G = g - 1, A = a - 1, L = l - 1, AL = (a - 1) * (l - 1), R = a * l * (r - 1),
          GA = (g - 1) * (a - 1), GL = (g - 1) * (l - 1), GAL = (g - 1) * (a - 1) * (l - 1),
          E = a * l * (g - 1) * (r - 1))
  MS <- SS / df
  an <- c(Genotipo = (MS[["G"]] - MS[["GA"]] - MS[["GL"]] + MS[["GAL"]]) / (r * a * l),
          `Genotipo x Anno` = (MS[["GA"]] - MS[["GAL"]]) / (r * l),
          `Genotipo x Localita'` = (MS[["GL"]] - MS[["GAL"]]) / (r * a),
          `Genotipo x Anno x Localita'` = (MS[["GAL"]] - MS[["E"]]) / r,
          Anno = (MS[["A"]] - MS[["GA"]] - MS[["AL"]] + MS[["GAL"]]) / (g * r * l),
          `Localita'` = (MS[["L"]] - MS[["GL"]] - MS[["AL"]] + MS[["GAL"]]) / (g * r * a),
          `Anno x Localita'` = (MS[["AL"]] - MS[["GAL"]] - MS[["R"]] + MS[["E"]]) / (g * r),
          `Ripetizione (entro prova)` = (MS[["R"]] - MS[["E"]]) / g, Errore = MS[["E"]])
  # mgcv, REML, replicate nested in the environment
  dd <- data.frame(y = y, G = G, A = A, L = L, RU = interaction(A, L, R, drop = TRUE))
  mg <- mgcv::gam(y ~ s(G, bs = "re") + s(G, A, bs = "re") + s(G, L, bs = "re") + s(G, A, L, bs = "re") +
                    s(A, bs = "re") + s(L, bs = "re") + s(A, L, bs = "re") + s(RU, bs = "re"),
                  data = dd, method = "REML")
  sink(tempfile()); vv <- mgcv::gam.vcomp(mg); sink()
  if (is.list(vv)) vv <- vv$vc
  stopifnot(nrow(vv) == length(an))      # 8 random terms + the scale (error)
  gv <- stats::setNames(vv[, 1]^2, names(an))

  vm <- stats::setNames(cb$vcomp$Varianza, cb$vcomp$Componente)[names(an)]
  cat(sprintf("--- %s: componenti di varianza dell'analisi combinata ---\n", t))
  print(round(data.frame(motore = vm, ANOVA_a_mano = an, mgcv_REML = gv, check.names = FALSE), 6))
  if (any(an < 0)) cat("   (stime ANOVA negative: li' il REML si ferma a zero, vale il confronto con mgcv)\n")
  cat("\n")
  conf(t, "combinata: componenti di varianza, motore contro mgcv (REML)", vm, gv, 2e-3)
  if (all(an >= 0)) conf(t, "combinata: componenti di varianza, motore contro ANOVA a mano", vm, an, 2e-3)
  # derived quantities, with the mgcv components
  den <- gv[["Genotipo"]] + gv[["Genotipo x Anno"]] / a + gv[["Genotipo x Localita'"]] / l +
    gv[["Genotipo x Anno x Localita'"]] / (a * l) + gv[["Errore"]] / (a * l * r)
  h2c <- gv[["Genotipo"]] / den
  vbar <- 2 * (den - gv[["Genotipo"]])
  dfge <- (g - 1) * (a * l - 1)
  s <- cb$stat
  conf(t, "combinata: media generale", s$Media, gm)
  conf(t, "combinata: ereditabilita' classica (su base media)", s$h2_classica, h2c, 2e-3)
  conf(t, "combinata: ereditabilita' H2 (Piepho-Moehring)", s$H2, h2c, 2e-3)
  conf(t, "combinata: LSD dei BLUE", s$LSD_BLUE, qt(1 - ALFA / 2, dfge) * sqrt(vbar), 2e-3)
  conf(t, "combinata: CV %", s$CV, 100 * sqrt(gv[["Errore"]]) / gm, 2e-3)
  mgen <- tapply(y, as.character(G), mean)
  conf(t, "combinata: BLUE di ogni genotipo (30 valori)", cb$blue[names(mgen)], mgen)
  conf(t, "combinata: BLUP di ogni genotipo (30 valori)", cb$blup[names(mgen)], gm + h2c * (mgen - gm), 2e-3)
  # the standard error of a BLUE (not of a difference) also contains the
  # variances of the random effects of the environment
  se_blue <- sqrt(vbar / 2 + gv[["Anno"]] / a + gv[["Localita'"]] / l +
                    gv[["Anno x Localita'"]] / (a * l) +
                    gv[["Ripetizione (entro prova)"]] / (a * l * r))
  conf(t, "combinata: errore standard dei BLUE", cb$se[names(mgen)], rep(se_blue, g), 2e-3)
  if (all(an >= 0)) {
    Fq <- MS[["G"]] / (MS[["GA"]] + MS[["GL"]] - MS[["GAL"]])
    conf(t, "combinata: p del genotipo (F contro l'interazione)", s$p_genotipo_BLUE,
         pf(Fq, g - 1, dfge, lower.tail = FALSE), 2e-3)
  }

  # ================= 3. correlations between environments ========================
  co <- res$correlazioni[[t]]
  bm <- cella[, colnames(co$rP)]
  rP <- cor(bm)
  hv <- ind$H2[match(colnames(bm), ind$Ambiente)]; hv[!is.finite(hv) | hv <= 0] <- NA
  rG <- rP / sqrt(outer(hv, hv)); rG[which(rG > 1)] <- 0.9999; rG[which(rG < -1)] <- -0.9999
  diag(rG) <- ifelse(is.na(hv), NA, 1)
  fuori <- upper.tri(rP)
  conf(t, "correlazioni fra ambienti: fenotipiche", co$rP[fuori], rP[fuori])
  conf(t, "correlazioni fra ambienti: genetiche", co$rG[fuori], rG[fuori], 1e-4)
  pp <- 2 * pt(abs(rP) * sqrt(g - 2) / sqrt(1 - rP^2), g - 2, lower.tail = FALSE)
  conf(t, "correlazioni fra ambienti: p delle fenotipiche", co$pP[fuori], pp[fuori], 1e-5)

  # ================= 4. stability ==================================================
  st <- res$stabilita[[t]]$tabella
  M <- cella[st$Genotipo, ]
  gi <- rowMeans(M); ej <- colMeans(M); I <- ej - mean(M)
  W <- rowSums((M - outer(gi, rep(1, ncol(M))) - outer(rep(1, nrow(M)), ej) + mean(M))^2)
  p <- nrow(M); q <- ncol(M)
  shu <- (p * (p - 1) * W - sum(W)) / ((p - 1) * (p - 2) * (q - 1))
  fw <- t(vapply(seq_len(p), function(i) {
    m <- lm(M[i, ] ~ I); c(b = unname(coef(m)[2]), s2d = sum(resid(m)^2) / (q - 2),
                             R2 = summary(m)$r.squared) }, numeric(3)))
  conf(t, "stabilita': ecovalenza di Wricke", st$Ecovalenza_W, W)
  conf(t, "stabilita': varianza di Shukla", st$Varianza_Shukla, shu)
  conf(t, "stabilita': coefficiente b di Finlay-Wilkinson (lm)", st$b_Finlay_Wilkinson, fw[, "b"])
  conf(t, "stabilita': deviazioni dalla regressione s2d (lm)", st$s2d, fw[, "s2d"])
  conf(t, "stabilita': R2 della regressione (lm)", st$R2, fw[, "R2"])

  # ================= 5. correlations between years and between locations ============
  for (per in c("Anno", "Loc")) {
    cg <- if (per == "Anno") res$corr_anni[[t]] else res$corr_loc[[t]]
    Fp <- if (per == "Anno") A else L; Fo <- if (per == "Anno") L else A
    liv <- levels(Fp)
    hg <- vapply(liv, function(v) {
      k <- Fp == v
      z <- anova_ge(y[k], droplevels(G[k]), droplevels(Fo[k]),
                    interaction(droplevels(Fo[k]), R[k], drop = TRUE))
      if (any(z$s2 < 0)) return(NA_real_)       # at the boundary: the formulas by hand do not hold
      z$s2[["G"]] / (z$s2[["G"]] + z$MS[["GE"]] / (z$r * z$e))
    }, numeric(1))
    bg <- tapply(y, list(as.character(G), as.character(Fp)), mean)[rownames(cg$blue), liv]
    et <- if (per == "Anno") "fra anni" else "fra localita'"
    conf(t, sprintf("correlazioni %s: BLUE di ogni gruppo", et), cg$blue[, liv], bg)
    ok <- !is.na(hg)
    if (any(ok)) conf(t, sprintf("correlazioni %s: H2 di ogni gruppo (ANOVA a mano)", et), cg$h2[liv][ok], hg[ok], 2e-3)
    if (any(!ok)) cat(sprintf("   %s, %s: %d gruppi con una stima al limite, H2 non confrontata a mano\n",
                              t, et, sum(!ok)))
    if (all(ok)) {
      rr <- cor(bg) / sqrt(outer(hg, hg)); rr[which(rr > 1)] <- 0.9999; rr[which(rr < -1)] <- -0.9999
      conf(t, sprintf("correlazioni %s: genetiche", et), cg$correlazioni$rG[upper.tri(rr)], rr[upper.tri(rr)], 2e-3)
    }
  }
}

# ================= 6. correlations between traits ===================================
cc <- res$cor_caratteri
if (!is.null(cc)) {
  s2g_a_mano <- function(v) {
    gm <- mean(v); yg <- m_di(v, G); yga <- m_di(v, G, A); ygl <- m_di(v, G, L); ygal <- m_di(v, G, A, L)
    ya <- m_di(v, A); yl <- m_di(v, L); yal <- m_di(v, A, L); yalr <- m_di(v, A, L, R)
    MSG <- sum((yg - gm)^2) / (g - 1); MSGA <- sum((yga - yg - ya + gm)^2) / ((g - 1) * (a - 1))
    MSGL <- sum((ygl - yg - yl + gm)^2) / ((g - 1) * (l - 1))
    MSGAL <- sum((ygal - yga - ygl - yal + yg + ya + yl - gm)^2) / ((g - 1) * (a - 1) * (l - 1))
    SSE <- sum((v - gm)^2) - sum((yg - gm)^2) - sum((ya - gm)^2) - sum((yl - gm)^2) -
      sum((yal - ya - yl + gm)^2) - sum((yalr - yal)^2) - sum((yga - yg - ya + gm)^2) -
      sum((ygl - yg - yl + gm)^2) - sum((ygal - yga - ygl - yal + yg + ya + yl - gm)^2)
    MSE <- SSE / (a * l * (g - 1) * (r - 1))
    c(s2g = (MSG - MSGA - MSGL + MSGAL) / (r * a * l),
      minimo = min((MSGA - MSGAL) / (r * l), (MSGL - MSGAL) / (r * a), (MSGAL - MSE) / r))
  }
  k <- length(TRATTI); rg <- matrix(NA_real_, k, k, dimnames = list(TRATTI, TRATTI)); limite <- rg
  for (i in seq_len(k - 1)) for (j in (i + 1):k) {
    v1 <- as.numeric(scale(d0[[TRATTI[i]]])); v2 <- as.numeric(scale(d0[[TRATTI[j]]]))
    s1 <- s2g_a_mano(v1); s2 <- s2g_a_mano(v2); s3 <- s2g_a_mano(v1 + v2)
    rg[i, j] <- ((s3[["s2g"]] - s1[["s2g"]] - s2[["s2g"]]) / 2) / sqrt(s1[["s2g"]] * s2[["s2g"]])
    limite[i, j] <- min(s1[["minimo"]], s2[["minimo"]], s3[["minimo"]], s1[["s2g"]], s2[["s2g"]])
  }
  rg[] <- pmax(-0.9999, pmin(0.9999, rg))     # with [] it stays a matrix
  su <- upper.tri(rg)
  pulite <- su & !is.na(limite) & limite >= 0
  if (any(pulite)) conf("(tutti)", sprintf("fra caratteri: genetiche, coppie senza stime al limite (%d su %d)",
                                           sum(pulite), sum(su)), cc$rG[pulite], rg[pulite], 5e-3)
  if (any(su & !pulite)) {
    cat("Correlazioni genetiche fra caratteri, coppie con una stima al limite (REML si ferma a zero,\n",
        "l'ANOVA a mano no: qui un piccolo scarto e' atteso):\n", sep = "")
    w <- which(su & !pulite, arr.ind = TRUE)
    print(data.frame(a = TRATTI[w[, 1]], b = TRATTI[w[, 2]], motore = round(cc$rG[su & !pulite], 4),
                     ANOVA_a_mano = round(rg[su & !pulite], 4)), row.names = FALSE)
    cat("\n")
  }
  bc <- sapply(TRATTI, function(t) tapply(as.numeric(d0[[t]]), as.character(G), mean))
  conf("(tutti)", "fra caratteri: fenotipiche (sui BLUE combinati)", cc$rP[su], cor(bc)[su])
}

tab <- do.call(rbind, righe)
tab$diff_max <- signif(tab$diff_max, 3); tab$diff_rel <- signif(tab$diff_rel, 3)
cat("=== Confronto motore del programma / ricalcolo indipendente ===\n")
print(tab, row.names = FALSE, right = FALSE)
cat(sprintf("\nControlli: %d   uguali: %d   diversi: %d   da guardare: %d\n", nrow(tab),
            sum(tab$Esito == "uguale"), sum(tab$Esito == "DIVERSO"), sum(tab$Esito == "DA GUARDARE")))
if (length(res$log)) { cat("\nNote del motore:\n"); cat(paste0("  ", res$log, "\n"), sep = "") }
note <- unique(unlist(lapply(res$combinata, function(x) x$stat$Note)))
note <- note[nzchar(note)]
if (length(note)) { cat("\nAvvisi dei modelli combinati:\n"); cat(paste0("  ", note, "\n"), sep = "") }
