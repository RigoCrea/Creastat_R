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
messaggio <- function(espr) tryCatch({ espr; "" }, error = function(e) conditionMessage(e))
zitto <- function(x) suppressMessages(suppressWarnings(x))

e <- new.env()
invisible(capture.output(suppressMessages(suppressWarnings(
  source(file.path(DIR, "CreaStat.R"), local = e)))))
tr <- e$tr

set.seed(1)
geni <- sprintf("G%02d", 1:12)
d <- expand.grid(Genotipo = geni, Rip = 1:3, stringsAsFactors = FALSE)
d$Resa <- 7 + rnorm(12, 0, .5)[match(d$Genotipo, geni)] + c(0, 1, -1)[d$Rip] + rnorm(36, 0, .3)
d$Block <- c(rep(1:3, each = 4), rep(1:3, 4), (rep(0:2, each = 4) + rep(0:3, 3)) %% 3 + 1)
campo <- d[order(d$Rip, d$Block, runif(36)), ]
singola <- function(x, ...) zitto(e$elaborazione_run(x, "Genotipo", e$ELAB_CODICE_DA_ID, "Resa", ...))
riga <- function(r, nome, col = "Resa_BLUE") as.numeric(r$blue_blup[[col]][r$blue_blup$ID == nome])
valori <- function(r, col) {
  v <- stats::setNames(as.numeric(r$blue_blup[[col]]), r$blue_blup$ID)
  v[!names(v) %in% c(tr("Media"), "LSD_5%", "CV_%")]
}
come_ambiente <- function(r, x, blocchi) {
  a <- zitto(e$pl_ambiente(data.frame(y = x$Resa, Entry = factor(x$Genotipo), RepU = factor(x$Rip),
                                      Block = factor(x$Block)), blocchi))
  uguale(valori(r, "Resa_BLUE")[names(a$blue)], a$blue) && uguale(valori(r, "Resa_BLUP")[names(a$blup)], a$blup) &&
    abs(riga(r, "LSD_5%") - a$stat$LSD_BLUE) < 6e-5 && abs(riga(r, "LSD_5%", "Resa_BLUP") - a$stat$LSD_BLUP) < 6e-5 &&
    abs(riga(r, "CV_%") - a$stat$CV) < 6e-3 && uguale(r$heritability$heritability, a$stat$H2)
}
r <- singola(campo, rep_col = "Rip")
prova("singola prova, 3 ripetizioni in ordine di campo: come l'analisi di un ambiente",
      come_ambiente(r, campo, FALSE) && !length(r$note))
prova("singola prova: media dei BLUP = media dei BLUE",
      uguale(riga(r, tr("Media"), "Resa_BLUP"), riga(r, tr("Media"))) && uguale(riga(r, tr("Media")), mean(d$Resa), 1e-4))
q <- singola(campo)
prova("ripetizione dall'ordine delle righe, file in ordine di campo: stessi numeri, con l'avviso",
      identical(q$blue_blup, r$blue_blup) && length(q$note) == 1L)
q <- singola(d[order(d$Genotipo, d$Rip), ])
prova("ripetizione dall'ordine delle righe, file ordinato per genotipo: stessi numeri",
      uguale(valori(q, "Resa_BLUE")[geni], valori(r, "Resa_BLUE")[geni]) && uguale(riga(q, "LSD_5%"), riga(r, "LSD_5%")))
q <- singola(campo, rep_col = "Rip", design = "Lattice", mapped_blocks = "Block")
prova("singola prova + Lattice, 3 ripetizioni: BLUP di tutti, come l'analisi di un ambiente",
      !anyNA(valori(q, "Resa_BLUP")) && come_ambiente(q, campo, TRUE))
f2 <- merge(d, data.frame(Dose = c("N0", "N1"), effetto = c(0, 2)))
f2$Resa <- f2$Resa + f2$effetto
em <- as.data.frame(emmeans(lm(Resa ~ Genotipo + factor(Rip) + Dose, f2), "Genotipo"))
q <- singola(f2, rep_col = "Rip", f2_col = "Dose")
prova("singola prova con il secondo fattore: BLUE = medie sui livelli del fattore",
      uguale(valori(q, "Resa_BLUE")[as.character(em$Genotipo)], em$emmean) &&
        uguale(riga(q, tr("Media")), mean(f2$Resa), 1e-4))
codici <- function(cod) {
  x <- d[d$Genotipo %in% geni[1:3], ]
  x$Codice <- cod[match(x$Genotipo, geni)]
  if (length(cod) == 1L) x$Codice <- paste0(match(x$Genotipo, geni) + 19, cod, x$Rip)
  zitto(e$elaborazione_run(x, "Genotipo", "Codice", "Resa", rep_col = "Rip"))$blue_blup[[1]][1:3]
}
prova("codice genotipo con il punto: A.12 e A.13 restano interi", identical(codici(c("A.12", "A.13", "B")), c("A.12", "A.13", "B")))
prova("codice genotipo per parcella: 20.1, 20.2, 20.3 -> 20", identical(codici("."), c("20", "21", "22")))
x <- d; x$Rip <- x$Genotipo; names(x)[1] <- "Nome"; x$Genotipo <- x$Nome
q <- singola(x, rep_col = "Rip")
prova("una ripetizione sola per genotipo: avviso, statistiche descrittive comunque",
      length(q$note) == 1L && !nrow(q$heritability) && nrow(q$descr) > 1L)
x <- d; x$Rip[c(2, 9)] <- NA
prova("righe senza ripetizione: escluse, con l'avviso",
      identical(singola(x, rep_col = "Rip")$note, sprintf(tr("%d righe senza la ripetizione: escluse dai calcoli."), 2L)))
prova("la stessa colonna scelta due volte: messaggio",
      grepl("Rip", messaggio(singola(d, rep_col = "Rip", f2_col = "Rip")), fixed = TRUE))
prova("colonna della ripetizione riconosciuta dal nome",
      e$elaborazione_rep_default(c("Genotipo", "Ripetizione")) == "Ripetizione" &&
        e$elaborazione_rep_default(c("Genotype", "Rep")) == "Rep" &&
        e$elaborazione_rep_default("Genotipo") == e$ELAB_REP_DA_RIGHE)

anova_di <- function(...) zitto(e$factor_run_df(...))
separa <- function(...) zitto(e$factor_mean_separation(...))
prob <- function(r, f) r$table$Prob[max(which(r$table$Source == f))]
g <- expand.grid(A = letters[1:6], R = 1:3)
g$y <- 10 + rep(c(0, .5, 1, 1.2, .2, .8), 3) + g$R * .5 + rnorm(18, 0, .8)
g$y[c(2, 9, 14, 17)] <- NA
m <- lm(y ~ factor(R) + A, g)
r <- anova_di(g, 7L, c(R = "R", A = "A"), "y", estimate_missing = TRUE)
prova("4 mancanti stimati su 18: F e Prob. come lm() sulle parcelle rilevate",
      uguale(prob(r, "A"), anova(m)["A", 5]) && uguale(r$ms_error, sigma(m)^2) && r$df_error == df.residual(m))
em <- emmeans(m, "A")
prova("medie con i valori stimati = medie corrette di emmeans", uguale(e$factor_means(r, "A")[[2]], as.data.frame(em)$emmean))
s <- separa(r, "A")
prova("separazione con i valori stimati: varianza media delle differenze come emmeans",
      uguale(s$statistics$MSerror * 2 / 3, mean(as.data.frame(pairs(em))$SE^2)))
g <- expand.grid(A = c("a1", "a2"), B = c("b1", "b2"), R = 1:4)
g$y <- 10 + 3 * (g$A == "a2" & g$B == "b2") + g$R * .3 + rnorm(16, 0, .2); g$y[4] <- NA
r <- anova_di(g, 8L, c(R = "R", A = "A", B = "B"), "y", estimate_missing = TRUE)
m <- lm(y ~ factor(R) + A * B, g)
prova("fattoriale con un mancante: stima e test con l'interazione",
      uguale(r$data$y[4], predict(m, g[4, ])) && uguale(prob(r, "A:B"), anova(m)["A:B", 5]))
livelli <- list(L = 1:3, R = 1:3, A = 1:3, B = 1:2, C = 1:2, D = 1:2)
uguali <- vapply(1:34, function(id) {
  ruoli <- e$factor_design_roles(id)
  x <- expand.grid(livelli[ruoli]); x$y <- rnorm(nrow(x))
  r <- anova_di(x, id, stats::setNames(ruoli, ruoli), "y")
  isTRUE(all.equal(r$table, e$.factor_table_stimati(r$data, r$osservati, r$termini)))
}, logical(1))
prova("34 disegni senza mancanti: la tabella strato per strato = quella di aov", all(uguali))
sp <- expand.grid(B = paste0("b", 1:4), A = paste0("a", 1:3), R = 1:4)
principale <- (sp$R - 1) * 3 + as.integer(sp$A)
sp$X <- 30 + rnorm(48, 0, 3) + 2 * as.integer(sp$A) + rnorm(12)[principale]
sp$y <- 5 + .4 * sp$X + rnorm(12, 0, .5)[principale] + rnorm(48, 0, .4)
ruoli <- c(R = "R", A = "A", B = "B")
x <- sp; x$y[x$A == "a2" & x$R == 3] <- NA
r <- anova_di(x, 9L, ruoli, "y", estimate_missing = TRUE)
pp <- aggregate(y ~ A + R, x, mean)
prova("split-plot, una parcella principale persa: A provato sulle altre",
      uguale(prob(r, "A"), anova(lm(y ~ factor(R) + A, pp))["A", 5]) && r$n_estimated == 4L)
x <- sp; x$y[x$R == 2] <- NA
prova("un blocco intero perso: non si stima, con il messaggio",
      nzchar(messaggio(anova_di(x, 9L, ruoli, "y", estimate_missing = TRUE))))

r <- anova_di(sp, 9L, ruoli, "y")
errore <- function(s, nome) uguale(s$statistics$MSerror, r$table$MS[r$table$Source == nome]) &&
  s$statistics$Df == r$table$DF[r$table$Source == nome]
prova("split-plot: A con l'errore delle parcelle principali, B con quello delle sotto-parcelle",
      errore(separa(r, "A", "Tukey"), "Error R:A") && errore(separa(r, "B", "Tukey"), "Error Within"))
strati <- vapply(list(list(2L, "A"), list(12L, "B"), list(13L, "B"), list(15L, "L"), list(20L, "A"), list(31L, "B"), list(8L, "A")),
                 function(k) {
  ruoli <- e$factor_design_roles(k[[1]])
  x <- expand.grid(livelli[ruoli]); x$y <- rnorm(nrow(x))
  e$.factor_errore(anova_di(x, k[[1]], stats::setNames(ruoli, ruoli), "y"), k[[2]])$strato
}, "")
prova("l'errore giusto negli altri disegni (split, sub-split, combinati, a strisce)",
      identical(strati, c("MP", "R:AB", "R:A:B", "L:R", "L:R:A", "R:B", "Within")))
x <- expand.grid(R = 1:5, A = 1:2, B = 1:2); x$y <- rnorm(20)
x$y[x$R > 1 & x$B == 1 + (x$R + x$A) %% 2] <- NA
r <- anova_di(x, 9L, ruoli, "y")
prova("nessun errore per le sotto-parcelle: messaggio, non il confronto con quello di A",
      nzchar(messaggio(separa(r, "B"))) && !nzchar(messaggio(separa(r, "A"))))
x <- expand.grid(A = letters[1:4], R = 1:4); x$X <- 20 + 4 * as.integer(x$A) + rnorm(16)
x$y <- 5 + .3 * x$X + rnorm(16, 0, .3)
r <- anova_di(x, 7L, c(R = "R", A = "A"), "y", covariate = "X")
em <- emmeans(lm(y ~ X + factor(R) + A, x), "A"); s <- separa(r, "A")
corrette <- e$factor_means(r, "A")[[tr("Media corretta")]]
prova("covariata: medie corrette e loro varianza come emmeans",
      uguale(corrette, as.data.frame(em)$emmean) && uguale(sort(s$groups[[2]]), sort(corrette)) &&
        uguale(s$statistics$MSerror * 2 / 4, mean(as.data.frame(pairs(em))$SE^2)))
z <- anova_di(rbind(x, data.frame(A = "z", R = NA, X = 20, y = 5)), 7L, c(R = "R", A = "A"), "y", covariate = "X")
prova("covariata, un livello del fattore senza parcelle: stessi gruppi",
      isTRUE(all.equal(separa(z, "A")$groups, s$groups)))
r <- anova_di(sp, 9L, ruoli, "y", covariate = "X")
pp <- aggregate(cbind(y, X) ~ A + R, sp, mean)
ea <- as.data.frame(emmeans(lm(y ~ factor(R) + X + A, pp), "A"))$emmean
eb <- as.data.frame(zitto(emmeans(lm(y ~ factor(R) * A + X + A * B, sp), "B")))$emmean
ma <- e$factor_means(r, "A")[[3]]; mb <- e$factor_means(r, "B")[[3]]
prova("covariata nello split-plot: la regressione dello strato di ogni fattore",
      uguale(ma - ma[1], ea - ea[1]) && uguale(mb - mb[1], eb - eb[1]))
x$X <- as.integer(x$A)
r <- anova_di(x, 7L, c(R = "R", A = "A"), "y", covariate = "X")
prova("covariata confusa con il fattore: messaggio al posto della separazione", nzchar(messaggio(separa(r, "A"))))

x <- data.frame(y = d$Resa, Entry = factor(d$Genotipo), RepU = factor(d$Rip))
p_di <- function(x) e$pl_ambiente(x)$stat[[tr("p_genotipo_BLUE")]]
prova("un ambiente bilanciato: il test del genotipo e' quello dell'ANOVA",
      uguale(p_di(x), anova(lm(y ~ Entry + RepU, x))["Entry", 5]))
x <- x[-c(3, 17, 30), ]
prova("un ambiente con parcelle perse: il genotipo aggiustato per la ripetizione",
      uguale(p_di(x), anova(lm(y ~ RepU, x), lm(y ~ RepU + Entry, x))[2, 6]))
x <- do.call(rbind, lapply(1:4, function(a)
  expand.grid(Entry = sprintf("G%02d", (4 * a - 3):(4 * a + 8)), Rep = 1:3, Anno = as.character(2021 + a),
              stringsAsFactors = FALSE)))
celle <- paste(x$Entry, x$Anno)
x$y <- 7 + 3 * as.integer(x$Anno) + rnorm(48, 0, .15)[match(celle, unique(celle))] + rnorm(nrow(x), 0, .3)
x$Loc <- "-"; x$Amb <- x$Anno; x$Block <- NA; x$RepU <- paste(x$Anno, x$Rep)
r <- zitto(e$pl_combinata(x, "Anno", c(Anno = TRUE)))
medie <- aggregate(y ~ Entry + Anno, x, mean)
giusto <- anova(lm(y ~ Anno, medie), lm(y ~ Anno + Entry, medie))
prova("anni fissi e genotipi che cambiano: il genotipo aggiustato per l'anno",
      uguale(r$stat[[tr("p_genotipo_BLUE")]], giusto[2, 6], 1e-3))
prova("gradi di liberta' della LSD: le combinazioni genotipo x anno che ci sono",
      giusto[2, 1] == 48 - 24 - 4 + 1 &&
        uguale(r$stat$LSD_BLUE, qt(.975, giusto[2, 1]) *
                 sqrt(mean(as.data.frame(pairs(emmeans(lm(y ~ Anno + Entry, medie), "Entry"), adjust = "none"))$SE^2)), 1e-3))

cat(sprintf("\n%d prove riuscite, %d non riuscite\n", riuscite, fallite))
if (fallite) quit(status = 1)
