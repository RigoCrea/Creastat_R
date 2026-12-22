# ---------------------------------------------------------------------------
#  R/anova_factor.R - Factorial and split-plot ANOVA (FACTOR page)
#  Analysis of variance for factorial and split-plot experiments.
#  The list includes 35 designs, each with its description and the roles of
#  the required variables; the number only serves to identify them.
# ---------------------------------------------------------------------------

# roles: R = Replication, A/B/C/D = factors, L = Location (environment)
FACTOR_DESIGNS <- local({
  d <- function(id, label, roles, model, strata = NA_character_, desc = "")
    data.frame(id = id, label = label, roles = paste(roles, collapse = ","),
               model = model, strata = strata, desc = desc,
               stringsAsFactors = FALSE)
  rbind(
    d(1,  "CRD 2 Factor (a)", c("R","A","B"), "y ~ A*B", NA,
      "Disegno completamente randomizzato a due fattori"),
    d(2,  "CRD 2 Factor (b)", c("R","A","B"), "y ~ A*B", "MP",
      "Completamente randomizzato per il fattore A, il fattore B e' split-plot su A"),
    d(3,  "CRD 3 Factor (a)", c("R","A","B","C"), "y ~ A*B*C", NA,
      "Disegno completamente randomizzato a tre fattori"),
    d(4,  "CRD 3 Factor (b)", c("R","A","B","C"), "y ~ A*B*C", "MP",
      "Completamente randomizzato per A, i fattori B e C sono split-plot su A"),
    d(5,  "CRD 3 Factor (c)", c("R","A","B","C"), "y ~ A*B*C", "MPAB",
      "Completamente randomizzato per A e B, il fattore C e' split-plot su A e B"),
    d(6,  "CRD 4 Factor", c("R","A","B","C","D"), "y ~ A*B*C*D", NA,
      "Disegno completamente randomizzato a quattro fattori"),
    d(7,  "RCBD 1 Factor", c("R","A"), "y ~ R + A", NA,
      "Blocchi randomizzati completi a un fattore"),
    d(8,  "RCBD 2 Factor (a)", c("R","A","B"), "y ~ R + A*B", NA,
      "Blocchi randomizzati completi a due fattori"),
    d(9,  "RCBD 2 Factor (b)", c("R","A","B"), "y ~ A*B", "R/A",
      "Blocchi randomizzati per il fattore A, con il fattore B split-plot su A"),
    d(10, "RCBD 3 Factor (a)", c("R","A","B","C"), "y ~ R + A*B*C", NA,
      "Blocchi randomizzati completi a tre fattori"),
    d(11, "RCBD 3 Factor (b)", c("R","A","B","C"), "y ~ A*B*C", "R/A",
      "Blocchi randomizzati per A, con i fattori B e C split-plot su A"),
    d(12, "RCBD 3 Factor (c)", c("R","A","B","C"), "y ~ A*B*C", "R/AB",
      "Blocchi randomizzati per A e B, con il fattore C split-plot su A e B"),
    d(13, "RCBD 3 Factor (d)", c("R","A","B","C"), "y ~ A*B*C", "R/A/B",
      "Blocchi randomizzati per A, B split-plot su A e C split-plot su B"),
    d(14, "RCBD 4 Factor", c("R","A","B","C","D"), "y ~ R + A*B*C*D", NA,
      "Blocchi randomizzati completi a quattro fattori"),
    d(15, "RCBD 1 Factor Combined (a)", c("L","R","A"), "y ~ A*L", "L/R",
      "Blocchi randomizzati a un fattore combinati su localita' (o su anni)"),
    d(16, "RCBD 1 Factor Combined (b)", c("L","R","A"), "y ~ A*L", "L/R",
      "Combinato su localita' e anni, con localita' nuove ogni anno"),
    d(17, "RCBD 1 Factor Combined (c)", c("L","R","A"), "y ~ A*L", "L/R",
      "Combinato su localita' e anni, stesse localita' ma randomizzate ogni anno"),
    d(18, "RCBD 1 Factor Combined (d)", c("L","R","A"), "y ~ A*L", "L/R",
      "Combinato su localita' e anni, stessa localita' e randomizzazione (colture poliennali)"),
    d(19, "RCBD 2 Factor Combined (a)", c("L","R","A","B"), "y ~ A*B*L", "L/R",
      "Blocchi randomizzati a due fattori combinati su localita' (o su anni)"),
    d(20, "RCBD 2 Factor Combined (b)", c("L","R","A","B"), "y ~ A*B*L", "L/R/A",
      "Due fattori con split-plot, combinato su localita'"),
    d(21, "RCBD 2 Factor Combined (c)", c("L","R","A","B"), "y ~ A*B*L", "L/R",
      "Combinato su localita' e anni, localita' nuova ogni anno"),
    d(22, "RCBD 2 Factor Combined (d)", c("L","R","A","B"), "y ~ A*B*L", "L/R",
      "Combinato su localita' e anni, stessa localita' ma randomizzata ogni anno"),
    d(23, "RCBD 2 Factor Combined (e)", c("L","R","A","B"), "y ~ A*B*L", "L/R",
      "Combinato su localita' e anni, stessa localita' e stessa randomizzazione"),
    d(24, "RCBD 2 Factor Combined (f)", c("L","R","A","B"), "y ~ A*B*L", "L/R/A",
      "Con split, combinato su localita' e anni, localita' nuova ogni anno"),
    d(25, "RCBD 2 Factor Combined (g)", c("L","R","A","B"), "y ~ A*B*L", "L/R/A",
      "Con split, combinato su localita' e anni, stessa localita' randomizzata ogni anno"),
    d(26, "RCBD 2 Factor Combined (h)", c("L","R","A","B"), "y ~ A*B*L", "L/R/A",
      "Con split, combinato su localita' e anni, stessa localita' e randomizzazione"),
    d(27, "RCBD 3 Factor Combined (a)", c("L","R","A","B","C"), "y ~ A*B*C*L", "L/R",
      "Tre fattori combinati su localita' e anni, localita' nuova ogni anno"),
    d(28, "RCBD 3 Factor Combined (b)", c("L","R","A","B","C"), "y ~ A*B*C*L", "L/R",
      "Tre fattori combinati su localita' e anni, stessa localita' randomizzata ogni anno"),
    d(29, "RCBD 4 Factor Combined (a)", c("L","R","A","B","C","D"), "y ~ A*B*C*D*L", "L/R",
      "Quattro fattori combinati su localita' e anni, localita' nuova ogni anno"),
    d(30, "RCBD 4 Factor Combined (b)", c("L","R","A","B","C","D"), "y ~ A*B*C*D*L", "L/R",
      "Quattro fattori combinati su localita' e anni, stessa localita' randomizzata ogni anno"),
    d(31, "RCBD 2 Factor Strip Plots", c("R","A","B"), "y ~ A*B", "STRIP2",
      "Due fattori a strisce incrociate (strip-plot): A orizzontale, B verticale"),
    d(32, "RCBD 3 Factor Strip Plots", c("R","A","B","C"), "y ~ A*B*C", "STRIP3",
      "Tre fattori a strisce: A orizzontale, B verticale, C sub-parcella"),
    d(33, "RCBD 4 Factor Split Plots (a)", c("R","A","B","C","D"), "y ~ A*B*C*D", "R/A",
      "Quattro fattori con B, C e D split-plot sul fattore A"),
    d(34, "RCBD 4 Factor Split Plots (b)", c("R","A","B","C","D"), "y ~ A*B*C*D", "R/A/B",
      "Quattro fattori con B split-plot su A e C, D split-plot su B"),
    d(35, "Other Type of Design", c("R","A"), "", NA,
      "Disegno non presente nel menu: specificare direttamente il modello")
  )
})

# What each design is for and when to use it: shown under the choice of the
# design and in the table of all the designs of the page.
FACTOR_USO <- c(
  "1" = "Per due fattori e la loro interazione su unita' omogenee che non serve raggruppare in blocchi: vasi in cella climatica, piastre, prove di germinazione. Tutte le combinazioni A x B sono assegnate a caso alle unita' e A, B e A x B si provano contro un unico errore.",
  "2" = "Parcelle suddivise senza blocchi: A e' applicato a unita' grandi (cella, vasca, contenitore) assegnate a caso, ognuna divisa in sotto-unita' che ricevono B. Si usa quando A non si puo' applicare a unita' piccole: A si prova contro l'errore delle unita' principali, B e A x B contro quello, piu' preciso, delle sotto-unita'.",
  "3" = "Come il disegno 1 con tre fattori: tutte le combinazioni A x B x C assegnate a caso a unita' omogenee, in laboratorio o in ambiente controllato, quando le combinazioni non sono troppe.",
  "4" = "Senza blocchi, A sulle unita' principali e le combinazioni B x C sulle sotto-unita': quando un solo fattore richiede unita' grandi (il regime termico di una cella, per esempio) e gli altri due si combinano dentro ognuna.",
  "5" = "Senza blocchi, le combinazioni A x B sulle unita' principali e C sulle sotto-unita': quando due fattori si applicano insieme a unita' grandi (temperatura e fotoperiodo di una cella) e il terzo, spesso la varieta', dentro ognuna.",
  "6" = "Fattoriale completo a quattro fattori senza blocchi, su unita' omogenee in ambiente controllato. Le combinazioni crescono in fretta: conviene solo con pochi livelli per fattore.",
  "7" = "La classica prova varietale in campo: ogni blocco (ripetizione) contiene tutte le tesi una volta, in ordine casuale, e i blocchi tolgono dall'errore le differenze del terreno. Per confrontare varieta', dosi o prodotti quando le tesi non sono cosi' tante da rendere il blocco disomogeneo.",
  "8" = "Fattoriale a due fattori in blocchi completi, tutte le combinazioni A x B sorteggiate in ogni blocco su parcelle uguali. Quando i due fattori si applicano facilmente alla stessa parcella (varieta' x densita' di semina, varieta' x dose di azoto) e interessano allo stesso modo A, B e l'interazione.",
  "9" = "Parcelle suddivise (split-plot) in blocchi: A sulle parcelle principali, B sulle sotto-parcelle sorteggiate dentro ognuna. Quando A richiede parcelle grandi o e' scomodo da cambiare (irrigazione, lavorazione, epoca di semina) e B si applica a parcelle piccole (varieta'); B e A x B sono stimati con piu' precisione di A. Va bene anche per le misure ripetute negli anni sulle stesse parcelle, con l'anno come fattore B (parcelle suddivise nel tempo).",
  "10" = "Fattoriale a tre fattori in blocchi completi, tutte le combinazioni su parcelle uguali. Adatto quando le combinazioni non sono troppe: con molte tesi il blocco diventa grande e poco omogeneo e conviene uno schema a parcelle suddivise.",
  "11" = "Split-plot in blocchi con A sulle parcelle principali e le combinazioni B x C sulle sotto-parcelle. Esempio: lavorazione del terreno sulle parcelle principali, varieta' x dose di azoto sulle sotto-parcelle.",
  "12" = "Split-plot in blocchi con le combinazioni A x B sulle parcelle principali e C sulle sotto-parcelle. Esempio: irrigazione x lavorazione sulle parcelle principali, varieta' sulle sotto-parcelle.",
  "13" = "Parcelle sub-suddivise (split-split-plot): A sulle parcelle principali, B sulle sotto-parcelle, C sulle sotto-sotto-parcelle. Per tre fattori che richiedono parcelle di dimensione decrescente (irrigazione, concimazione, varieta' o trattamento); la precisione cresce da A a C.",
  "14" = "Fattoriale a quattro fattori in blocchi completi; solo con pochi livelli per fattore, perche' ogni blocco contiene tutte le combinazioni.",
  "15" = "La stessa prova a blocchi a un fattore ripetuta in piu' localita' (o in piu' anni) e analizzata insieme: dice se le differenze fra le tesi si mantengono, con l'interazione tesi x localita'. I blocchi sono entro la localita'.",
  "16" = "Prova a un fattore su piu' anni con localita' nuove ogni anno (aziende che cambiano, per esempio). Il calcolo e' quello del disegno 15: ogni localita' compare in un anno solo.",
  "17" = "Prova a un fattore nelle stesse localita' ogni anno, randomizzata di nuovo ogni anno (colture annuali in campi sperimentali fissi). Il calcolo e' quello del disegno 15: la colonna della localita' deve distinguere localita' e anno (FI-2023, FI-2024...), altrimenti i blocchi dei due anni si confondono.",
  "18" = "Stessa localita' e stessa randomizzazione negli anni: colture poliennali (erba medica, prati, arboree) rilevate sulle stesse parcelle. Il calcolo e' quello del disegno 15, con la colonna della localita' che distingue gli anni; dato che gli anni cadono sulle stesse parcelle, e' spesso preferibile il disegno 9 con l'anno come fattore B.",
  "19" = "Fattoriale a due fattori in blocchi ripetuto in piu' localita' (o in piu' anni) e analizzato insieme, con le interazioni dei due fattori con la localita'.",
  "20" = "Split-plot (A sulle parcelle principali, B sulle sotto-parcelle) ripetuto in piu' localita' o anni e analizzato insieme.",
  "21" = "Come il disegno 19 su piu' anni, con localita' nuove ogni anno; il calcolo e' quello del 19.",
  "22" = "Come il disegno 19 nelle stesse localita' ogni anno, randomizzate di nuovo; il calcolo e' quello del 19, con la colonna della localita' che distingue localita' e anno.",
  "23" = "Come il disegno 19 nella stessa localita' con la stessa randomizzazione negli anni (colture poliennali); il calcolo e' quello del 19, con la colonna della localita' che distingue gli anni.",
  "24" = "Come il disegno 20 (split-plot) su piu' anni, con localita' nuove ogni anno; il calcolo e' quello del 20.",
  "25" = "Come il disegno 20 nelle stesse localita' ogni anno, randomizzate di nuovo; il calcolo e' quello del 20, con la colonna della localita' che distingue localita' e anno.",
  "26" = "Come il disegno 20 nella stessa localita' con la stessa randomizzazione negli anni (colture poliennali); il calcolo e' quello del 20, con la colonna della localita' che distingue gli anni.",
  "27" = "Fattoriale a tre fattori in blocchi su piu' localita' o anni, con localita' nuove ogni anno; la colonna della localita' ha un valore per ogni localita' e anno.",
  "28" = "Fattoriale a tre fattori in blocchi nelle stesse localita' ogni anno, randomizzate di nuovo; la colonna della localita' distingue localita' e anno.",
  "29" = "Fattoriale a quattro fattori in blocchi su piu' localita' o anni, con localita' nuove ogni anno.",
  "30" = "Fattoriale a quattro fattori in blocchi nelle stesse localita' ogni anno, randomizzate di nuovo; la colonna della localita' distingue localita' e anno.",
  "31" = "Parcelle a strisce (strip-plot): in ogni blocco i livelli di A sono strisce orizzontali e quelli di B strisce verticali che le incrociano. Quando tutti e due i fattori richiedono lavorazioni su strisce intere (lavorazione e concimazione, irrigazione e diserbo); l'interazione A x B e' la piu' precisa.",
  "32" = "Strisce incrociate di A e di B, con il fattore C nelle sotto-parcelle che nascono dagli incroci. Esempio: lavorazione (strisce orizzontali) x irrigazione (strisce verticali), con le varieta' dentro ogni incrocio.",
  "33" = "Split-plot a quattro fattori: A sulle parcelle principali, le combinazioni B x C x D sulle sotto-parcelle. Quando solo A richiede parcelle grandi.",
  "34" = "Split-split-plot a quattro fattori: A sulle parcelle principali, B sulle sotto-parcelle, le combinazioni C x D sulle sotto-sotto-parcelle.",
  "35" = "Per un disegno che non e' nell'elenco: si scrive direttamente il modello di R (per esempio y ~ R + A*B, anche con Error() per gli strati). Per chi conosce la sintassi dei modelli di R.")
FACTOR_DESIGNS$uso <- unname(FACTOR_USO[as.character(FACTOR_DESIGNS$id)])

# How to choose between the groups of designs: above the table of all the designs.
FACTOR_GUIDA <- c(
  "CRD (1-6): unita' omogenee senza blocchi, tipiche del laboratorio e dell'ambiente controllato.",
  "RCBD (7-14): prove in campo, con i blocchi che controllano le differenze del terreno.",
  "Combined (15-30): la stessa prova in piu' localita' o in piu' anni, analizzata insieme.",
  "Strip e Split (31-34): fattori che richiedono parcelle di dimensione diversa.",
  "Le lettere (a), (b)... distinguono come i fattori sono assegnati alle parcelle.")

FACTOR_ROLE_LABEL <- c(R = "Replicazione", A = "Fattore A", B = "Fattore B",
                       C = "Fattore C", D = "Fattore D", L = "Localita'")

factor_design_roles <- function(id)
  strsplit(FACTOR_DESIGNS$roles[FACTOR_DESIGNS$id == id], ",")[[1]]

# --- building the model -----------------------------------------------------

#' Builds the complete aov formula (with the Error term, if any) and the
#' auxiliary columns needed for the strata.
.factor_build <- function(design_id, dd, covariate = FALSE) {
  row <- FACTOR_DESIGNS[FACTOR_DESIGNS$id == design_id, ]
  model  <- row$model
  strata <- row$strata

  if (covariate) model <- paste("y ~ COV +", sub("^y ~ ", "", model))

  err <- NULL
  if (!is.na(strata)) {
    err <- switch(strata,
      "MP"     = { dd$MP <- interaction(dd$R, dd$A, drop = TRUE); "MP" },
      "MPAB"   = { dd$MP <- interaction(dd$R, dd$A, dd$B, drop = TRUE); "MP" },
      "R/A"    = "R/A",
      "R/AB"   = { dd$AB <- interaction(dd$A, dd$B, drop = TRUE); "R/AB" },
      "R/A/B"  = "R/A/B",
      "L/R"    = "L/R",
      "L/R/A"  = "L/R/A",
      "STRIP2" = "R + R:A + R:B",
      "STRIP3" = "R + R:A + R:B + R:A:B",
      NULL)
  }
  fml <- if (is.null(err)) model else paste0(model, " + Error(", err, ")")
  list(formula = stats::as.formula(fml), data = dd, has_error = !is.null(err),
       text = fml)
}

.factor_termini <- function(formula, dd) {
  variabili <- function(tt) unique(unlist(lapply(tt, function(t) all.vars(str2lang(t)))))
  tt <- stats::terms(formula, specials = "Error", data = dd)
  e  <- attr(tt, "specials")$Error
  strati <- if (length(e))
    attr(stats::terms(eval(call("~", attr(tt, "variables")[[e + 1L]][[2L]]))), "term.labels")
  fissi <- grep("^Error\\(", attr(tt, "term.labels"), value = TRUE, invert = TRUE)
  list(fissi = fissi, strati = as.character(strati), variabili = variabili(c(fissi, strati)))
}

.factor_matrice <- function(termini, dd)
  stats::model.matrix(stats::terms(stats::reformulate(if (length(termini)) termini else "1"),
                                   keep.order = TRUE), data = dd)

.factor_unita <- function(termine, dd)
  do.call(paste, c(lapply(dd[all.vars(str2lang(termine))], as.character), sep = "\r"))

.factor_strato <- function(strato, dd, osservati, termini) {
  tieni <- !is.na(dd$y)
  con_cov <- "COV" %in% termini$variabili
  if (con_cov) tieni <- tieni & !is.na(dd$COV)
  dd <- dd[tieni, , drop = FALSE]
  u <- if (strato == "Within") seq_len(nrow(dd)) else .factor_unita(strato, dd)
  g <- match(u, unique(u)); prima <- !duplicated(g)
  unita <- dd[prima, , drop = FALSE]
  unita$y <- as.vector(tapply(dd$y, g, mean))
  if (con_cov) unita$COV <- as.vector(tapply(dd$COV, g, mean))
  costanti <- function(tt) tt[vapply(tt, function(t) {
    k <- .factor_unita(t, dd)
    all(k == k[prima][g])
  }, logical(1))]
  list(unita = unita, osservate = as.vector(tapply(osservati[tieni], g, any)),
       parcelle = nrow(dd) / nrow(unita), covariata = intersect(termini$fissi, "COV"),
       sopra = setdiff(costanti(termini$strati), strato),
       dentro = costanti(setdiff(termini$fissi, "COV")))
}

.factor_minimi <- function(X, y) {
  q <- qr(X)
  r <- seq_len(q$rank)
  R <- qr.R(q)[r, r, drop = FALSE]
  servono <- q$pivot[r]; altre <- q$pivot[-r]
  lega <- if (length(altre)) backsolve(R, qr.R(q)[r, -r, drop = FALSE])
  list(colonne = servono, b = qr.coef(q, y)[servono], varianza = chol2inv(R),
       scarto = function(X0) {
         if (!length(altre)) return(matrix(0, nrow(X0), 1L))
         X0[, altre, drop = FALSE] - X0[, servono, drop = FALSE] %*% lega
       })
}

# --- estimation of missing values -------------------------------------------

#' Iterative estimation of the missing data ("missing plot technique"): the
#' missing values are replaced by the expected values of the additive model
#' until they stabilize.
factor_estimate_missing <- function(dd, termini) {
  impossibile <- function() stop(tr("I valori mancanti non si possono stimare: di una combinazione dei fattori, o di un blocco intero, non c'e' nessun dato. Togliere la spunta a Stima i valori mancanti."))
  y    <- dd$y
  usa  <- stats::complete.cases(dd[termini$variabili])
  oss  <- usa & !is.na(y)
  miss <- which(usa & is.na(y))
  if (!length(miss)) return(list(y = y, n_estimated = 0L))
  visti <- matrix(vapply(termini$strati, function(s) {
    u <- .factor_unita(s, dd)
    u[miss] %in% u[oss]
  }, logical(length(miss))), nrow = length(miss))
  blocchi <- vapply(termini$strati, function(s)
    !any(all.vars(str2lang(s)) %in% c("A", "B", "C", "D", "AB", "MP")), logical(1))
  if (!any(oss) || !all(visti[, blocchi])) impossibile()
  gruppo <- apply(visti, 1, function(v) paste(which(v), collapse = " "))
  for (g in unique(gruppo[order(-rowSums(visti))])) {
    i <- which(gruppo == g)
    X <- .factor_matrice(c(termini$fissi, termini$strati[visti[i[1], ]]), dd[usa, , drop = FALSE])
    noti <- !is.na(y[usa])
    m  <- .factor_minimi(X[noti, , drop = FALSE], y[usa][noti])
    X0 <- X[match(miss[i], which(usa)), , drop = FALSE]
    if (any(abs(m$scarto(X0)) > 1e-6)) impossibile()
    y[miss[i]] <- drop(X0[, m$colonne, drop = FALSE] %*% m$b)
  }
  list(y = y, n_estimated = length(miss))
}

# --- running the analysis ---------------------------------------------------

#' Runs the FACTOR ANOVA.
#'
#' @param obj data object
#' @param role_idx named integer: role -> index of the variable in the file
#' @param design_id number of the design (1-35)
#' @param response index of the response variable
#' @param covariate index of the covariate (or NULL)
#' @param custom_model formula for design 35 (e.g. "y ~ R + A*B")
#' @param estimate_missing replaces the missing data with the iterative estimate
factor_run <- function(obj, design_id, role_idx, response,
                             covariate = NULL, custom_model = NULL,
                             estimate_missing = FALSE) {
  roles <- factor_design_roles(design_id)
  if (!all(roles %in% names(role_idx)))
    stop(tr("Assegnare una variabile a ogni ruolo richiesto dal disegno."))
  role_idx  <- lapply(role_idx, as.integer)
  role_vars <- lapply(role_idx, function(i) obj$vars$name[i])
  response  <- as.integer(response)
  df <- obj$data
  dd <- data.frame(y = as.numeric(df[[response]]))
  for (r in roles) dd[[r]] <- factor(df[[role_idx[[r]]]])
  if (!is.null(covariate) && !is.na(covariate) && nzchar(as.character(covariate)))
    dd$COV <- as.numeric(df[[as.integer(covariate)]])

  keep <- stats::complete.cases(dd[, roles, drop = FALSE])
  dropped <- sum(!keep)
  dd <- dd[keep, , drop = FALSE]
  if (!nrow(dd)) stop(tr("Nessun caso utilizzabile dopo l'esclusione dei mancanti nei fattori."))

  if (design_id == 35) {
    if (is.null(custom_model) || !nzchar(custom_model))
      stop(tr("Per il disegno 35 occorre specificare il modello."))
    build <- list(formula = stats::as.formula(custom_model), data = dd,
                  has_error = grepl("Error\\(", custom_model), text = custom_model)
  } else {
    build <- .factor_build(design_id, dd, covariate = !is.null(dd$COV))
  }

  n_est <- 0L
  termini <- .factor_termini(build$formula, build$data)
  osservati <- !is.na(build$data$y)
  if (estimate_missing && !all(osservati)) {
    if (!identical(build$formula[[2L]], quote(y)))
      stop(tr("Per stimare i valori mancanti la risposta del modello deve essere y."))
    est <- factor_estimate_missing(build$data, termini)
    build$data$y <- est$y; n_est <- est$n_estimated
  }

  fit <- stats::aov(build$formula, data = build$data)
  tab <- if (n_est > 0L) .factor_table_stimati(build$data, osservati, termini) else .aov_to_table(fit)

  # "within" error = last residual term, used for CV and separation of means
  errows <- which(grepl("^Residuals", tab$Source) | grepl("^Error", tab$Source))
  ms_err <- if (length(errows)) tab$MS[tail(errows, 1)] else NA_real_
  df_err <- if (length(errows)) tab$DF[tail(errows, 1)] else NA_real_
  gm <- mean(build$data$y, na.rm = TRUE)

  list(design = FACTOR_DESIGNS[FACTOR_DESIGNS$id == design_id, ],
       formula_text = build$text, fit = fit, table = tab, data = build$data,
       termini = termini, osservati = osservati,
       roles = roles, role_vars = role_vars, response = obj$vars$name[response],
       grand_mean = gm, ms_error = ms_err, df_error = df_err,
       cv = 100 * sqrt(ms_err) / gm, n_estimated = n_est, n_dropped = dropped)
}

#' Runs FACTOR directly on a data.frame, giving the columns by name.
#' Used by the data analysis app, which works on CSV/Excel files.
#'
#' @param df data.frame of the data
#' @param design_id number of the design (1-35)
#' @param role_cols named character: role ("R","A","B","C","D","L") -> column name
#' @param response name of the response column
#' @param covariate name of the covariate column (or NULL/"")
factor_run_df <- function(df, design_id, role_cols, response,
                                covariate = NULL, custom_model = NULL,
                                estimate_missing = FALSE) {
  obj <- list(data = df,
              vars = data.frame(name = names(df), stringsAsFactors = FALSE))
  idx <- function(nm) {
    i <- match(nm, names(df))
    if (is.na(i)) stop(sprintf(tr("Colonna non trovata nel file: %s"), nm))
    i
  }
  factor_run(obj, design_id,
                   role_idx = lapply(role_cols, idx),
                   response = idx(response),
                   covariate = if (!is.null(covariate) && nzchar(covariate)) idx(covariate) else NULL,
                   custom_model = custom_model,
                   estimate_missing = estimate_missing)
}

#' Converts the aov output (also with Error strata) into a single table.
.aov_to_table <- function(fit) {
  s <- summary(fit)
  out <- NULL
  if (inherits(fit, "aovlist")) {
    for (nm in names(s)) {
      st <- s[[nm]]
      if (!length(st) || is.null(st[[1]])) next
      a <- st[[1]]
      lab <- sub("^Error: ", "", nm)
      src <- trimws(rownames(a))
      src[src == "Residuals"] <- paste0("Error ", lab)
      out <- rbind(out, data.frame(
        Source = src, DF = a[["Df"]], SS = a[["Sum Sq"]], MS = a[["Mean Sq"]],
        F = if ("F value" %in% names(a)) a[["F value"]] else NA_real_,
        Prob = if ("Pr(>F)" %in% names(a)) a[["Pr(>F)"]] else NA_real_,
        stringsAsFactors = FALSE))
    }
  } else {
    a <- s[[1]]
    out <- data.frame(
      Source = trimws(rownames(a)), DF = a[["Df"]], SS = a[["Sum Sq"]],
      MS = a[["Mean Sq"]],
      F = if ("F value" %in% names(a)) a[["F value"]] else NA_real_,
      Prob = if ("Pr(>F)" %in% names(a)) a[["Pr(>F)"]] else NA_real_,
      stringsAsFactors = FALSE)
  }
  rownames(out) <- NULL
  out
}

.factor_table_stimati <- function(dd, osservati, termini) {
  contiene <- function(t, v) all(all.vars(str2lang(v)) %in% all.vars(str2lang(t)))
  out <- NULL; fatti <- character(0)
  for (s in c(termini$strati, "Within")) {
    k  <- .factor_strato(s, dd, osservati, termini)
    du <- k$unita[k$osservate, , drop = FALSE]
    cov <- k$covariata; dentro <- k$dentro
    minimi <- function(...) {
      q <- qr(.factor_matrice(c(k$sopra, ...), du))
      list(gl = q$rank, ss = sum(qr.resid(q, du$y)^2) * k$parcelle)
    }
    pieno <- minimi(cov, dentro)
    # the degrees of freedom of the final error are reduced by the estimated values
    gl_err <- nrow(du) - pieno$gl
    ms_err <- if (gl_err > 0) pieno$ss / gl_err else NA_real_
    riga <- function(nome, senza, con) {
      gl <- con$gl - senza$gl
      if (gl < 1) return(NULL)
      ms <- (senza$ss - con$ss) / gl
      data.frame(Source = nome, DF = gl, SS = ms * gl, MS = ms, F = ms / ms_err,
                 Prob = stats::pf(ms / ms_err, gl, gl_err, lower.tail = FALSE),
                 stringsAsFactors = FALSE)
    }
    if (length(cov)) out <- rbind(out, riga("COV", minimi(), minimi(cov)))
    for (t in setdiff(dentro, fatti)) {
      altri <- dentro[!vapply(dentro, contiene, logical(1), v = t)]
      out <- rbind(out, riga(t, minimi(cov, altri), minimi(cov, altri, t)))
    }
    if (gl_err > 0)
      out <- rbind(out, data.frame(
        Source = if (length(termini$strati)) paste("Error", s) else "Residuals",
        DF = gl_err, SS = pieno$ss, MS = ms_err, F = NA_real_, Prob = NA_real_,
        stringsAsFactors = FALSE))
    fatti <- c(fatti, dentro)
  }
  rownames(out) <- NULL
  out
}

#' Formats the ANOVA table as a text report.
factor_report <- function(res) {
  tb <- res$table
  lines <- c(
    "",
    tr("        A N A L I S I   D E L L A   V A R I A N Z A"),
    "",
    paste0(tr("  Disegno  : "), res$design$label),
    paste0("             ", tr(res$design$desc)),
    paste0(tr("  Modello  : "), res$formula_text),
    paste0(tr("  Variabile: "), res$response),
    "",
    sprintf("  %-34s %5s %14s %14s %9s %8s",
            tr("Fonte di variazione"), tr("GL"), tr("Devianza"), tr("Varianza"), "F", "Prob."),
    paste0("  ", strrep("-", 88)))
  for (i in seq_len(nrow(tb))) {
    lines <- c(lines, sprintf("  %-34s %5d %14.4f %14.4f %9s %8s",
      substr(tb$Source[i], 1, 34), as.integer(tb$DF[i]), tb$SS[i], tb$MS[i],
      ifelse(is.na(tb$F[i]), "", formatC(tb$F[i], format = "f", digits = 4)),
      ifelse(is.na(tb$Prob[i]), "", formatC(tb$Prob[i], format = "f", digits = 4))))
  }
  lines <- c(lines, paste0("  ", strrep("-", 88)), "",
    sprintf(tr("  Media generale : %12.4f"), res$grand_mean),
    sprintf(tr("  Varianza errore: %12.4f   (GL = %d)"), res$ms_error, as.integer(res$df_error)),
    sprintf("  C.V.           : %12.2f %%", res$cv))
  if (res$n_estimated > 0)
    lines <- c(lines, sprintf(tr("  Valori mancanti stimati: %d (GL dell'errore ridotti di altrettanto)"),
                              res$n_estimated))
  if (res$n_dropped > 0)
    lines <- c(lines, sprintf(tr("  Casi esclusi per fattori mancanti: %d"), res$n_dropped))
  paste(lines, collapse = "\n")
}

.factor_errore <- function(res, role) {
  distinti <- function(v) length(unique(v))
  tb <- res$table
  i  <- match(if (length(res$termini$strati)) "Error Within" else "Residuals", tb$Source)
  strato <- "Within"
  for (s in res$termini$strati) {
    u <- .factor_unita(s, res$data)
    if (distinti(paste(u, res$data[[role]], sep = "\r")) > distinti(u)) next
    strato <- s
    i <- match(paste("Error", s), tb$Source)
    if (distinti(u) > distinti(res$data[[role]]) && !is.na(i)) break
    i <- NA
  }
  if (is.na(i))
    stop(tr("Le medie di questo fattore non si possono confrontare: le parcelle a cui e' assegnato non sono ripetute e manca il loro errore."))
  list(ms = tb$MS[i], gl = tb$DF[i], strato = strato)
}

.factor_corrette <- function(res, role, errore) {
  dd <- res$data
  if (!res$n_estimated)
    dd$y <- tryCatch(factor_estimate_missing(dd, res$termini)$y, error = function(e) dd$y)
  k <- .factor_strato(errore$strato, dd, res$osservati, res$termini)
  modello <- c(setdiff(k$sopra, k$dentro), k$covariata, k$dentro)
  alla_media <- k$unita
  if (!is.null(alla_media$COV)) alla_media$COV <- mean(alla_media$COV)
  X  <- .factor_matrice(modello, k$unita)
  X0 <- .factor_matrice(modello, alla_media)
  m  <- .factor_minimi(X[k$osservate, , drop = FALSE], k$unita$y[k$osservate])
  livello <- droplevels(k$unita[[role]])
  medie <- tapply(k$unita$y - drop((X - X0)[, m$colonne, drop = FALSE] %*% m$b), livello, mean)
  L <- rowsum(X0, livello) / as.vector(table(livello))
  if (any(abs(sweep(m$scarto(L), 2, m$scarto(L)[1, ])) > 1e-6))
    stop(tr("Le medie corrette non si possono stimare: il fattore si confonde con la covariata o con i blocchi."))
  V <- L[, m$colonne, drop = FALSE] %*% m$varianza %*% t(L[, m$colonne, drop = FALSE])
  vbar <- 2 * (mean(diag(V)) - mean(V[lower.tri(V)]))
  r <- tapply(!is.na(res$data$y), res$data[[role]], sum)
  list(medie = medie, ms = errore$ms / k$parcelle * vbar / 2 / mean(1 / r[which(r > 0)]))
}

#' Table of the means for a factor (or for the interaction of two factors).
factor_means <- function(res, role, role2 = NULL) {
  dd <- res$data
  if (is.null(role2) || !nzchar(role2)) {
    ag <- stats::aggregate(list(Media = dd$y), by = setNames(list(dd[[role]]),
          res$role_vars[[role]]), FUN = function(v) mean(v, na.rm = TRUE))
    n  <- stats::aggregate(list(N = dd$y), by = setNames(list(dd[[role]]),
          res$role_vars[[role]]), FUN = function(v) sum(!is.na(v)))
    if ("COV" %in% res$termini$variabili) {
      corrette <- tryCatch(.factor_corrette(res, role, .factor_errore(res, role))$medie,
                           error = function(e) NULL)
      ag[["Media corretta"]] <- as.vector(corrette[match(ag[[1]], names(corrette))])
    }
    tr_colonne(cbind(ag, N = n$N), c("Media", "Media corretta"))
  } else {
    tr_colonne(stats::aggregate(list(Media = dd$y),
      by = setNames(list(dd[[role]], dd[[role2]]),
                    c(res$role_vars[[role]], res$role_vars[[role2]])),
      FUN = function(v) mean(v, na.rm = TRUE)), "Media")
  }
}

#' Separation of means (LSD, Duncan, SNK, Tukey).
factor_mean_separation <- function(res, role, test = c("LSD", "Duncan", "SNK", "Tukey"),
                                  alpha = 0.05) {
  test <- match.arg(test)
  if (!requireNamespace("agricolae", quietly = TRUE))
    stop(tr("Il pacchetto 'agricolae' e' necessario per la separazione delle medie."))
  trt <- res$data[[role]]
  y   <- res$data$y
  err <- .factor_errore(res, role)
  ms  <- err$ms
  con_cov <- "COV" %in% res$termini$variabili
  if (con_cov || res$n_estimated) {
    corrette <- .factor_corrette(res, role, err)
    ms <- corrette$ms
    y  <- y - stats::ave(y, trt, FUN = function(v) mean(v, na.rm = TRUE)) +
      as.vector(corrette$medie[match(trt, names(corrette$medie))])
  }
  fn <- switch(test,
    LSD    = agricolae::LSD.test,
    Duncan = agricolae::duncan.test,
    SNK    = agricolae::SNK.test,
    Tukey  = agricolae::HSD.test)
  out <- fn(y, trt, DFerror = err$gl, MSerror = ms,
            alpha = alpha, group = TRUE, console = FALSE)
  gr <- out$groups
  gr <- tr_nomi(data.frame(Livello = rownames(gr), Media = gr[[1]],
                           Gruppo = gr[["groups"]], stringsAsFactors = FALSE))
  list(groups = gr, statistics = out$statistics, parameters = out$parameters,
       label = paste0(sprintf(tr("Test %s  alpha = %.2f  (MS errore = %.4f, GL = %d)"),
                              test, alpha, err$ms, as.integer(err$gl)),
                      if (con_cov) paste0("\n", tr("Medie corrette per la covariata"))))
}
