# ===========================================================================
#  R/analisi_pluriennale.R
#  Combined analysis of several trials: the same group of genotypes evaluated
#  in different years and, when given, in different locations.
#
#  The approach is that of META-R (CIMMYT, Alvarado et al.), whose models,
#  formulas and checks it takes up:
#    - analysis of each environment with the genotype fixed (BLUE) and
#      random (BLUP);
#    - heritability of each environment, used to discard the less
#      informative ones before the combined analysis;
#    - combined analysis with random genotype x environment interactions;
#    - genetic and phenotypic correlations between environments, with
#      dendrogram and biplot;
#    - genetic correlations between traits from the variance of the sum.
#  On the META-R example data the analysis of one environment reproduces its
#  values (BLUE, BLUP, variances, heritability, LSD, CV, p) up to the ninth
#  digit.
#
#  Compared with META-R, to get reliable results also with unbalanced data
#  (genotypes entering and leaving over the years, lost plots):
#    - the replicates are always nested in the trial and in the environment,
#      so replicate 1 of one year is not confused with replicate 1 of
#      another, even when all the environments are in the same file;
#    - besides the classical heritability, the generalized one of Piepho and
#      Moehring (2007) is computed, H2 = s2G / (s2G + v/2), where v is the
#      mean variance of the differences between BLUEs: with balanced data it
#      coincides with the classical one, with unbalanced data or incomplete
#      blocks it is the right one, and it is the one used for the threshold
#      and for the genetic correlations;
#    - with years and locations together the model separates the genotype x
#      year interaction (not repeatable) from the genotype x location one
#      (exploitable) and from the third-order one; if the locations are not
#      repeated over the years the model switches by itself to the
#      hierarchical form, where those interactions cannot be separated;
#    - the traits are compared only on the rows where both are present;
#    - the stability indices are added (Wricke's ecovalence, Shukla's
#      variance, Finlay and Wilkinson regression).
#
#  Since 09/12/2026, as in META-R (compared on the same data: equal):
#    - the LSD of the BLUPs also in the combined analysis;
#    - the tables of the combined analysis of each year and each location
#      (META-R's "Combined by Management"), previously computed only for the
#      correlations between years and between locations;
#    - the correlations between traits also within each environment, with
#      the genetic covariances;
#    - the principal components of the genetic correlation matrices, and the
#      correlation charts in PDF (R/modulo_pluriennale.R).
#
#  Covariates, as in META-R: one or more columns measured on the plots (plant
#  stand, heading date...) enter all the models of the traits to be adjusted
#  as a linear fixed effect, centred and scaled. The BLUEs are the means
#  adjusted to the mean value of the covariate; for each covariate the
#  regression coefficient and its test are reported in the model with the
#  genotype fixed and in the one with the genotype random.
#
#  The engine is generic in the environmental factors: it receives "Anno", or
#  "Anno" and "Loc", and builds the model with those that really vary in the
#  data.
# ===========================================================================

PL_ETICHETTA <- c(Anno = "Anno", Loc = "Localita'", Amb = "Ambiente")

.pl_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

.pl_chr <- function(x) {
  x <- trimws(as.character(x))
  x[!nzchar(x)] <- NA_character_
  x
}

# ---------------------------------------------------------------------------
#  Data preparation
# ---------------------------------------------------------------------------

#' Puts the trials together in a single long table.
#'
#' @param prove list of trials, each one list(id, nome, d, anno, loc): d is
#'   the data.frame of the data, anno and loc the values assigned to the trial
#' @param col_gen,col_rep columns of the genotype and of the replicate
#' @param tratti traits to analyse
#' @param col_blocco column of the incomplete block (NULL if RCBD)
#' @param col_anno,col_loc columns of the file with year and location; NULL to
#'   use the value assigned to each trial
#' @param usa_loc whether to take the location into account
#' @param covariate covariate columns (NULL if none): in the table they become
#'   the columns COVARIATA_1, COVARIATA_2... (see pl_covariate)
#' @return data.frame with Prova, Anno, Loc, Amb, Entry, Rep, RepU, Block, the
#'   traits and the covariates
pl_prepara <- function(prove, col_gen, col_rep, tratti, col_blocco = NULL,
                       col_anno = NULL, col_loc = NULL, usa_loc = FALSE,
                       covariate = NULL) {
  if (!length(prove)) stop(tr("Nessuna prova da analizzare."))
  if (!length(tratti)) stop(tr("Selezionare almeno un carattere."))
  pezzi <- lapply(prove, function(p) {
    d <- p$d
    servono <- c(col_gen, col_rep, tratti, col_blocco, col_anno,
                 if (usa_loc) col_loc, covariate)
    manca <- setdiff(servono, names(d))
    if (length(manca))
      stop(sprintf(tr("Nella prova %s manca la colonna: %s"), p$nome,
                   paste(manca, collapse = ", ")))
    anno <- if (is.null(col_anno)) rep(p$anno %||% NA, nrow(d)) else d[[col_anno]]
    loc  <- if (!usa_loc) rep("-", nrow(d))
            else if (is.null(col_loc)) rep(p$loc %||% NA, nrow(d)) else d[[col_loc]]
    out <- data.frame(
      Prova = p$nome, Anno = .pl_chr(anno), Loc = .pl_chr(loc),
      Entry = .pl_chr(d[[col_gen]]), Rep = .pl_chr(d[[col_rep]]),
      stringsAsFactors = FALSE)
    out$Block <- if (is.null(col_blocco)) NA_character_ else .pl_chr(d[[col_blocco]])
    for (t in tratti) out[[t]] <- .pl_num(d[[t]])
    cv <- pl_covariate(covariate)
    for (i in seq_along(cv)) out[[cv[[i]]]] <- .pl_num(d[[names(cv)[i]]])
    out
  })
  d <- do.call(rbind, pezzi)
  senza <- unique(d$Prova[is.na(d$Anno)])
  if (length(senza))
    stop(sprintf(tr("Manca l'anno per: %s"), paste(senza, collapse = ", ")))
  if (usa_loc) {
    senza <- unique(d$Prova[is.na(d$Loc)])
    if (length(senza))
      stop(sprintf(tr("Manca la localita' per: %s"), paste(senza, collapse = ", ")))
  }
  d <- d[!is.na(d$Entry) & !is.na(d$Rep), , drop = FALSE]
  if (!nrow(d)) stop(tr("Nessuna riga con genotipo e ripetizione compilati."))
  d$Amb  <- if (usa_loc) paste(d$Anno, d$Loc, sep = " - ") else d$Anno
  # The replicate is nested in the trial and in the environment: the "1"s of
  # different trials are different plots, and so are the "1"s of different
  # years or locations when a single file contains several environments (year
  # and location read from its columns). Until 10/11/2026 only the trial
  # counted: with a single file the combined analysis saw the same two or
  # three replicates in all the environments, and the block effect of each
  # environment ended up in the error.
  d$RepU <- paste(d$Prova, d$Amb, paste0("R", d$Rep), sep = " / ")
  rownames(d) <- NULL
  d
}

#' Overview of the trials: for each environment how many trials, genotypes and plots.
pl_quadro <- function(d) {
  s <- split(d, d$Amb)
  tr_nomi(data.frame(
    Ambiente = names(s),
    Anno = vapply(s, function(x) x$Anno[1], character(1)),
    Localita = vapply(s, function(x) x$Loc[1], character(1)),
    Prove = vapply(s, function(x) paste(unique(x$Prova), collapse = ", "), character(1)),
    Genotipi = vapply(s, function(x) length(unique(x$Entry)), integer(1)),
    Ripetizioni = vapply(s, function(x) length(unique(x$RepU)), integer(1)),
    Parcelle = vapply(s, nrow, integer(1)),
    row.names = NULL, stringsAsFactors = FALSE))
}

#' Genotypes in common between each pair of environments.
pl_comuni <- function(d, per = "Amb") {
  g <- split(d$Entry, d[[per]])
  g <- lapply(g, unique)
  n <- length(g)
  m <- matrix(0L, n, n, dimnames = list(names(g), names(g)))
  for (i in seq_len(n)) for (j in seq_len(n))
    m[i, j] <- length(intersect(g[[i]], g[[j]]))
  m
}

# ---------------------------------------------------------------------------
#  Checks on the data of an environment (checa_datos in META-R)
# ---------------------------------------------------------------------------

pl_controlla <- function(x) {
  y <- x$y
  if (all(is.na(y))) return(tr("nessun dato"))
  x <- x[!is.na(y), , drop = FALSE]
  nrep <- length(unique(x$RepU))
  if (nrep < 2L) return(tr("una sola ripetizione"))
  if (length(unique(x$Entry)) < 3L) return(tr("meno di tre genotipi"))
  if (stats::var(x$y) == 0) return(tr("nessuna variabilita'"))
  # identical replicates: usually a column copied by mistake
  # (with the checks repeated in the same replicate the first plot is kept:
  # that is enough for this check)
  w <- tryCatch(suppressWarnings(stats::reshape(
                  x[!duplicated(x[, c("Entry", "RepU")]), c("Entry", "RepU", "y")],
                  idvar = "Entry", timevar = "RepU", direction = "wide")),
                error = function(e) NULL)
  if (!is.null(w) && ncol(w) > 2L) {
    r <- suppressWarnings(stats::cor(w[, -1, drop = FALSE],
                                     use = "pairwise.complete.obs"))
    r <- r[lower.tri(r)]
    if (any(!is.na(r) & abs(r - 1) < 1e-12)) return(tr("ripetizioni identiche"))
  }
  sd_rep <- tapply(x$y, x$RepU, stats::sd)
  if (sum(!is.na(sd_rep) & sd_rep == 0) > 1L)
    return(tr("nessuna variabilita' dentro le ripetizioni"))
  ""
}

# ---------------------------------------------------------------------------
#  Common tools
# ---------------------------------------------------------------------------

#' Fits a mixed model, collecting convergence and singularity warnings.
#'
#' With factors that have few levels (three years, three locations) the
#' likelihood is almost flat with respect to their variances and the
#' optimizer may stop a little before the maximum: lme4 reports it with a
#' convergence warning. In that case the estimation restarts from the point
#' reached, with a second optimizer; the result is kept if it does not worsen
#' the REML criterion, and the warning stays only if it is still there.
.pl_lmer <- function(f, data) {
  avvisi <- character(0)
  adatta <- function(...) withCallingHandlers(
    suppressMessages(lme4::lmer(f, data = data, REML = TRUE, ...)),
    warning = function(w) {
      avvisi <<- c(avvisi, conditionMessage(w)); invokeRestart("muffleWarning")
    })
  m <- adatta()
  if (any(grepl("converge", avvisi, ignore.case = TRUE))) {
    primi <- avvisi; avvisi <- character(0)
    m2 <- tryCatch(
      adatta(start = lme4::getME(m, "theta"),
             control = lme4::lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))),
      error = function(e) NULL)
    if (!is.null(m2) && lme4::REMLcrit(m2) <= lme4::REMLcrit(m) + 1e-8) m <- m2
    else avvisi <- primi
  }
  attr(m, "avvisi") <- unique(avvisi)
  m
}

#' BLUE of each genotype and mean variance of the differences between BLUEs.
.pl_blue <- function(fm) {
  em <- suppressMessages(emmeans::emmeans(fm, "Entry", lmer.df = "asymptotic", rg.limit = 1e5))
  s  <- summary(em)
  V  <- stats::vcov(em)
  k  <- nrow(V)
  dv <- diag(V)
  vbar <- if (k > 1L) (sum(outer(dv, dv, "+")) - 2 * sum(V)) / (k * (k - 1L)) else NA_real_
  list(blue = stats::setNames(s$emmean, as.character(s$Entry)),
       se = stats::setNames(s$SE, as.character(s$Entry)),
       vbar = vbar)
}

.pl_vc <- function(m, termine) {
  vc <- lme4::VarCorr(m)
  if (termine %in% names(vc)) as.numeric(vc[[termine]][1]) else NA_real_
}

#' Likelihood ratio test (REML, same fixed effects) for a random term, like
#' the rand() function used by META-R.
.pl_lrt <- function(m, m0) {
  l1 <- as.numeric(stats::logLik(m, REML = TRUE))
  l0 <- as.numeric(stats::logLik(m0, REML = TRUE))
  stat <- max(0, 2 * (l1 - l0))
  stats::pchisq(stat, 1, lower.tail = FALSE)
}

.pl_media_rep <- function(x) {
  # number of replicates per genotype, as a harmonic mean: with balanced data
  # it is the number of replicates
  n <- table(x$Entry)
  n <- n[n > 0]
  length(n) / sum(1 / as.numeric(n))
}

# ---------------------------------------------------------------------------
#  Covariates
# ---------------------------------------------------------------------------
#  In the prepared data the covariates are in the columns COVARIATA_1,
#  COVARIATA_2...: a name that cannot be confused with the traits. The
#  functions receive the vector of the columns with the name of the file
#  column as name, c("Investimento" = "COVARIATA_1"), the one from
#  pl_covariate.

#' The internal covariate columns, with the name of the file column.
pl_covariate <- function(nomi) {
  if (!length(nomi)) return(NULL)
  stats::setNames(paste0("COVARIATA_", seq_along(nomi)), nomi)
}

#' The plots without the value of a covariate stay out of the analysis of
#' the trait (the trait becomes missing).
.pl_cov_prepara <- function(x, cov) {
  note <- character(0)
  if (length(cov)) {
    senza <- !is.na(x$y) & !stats::complete.cases(x[, unname(cov), drop = FALSE])
    if (any(senza)) {
      note <- sprintf(tr("%d parcelle senza il valore della covariata: escluse"), sum(senza))
      x$y[senza] <- NA
    }
  }
  list(x = x, note = note)
}

#' Centres and scales the covariates on the rows of the model, as META-R
#' does: the estimates do not change and the mixed model converges better. A
#' constant covariate does not enter the model. Also returns the standard
#' deviations, to report the coefficient in the units of the covariate.
.pl_cov_scala <- function(x, cov) {
  note <- character(0); sd <- numeric(0)
  tieni <- logical(length(cov))
  for (i in seq_along(cov)) {
    k <- cov[[i]]
    s <- stats::sd(x[[k]])
    if (is.finite(s) && s > 0) {
      x[[k]] <- (x[[k]] - mean(x[[k]])) / s
      sd[[k]] <- s
      tieni[i] <- TRUE
    } else {
      note <- c(note, sprintf(tr("covariata %s costante: non usata"), names(cov)[i]))
    }
  }
  list(x = x, cov = cov[tieni], sd = sd, note = note)
}

#' The covariate terms to add to the formula.
.pl_cov_termini <- function(cov)
  if (length(cov)) paste("+", paste(unname(cov), collapse = " + ")) else ""

#' The covariates that the model cannot estimate because they are confounded
#' with the other fixed effects (for example measured once per genotype).
.pl_cov_alias <- function(m, cov) {
  if (!length(cov)) return(cov)
  b <- if (inherits(m, "merMod")) lme4::fixef(m) else stats::coef(m)
  cov[!(unname(cov) %in% names(b)) | is.na(b[unname(cov)])]
}

#' Regression coefficient of each covariate (in its units) and t test with
#' gdl degrees of freedom (equivalent to the F test with 1 and gdl degrees of
#' freedom of the covariate adjusted for all the other fixed effects).
.pl_cov_test <- function(m, cov, sd, gdl) {
  if (!length(cov)) return(NULL)
  cf <- stats::coef(summary(m))
  t(vapply(unname(cov), function(k) {
    if (!k %in% rownames(cf)) return(c(b = NA_real_, p = NA_real_))
    tv <- cf[k, "t value"]
    c(b = cf[k, "Estimate"] / sd[[k]],
      p = 2 * stats::pt(abs(tv), gdl, lower.tail = FALSE))
  }, numeric(2)))
}

#' The covariate columns in the statistics: coefficient b and p value in the
#' model with the genotype fixed (BLUE) and random (BLUP). A covariate not
#' used in an environment has empty columns.
.pl_cov_colonne <- function(cov, tf, tb) {
  out <- list()
  val <- function(t, k, col) if (!is.null(t) && k %in% rownames(t)) t[k, col] else NA_real_
  for (i in seq_along(cov)) {
    k <- cov[[i]]; nm <- names(cov)[i]
    out[[paste0("b_", nm)]] <- val(tf, k, "b")
    out[[paste0("p_", nm, "_BLUE")]] <- val(tf, k, "p")
    out[[paste0("p_", nm, "_BLUP")]] <- val(tb, k, "p")
  }
  as.data.frame(out, check.names = FALSE, stringsAsFactors = FALSE)
}

#' Adds columns to a table after the one named `dopo` (at the end if it is
#' not there).
.pl_inserisci_dopo <- function(df, dopo, nuove) {
  if (is.null(nuove) || !ncol(nuove)) return(df)
  k <- match(dopo, names(df))
  if (is.na(k)) k <- ncol(df)
  resto <- setdiff(seq_len(ncol(df)), seq_len(k))
  cbind(df[, seq_len(k), drop = FALSE], nuove, df[, resto, drop = FALSE])
}

#' Wald F of the genotype effect, adjusted for all the other fixed effects
#' (covariates included): the test of the differences between the adjusted
#' means. In the linear model it coincides with the classical F test of the
#' analysis of covariance.
.pl_f_entry <- function(fm) {
  b <- if (inherits(fm, "merMod")) lme4::fixef(fm) else stats::coef(fm)
  k <- grep("^Entry", names(b))
  k <- k[is.finite(b[k])]
  if (!length(k)) return(NA_real_)
  V <- as.matrix(stats::vcov(fm))[names(b)[k], names(b)[k], drop = FALSE]
  as.numeric(crossprod(b[k], solve(V, b[k]))) / length(k)
}

#' Error degrees of freedom of the combined analysis with covariates: those
#' of the linear model with all the fixed terms (the error of the classical
#' combined analysis of variance), minus one per covariate.
.pl_gdl_errore <- function(x, st, blocchi, cov) {
  termini <- c("Entry", st$env_fix, st$env_rnd, "RepU", if (blocchi) "RB",
               st$gxe, unname(cov))
  f <- stats::as.formula(paste("y ~", paste(termini, collapse = " + ")))
  stats::df.residual(stats::lm(f, data = x))
}

# ---------------------------------------------------------------------------
#  Analysis of one environment
# ---------------------------------------------------------------------------

#' @param x rows of one environment, with Entry, RepU, Block and y
#' @param blocchi TRUE if the design has incomplete blocks (Block)
#' @param cov covariates used to adjust the trait (see pl_covariate)
pl_ambiente <- function(x, blocchi = FALSE, alfa = 0.05, cov = NULL) {
  vuoto <- list(stat = NULL, blue = NULL, blup = NULL, se = NULL)
  cov_tutte <- cov
  pc <- .pl_cov_prepara(x, cov); x <- pc$x; note <- pc$note
  motivo <- pl_controlla(x)
  if (nzchar(motivo)) return(c(vuoto, motivo = motivo))
  x <- droplevels(x[!is.na(x$y), , drop = FALSE])
  x$Entry <- factor(x$Entry); x$RepU <- factor(x$RepU)
  blocchi <- blocchi && any(!is.na(x$Block)) && length(unique(x$Block)) > 1L
  if (blocchi) {
    x$Block <- factor(x$Block)
    x$RB <- factor(paste(x$RepU, x$Block))
  }
  ng <- nlevels(x$Entry)
  out <- tryCatch({
    sc <- .pl_cov_scala(x, cov); x <- sc$x; cov <- sc$cov; note <- c(note, sc$note)
    # --- genotype fixed: BLUE -------------------------------------------
    # a covariate confounded with genotype and replicate (measured once per
    # genotype, for example) cannot be estimated: it is removed and the model
    # is fitted again
    repeat {
      cv <- .pl_cov_termini(cov)
      f_fm <- if (blocchi) stats::as.formula(paste("y ~ Entry + RepU", cv, "+ (1 | RB)"))
              else stats::as.formula(paste("y ~ Entry + RepU", cv))
      fm <- if (blocchi) .pl_lmer(f_fm, x) else stats::lm(f_fm, data = x)
      al <- .pl_cov_alias(fm, cov)
      if (!length(al)) break
      note <- c(note, sprintf(tr("covariata %s confusa con genotipo e ripetizione: non usata"),
                              names(al)))
      cov <- cov[!cov %in% al]
    }
    if (blocchi) {
      lm0 <- stats::lm(stats::as.formula(paste("y ~ Entry + RepU + RB", cv)), data = x)
      mse <- stats::sigma(fm)^2
      dfe <- stats::df.residual(lm0)
      # with covariates the genotype test is the one of the adjusted means
      fv  <- tryCatch(.pl_f_entry(fm), error = function(e) NA_real_)
      pfix <- stats::pf(fv, ng - 1L, dfe, lower.tail = FALSE)
    } else {
      mse <- summary(fm)$sigma^2
      dfe <- stats::df.residual(fm)
      fv  <- tryCatch(.pl_f_entry(fm), error = function(e) NA_real_)
      pfix <- stats::pf(fv, ng - 1L, dfe, lower.tail = FALSE)
    }
    b <- .pl_blue(fm)
    # --- genotype random: BLUP ------------------------------------------
    if (blocchi) {
      rm  <- .pl_lmer(stats::as.formula(paste("y ~ RepU", cv, "+ (1 | Entry) + (1 | RB)")), x)
      rm0 <- .pl_lmer(stats::as.formula(paste("y ~ RepU", cv, "+ (1 | RB)")), x)
    } else {
      rm  <- .pl_lmer(stats::as.formula(paste("y ~ RepU", cv, "+ (1 | Entry)")), x)
      rm0 <- stats::lm(stats::as.formula(paste("y ~ RepU", cv)), data = x)
    }
    s2g <- .pl_vc(rm, "Entry")
    s2e <- stats::sigma(rm)^2
    re  <- lme4::ranef(rm, condVar = TRUE)$Entry
    media <- mean(b$blue)
    blup <- stats::setNames(media + re[, 1], rownames(re))
    pv  <- as.vector(attr(re, "postVar"))
    sed_blup <- if (length(pv) > 1L)
      mean(sqrt(outer(pv, pv, "+")[lower.tri(diag(length(pv)))])) else NA_real_
    r   <- .pl_media_rep(x)
    nr  <- length(unique(x$RepU))
    tq  <- stats::qt(1 - alfa / 2, dfe)
    h2  <- s2g / (s2g + s2e / r)
    H2  <- if (is.finite(b$vbar)) s2g / (s2g + b$vbar / 2) else NA_real_
    avv <- unique(c(attr(rm, "avvisi"), if (blocchi) attr(fm, "avvisi")))
    stat <- tr_nomi(data.frame(
      Genotipi = ng, Ripetizioni = nr, Parcelle = nrow(x),
      Media = media, Var_genetica = s2g, Var_errore = s2e,
      MSE_BLUE = mse, GdL_errore = dfe,
      H2 = H2, h2_classica = h2,
      LSD_BLUE = tq * sqrt(b$vbar), LSD_BLUP = tq * sed_blup,
      CV = 100 * sqrt(mse) / abs(media),
      p_genotipo_BLUE = pfix, p_genotipo_BLUP = .pl_lrt(rm, rm0),
      Note = paste(c(note, avv), collapse = "; "),
      stringsAsFactors = FALSE))
    if (length(cov_tutte))
      stat <- .pl_inserisci_dopo(stat, tr("p_genotipo_BLUP"), .pl_cov_colonne(
        cov_tutte, .pl_cov_test(fm, cov, sc$sd, dfe), .pl_cov_test(rm, cov, sc$sd, dfe)))
    list(stat = stat, blue = b$blue, se = b$se, blup = blup, motivo = "")
  }, error = function(e) c(vuoto, motivo = paste(tr("errore:"), conditionMessage(e))))
  out
}

# ---------------------------------------------------------------------------
#  Combined analysis
# ---------------------------------------------------------------------------

#' Structure of the combined model: which environmental factors vary, whether
#' year and location are crossed or hierarchical, and the corresponding terms.
#'
#' @param fissi named logical, e.g. c(Anno = FALSE, Loc = TRUE)
pl_struttura <- function(x, fattori, fissi) {
  var <- fattori[vapply(fattori, function(f) length(unique(x[[f]])) > 1L, logical(1))]
  # a factor not named among the fixed ones is random
  fis <- function(f) isTRUE(unname(fissi[f]))
  env_fix <- character(0); env_rnd <- character(0); gxe <- character(0)
  tipo <- tr("singolo")
  if (length(var) == 1L) {
    f <- var
    if (fis(f)) env_fix <- f else env_rnd <- f
    gxe <- paste0("Entry:", f)
    tipo <- f
  } else if (length(var) == 2L) {
    # crossed if at least one location comes back in more than one year and at
    # least one year has more than one location
    la <- tapply(x$Anno, x$Loc, function(v) length(unique(v)))
    al <- tapply(x$Loc, x$Anno, function(v) length(unique(v)))
    incrociati <- any(la > 1L) && any(al > 1L)
    if (incrociati) {
      for (f in c("Anno", "Loc")) if (fis(f)) env_fix <- c(env_fix, f) else env_rnd <- c(env_rnd, f)
      if (fis("Anno") && fis("Loc")) env_fix <- c(env_fix, "Anno:Loc")
      else env_rnd <- c(env_rnd, "Anno:Loc")
      gxe <- c("Entry:Anno", "Entry:Loc", "Entry:Anno:Loc")
      tipo <- tr("incrociato")
    } else {
      # different locations every year: the location is nested in the year
      if (fis("Anno")) env_fix <- "Anno" else env_rnd <- "Anno"
      if (fis("Loc")) env_fix <- c(env_fix, "Amb") else env_rnd <- c(env_rnd, "Amb")
      gxe <- c("Entry:Anno", "Entry:Amb")
      tipo <- tr("gerarchico")
    }
  }
  list(variano = var, tipo = tipo, env_fix = env_fix, env_rnd = env_rnd, gxe = gxe)
}

.pl_formula <- function(risposta, genotipo, st, blocchi, cov = NULL) {
  fix <- c(if (genotipo == "fisso") "Entry", st$env_fix, unname(cov))
  rnd <- c(if (genotipo == "casuale") "Entry", st$env_rnd, "RepU",
           if (blocchi) "RB", st$gxe)
  rhs <- c(if (length(fix)) fix else "1", sprintf("(1 | %s)", rnd))
  stats::as.formula(paste(risposta, "~", paste(rhs, collapse = " + ")))
}

#' Number of levels by which each interaction variance is divided in the
#' heritability on a mean basis.
.pl_divisori <- function(x, gxe) {
  vapply(gxe, function(t) {
    f <- strsplit(sub("^Entry:", "", t), ":", fixed = TRUE)[[1]]
    length(unique(do.call(paste, x[f])))
  }, numeric(1))
}

#' Combined analysis of one trait over several environments.
#'
#' @param x rows of the environments to combine, with y
#' @param fattori available environmental factors: "Anno" or c("Anno", "Loc")
#' @param fissi which environmental factors to treat as fixed
#' @param cov covariates used to adjust the trait (see pl_covariate)
pl_combinata <- function(x, fattori, fissi, blocchi = FALSE, alfa = 0.05, cov = NULL) {
  cov_tutte <- cov
  pc <- .pl_cov_prepara(x, cov); x <- pc$x; note <- pc$note
  x <- x[!is.na(x$y), , drop = FALSE]
  st <- pl_struttura(x, fattori, fissi)
  if (!length(st$variano))
    return(list(motivo = tr("un solo ambiente: nulla da combinare")))
  blocchi <- blocchi && any(!is.na(x$Block))
  for (f in c("Entry", "RepU", "Anno", "Loc", "Amb")) x[[f]] <- factor(x[[f]])
  if (blocchi) x$RB <- factor(paste(x$RepU, x$Block))
  ng   <- nlevels(x$Entry)
  namb <- length(unique(x$Amb))

  out <- tryCatch({
    sc <- .pl_cov_scala(x, cov); x <- sc$x; cov <- sc$cov; note <- c(note, sc$note)
    repeat {
      fm <- .pl_lmer(.pl_formula("y", "fisso", st, blocchi, cov), x)
      al <- .pl_cov_alias(fm, cov)
      if (!length(al)) break
      note <- c(note, sprintf(tr("covariata %s confusa con gli effetti fissi: non usata"),
                              names(al)))
      cov <- cov[!cov %in% al]
    }
    rm <- .pl_lmer(.pl_formula("y", "casuale", st, blocchi, cov), x)
    b  <- .pl_blue(fm)
    media <- mean(b$blue)
    re <- lme4::ranef(rm, condVar = TRUE)$Entry
    blup <- stats::setNames(media + re[, 1], rownames(re))
    # mean standard error of the differences between BLUPs, from their
    # posterior variances: META-R's LSD of the BLUPs (and of the single environment)
    pv <- as.vector(attr(re, "postVar"))
    sed_blup <- if (length(pv) > 1L)
      mean(sqrt(outer(pv, pv, "+")[lower.tri(diag(length(pv)))])) else NA_real_

    # variance components
    termini <- c("Entry", st$gxe, st$env_rnd, "RepU", if (blocchi) "RB")
    vc <- stats::setNames(vapply(termini, function(t) .pl_vc(rm, t), numeric(1)), termini)
    s2e <- stats::sigma(rm)^2
    div <- .pl_divisori(x, st$gxe)
    r   <- mean(tapply(as.character(x$RepU), x$Amb, function(v) length(unique(v))))
    den <- vc[["Entry"]] + sum(vc[st$gxe] / div, na.rm = TRUE) + s2e / (namb * r)
    h2  <- vc[["Entry"]] / den
    H2  <- vc[["Entry"]] / (vc[["Entry"]] + b$vbar / 2)

    # tests: genotype fixed against the interaction, random terms with LRT
    # (with covariates the genotype test is the one of the adjusted means)
    dfge <- nrow(unique(x[c("Entry", "Amb")])) - ng - namb + 1L
    if (dfge < 1L) dfge <- NA_real_
    fv <- tryCatch(.pl_f_entry(fm), error = function(e) NA_real_)
    p_gen_fix <- stats::pf(fv, ng - 1L, dfge, lower.tail = FALSE)
    prova_lrt <- function(t) {
      st0 <- st
      if (t == "Entry") {
        f0 <- .pl_formula("y", "nessuno", st0, blocchi, cov)
      } else {
        st0$gxe <- setdiff(st0$gxe, t); st0$env_rnd <- setdiff(st0$env_rnd, t)
        f0 <- .pl_formula("y", "casuale", st0, blocchi, cov)
      }
      m0 <- tryCatch(.pl_lmer(f0, x), error = function(e) NULL)
      if (is.null(m0)) NA_real_ else .pl_lrt(rm, m0)
    }
    p_rnd <- vapply(c("Entry", st$gxe, st$env_rnd), prova_lrt, numeric(1))

    tq <- stats::qt(1 - alfa / 2, dfge)
    presenze <- tapply(x$Amb, x$Entry, function(v) length(unique(v)))

    vcomp <- tr_nomi(data.frame(
      Componente = c(.pl_nome_termine(termini), tr("Errore")),
      Varianza = c(unname(vc), s2e),
      p_LRT = c(unname(p_rnd[match(termini, names(p_rnd))]), NA_real_),
      stringsAsFactors = FALSE))
    stat <- tr_nomi(data.frame(
      Genotipi = ng, Ambienti = namb, Ripetizioni_medie = r,
      Media = media, Var_genetica = vc[["Entry"]], Var_errore = s2e,
      H2 = H2, h2_classica = h2,
      LSD_BLUE = tq * sqrt(b$vbar), LSD_BLUP = tq * sed_blup,
      CV = 100 * sqrt(s2e) / abs(media),
      p_genotipo_BLUE = p_gen_fix, p_genotipo_BLUP = p_rnd[["Entry"]],
      Modello = .pl_descrivi(st, blocchi, cov),
      Note = paste(unique(c(note, attr(fm, "avvisi"), attr(rm, "avvisi"))), collapse = "; "),
      stringsAsFactors = FALSE, row.names = NULL))
    if (length(cov_tutte)) {
      gdl <- if (length(cov)) .pl_gdl_errore(x, st, blocchi, cov) else NA_real_
      stat <- .pl_inserisci_dopo(stat, tr("p_genotipo_BLUP"), .pl_cov_colonne(
        cov_tutte, .pl_cov_test(fm, cov, sc$sd, gdl), .pl_cov_test(rm, cov, sc$sd, gdl)))
    }
    for (t in st$gxe)
      stat[[tr(paste0("p_", .pl_nome_breve(t)))]] <- p_rnd[[t]]
    list(stat = stat, vcomp = vcomp, blue = b$blue, blup = blup, se = b$se,
         presenze = presenze, struttura = st, motivo = "")
  }, error = function(e) list(motivo = paste(tr("errore:"), conditionMessage(e))))
  out
}

.pl_nome_termine <- function(t) {
  map <- c(Entry = tr("Genotipo"), RepU = tr("Ripetizione (entro prova)"),
           RB = tr("Blocco incompleto"), Anno = tr("Anno"), Loc = tr("Localita'"),
           Amb = tr("Localita' entro anno"), `Anno:Loc` = tr("Anno x Localita'"),
           `Entry:Anno` = tr("Genotipo x Anno"), `Entry:Loc` = tr("Genotipo x Localita'"),
           `Entry:Anno:Loc` = tr("Genotipo x Anno x Localita'"),
           `Entry:Amb` = tr("Genotipo x Localita' entro anno"))
  unname(ifelse(t %in% names(map), map[t], t))
}
.pl_nome_breve <- function(t) gsub("[^A-Za-z]+", "_", sub("^Entry:", "Gx", t))

#' The model in readable form, with the names of the terms in the active
#' language and those of the covariate columns.
.pl_descrivi <- function(st, blocchi, cov = NULL) {
  f <- .pl_formula("y", "casuale", st, blocchi, cov)
  s <- paste(deparse(f, width.cutoff = 500L), collapse = " ")
  nomi <- c(Entry = tr("Genotipo"), RepU = tr("Ripetizione"), RB = tr("Blocco"),
            Loc = tr("Localita"), Amb = tr("Localita_entro_anno"), Anno = tr("Anno"))
  for (k in names(nomi)) s <- gsub(paste0("\\b", k, "\\b"), nomi[[k]], s, perl = TRUE)
  # from the last one: COVARIATA_1 is also the beginning of COVARIATA_10
  for (i in rev(seq_along(cov))) s <- gsub(cov[[i]], names(cov)[i], s, fixed = TRUE)
  s
}

# ---------------------------------------------------------------------------
#  Correlations between environments (or groups of environments)
# ---------------------------------------------------------------------------

#' @param blue matrix genotypes x units (environments, years or locations)
#' @param h2 heritability of the units, same order as the columns
pl_correlazioni <- function(blue, h2) {
  u <- colnames(blue)
  k <- length(u)
  n <- matrix(0L, k, k, dimnames = list(u, u))
  for (i in seq_len(k)) for (j in seq_len(k))
    n[i, j] <- sum(!is.na(blue[, i]) & !is.na(blue[, j]))
  rP <- suppressWarnings(stats::cor(blue, use = "pairwise.complete.obs"))
  rP[n < 3L] <- NA_real_
  diag(rP) <- 1
  h <- as.numeric(h2)
  h[!is.finite(h) | h <= 0] <- NA_real_
  rG <- rP / sqrt(outer(h, h))
  rG[rG > 1] <- 0.9999; rG[rG < -1] <- -0.9999
  diag(rG) <- ifelse(is.na(h), NA_real_, 1)
  pval <- function(r) {
    t <- abs(r) * sqrt(pmax(n - 2, 1)) / sqrt(pmax(1 - r^2, 1e-12))
    p <- 2 * stats::pt(t, pmax(n - 2, 1), lower.tail = FALSE)
    p[is.na(r) | n < 3L] <- NA_real_
    diag(p) <- NA_real_
    p
  }
  list(rG = rG, pG = pval(rG), rP = rP, pP = pval(rP), n = n)
}

#' Units with the complete genetic matrix, ready for dendrogram and biplot.
pl_completa <- function(rG) {
  ok <- !is.na(diag(rG))
  m <- rG[ok, ok, drop = FALSE]
  # the units with the most gaps are removed one at a time
  while (nrow(m) > 2L && anyNA(m)) {
    peggiore <- which.max(colSums(is.na(m)))
    m <- m[-peggiore, -peggiore, drop = FALSE]
  }
  if (anyNA(m) || nrow(m) < 3L) NULL else m
}

pl_dendrogramma <- function(rG, titolo = "") {
  m <- pl_completa(rG)
  if (is.null(m)) {
    graphics::plot.new()
    graphics::title(main = paste0(titolo, tr("\nServono almeno tre unita' con correlazioni complete")))
    return(invisible(NULL))
  }
  hc <- stats::hclust(stats::as.dist(1 - m), method = "ward.D2")
  graphics::plot(hc, main = titolo, sub = tr("Ward, distanza = 1 - correlazione genetica"),
                 xlab = "", ylab = tr("Distanza"), hang = -0.1)
  invisible(hc)
}

#' Principal components of the matrix of the genetic correlations: the
#' spectral decomposition R = V diag(lambda) V', with the coordinates of each
#' unit on the axes equal to the eigenvector multiplied by the square root of
#' the eigenvalue (so the scalar product of two units rebuilds their
#' correlation). The negative eigenvalues, possible when the matrix is not
#' positive semidefinite, are set to zero.
#'
#' @return NULL with fewer than three units with a complete matrix;
#'   otherwise a list with coord (units x components), autovalori, percento,
#'   cumulata
pl_componenti <- function(rG) {
  m <- pl_completa(rG)
  if (is.null(m)) return(NULL)
  e <- eigen(m, symmetric = TRUE)
  val <- pmax(e$values, 0)
  coord <- e$vectors %*% diag(sqrt(val), length(val))
  # the sign of the eigenvectors is arbitrary: the arrows are oriented to the
  # right and upwards, as they are usually read
  for (j in seq_len(ncol(coord))) if (sum(coord[, j]) < 0) coord[, j] <- -coord[, j]
  dimnames(coord) <- list(rownames(m), paste0("PC", seq_len(ncol(coord))))
  perc <- if (sum(val) > 0) 100 * val / sum(val) else rep(NA_real_, length(val))
  list(coord = coord, autovalori = val, percento = perc, cumulata = cumsum(perc))
}

#' Biplot of the units: the vectors are the eigenvectors of the matrix of the
#' genetic correlations weighted with the square root of the eigenvalues.
#' Units with a small angle rank the genotypes in the same way.
pl_biplot_dati <- function(rG) {
  pc <- pl_componenti(rG)
  if (is.null(pc)) return(NULL)
  tr_nomi(data.frame(Unita = rownames(pc$coord), PC1 = pc$coord[, 1], PC2 = pc$coord[, 2],
             var1 = pc$percento[1], var2 = pc$percento[2],
             stringsAsFactors = FALSE))
}

# ---------------------------------------------------------------------------
#  Stability
# ---------------------------------------------------------------------------

#' Stability indices on the genotypes present in all the environments.
pl_stabilita <- function(blue) {
  m <- blue[stats::complete.cases(blue), , drop = FALSE]
  p <- nrow(m); q <- ncol(m)
  if (p < 3L || q < 3L)
    return(list(tabella = NULL,
                motivo = sprintf(paste(tr("servono almeno 3 genotipi presenti in almeno 3"),
                                       tr("ambienti (qui %d genotipi completi su %d ambienti)")),
                                 p, q)))
  gi <- rowMeans(m); ej <- colMeans(m); gm <- mean(m)
  res <- sweep(sweep(m, 1, gi), 2, ej) + gm
  W <- rowSums(res^2)
  shukla <- p / ((p - 2) * (q - 1)) * W - sum(W) / ((p - 1) * (p - 2) * (q - 1))
  I <- ej - gm
  sI <- sum(I^2)
  b <- as.vector(sweep(m, 1, gi) %*% I) / sI
  dev <- rowSums((sweep(m, 1, gi) - outer(b, I))^2)
  s2d <- dev / (q - 2)
  tot <- rowSums(sweep(m, 1, gi)^2)
  r2 <- ifelse(tot > 0, 1 - dev / tot, NA_real_)
  tab <- tr_nomi(data.frame(Genotipo = rownames(m), Media = gi,
                    Ecovalenza_W = W, W_percento = 100 * W / sum(W),
                    Varianza_Shukla = shukla,
                    b_Finlay_Wilkinson = b, s2d = s2d, R2 = r2,
                    row.names = NULL, stringsAsFactors = FALSE))
  list(tabella = tab[order(-tab[[tr("Media")]]), ], motivo = "",
       esclusi = setdiff(rownames(blue), rownames(m)))
}

# ---------------------------------------------------------------------------
#  Genetic correlations between traits (GenCorrVar in META-R)
# ---------------------------------------------------------------------------

#' Genetic correlations and covariances between each pair of traits, from the
#' variance of the sum (as META-R does). For the pair (a, b), on the rows
#' where both are present: V1 and V2 are the two standardized traits,
#' V3 = V1 + V2, and with s2g() the genetic variance estimated by the model
#'   cov_g(V1, V2) = (s2g(V3) - s2g(V1) - s2g(V2)) / 2
#'   r_g = cov_g(V1, V2) / sqrt(s2g(V1) s2g(V2))
#' The covariance is also given in the units of the two traits, multiplied by
#' their standard deviations: cov_g(a, b) = cov_g(V1, V2) ds(a) ds(b). On the
#' diagonal, the genetic variances of each trait.
#'
#' @param base data with the factors already prepared
#' @param var_g function(dati, colonna, covariate) that returns the genetic
#'   variance
#' @param cov,cov_tratti the covariates and the traits they adjust: they
#'   enter the models of a single trait they adjust, and those of a pair when
#'   they adjust both traits
.pl_cor_coppie <- function(base, tratti, var_g, cov = NULL, cov_tratti = character(0)) {
  k <- length(tratti)
  vuota <- matrix(NA_real_, k, k, dimnames = list(tratti, tratti))
  rG <- vuota; diag(rG) <- 1; pG <- vuota; cov_g <- vuota; cov_std <- vuota
  usa <- function(...) if (length(cov) && all(c(...) %in% cov_tratti)) cov else NULL
  # the rows with the traits (and the covariates, if needed), with the
  # covariates centred and scaled
  righe <- function(car, cv) {
    ok <- Reduce(`&`, lapply(car, function(cc) !is.na(base[[cc]])))
    if (length(cv)) ok <- ok & stats::complete.cases(base[, unname(cv), drop = FALSE])
    dd <- droplevels(base[ok, , drop = FALSE])
    if (!length(cv)) return(list(dd = dd, cv = NULL))
    sc <- .pl_cov_scala(dd, cv)
    list(dd = sc$x, cv = sc$cov)
  }
  for (i in seq_len(k)) {
    a <- tratti[i]
    r <- righe(a, usa(a)); dd <- r$dd
    if (nrow(dd) < 10L || length(unique(dd$Entry)) < 4L) next
    dd$V1 <- as.numeric(scale(dd[[a]]))
    v <- var_g(dd, "V1", r$cv)
    if (is.finite(v)) { cov_std[i, i] <- v; cov_g[i, i] <- v * stats::var(dd[[a]]) }
  }
  for (i in seq_len(k - 1L)) for (j in (i + 1L):k) {
    a <- tratti[i]; b <- tratti[j]
    r <- righe(c(a, b), usa(a, b)); dd <- r$dd
    if (nrow(dd) < 10L || length(unique(dd$Entry)) < 4L) next
    dd$V1 <- as.numeric(scale(dd[[a]])); dd$V2 <- as.numeric(scale(dd[[b]]))
    dd$V3 <- dd$V1 + dd$V2
    v1 <- var_g(dd, "V1", r$cv); v2 <- var_g(dd, "V2", r$cv); v3 <- var_g(dd, "V3", r$cv)
    if (!all(is.finite(c(v1, v2, v3))) || v1 <= 0 || v2 <= 0) next
    cs <- (v3 - v1 - v2) / 2
    rg <- cs / sqrt(v1 * v2)
    rg <- max(-0.9999, min(0.9999, rg))
    ngen <- length(unique(dd$Entry))
    t <- abs(rg) * sqrt(ngen - 2) / sqrt(1 - rg^2)
    rG[i, j] <- rG[j, i] <- rg
    pG[i, j] <- pG[j, i] <- 2 * stats::pt(t, ngen - 2, lower.tail = FALSE)
    cov_std[i, j] <- cov_std[j, i] <- cs
    cov_g[i, j] <- cov_g[j, i] <- cs * stats::sd(dd[[a]]) * stats::sd(dd[[b]])
  }
  list(rG = rG, pG = pG, cov = cov_g, cov_std = cov_std)
}

#' Phenotypic correlations between the columns of a matrix of BLUEs
#' (genotypes x traits), with the p value of the t test on n - 2 degrees of
#' freedom.
.pl_cor_fenotipiche <- function(blue) {
  if (is.null(blue) || ncol(blue) < 2L) return(list(rP = NULL, pP = NULL))
  rP <- suppressWarnings(stats::cor(blue, use = "pairwise.complete.obs"))
  n <- crossprod(!is.na(blue))
  rP[n < 3L] <- NA_real_
  t <- abs(rP) * sqrt(pmax(n - 2, 1)) / sqrt(pmax(1 - rP^2, 1e-12))
  pP <- 2 * stats::pt(t, pmax(n - 2, 1), lower.tail = FALSE)
  pP[n < 3L] <- NA_real_
  diag(pP) <- NA_real_
  list(rP = rP, pP = pP)
}

#' Correlations between traits in the combined analysis: genetic variances
#' from the combined model, phenotypic correlations from the combined BLUEs.
pl_cor_caratteri <- function(d, tratti, fattori, fissi, blocchi = FALSE,
                             blue_comb = NULL, cov = NULL, cov_tratti = character(0)) {
  if (length(tratti) < 2L) return(NULL)
  base <- d
  for (f in c("Entry", "RepU", "Anno", "Loc", "Amb")) base[[f]] <- factor(base[[f]])
  if (blocchi) base$RB <- factor(paste(base$RepU, base$Block))
  var_g <- function(dd, col, cv = NULL) {
    st <- pl_struttura(dd, fattori, fissi)
    m <- tryCatch(.pl_lmer(.pl_formula(col, "casuale", st, blocchi, cv), dd),
                  error = function(e) NULL)
    if (is.null(m)) NA_real_ else .pl_vc(m, "Entry")
  }
  c(.pl_cor_coppie(base, tratti, var_g, cov, cov_tratti), .pl_cor_fenotipiche(blue_comb))
}

#' Correlations between traits within each environment (META-R: "Individual"):
#' genetic variances from the model of the single environment (replicates
#' fixed, genotype random, incomplete blocks random), phenotypic correlations
#' from the BLUEs of the environment.
#'
#' @param blue_amb list, per trait, of the genotypes x environments matrix of the BLUEs
#' @return list named by environment; each entry as pl_cor_caratteri
pl_cor_caratteri_amb <- function(d, tratti, blue_amb, blocchi = FALSE,
                                 cov = NULL, cov_tratti = character(0)) {
  if (length(tratti) < 2L) return(NULL)
  out <- list()
  for (a in sort(unique(d$Amb))) {
    base <- d[d$Amb == a, , drop = FALSE]
    base$Entry <- factor(base$Entry); base$RepU <- factor(base$RepU)
    usa_b <- blocchi && any(!is.na(base$Block)) && length(unique(base$Block)) > 1L
    if (usa_b) base$RB <- factor(paste(base$RepU, base$Block))
    var_g <- function(dd, col, cv = NULL) {
      f <- stats::as.formula(paste(col, "~ RepU", .pl_cov_termini(cv), "+ (1 | Entry)",
                                   if (usa_b) "+ (1 | RB)" else ""))
      m <- tryCatch(.pl_lmer(f, dd), error = function(e) NULL)
      if (is.null(m)) NA_real_ else .pl_vc(m, "Entry")
    }
    bm <- vapply(tratti, function(t) {
      b <- blue_amb[[t]]
      if (is.null(b) || !a %in% colnames(b)) rep(NA_real_, length(unique(d$Entry)))
      else b[sort(unique(d$Entry)), a]
    }, numeric(length(unique(d$Entry))))
    bm <- matrix(bm, ncol = length(tratti), dimnames = list(sort(unique(d$Entry)), tratti))
    out[[a]] <- c(.pl_cor_coppie(base, tratti, var_g, cov, cov_tratti), .pl_cor_fenotipiche(bm))
  }
  out
}

# ---------------------------------------------------------------------------
#  Complete run
# ---------------------------------------------------------------------------

#' @param d table produced by pl_prepara
#' @param fattori "Anno" or c("Anno", "Loc")
#' @param fissi named logical of the fixed environmental factors
#' @param soglia_h2 environments with H2 not above the threshold stay out of
#'   the combined analysis and of the correlations
#' @param covariate covariates (see pl_covariate; NULL if none)
#' @param cov_tratti the traits to adjust with the covariates (a trait that
#'   is also a covariate is not adjusted)
#' @param avanzamento function(valore, testo) for the progress bar
pl_esegui <- function(d, tratti, fattori = "Anno", fissi = c(Anno = FALSE),
                      blocchi = FALSE, soglia_h2 = 0, alfa = 0.05,
                      cor_caratteri = FALSE, gruppi = TRUE,
                      covariate = NULL, cov_tratti = tratti,
                      avanzamento = function(v, t) NULL) {
  cov_tratti <- if (length(covariate)) setdiff(intersect(cov_tratti, tratti), names(covariate))
                else character(0)
  usa_loc <- "Loc" %in% fattori && length(unique(d$Loc)) > 1L
  amb <- sort(unique(d$Amb))
  passi <- length(tratti) * (length(amb) + 3L) + if (cor_caratteri) 3L else 0L
  fatto <- 0
  avanza <- function(testo) { fatto <<- fatto + 1; avanzamento(fatto / passi, testo) }

  per_amb <- list(); comb <- list(); corr <- list(); corr_anni <- list()
  corr_loc <- list(); stab <- list(); log <- character(0)
  riga_amb <- list(); lungo <- list()

  for (t in tratti) {
    d$y <- d[[t]]
    cv <- if (t %in% cov_tratti) covariate else NULL
    blue_m <- matrix(NA_real_, length(unique(d$Entry)), length(amb),
                     dimnames = list(sort(unique(d$Entry)), amb))
    h2v <- stats::setNames(rep(NA_real_, length(amb)), amb)
    usati <- character(0)
    for (a in amb) {
      avanza(sprintf("%s - %s", t, a))
      x <- d[d$Amb == a, , drop = FALSE]
      r <- pl_ambiente(x, blocchi = blocchi, alfa = alfa, cov = cv)
      esito <- if (nzchar(r$motivo)) paste(tr("escluso:"), r$motivo)
               else if (!is.finite(r$stat$H2) || r$stat$H2 <= soglia_h2)
                 sprintf(tr("escluso: H2 %s non superiore alla soglia %s"),
                         format(signif(r$stat$H2, 3)), soglia_h2)
               else tr("incluso")
      riga <- tr_nomi(data.frame(Carattere = t, Ambiente = a, Anno = x$Anno[1],
                         Localita = x$Loc[1], Esito = esito,
                         stringsAsFactors = FALSE))
      if (!is.null(r$stat)) riga <- cbind(riga, r$stat)
      riga_amb[[length(riga_amb) + 1L]] <- riga
      if (!is.null(r$blue)) {
        blue_m[names(r$blue), a] <- r$blue
        h2v[a] <- r$stat$H2
        lungo[[length(lungo) + 1L]] <- tr_nomi(data.frame(
          Carattere = t, Ambiente = a, Genotipo = names(r$blue),
          BLUE = unname(r$blue), SE = unname(r$se),
          BLUP = unname(r$blup[names(r$blue)]), stringsAsFactors = FALSE))
      }
      if (identical(esito, tr("incluso"))) usati <- c(usati, a)
    }
    per_amb[[t]] <- list(blue = blue_m, h2 = h2v, usati = usati)

    avanza(sprintf(tr("%s - analisi combinata"), t))
    if (length(usati) >= 2L) {
      cb <- pl_combinata(d[d$Amb %in% usati, , drop = FALSE], fattori, fissi,
                         blocchi, alfa, cov = cv)
      comb[[t]] <- cb
      if (nzchar(cb$motivo %||% "")) log <- c(log, sprintf(tr("%s, analisi combinata: %s"), t, cb$motivo))
    } else {
      comb[[t]] <- list(motivo = sprintf(tr("ambienti utilizzabili: %d, ne servono almeno 2"),
                                         length(usati)))
      log <- c(log, sprintf("%s: %s", t, comb[[t]]$motivo))
    }

    avanza(sprintf(tr("%s - correlazioni"), t))
    bu <- blue_m[, usati, drop = FALSE]
    corr[[t]] <- if (length(usati) >= 2L) pl_correlazioni(bu, h2v[usati]) else NULL
    stab[[t]] <- pl_stabilita(bu)

    # correlations between years and between locations: each group is the
    # combined analysis of the environments it contains
    avanza(sprintf(tr("%s - correlazioni per gruppi"), t))
    if (usa_loc && gruppi && length(usati) >= 2L) {
      du <- d[d$Amb %in% usati, , drop = FALSE]
      corr_anni[[t]] <- .pl_per_gruppo(du, "Anno", fattori, fissi, blocchi, alfa, cv)
      corr_loc[[t]]  <- .pl_per_gruppo(du, "Loc", fattori, fissi, blocchi, alfa, cv)
    }
  }

  cc <- NULL; cc_amb <- NULL
  if (cor_caratteri && length(tratti) >= 2L) {
    avanza(tr("correlazioni fra caratteri"))
    blue_comb <- .pl_tab_blue(comb, tratti, "blue")
    dd <- d[d$Amb %in% Reduce(union, lapply(per_amb, `[[`, "usati")), , drop = FALSE]
    cc <- tryCatch(pl_cor_caratteri(dd, tratti, fattori, fissi, blocchi, blue_comb,
                                    covariate, cov_tratti),
                   error = function(e) { log <<- c(log, paste(tr("correlazioni fra caratteri:"),
                                                             conditionMessage(e))); NULL })
    # the same correlations within each environment
    avanza(tr("correlazioni fra caratteri in ogni ambiente"))
    cc_amb <- tryCatch(pl_cor_caratteri_amb(d, tratti, lapply(per_amb, `[[`, "blue"), blocchi,
                                            covariate, cov_tratti),
                       error = function(e) { log <<- c(log, paste(tr("correlazioni fra caratteri:"),
                                                                 conditionMessage(e))); NULL })
    avanza(tr("fine"))
  }

  list(tratti = tratti, fattori = fattori, fissi = fissi, blocchi = blocchi,
       soglia_h2 = soglia_h2, alfa = alfa, ambienti = amb,
       covariate = names(covariate), cov_tratti = cov_tratti,
       quadro = pl_quadro(d),
       per_ambiente = do.call(.pl_rbind, riga_amb),
       lungo = if (length(lungo)) do.call(rbind, lungo) else NULL,
       per_amb = per_amb, combinata = comb, correlazioni = corr,
       corr_anni = corr_anni, corr_loc = corr_loc,
       stabilita = stab, cor_caratteri = cc, cor_caratteri_amb = cc_amb, log = log)
}

.pl_rbind <- function(...) {
  l <- Filter(Negate(is.null), list(...))
  if (!length(l)) return(NULL)
  nomi <- Reduce(union, lapply(l, names))
  do.call(rbind, lapply(l, function(x) {
    for (n in setdiff(nomi, names(x))) x[[n]] <- NA
    x[, nomi, drop = FALSE]
  }))
}

#' Analysis of each year (over its locations) or of each location (over its
#' years): the combined analysis of the environments of the group, with the
#' model of the general analysis restricted to the remaining factor (in
#' META-R it is the "Combined by Management"); a group with a single
#' environment has the analysis of the single environment. From the BLUEs
#' and the H2 of the groups, the correlations between years or between
#' locations.
#'
#' @return list with correlations, h2, notes, blue and ris (the result of
#'   each group, for the tables)
.pl_per_gruppo <- function(d, per, fattori, fissi, blocchi, alfa, cov = NULL) {
  livelli <- sort(unique(d[[per]]))
  if (length(livelli) < 2L) return(NULL)
  altri <- setdiff(fattori, per)
  geno <- sort(unique(d$Entry))
  blue <- matrix(NA_real_, length(geno), length(livelli),
                 dimnames = list(geno, livelli))
  h2 <- stats::setNames(rep(NA_real_, length(livelli)), livelli)
  nota <- stats::setNames(rep("", length(livelli)), livelli)
  ris <- list()
  for (l in livelli) {
    x <- d[d[[per]] == l, , drop = FALSE]
    r <- if (length(unique(x$Amb)) > 1L) pl_combinata(x, altri, fissi, blocchi, alfa, cov)
         else pl_ambiente(x, blocchi, alfa, cov)
    ris[[l]] <- r
    if (nzchar(r$motivo %||% "") || is.null(r$blue)) { nota[l] <- r$motivo %||% ""; next }
    blue[names(r$blue), l] <- r$blue
    h2[l] <- r$stat$H2
  }
  list(correlazioni = pl_correlazioni(blue, h2), h2 = h2, note = nota, blue = blue,
       ris = ris)
}

.pl_tab_blue <- function(comb, tratti, quale) {
  geno <- sort(unique(unlist(lapply(comb, function(x) names(x[[quale]])))))
  m <- matrix(NA_real_, length(geno), length(tratti), dimnames = list(geno, tratti))
  for (t in tratti) {
    v <- comb[[t]][[quale]]
    if (!is.null(v)) m[names(v), t] <- v
  }
  m
}

# ---------------------------------------------------------------------------
#  Tables for screen and export
# ---------------------------------------------------------------------------

#' Table of the genotypes with combined BLUEs and BLUPs of all the traits, the
#' number of environments in which each genotype appears and, at the bottom,
#' the summary rows as in the analysis of the single trial.
pl_tab_genotipi <- function(res) {
  tr <- res$tratti
  comb <- res$combinata
  geno <- sort(unique(unlist(lapply(comb, function(x) names(x$blue)))))
  if (!length(geno)) return(NULL)
  out <- tr_nomi(data.frame(Genotipo = geno, stringsAsFactors = FALSE))
  for (t in tr) {
    cb <- comb[[t]]
    if (is.null(cb$blue)) next
    out[[paste0(t, "_BLUE")]] <- unname(cb$blue[geno])
    out[[paste0(t, "_BLUP")]] <- unname(cb$blup[geno])
    out[[paste0(t, tr("_ambienti"))]] <- as.integer(unname(cb$presenze[geno]))
  }
  # f_blup: the value of the BLUP column, if different from that of the BLUEs
  riep <- function(nome, f, f_blup = f) {
    r <- out[1, , drop = FALSE]
    r[1, ] <- NA
    r[[tr("Genotipo")]] <- nome
    for (t in tr) {
      cb <- comb[[t]]
      if (is.null(cb$stat)) next
      r[[paste0(t, "_BLUE")]] <- f(cb$stat)
      r[[paste0(t, "_BLUP")]] <- f_blup(cb$stat)
    }
    r
  }
  rbind(out,
        riep(tr("Media"), function(s) s[[tr("Media")]]),
        riep("LSD", function(s) s$LSD_BLUE, function(s) s$LSD_BLUP %||% NA_real_),
        riep("CV %", function(s) s$CV),
        riep("H2", function(s) s$H2))
}

#' A column of a results table, looked up by its Italian name in the active
#' language; NA if the table does not have it.
.pl_col <- function(df, nome) {
  for (k in unique(c(tr(nome), nome))) if (k %in% names(df)) return(df[[k]][1])
  NA
}

#' Combined analysis of each year (over its locations) and of each location
#' (over its years): one row per trait and group. Var_GxE is the interaction
#' of the genotype with the factor that remains within the group (the
#' locations of a year, the years of a location); a group with a single
#' environment has the analysis of the single environment.
pl_tab_gruppi <- function(res) {
  righe <- list()
  for (livello in c("anni", "loc")) {
    l <- if (livello == "anni") res$corr_anni else res$corr_loc
    etichetta <- if (livello == "anni") tr("Anno") else tr("Localita'")
    for (t in names(l)) for (g in names(l[[t]]$ris)) {
      r <- l[[t]]$ris[[g]]
      s <- r$stat
      vgxe <- if (!is.null(r$vcomp) && length(r$struttura$gxe))
        sum(r$vcomp[[tr("Varianza")]][1L + seq_along(r$struttura$gxe)], na.rm = TRUE)
      else NA_real_
      righe[[length(righe) + 1L]] <- tr_nomi(data.frame(
        Carattere = t, Livello = etichetta, Gruppo = g,
        Ambienti = if (is.null(s)) NA_integer_ else if (is.na(.pl_col(s, "Ambienti"))) 1L
                   else as.integer(.pl_col(s, "Ambienti")),
        Genotipi = .pl_col(s, "Genotipi"), Media = .pl_col(s, "Media"),
        Var_genetica = .pl_col(s, "Var_genetica"), Var_GxE = vgxe,
        Var_errore = .pl_col(s, "Var_errore"), H2 = .pl_col(s, "H2"),
        h2_classica = .pl_col(s, "h2_classica"), LSD_BLUE = .pl_col(s, "LSD_BLUE"),
        LSD_BLUP = .pl_col(s, "LSD_BLUP"), CV = .pl_col(s, "CV"),
        p_genotipo_BLUE = .pl_col(s, "p_genotipo_BLUE"),
        p_genotipo_BLUP = .pl_col(s, "p_genotipo_BLUP"),
        Note = if (is.null(s)) r$motivo %||% "" else as.character(.pl_col(s, "Note") %||% ""),
        stringsAsFactors = FALSE))
    }
  }
  if (length(righe)) do.call(rbind, righe) else NULL
}

#' BLUEs and BLUPs of each genotype in the analysis of each year and each location.
pl_tab_gruppi_genotipi <- function(res) {
  out <- list()
  for (livello in c("anni", "loc")) {
    l <- if (livello == "anni") res$corr_anni else res$corr_loc
    etichetta <- if (livello == "anni") tr("Anno") else tr("Localita'")
    for (t in names(l)) for (g in names(l[[t]]$ris)) {
      r <- l[[t]]$ris[[g]]
      if (is.null(r$blue)) next
      gen <- names(r$blue)
      out[[length(out) + 1L]] <- tr_nomi(data.frame(
        Carattere = t, Livello = etichetta, Gruppo = g, Genotipo = gen,
        BLUE = unname(r$blue), BLUP = unname(r$blup[gen]), stringsAsFactors = FALSE))
    }
  }
  if (length(out)) do.call(rbind, out) else NULL
}

#' Combined statistics: one row per trait.
pl_tab_statistiche <- function(res) {
  l <- lapply(res$tratti, function(t) {
    cb <- res$combinata[[t]]
    if (is.null(cb$stat)) return(tr_nomi(data.frame(Carattere = t, Note = cb$motivo %||% "",
                                            stringsAsFactors = FALSE)))
    tr_colonne(cbind(Carattere = t, cb$stat, stringsAsFactors = FALSE), "Carattere")
  })
  do.call(.pl_rbind, l)
}

pl_tab_varianze <- function(res) {
  l <- lapply(res$tratti, function(t) {
    cb <- res$combinata[[t]]
    if (is.null(cb$vcomp)) return(NULL)
    v <- cb$vcomp
    v[[tr("Percento")]] <- 100 * v[[tr("Varianza")]] / sum(v[[tr("Varianza")]], na.rm = TRUE)
    tr_colonne(cbind(Carattere = t, v, stringsAsFactors = FALSE), "Carattere")
  })
  l <- Filter(Negate(is.null), l)
  if (length(l)) do.call(rbind, l) else NULL
}

#' Correlation matrix in table form: genetic below the diagonal, phenotypic
#' above, as it is usually read.
pl_tab_matrice <- function(cr, quale = c("rG", "rP", "pG", "pP", "n")) {
  quale <- match.arg(quale)
  m <- cr[[quale]]
  if (is.null(m)) return(NULL)
  tr_colonne(data.frame(Unita = rownames(m), m, check.names = FALSE, row.names = NULL,
             stringsAsFactors = FALSE), "Unita")
}

#' Correlations in long form, one row per pair: handy for filtering and
#' exporting.
pl_tab_coppie <- function(cr, carattere, livello = tr("Ambienti")) {
  if (is.null(cr)) return(NULL)
  u <- rownames(cr$rG)
  if (length(u) < 2L) return(NULL)
  idx <- which(upper.tri(cr$rG), arr.ind = TRUE)
  tr_nomi(data.frame(Carattere = carattere, Livello = livello,
             Unita_1 = u[idx[, 1]], Unita_2 = u[idx[, 2]],
             Genotipi_comuni = cr$n[idx],
             r_genetica = cr$rG[idx], p_genetica = cr$pG[idx],
             r_fenotipica = cr$rP[idx], p_fenotipica = cr$pP[idx],
             stringsAsFactors = FALSE))
}

pl_tab_stabilita <- function(res) {
  l <- lapply(res$tratti, function(t) {
    s <- res$stabilita[[t]]
    if (is.null(s$tabella)) return(NULL)
    tr_colonne(cbind(Carattere = t, s$tabella, stringsAsFactors = FALSE), "Carattere")
  })
  l <- Filter(Negate(is.null), l)
  if (length(l)) do.call(rbind, l) else NULL
}

#' The pairs of traits of a pl_cor_caratteri result, one row per pair:
#' genetic and phenotypic correlations with their p, genetic covariance in
#' the units of the traits and on the standardized data (the one META-R
#' writes), genetic variances of the two traits.
.pl_tab_coppie_car <- function(cc, ambiente = NULL) {
  if (is.null(cc) || is.null(cc$rG) || nrow(cc$rG) < 2L) return(NULL)
  car <- rownames(cc$rG)
  idx <- which(upper.tri(cc$rG), arr.ind = TRUE)
  diagonale <- function(m, k) if (is.null(m)) NA_real_ else diag(m)[k]
  df <- tr_nomi(data.frame(Carattere_1 = car[idx[, 1]], Carattere_2 = car[idx[, 2]],
             r_genetica = cc$rG[idx], p_genetica = cc$pG[idx],
             r_fenotipica = if (is.null(cc$rP)) NA_real_ else cc$rP[idx],
             p_fenotipica = if (is.null(cc$pP)) NA_real_ else cc$pP[idx],
             Cov_genetica = if (is.null(cc$cov)) NA_real_ else cc$cov[idx],
             Cov_genetica_std = if (is.null(cc$cov_std)) NA_real_ else cc$cov_std[idx],
             Var_genetica_1 = diagonale(cc$cov, idx[, 1]),
             Var_genetica_2 = diagonale(cc$cov, idx[, 2]),
             stringsAsFactors = FALSE))
  if (!is.null(ambiente))
    df <- cbind(tr_nomi(data.frame(Ambiente = rep(ambiente, nrow(df)), stringsAsFactors = FALSE)), df)
  df
}

pl_tab_cor_caratteri <- function(res) .pl_tab_coppie_car(res$cor_caratteri)

#' Correlations between traits within each environment, one row per
#' environment and pair.
pl_tab_cor_caratteri_amb <- function(res) {
  cc <- res$cor_caratteri_amb
  if (!length(cc)) return(NULL)
  l <- Filter(Negate(is.null), lapply(names(cc), function(a) .pl_tab_coppie_car(cc[[a]], a)))
  if (length(l)) do.call(rbind, l) else NULL
}

#' Principal components of the genetic correlation matrices: between
#' environments, between years and between locations of each trait, and
#' between traits. Two tables: the coordinates of the units on all the axes
#' and the eigenvalues.
pl_tab_componenti <- function(res) {
  coord <- list(); auto <- list()
  aggiungi <- function(carattere, livello, rG) {
    pc <- if (is.null(rG)) NULL else pl_componenti(rG)
    if (is.null(pc)) return(invisible())
    testa <- tr_nomi(data.frame(Carattere = carattere, Livello = livello,
                                Unita = rownames(pc$coord), stringsAsFactors = FALSE))
    coord[[length(coord) + 1L]] <<- cbind(testa, as.data.frame(pc$coord))
    auto[[length(auto) + 1L]] <<- tr_nomi(data.frame(
      Carattere = carattere, Livello = livello, Componente = colnames(pc$coord),
      Autovalore = pc$autovalori, Varianza_percento = pc$percento,
      Cumulata_percento = pc$cumulata, stringsAsFactors = FALSE))
  }
  for (t in res$tratti) {
    aggiungi(t, tr("Ambienti"), res$correlazioni[[t]]$rG)
    aggiungi(t, tr("Anni"), res$corr_anni[[t]]$correlazioni$rG)
    aggiungi(t, tr("Localita'", "plurale"), res$corr_loc[[t]]$correlazioni$rG)
  }
  aggiungi(tr("(tutti i caratteri)"), tr("Caratteri"), res$cor_caratteri$rG)
  list(coordinate = if (length(coord)) do.call(.pl_rbind, coord) else NULL,
       autovalori = if (length(auto)) do.call(rbind, auto) else NULL)
}

#' All the tables, with the name they have in the Excel sheets.
pl_tabelle <- function(res) {
  corr <- do.call(.pl_rbind, c(
    lapply(res$tratti, function(t) pl_tab_coppie(res$correlazioni[[t]], t, tr("Ambienti"))),
    lapply(names(res$corr_anni), function(t)
      pl_tab_coppie(res$corr_anni[[t]]$correlazioni, t, tr("Anni"))),
    lapply(names(res$corr_loc), function(t)
      pl_tab_coppie(res$corr_loc[[t]]$correlazioni, t, tr("Localita'", "plurale")))))
  info <- tr_nomi(data.frame(
    Voce = c(tr("Caratteri"), tr("Fattori ambientali"), tr("Fattori fissi"), tr("Blocchi incompleti"),
             tr("Soglia di ereditabilita'"), tr("Livello per la LSD"), tr("Ambienti"), tr("Data")),
    Valore = c(paste(res$tratti, collapse = ", "),
               paste(tr(PL_ETICHETTA[res$fattori]), collapse = ", "),
               paste(tr(PL_ETICHETTA[names(res$fissi)[unlist(res$fissi)]]), collapse = ", "),
               if (res$blocchi) tr("si") else "no", res$soglia_h2, res$alfa,
               length(res$ambienti), format(Sys.time(), "%Y-%m-%d %H:%M")),
    stringsAsFactors = FALSE))
  if (length(res$covariate))
    info <- rbind(info, tr_nomi(data.frame(
      Voce = c(tr("Covariate"), tr("Caratteri corretti con le covariate")),
      Valore = c(paste(res$covariate, collapse = ", "),
                 if (length(res$cov_tratti)) paste(res$cov_tratti, collapse = ", ")
                 else tr("nessuno")),
      stringsAsFactors = FALSE)))
  if (length(res$log))
    info <- rbind(info, tr_nomi(data.frame(Voce = "Avvisi", Valore = res$log,
                                   stringsAsFactors = FALSE)))
  comp <- pl_tab_componenti(res)
  # the names of the Excel sheets stay within 31 characters and do not end
  # with an apostrophe, which Excel does not accept at the end of the name
  out <- tr_nomi(list(
    "Info" = info,
    "Prove e ambienti" = res$quadro,
    "Singoli ambienti" = res$per_ambiente,
    "BLUE BLUP combinati" = pl_tab_genotipi(res),
    "Statistiche combinate" = pl_tab_statistiche(res),
    "Componenti varianza" = pl_tab_varianze(res),
    "Combinata per localita' e anno" = pl_tab_gruppi(res),
    "BLUE BLUP per localita' e anno" = pl_tab_gruppi_genotipi(res),
    "Correlazioni" = corr,
    "Componenti principali" = comp$coordinate,
    "Autovalori" = comp$autovalori,
    "Stabilita" = pl_tab_stabilita(res),
    "Correlazioni caratteri" = pl_tab_cor_caratteri(res),
    "Corr caratteri per ambiente" = pl_tab_cor_caratteri_amb(res),
    "BLUE per ambiente" = res$lungo))
  Filter(function(x) !is.null(x) && nrow(x) > 0L, out)
}

#' Rounds the numeric columns for display (five significant digits, as in
#' the rest of the program).
pl_arrotonda <- function(df, cifre = 5L) {
  if (is.null(df)) return(df)
  for (j in seq_along(df)) if (is.numeric(df[[j]]) && !is.integer(df[[j]]))
    df[[j]] <- signif(df[[j]], cifre)
  df
}

pl_scrivi_xlsx <- function(res, file) {
  tab <- pl_tabelle(res)
  wb <- openxlsx::createWorkbook()
  st <- openxlsx::createStyle(textDecoration = "bold")
  for (n in names(tab)) {
    foglio <- substr(n, 1, 31)
    openxlsx::addWorksheet(wb, foglio)
    openxlsx::writeData(wb, foglio, tab[[n]], headerStyle = st)
    openxlsx::setColWidths(wb, foglio, cols = seq_along(tab[[n]]), widths = "auto")
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}
