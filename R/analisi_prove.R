# ===========================================================================
#  R/analisi_prove.R
#  Analysis of several trials (pages of the "Trial Analysis" group): tables
#  of the traits trial by trial, means over several locations, means by
#  location, percentage indices and Scott and Knott grouping.
#
#  All outputs are tables: on screen as aligned text and on file in TXT
#  (UTF-8), Excel and CSV.
#
#  Statistics of each trial:
#     C. V.      = 100 * sqrt(MSE) / grand mean of the trial
#     LSD 5%     = 2.77 * sqrt(MSE / replicates)   (d.m.s. in Italian)
#     index      = 100 * mean of the variety / grand mean of the field
#  The LSD uses the fixed coefficient 2.77 (the shortcut for 1.96 * sqrt(2))
#  and not Student's t: it is the rule of the historical trial reports, which
#  in this way stay comparable with those of past years (verified on 63
#  trait/trial comparisons out of 63).
#
#  MSE, degrees of freedom and replicates come from the randomized block
#  ANOVA of each trial, computed with the engine of the FACTOR page
#  (factor_run_df, one-factor RCBD design).
# ===========================================================================

# Internal missing-value code: in the printed tables the cell stays empty.
PROVE_MANCANTE <- NA_real_

# --- basic utilities -------------------------------------------------------

.int_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

# Fixed-width alignment. sprintf("%-*s") is not used: with UTF-8 strings it
# counts bytes and not characters, and the headers with the accented "a"
# would come out one space shorter.
.int_pad <- function(x, n) {
  x <- substr(as.character(x), 1L, n)
  paste0(x, strrep(" ", pmax(0L, n - nchar(x, "chars"))))
}
.int_rgt <- function(x, n) {
  x <- substr(as.character(x), 1L, n)
  paste0(strrep(" ", pmax(0L, n - nchar(x, "chars"))), x)
}

#' Rounding like C's printf, i.e. to the nearest value and to the even one
#' only when the number falls exactly halfway: this is what R's round()
#' does. Verified on the three exact-halfway cases of the reports
#' (8.025 -> 8.03, 7.475 -> 7.47, 7.125 -> 7.12): forcing the half upwards
#' would get two out of three wrong.
.int_arr <- function(x, d = 0L) {
  out <- round(x, d)
  out[!is.finite(x)] <- NA_real_
  out
}

#' Single precision: the means over several locations are accumulated in
#' float as in the historical reports; only the last digit changes, but it is
#' the one that decides which way a value exactly halfway goes.
.int_f32 <- function(x)
  readBin(writeBin(as.numeric(x), raw(), size = 4L), "double", size = 4L,
          n = length(x))

#' Row mean on the values already rounded as they are printed, summed in
#' single precision.
.int_media <- function(v) {
  v <- v[is.finite(v)]
  if (!length(v)) return(NA_real_)
  s <- .int_f32(0)
  for (k in v) s <- .int_f32(s + .int_f32(k))
  .int_f32(s / .int_f32(length(v)))
}

#' Aligned numeric value; missing values leave the cell empty.
.int_val <- function(v, dec, w) {
  vapply(v, function(x) {
    if (!is.finite(x)) return(strrep(" ", w))
    formatC(x, format = "f", digits = dec, width = w)
  }, character(1), USE.NAMES = FALSE)
}

#' Variable name split into lines of `w` characters, as in the headers of
#' the reports ("PESO 1000 " / "SEMI g").
.int_spezza <- function(nome, righe = 3L, w = 10L)
  vapply(seq_len(righe), function(k) substr(as.character(nome), (k - 1) * w + 1, k * w),
         character(1))

#' Multi-line header with the aligned trait names.
.int_testata <- function(nomi, etichetta, namew, colw = 12L, subw = 10L, righe = 3L) {
  ch <- lapply(nomi, .int_spezza, righe = righe, w = subw)
  vapply(seq_len(righe), function(k)
    paste0(if (k == 2L) .int_pad(etichetta, namew) else strrep(" ", namew),
           paste(vapply(ch, function(c) .int_pad(c[k], colw), character(1)), collapse = "")),
    character(1))
}

#' Row of values in the layout with 12-character columns (tables, means,
#' Scott-Knott).
.int_riga12 <- function(testa, valori, decimali, namew = 18L, colw = 12L, valw = 8L)
  paste0(.int_pad(testa, namew),
         paste(vapply(seq_along(valori), function(i)
                 .int_pad(.int_val(valori[i], decimali[i], valw), colw),
               character(1)), collapse = ""), " ")

#' An empty line every five varieties, to follow the rows by eye.
.int_gruppi5 <- function(righe) {
  if (!length(righe)) return(character(0))
  out <- character(0)
  for (i in seq_along(righe)) {
    out <- c(out, righe[i])
    if (i %% 5L == 0L && i < length(righe)) out <- c(out, "")
  }
  out
}

#' Final legend: numbered list of the trials, as in all the reports.
.int_legenda <- function(prove, extra = character(0)) {
  c("", vapply(seq_along(prove), function(i)
        sprintf("(%d)  %s   %s", i, prove[[i]]$codice, prove[[i]]$titolo), character(1)),
    if (length(extra)) c("", extra) else character(0))
}

# Headers of the name columns. The degree sign and the accented "a" are
# built from their code, so this source stays made of ASCII characters only
# and does not depend on the encoding it is read with.
PROVE_ETICHETTA <- local({
  grado <- intToUtf8(176L); a_acc <- intToUtf8(224L)
  list(tab = paste0("n", grado, " Nome variet", a_acc),   # tables and means
       mdl = paste0("Nome variet", a_acc),                # means by location
       ind = paste0("    Nome Variet", a_acc),            # indices
       skt = paste0(" Nome variet", a_acc))               # Scott-Knott
})

#' The pages of a report in a single text: the pages are separated by an
#' empty line.
#'
#' @param pagine list of vectors of lines (one entry per page), or a single
#'   vector of lines
prove_testo <- function(pagine) {
  if (!is.list(pagine)) pagine <- list(pagine)
  paste(unlist(lapply(pagine, function(p) c(p, "")), use.names = FALSE),
        collapse = "\n")
}

#' Writes the report to a UTF-8 text file, ready to be opened with any
#' editor or to be printed.
prove_scrivi <- function(pagine, path) {
  con <- file(path, open = "w", encoding = "UTF-8")
  on.exit(close(con))
  writeLines(prove_testo(pagine), con)
  invisible(path)
}

# --- trial statistics ------------------------------------------------------

#' Least significant difference at 5% in the form of the trial reports.
PROVE_K_DMS <- 2.77

prove_dms <- function(mse, r) {
  if (length(mse) != 1L || length(r) != 1L) return(NA_real_)
  if (is.na(mse) || is.na(r) || !is.finite(mse) || r < 1) return(NA_real_)
  PROVE_K_DMS * sqrt(mse / r)
}

#' Randomized block ANOVA of a trial for a single trait.
#' It uses the FACTOR engine (one-factor RCBD design) already in the
#' program, so the values are the same that would be obtained from that page.
prove_anova <- function(d, rep_col, trt_col, resp) {
  vuoto <- list(gm = NA_real_, mse = NA_real_, df = NA_real_, r = NA_real_,
                cv = NA_real_, n = 0L, report = "")
  y <- .int_num(d[[resp]])
  R <- .int_num(d[[rep_col]]); A <- .int_num(d[[trt_col]])
  ok <- !is.na(y) & !is.na(R) & !is.na(A)
  if (!any(ok)) return(vuoto)
  dd <- data.frame(R = R[ok], A = A[ok], y = y[ok])
  names(dd) <- c(rep_col, trt_col, resp)
  gm <- mean(y[ok]); nr <- length(unique(R[ok]))
  if (nr < 2L || length(unique(A[ok])) < 2L)
    return(list(gm = gm, mse = NA_real_, df = NA_real_, r = nr, cv = NA_real_,
                n = sum(ok), report = ""))
  res <- tryCatch(
    factor_run_df(dd, 7L, c(R = rep_col, A = trt_col), response = resp),
    error = function(e) NULL)
  if (is.null(res))
    return(list(gm = gm, mse = NA_real_, df = NA_real_, r = nr, cv = NA_real_,
                n = sum(ok), report = ""))
  list(gm = res$grand_mean, mse = res$ms_error, df = res$df_error, r = nr,
       cv = res$cv, n = sum(ok),
       report = tryCatch(factor_report(res), error = function(e) ""))
}

#' Roles proposed automatically, recognised from the column names. In the
#' variety trial files the first five columns are normally replicate,
#' treatment number, plot number, a service column and variety name.
prove_ruoli_default <- function(nomi, tipi = NULL) {
  n <- .int_pad(tolower(trimws(nomi)), 40)
  cerca <- function(pattern, fallback) {
    i <- grep(pattern, n)
    if (length(i)) nomi[i[1]] else if (length(nomi) >= fallback) nomi[fallback] else nomi[1]
  }
  testo <- if (is.null(tipi)) integer(0) else which(tipi == "TEXT")
  # the column names are recognised in Italian and in English
  pat_nome <- "^ *(variety name|nome varieta|genotipo *$|genotype *$|varieta|variety)"
  list(rep  = cerca("^ *(rep|ripetiz|blocco|block)", 1L),
       trt  = cerca("^ *(treatment|trattamento|n\\. *trattamento|genotip|genotyp)", 2L),
       nome = if (any(grepl(pat_nome, n)))
                nomi[grep(pat_nome, n)[1]]
              else if (length(testo)) nomi[testo[1]]
              else if (length(nomi) >= 5L) nomi[5] else nomi[length(nomi)])
}

#' Prepares a trial: treatment means of each trait plus the ANOVA statistics
#' needed by the tables (mean, MSE, df, replicates, C.V., LSD).
#'
#' @param d data.frame of the trial data
#' @param vars traits to analyse
#' @param decimali named integer: trait -> print decimals (from the file
#'   dictionary; it is what decides how the number comes out in the reports)
prove_prova <- function(d, rep_col, trt_col, nome_col, vars,
                           decimali = NULL, codice = "", titolo = "",
                           origine = "file") {
  if (!is.data.frame(d) || !nrow(d)) stop(sprintf(tr("Prova %s: nessun dato."), codice))
  for (cc in c(rep_col, trt_col, nome_col))
    if (!cc %in% names(d))
      stop(sprintf(tr("Prova %s: manca la colonna '%s'."), codice, cc))
  vars <- intersect(vars, names(d))

  trt  <- .int_num(d[[trt_col]])
  nome <- trimws(as.character(d[[nome_col]]))
  nome[is.na(nome) | !nzchar(nome)] <- NA_character_
  liv  <- sort(unique(trt[!is.na(trt)]))
  if (!length(liv)) stop(sprintf(tr("Prova %s: nessun numero di trattamento."), codice))
  nomi <- vapply(liv, function(t) {
    v <- nome[!is.na(trt) & trt == t & !is.na(nome)]
    if (length(v)) v[1] else sprintf("T%g", t)
  }, character(1))

  medie <- data.frame(trt = liv, nome = nomi, stringsAsFactors = FALSE)
  stat  <- NULL
  for (v in vars) {
    y  <- .int_num(d[[v]])
    ok <- !is.na(y) & !is.na(trt)
    m  <- rep(NA_real_, length(liv))
    if (any(ok)) {
      agg <- tapply(y[ok], trt[ok], mean)
      m   <- as.numeric(agg[as.character(liv)])
    }
    medie[[v]] <- m
    an  <- prove_anova(d, rep_col, trt_col, v)
    dec <- if (!is.null(decimali) && v %in% names(decimali)) as.integer(decimali[[v]])
           else .guess_decimals(y)
    stat <- rbind(stat, data.frame(
      variabile = v, media = an$gm, mse = an$mse, df = an$df, r = an$r,
      cv = an$cv, dms = prove_dms(an$mse, an$r), n = an$n,
      dec = max(0L, min(4L, dec)), stringsAsFactors = FALSE))
  }
  list(codice = codice, titolo = titolo, origine = origine,
       rep_col = rep_col, trt_col = trt_col, nome_col = nome_col,
       medie = medie, stat = stat, dati = d, n = nrow(d),
       report = setNames(lapply(vars, function(v)
                  prove_anova(d, rep_col, trt_col, v)$report), vars))
}

#' Statistics of a trait in a trial, in a form handy for the formatters.
.int_stat <- function(p, vars) {
  s <- p$stat[match(vars, p$stat$variabile), , drop = FALSE]
  s$variabile <- vars
  s$dec[is.na(s$dec)] <- 2L
  s
}

#' Print decimals of a trait: those of the file dictionary.
prove_dec <- function(prove, v) {
  d <- unlist(lapply(prove, function(p) p$stat$dec[p$stat$variabile == v]))
  if (!length(d)) 2L else as.integer(max(d, na.rm = TRUE))
}

#' Matrix varieties x trials of the means of a trait. The trials are linked
#' through the variety name: the treatment numbers change from one field to
#' another, the name does not.
#'
#' Besides the means, the matrix `stampa` is returned with the same values
#' rounded as they come out in the reports, and the row mean computed on
#' those. It is not a cosmetic detail: MEDIE, MEDIELOC, INDICI and SCOTKNOT
#' read the tables produced by TABELLE, so they worked on numbers already
#' rounded. On the 216 indices of a test report, the calculation on the
#' rounded values reproduces 216 out of 216, the one on the raw means 203.
prove_matrice <- function(prove, v, dec = NULL) {
  chiavi <- unique(unlist(lapply(prove, function(p) toupper(trimws(p$medie$nome)))))
  chiavi <- chiavi[nzchar(chiavi)]
  etich  <- setNames(rep(NA_character_, length(chiavi)), chiavi)
  trtn   <- setNames(rep(NA_real_, length(chiavi)), chiavi)
  m <- matrix(NA_real_, length(chiavi), length(prove),
              dimnames = list(chiavi, vapply(prove, `[[`, character(1), "codice")))
  for (j in seq_along(prove)) {
    p <- prove[[j]]
    k <- toupper(trimws(p$medie$nome))
    for (i in seq_along(k)) {
      if (!nzchar(k[i])) next
      if (is.na(etich[[k[i]]])) { etich[[k[i]]] <- p$medie$nome[i]; trtn[[k[i]]] <- p$medie$trt[i] }
      if (v %in% names(p$medie)) m[k[i], j] <- p$medie[[v]][i]
    }
  }
  if (is.null(dec)) dec <- prove_dec(prove, v)
  stampa <- .int_arr(m, dec)
  media  <- apply(stampa, 1, .int_media)
  list(chiavi = chiavi, nomi = unname(etich[chiavi]), trt = unname(trtn[chiavi]),
       valori = m, stampa = stampa, media = media, dec = dec)
}

#' Grand mean of each trial for a trait, and the corresponding C.V. and LSD.
.int_perprova <- function(prove, v, campo) {
  vapply(prove, function(p) {
    s <- p$stat[p$stat$variabile == v, , drop = FALSE]
    if (nrow(s)) s[[campo]] else NA_real_
  }, numeric(1))
}

#' All the data of the selected trials in a single data.frame, so they are
#' not left out of the analysis: it is the basis of the Excel/CSV sheets.
prove_dati_lunghi <- function(prove) {
  do.call(rbind, lapply(prove, function(p) {
    d <- p$dati
    cbind(tr_nomi(data.frame(prova = p$codice, titolo = p$titolo, stringsAsFactors = FALSE)),
          d, row.names = NULL)
  }))
}

#' Summary of the ANOVAs of all the trials: it is the preliminary analysis
#' from which the tables take MSE, degrees of freedom and replicates.
prove_prospetto <- function(prove, vars = NULL) {
  do.call(rbind, lapply(prove, function(p) {
    s <- if (is.null(vars)) p$stat else .int_stat(p, intersect(vars, p$stat$variabile))
    if (is.null(s) || !nrow(s)) return(NULL)
    tr_nomi(data.frame(Prova = p$codice, Titolo = p$titolo, Carattere = s$variabile,
               Media = s$media, `Osservazioni` = s$n, Ripetizioni = s$r,
               `MSE` = s$mse, `gdl errore` = s$df, `C.V. %` = s$cv,
               `d.m.s. 5%` = s$dms, stringsAsFactors = FALSE, check.names = FALSE))
  }))
}

# ===========================================================================
#  TABELLE (TABLES)
#  One block per trial: the varieties in decreasing order of the first
#  trait, with Mean, LSD 5% and C.V. at the end.
# ===========================================================================
#' In the "Nome prova" line the title takes a fixed field of 64 characters
#' after the code, so the length of the line depends on how long the trial
#' code is and not on the number of characters printed: 90 with "NC1502",
#' 89 with "N2601" and with "B1826".
PROVE_W_TITOLO <- 64L

#' Order of the varieties in a TABELLE block: decreasing on the chosen
#' trait. Normally it is the first trait printed,
#' but not necessarily: where the first column is " tipo di spiga" (spike
#' type) the sorting follows the yield, i.e. the second one.
.int_ordine <- function(p, vars, ordina = NULL) {
  k <- if (!is.null(ordina) && ordina %in% names(p$medie)) ordina else vars[1]
  v <- p$medie[[k]]
  order(-ifelse(is.na(v), -Inf, v))
}

#' @param ordina trait to sort on (default: the first one printed)
#' @return list of pages, one per trial (each page is a printed sheet)
prove_tab <- function(prove, vars, ordina = NULL) {
  W <- 18L + 12L * length(vars)
  lapply(prove, function(p) {
    s  <- .int_stat(p, vars)
    o  <- .int_ordine(p, vars, ordina)
    righe <- vapply(o, function(i)
      .int_riga12(sprintf("%2d %s", as.integer(p$medie$trt[i]), p$medie$nome[i]),
                  as.numeric(p$medie[i, vars]), s$dec), character(1))
    c(strrep("-", W - 1L),
      sprintf(tr("   Nome prova:   %s   %s"), p$codice,
              .int_pad(p$titolo, PROVE_W_TITOLO)),
      strrep("-", W - 1L),
      .int_testata(vars, tr(PROVE_ETICHETTA$tab), 18L),
      strrep("-", W - 1L),
      .int_gruppi5(righe),
      strrep("-", W - 1L),
      .int_riga12(tr("       Media"),      s$media, s$dec),
      .int_riga12(tr("       d.m.s.  5%"), s$dms,   s$dec),
      .int_riga12("       C.V.",       s$cv,    rep(2L, nrow(s))),
      strrep("-", W - 1L))
  })
}

#' The pages of a report in a single vector of lines, for the screen.
prove_righe <- function(pagine) {
  if (!is.list(pagine)) return(pagine)
  unlist(lapply(pagine, function(p) c(p, "")), use.names = FALSE)
}

prove_tab_df <- function(prove, vars, ordina = NULL) {
  do.call(rbind, lapply(prove, function(p) {
    s  <- .int_stat(p, vars)
    o  <- .int_ordine(p, vars, ordina)
    base <- tr_nomi(data.frame(Prova = p$codice, `n.` = as.integer(p$medie$trt[o]),
                               `Nome varieta'` = p$medie$nome[o],
                               stringsAsFactors = FALSE, check.names = FALSE))
    val <- as.data.frame(lapply(vars, function(v) round(p$medie[[v]][o],
                          s$dec[match(v, s$variabile)])), col.names = vars)
    names(val) <- vars
    coda <- tr_nomi(data.frame(Prova = p$codice, `n.` = NA_integer_,
                               `Nome varieta'` = c(tr("Media"), tr("d.m.s. 5%"), "C.V. %"),
                               stringsAsFactors = FALSE, check.names = FALSE))
    codaval <- as.data.frame(setNames(lapply(seq_along(vars), function(k)
      round(c(s$media[k], s$dms[k], s$cv[k]), s$dec[k])), vars), check.names = FALSE)
    rbind(cbind(base, val), cbind(coda, codaval))
  }))
}

# ===========================================================================
#  MEDIE (MEANS)
#  Multi-location means of several traits: for each variety the mean of the
#  values of the fields where it appears. Varieties in alphabetical order,
#  numbered.
# ===========================================================================
.int_mdm_medie <- function(prove, vars) {
  mats <- lapply(vars, function(v) prove_matrice(prove, v))
  med  <- matrix(vapply(mats, `[[`, numeric(length(mats[[1]]$media)), "media"),
                 ncol = length(vars))
  list(nomi = mats[[1]]$nomi, ordine = order(toupper(mats[[1]]$nomi)),
       med = med, dec = vapply(mats, `[[`, integer(1), "dec"))
}

prove_mdm <- function(prove, vars, titolo = "") {
  W <- 18L + 12L * length(vars)
  a <- .int_mdm_medie(prove, vars)
  righe <- vapply(seq_along(a$ordine), function(k) {
    i <- a$ordine[k]
    .int_riga12(sprintf("%2d %s", k, a$nomi[i]), a$med[i, ], a$dec)
  }, character(1))
  gen <- vapply(seq_along(vars), function(k) .int_media(.int_arr(a$med[, k], a$dec[k])),
                numeric(1))

  c(strrep("-", W - 1L),
    sprintf("   %s", titolo),
    strrep("-", W - 1L),
    .int_testata(vars, tr(PROVE_ETICHETTA$tab), 18L),
    strrep("-", W - 1L),
    .int_gruppi5(righe),
    strrep("-", W - 1L),
    .int_riga12(tr("       Media"), gen, a$dec),
    strrep("-", W - 1L),
    .int_legenda(prove))
}

prove_mdm_df <- function(prove, vars) {
  a <- .int_mdm_medie(prove, vars)
  out <- tr_nomi(data.frame(`n.` = seq_along(a$ordine), `Nome varieta'` = a$nomi[a$ordine],
                            stringsAsFactors = FALSE, check.names = FALSE))
  for (k in seq_along(vars)) out[[vars[k]]] <- .int_arr(a$med[a$ordine, k], a$dec[k])
  out
}

# ===========================================================================
#  MEDIE PER LOCALITA' (MEANS BY LOCATION)
#  One trait, varieties by location, with the row mean at the end and
#  Mean / LSD / C.V. of each field at the bottom.
# ===========================================================================
prove_mdl <- function(prove, v, titolo = "") {
  m   <- prove_matrice(prove, v)
  np  <- length(prove)
  S   <- 15L + 8L * np + 10L           # width of the dashed line
  dec <- m$dec
  o   <- order(-ifelse(is.na(m$media), -Inf, m$media))
  gm  <- .int_perprova(prove, v, "media")

  riga <- function(testa, vals, media, decv = dec)
    paste0(.int_pad(testa, 15L), paste(.int_val(vals, decv, 8L), collapse = ""),
           if (is.null(media)) " " else paste0(" |", .int_val(media, dec, 7L), " "))

  c(strrep("-", S),
    sprintf("   %s", titolo),
    strrep("-", S),
    paste0(.int_pad(tr(PROVE_ETICHETTA$mdl), 15L),
           paste(vapply(seq_len(np), function(j) .int_rgt(sprintf("(%2d)", j), 8L),
                        character(1)), collapse = ""), tr(" |  MEDIA")),
    strrep("-", S),
    .int_gruppi5(vapply(o, function(i) riga(m$nomi[i], m$valori[i, ], m$media[i]),
                        character(1))),
    strrep("-", S),
    riga(tr("      Media"),  gm, NULL),
    riga(tr("      d.m.s."), .int_perprova(prove, v, "dms"), NULL),
    riga("      C. V.",  .int_perprova(prove, v, "cv"),  NULL, decv = 2L),
    strrep("-", S),
    .int_legenda(prove))
}

prove_mdl_df <- function(prove, v) {
  m   <- prove_matrice(prove, v)
  dec <- m$dec
  o   <- order(-ifelse(is.na(m$media), -Inf, m$media))
  out <- tr_nomi(data.frame(`Nome varieta'` = m$nomi[o], stringsAsFactors = FALSE,
                            check.names = FALSE))
  for (j in seq_along(prove)) out[[prove[[j]]$codice]] <- m$stampa[o, j]
  out[[tr("MEDIA")]] <- .int_arr(m$media[o], dec)
  gm  <- .int_perprova(prove, v, "media")
  add <- tr_nomi(data.frame(`Nome varieta'` = c(tr("Media"), tr("d.m.s. 5%"), "C.V. %"),
                            stringsAsFactors = FALSE, check.names = FALSE))
  coda <- list(gm, .int_perprova(prove, v, "dms"), .int_perprova(prove, v, "cv"))
  for (j in seq_along(prove))
    add[[prove[[j]]$codice]] <- c(.int_arr(coda[[1]][j], dec), .int_arr(coda[[2]][j], dec),
                                  .int_arr(coda[[3]][j], 2L))
  add[[tr("MEDIA")]] <- c(.int_arr(.int_media(.int_arr(gm, dec)), dec), NA, NA)
  rbind(out, add)
}

# ===========================================================================
#  INDICI (INDICES)
#  Index = 100 * mean of the variety / grand mean of the field. At the end
#  the number of fields with index >= 100 and the mean index of the variety.
# ===========================================================================
#' Indices, column of the fields above 100 and mean index.
#' The index is computed on the rounded values (216 cells out of 216 in the
#' test report); the count of the fields with index >= 100 uses instead the
#' index before rounding (36 rows out of 36: a field that prints 100 but is
#' 99.6 is not counted); the mean index is not the mean of the indices but
#' the index of the mean, 100 * mean of the variety / grand mean.
.int_indici <- function(prove, v) {
  m   <- prove_matrice(prove, v)
  gm  <- .int_perprova(prove, v, "media")
  gmr <- .int_arr(gm, 2L)
  rap <- sweep(m$stampa, 2, gmr, "/") * 100
  rap[!is.finite(rap)] <- NA_real_
  gen <- .int_media(gmr)
  list(m = m, gm = gm, gmr = gmr, generale = gen,
       indice = .int_arr(rap, 0L),
       n100 = rowSums(rap >= 100, na.rm = TRUE),
       medio = .int_arr(m$media / gen * 100, 0L))
}

prove_ind <- function(prove, v, titolo = "") {
  a  <- .int_indici(prove, v)
  np <- length(prove)
  S  <- 18L + 7L * np + 14L
  o  <- order(toupper(a$m$nomi))

  righe <- vapply(seq_along(o), function(k) {
    i <- o[k]
    paste0(sprintf("%2d  ", k), .int_pad(a$m$nomi[i], 14L),
           paste(.int_val(a$indice[i, ], 0L, 7L), collapse = ""),
           sprintf("  |%3d |%4s |", as.integer(a$n100[i]),
                   if (is.na(a$medio[i])) "" else format(a$medio[i])))
  }, character(1))

  c(strrep("-", S),
    sprintf("    %s", titolo),
    strrep("-", S),
    paste0(.int_pad(tr(PROVE_ETICHETTA$ind), 18L),
           paste(vapply(seq_len(np), function(j) .int_rgt(sprintf("(%2d)", j), 7L),
                        character(1)), collapse = ""),
           sprintf("   (%2d)  (%2d)", np + 1L, np + 2L)),
    strrep("-", S),
    .int_gruppi5(righe),
    strrep("-", S),
    # the tail has one column more than the body: the mean and the C.V. of the
    # fields are aligned one space further right than the indices
    paste0(.int_pad(tr("          Media"), 19L), paste(.int_val(a$gm, 2L, 7L), collapse = ""),
           .int_val(a$generale, 2L, 12L)),
    paste0(.int_pad("          C. V.", 19L),
           paste(.int_val(.int_perprova(prove, v, "cv"), 2L, 7L), collapse = ""), " "),
    strrep("-", S),
    .int_legenda(prove,
      c(sprintf(tr("(%d)  Numero campi con indice >= 100"), np + 1L),
        sprintf(tr("(%d)  Indice medio della variet\u00e0"), np + 2L))))
}

prove_ind_df <- function(prove, v) {
  a  <- .int_indici(prove, v)
  o  <- order(toupper(a$m$nomi))
  cv <- .int_perprova(prove, v, "cv")
  out <- tr_nomi(data.frame(`n.` = seq_along(o), `Nome varieta'` = a$m$nomi[o],
                            stringsAsFactors = FALSE, check.names = FALSE))
  for (j in seq_along(prove)) out[[prove[[j]]$codice]] <- a$indice[o, j]
  out[[tr("Campi con indice >= 100")]] <- as.integer(a$n100[o])
  out[[tr("Indice medio")]] <- a$medio[o]
  add <- tr_nomi(data.frame(`n.` = c(NA_integer_, NA_integer_),
                            `Nome varieta'` = c(tr("Media del campo"), "C.V. %"),
                            stringsAsFactors = FALSE, check.names = FALSE))
  for (j in seq_along(prove)) add[[prove[[j]]$codice]] <- .int_arr(c(a$gm[j], cv[j]), 2L)
  add[[tr("Campi con indice >= 100")]] <- c(NA_integer_, NA_integer_)
  add[[tr("Indice medio")]] <- c(.int_arr(a$generale, 2L), NA_real_)
  rbind(out, add)
}

# ===========================================================================
#  SCOTT-KNOTT
#  Hierarchical grouping of the means without overlaps between groups
#  (Scott & Knott, Biometrics 1974). Error variance, degrees of freedom and
#  replicates of each trial come from the ANOVAs already computed and are
#  pooled into a common variance.
# ===========================================================================

#' @param medie vector of the means to group
#' @param var_media variance of the single mean (common MSE / no. of observations)
#' @param df_err degrees of freedom of the common error
prove_scott_knott <- function(medie, var_media, df_err, alpha = 0.05) {
  k <- length(medie)
  ord <- order(medie, decreasing = TRUE)
  y <- as.numeric(medie)[ord]
  if (k < 2L || !is.finite(var_media) || !is.finite(df_err))
    return(list(ordine = ord, gruppo = rep(1L, k), passi = NULL, sigma2 = NA_real_))

  s2 <- (sum((y - mean(y))^2) + df_err * var_media) / (k + df_err)
  gruppo <- integer(k); passi <- NULL; ng <- 0L
  coda <- list(c(1L, k)); nd <- 0L
  while (length(coda)) {
    seg <- coda[[1]]; coda <- coda[-1]
    i1 <- seg[1]; i2 <- seg[2]; kk <- i2 - i1 + 1L
    taglio <- NA_integer_
    if (kk >= 2L) {
      v <- y[i1:i2]; tot <- sum(v); best <- -Inf; jb <- NA_integer_
      for (j in seq_len(kk - 1L)) {
        s1 <- sum(v[1:j])
        b  <- s1^2 / j + (tot - s1)^2 / (kk - j) - tot^2 / kk
        if (b > best) { best <- b; jb <- j }
      }
      lam  <- (pi / (2 * (pi - 2))) * best / s2
      crit <- stats::qchisq(1 - alpha, df = kk / (pi - 2))
      nd <- nd + 1L
      passi <- rbind(passi, tr_nomi(data.frame(
        Divisione = nd, Da = i1, A = i2, `N. medie` = kk,
        Lambda = lam, `Chi quadro` = crit,
        Esito = if (lam > crit) sprintf(tr("divide dopo la %d^ media"), i1 + jb - 1L)
                else tr("gruppo omogeneo"),
        stringsAsFactors = FALSE, check.names = FALSE)))
      if (lam > crit) taglio <- jb
    }
    if (is.na(taglio)) { ng <- ng + 1L; gruppo[i1:i2] <- ng }
    else coda <- c(list(c(i1, i1 + taglio - 1L), c(i1 + taglio, i2)), coda)
  }
  list(ordine = ord, gruppo = gruppo, passi = passi, sigma2 = s2)
}

#' Common variance of a variety mean computed over all the trials.
prove_errore_comune <- function(prove, v) {
  s <- do.call(rbind, lapply(prove, function(p) p$stat[p$stat$variabile == v, ]))
  if (is.null(s) || !nrow(s)) return(list(mse = NA_real_, df = NA_real_, n = NA_real_))
  ok <- is.finite(s$mse) & is.finite(s$df) & s$df > 0
  if (!any(ok)) return(list(mse = NA_real_, df = NA_real_, n = NA_real_))
  list(mse = sum(s$mse[ok] * s$df[ok]) / sum(s$df[ok]),
       df  = sum(s$df[ok]),
       n   = sum(s$r[ok], na.rm = TRUE))
}

#' All the varieties present in the loaded trials, in alphabetical order.
#' Used to offer them for selection: the names need not be typed by hand
#' nor the column indicated, they are read from the trials already prepared.
prove_varieta <- function(prove) {
  nomi <- unique(unlist(lapply(prove, function(p) p$medie$nome)))
  nomi <- nomi[!is.na(nomi) & nzchar(trimws(nomi))]
  sort(nomi)
}

#' In how many trials each variety appears. With trials from different years
#' not all the varieties are everywhere, and knowing on how many trials the
#' mean of each one is computed changes the reading of the grouping.
prove_presenze <- function(prove, v) {
  m <- prove_matrice(prove, v)
  setNames(rowSums(!is.na(m$valori)), m$nomi)
}

#' @param genotipi names of the varieties to include (NULL = all)
prove_skt_calcola <- function(prove, v, alpha = 0.05, genotipi = NULL) {
  m   <- prove_matrice(prove, v)
  med <- m$media
  ok  <- !is.na(med)
  if (!is.null(genotipi) && length(genotipi))
    ok <- ok & toupper(trimws(m$nomi)) %in% toupper(trimws(genotipi))
  if (!any(ok))
    stop(sprintf(tr("%s: nessuna varieta' con dati fra quelle scelte."), v))
  err <- prove_errore_comune(prove, v)
  vm  <- if (is.finite(err$mse) && is.finite(err$n) && err$n > 0) err$mse / err$n else NA_real_
  sk  <- prove_scott_knott(med[ok], vm, err$df, alpha)
  nomi <- m$nomi[ok][sk$ordine]
  valori <- med[ok][sk$ordine]
  mg <- ave(valori, sk$gruppo, FUN = mean)
  list(carattere = v, nomi = nomi, media = valori, gruppo = sk$gruppo,
       media_gruppo = mg, prove = rowSums(!is.na(m$valori))[ok][sk$ordine],
       passi = sk$passi, mse = err$mse, df = err$df, n = err$n, var_media = vm,
       esclusi = m$nomi[!is.na(med) & !ok])
}

#' A Scott-Knott page for a trait: two columns with the mean of the group
#' next to that of the variety.
.int_skt_pagina <- function(prove, r, titolo, dec) {
  S <- 16L + 12L * 2L + 1L
  righe <- character(0)
  for (i in seq_along(r$nomi)) {
    if (i > 1L && r$gruppo[i] != r$gruppo[i - 1L]) righe <- c(righe, "")
    righe <- c(righe, .int_riga12(paste0(" ", r$nomi[i]),
                                  c(r$media_gruppo[i], r$media[i]),
                                  c(dec, dec), namew = 16L))
  }
  gen <- .int_media(.int_arr(r$media, dec))
  c(strrep("-", S),
    sprintf("   %s", titolo),
    strrep("-", S),
    .int_testata(c(r$carattere, r$carattere), tr(PROVE_ETICHETTA$skt), 16L),
    strrep("-", S),
    righe,
    strrep("-", S),
    .int_riga12(tr("     Media"), c(gen, gen), c(dec, dec), namew = 16L),
    strrep("-", S),
    .int_legenda(prove))
}

#' Scott-Knott on one or more traits: one page per trait, each with its own
#' grouping. The groups depend on the trait, so they cannot all be in the
#' same table.
#'
#' @param vars one or more traits
#' @param genotipi varieties to include (NULL = all those with data)
prove_skt <- function(prove, vars, titolo = "", alpha = 0.05, genotipi = NULL) {
  lapply(vars, function(v) {
    r <- prove_skt_calcola(prove, v, alpha, genotipi)
    tit <- if (length(vars) > 1L) sprintf("%s - %s", titolo, v) else titolo
    .int_skt_pagina(prove, r, tit, prove_dec(prove, v))
  })
}

prove_skt_df <- function(prove, vars, alpha = 0.05, genotipi = NULL) {
  do.call(rbind, lapply(vars, function(v) {
    r <- prove_skt_calcola(prove, v, alpha, genotipi)
    dec <- prove_dec(prove, v)
    tr_nomi(data.frame(Carattere = v, `Nome varieta'` = r$nomi, Gruppo = r$gruppo,
               `Media del gruppo` = .int_arr(r$media_gruppo, dec),
               Media = .int_arr(r$media, dec), `Prove con dato` = as.integer(r$prove),
               stringsAsFactors = FALSE, check.names = FALSE))
  }))
}

