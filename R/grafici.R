# ===========================================================================
#  R/grafici.R
#  Charts (since 09/12/2026, in place of the Mathematical transformations):
#  one or more columns of the active file, the chart type chosen from a list,
#  the chart on screen and in PDF (or PNG).
#
#  grafici_crea(d, opz, scuro) builds the chart and a note with the numbers
#  that go with it (means, correlations, tests); grafici_disegna() draws it
#  on the open device; grafici_pdf() and grafici_png() write it to file. The
#  charts are made with ggplot2, except the scatter plot matrix (base R
#  graphics). grafici_codice() (since 10/12/2026) writes the R script that
#  redraws the same chart outside the program.
# ===========================================================================

# The chart types: identifier, name and what is needed to make it.
GRAFICI_TIPI <- data.frame(
  id = c("istogramma", "densita", "boxplot", "violino", "punti", "barre_medie",
         "medie_errore", "classifica", "linee", "dispersione", "matrice_dispersione",
         "correlazioni", "qq", "interazione", "frequenze", "torta", "pca"),
  nome = c("Istogramma", "Curva di densita'", "Box plot", "Violin plot",
           "Punti singoli (strip chart)", "Barre delle medie con barre di errore",
           "Medie con barre di errore (punti)", "Classifica (barre orizzontali ordinate)",
           "Grafico a linee", "Diagramma di dispersione (X-Y)", "Matrice di dispersione",
           "Mappa delle correlazioni", "Grafico Q-Q normale (normalita')",
           "Grafico delle interazioni", "Barre delle frequenze", "Grafico a torta",
           "Biplot delle componenti principali"),
  aiuto = c(
    "Una o piu' colonne numeriche, un riquadro per colonna. Con il raggruppamento gli istogrammi dei gruppi si sovrappongono a colori.",
    "Una o piu' colonne numeriche: la distribuzione dei valori come curva continua (stima a nucleo). Con il raggruppamento una curva per gruppo.",
    "Una o piu' colonne numeriche: mediana, quartili ed estremi; il rombo bianco e' la media, i punti sono i valori anomali. Con il raggruppamento una scatola per gruppo.",
    "Come il box plot, con ai lati la forma della distribuzione dei valori.",
    "Ogni osservazione come un punto, per colonna o per gruppo; il segmento orizzontale e' la media.",
    "Media di ogni gruppo (o della colonna) con la barra di errore scelta: errore standard, deviazione standard o intervallo di confidenza al 95%.",
    "Come le barre delle medie, con un punto al posto della barra.",
    "Una colonna numerica e il raggruppamento (per esempio il genotipo): le medie dei gruppi in ordine, dalla maggiore alla minore; la linea tratteggiata e' la media generale.",
    "Asse X: una colonna (numerica o di testo, per esempio l'anno); asse Y: una o piu' colonne numeriche. Per ogni valore di X si unisce la media; con il raggruppamento una linea per gruppo.",
    "Asse X: una colonna numerica; asse Y: una o piu' colonne numeriche. Con la retta di regressione si leggono l'equazione, r e R2.",
    "Almeno due colonne numeriche: ogni coppia in un riquadro, con il coefficiente di correlazione di Pearson.",
    "Almeno due colonne numeriche: la correlazione di Pearson di ogni coppia, a colori, con il valore e gli asterischi di significativita' (* 5%, ** 1%, *** 0,1%).",
    "Una o piu' colonne numeriche: i quantili osservati contro quelli della distribuzione normale, con il test di Shapiro-Wilk. Se i punti stanno sulla retta i dati sono normali.",
    "Una colonna numerica, la colonna dell'asse X (per esempio l'anno) e il raggruppamento (per esempio il genotipo): una linea di medie per gruppo. Linee parallele = nessuna interazione.",
    "Una colonna, di solito di testo: quante volte compare ogni valore. Con il raggruppamento le barre si dividono per gruppo.",
    "Una colonna: la quota di ogni valore sul totale.",
    "Almeno due colonne numeriche: le osservazioni sui primi due assi delle componenti principali dei dati standardizzati, con le frecce delle colonne. Con il raggruppamento i punti sono colorati per gruppo."),
  stringsAsFactors = FALSE)

GRAFICI_PALETTE <- c("Classica" = "classica", "Okabe-Ito (leggibile anche dai daltonici)" = "okabe",
                     "Pastello" = "pastello", "Vivace" = "vivace", "Viridis" = "viridis",
                     "Toni di grigio" = "grigi")

# page format: width and height in inches
GRAFICI_FORMATI <- list(a4o = c(11.69, 8.27), a4v = c(8.27, 11.69), largo = c(13.33, 7.5))

#' The name of the chart type, in the active language.
grafici_nome <- function(tipo) {
  k <- match(tipo, GRAFICI_TIPI$id)
  if (is.na(k)) tipo else tr(GRAFICI_TIPI$nome[k])
}
#' What is needed for the chart type, in the active language.
grafici_aiuto <- function(tipo) {
  k <- match(tipo, GRAFICI_TIPI$id)
  if (is.na(k)) "" else tr(GRAFICI_TIPI$aiuto[k])
}

# --- tools -------------------------------------------------------------------

.gr_num <- function(v) {
  if (is.numeric(v)) return(as.numeric(v))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(v)))))
}

#' n colours of the chosen palette (just one: the main colour).
.gr_colori <- function(n, palette = "classica") {
  n <- max(1L, as.integer(n))
  if (n == 1L && palette %in% c("classica", "vivace")) return("#3a6ea5")
  switch(palette %||% "classica",
         okabe = rep_len(c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2",
                           "#D55E00", "#CC79A7", "#999999"), n),
         pastello = grDevices::hcl.colors(n, "Pastel 1"),
         vivace = grDevices::hcl.colors(n, "Dark 3"),
         viridis = grDevices::hcl.colors(n, "viridis"),
         grigi = grDevices::grey.colors(n, 0.25, 0.8),
         grDevices::hcl(h = seq(15, 375, length.out = n + 1L)[seq_len(n)], c = 100, l = 65))
}

#' The chart theme: light, or dark like the page.
.gr_tema <- function(scuro = FALSE, base = 13) {
  t <- ggplot2::theme_bw(base_size = base) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"),
                   panel.grid.minor = ggplot2::element_blank(),
                   strip.background = ggplot2::element_rect(fill = "#e3ecf6", colour = "#b8c4d0"),
                   strip.text = ggplot2::element_text(face = "bold"))
  if (isTRUE(scuro))
    t <- t + ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#1f252c", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#1f252c"),
      panel.border = ggplot2::element_rect(colour = "#56606b", fill = NA),
      panel.grid.major = ggplot2::element_line(colour = "#3a434d"),
      text = ggplot2::element_text(colour = "#e6e9ec"),
      axis.text = ggplot2::element_text(colour = "#c9d1d9"),
      axis.ticks = ggplot2::element_line(colour = "#56606b"),
      strip.background = ggplot2::element_rect(fill = "#2d4460", colour = "#3a434d"),
      strip.text = ggplot2::element_text(colour = "#e6e9ec", face = "bold"),
      legend.background = ggplot2::element_rect(fill = "#1f252c"),
      legend.key = ggplot2::element_rect(fill = "#1f252c", colour = NA))
  t
}

#' Summary of a group of values: mean and error bar.
#'   se = sd / sqrt(n); sd; ci = t(0.975; n - 1) * se
.gr_riassunto <- function(v, barre = "se") {
  v <- v[is.finite(v)]
  n <- length(v)
  m <- if (n) mean(v) else NA_real_
  s <- if (n > 1L) stats::sd(v) else NA_real_
  se <- s / sqrt(n)
  h <- switch(barre %||% "se", sd = s, ic = if (n > 1L) stats::qt(0.975, n - 1L) * se else NA_real_,
              no = NA_real_, se)
  c(n = n, media = m, ds = s, es = se, basso = m - h, alto = m + h)
}

#' A table as aligned text, for the note under the chart.
.gr_testo <- function(df, cifre = 4L) {
  if (is.null(df) || !nrow(df)) return(character(0))
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- signif(df[[j]], cifre)
  utils::capture.output(print(df, row.names = FALSE))
}

.gr_stelle <- function(p) ifelse(is.na(p), "", ifelse(p < 0.001, "***", ifelse(p < 0.01, "**",
                                                       ifelse(p < 0.05, "*", ""))))

# --- construction --------------------------------------------------------------

#' Builds the chart.
#'
#' @param d data.frame of the data (the active cases of the file)
#' @param opz list: tipo, y (columns to plot), x (column of the X axis, ""
#'   if not needed), gruppo ("" if none), titolo, xlab, ylab, palette,
#'   barre ("se", "sd", "ic", "no"), valori, retta, ordina (logical)
#' @param scuro TRUE for the colours of the dark theme (on screen)
#' @return list with oggetto (a ggplot, or a function that draws with base
#'   graphics) and nota (lines of text with the numbers of the chart)
grafici_crea <- function(d, opz, scuro = FALSE) {
  tipo <- opz$tipo %||% "boxplot"
  if (!tipo %in% GRAFICI_TIPI$id) stop(sprintf(tr("Tipo di grafico sconosciuto: %s"), tipo))
  y <- intersect(opz$y %||% character(0), names(d))
  if (!length(y)) stop(tr("Scegliere almeno una colonna da rappresentare."))
  x <- opz$x %||% ""; if (!x %in% names(d)) x <- ""
  g <- opz$gruppo %||% ""; if (!g %in% names(d)) g <- ""
  pal <- opz$palette %||% "classica"
  barre <- opz$barre %||% "se"
  serve_num <- !tipo %in% c("frequenze", "torta")
  if (serve_num) for (v in y)
    if (all(is.na(.gr_num(d[[v]]))))
      stop(sprintf(tr("La colonna %s non contiene numeri: questo grafico vuole colonne numeriche."), v))
  if (tipo %in% c("matrice_dispersione", "correlazioni", "pca") && length(y) < 2L)
    stop(tr("Questo grafico richiede almeno due colonne numeriche."))
  if (tipo %in% c("linee", "dispersione", "interazione") && !nzchar(x))
    stop(tr("Questo grafico richiede la colonna dell'asse X."))
  if (tipo %in% c("classifica", "interazione") && !nzchar(g))
    stop(tr("Questo grafico richiede la colonna per il raggruppamento."))
  if (tipo == "dispersione" && all(is.na(.gr_num(d[[x]]))))
    stop(tr("Nel diagramma di dispersione la colonna dell'asse X deve essere numerica."))

  gruppo <- if (nzchar(g)) {
    v <- trimws(as.character(d[[g]])); v[is.na(v) | !nzchar(v)] <- NA_character_
    factor(v, levels = unique(v[!is.na(v)][order(suppressWarnings(as.numeric(v[!is.na(v)])),
                                                v[!is.na(v)])]))
  } else NULL
  ng <- if (is.null(gruppo)) 1L else nlevels(gruppo)
  colori <- .gr_colori(if (is.null(gruppo)) length(y) else ng, pal)
  col1 <- .gr_colori(1L, pal)

  titolo <- trimws(opz$titolo %||% "")
  if (!nzchar(titolo))
    titolo <- paste0(grafici_nome(tipo), ": ", paste(y, collapse = ", "),
                     if (nzchar(g)) paste0(tr(" per "), g) else "")
  etx <- trimws(opz$xlab %||% ""); ety <- trimws(opz$ylab %||% "")
  tema <- .gr_tema(scuro)
  ruota <- ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))

  # the data in long form: one row per observation and column
  lungo <- function(cols = y) {
    out <- do.call(rbind, lapply(cols, function(v) data.frame(
      variabile = v, valore = .gr_num(d[[v]]),
      gruppo = if (is.null(gruppo)) factor("") else gruppo,
      asse_x = if (nzchar(x)) d[[x]] else NA, stringsAsFactors = FALSE)))
    out$variabile <- factor(out$variabile, levels = cols)
    out <- out[is.finite(out$valore) & !is.na(out$gruppo), , drop = FALSE]
    if (!nrow(out)) stop(tr("Nessun dato da rappresentare."))
    out
  }
  scala_fill <- function(n) ggplot2::scale_fill_manual(values = .gr_colori(n, pal), drop = FALSE)
  scala_col <- function(n) ggplot2::scale_colour_manual(values = .gr_colori(n, pal), drop = FALSE)
  etichette <- function(p, xd = NULL, yd = NULL)
    p + ggplot2::labs(title = titolo, x = if (nzchar(etx)) etx else xd,
                      y = if (nzchar(ety)) ety else yd)
  descr <- function(L) {
    s <- do.call(rbind, lapply(split(L, list(L$variabile, L$gruppo), drop = TRUE), function(z) {
      v <- z$valore
      data.frame(Colonna = as.character(z$variabile[1]),
                 Gruppo = as.character(z$gruppo[1]), n = length(v), Media = mean(v),
                 Mediana = stats::median(v), Dev_st = if (length(v) > 1L) stats::sd(v) else NA_real_,
                 Min = min(v), Max = max(v), stringsAsFactors = FALSE)
    }))
    if (is.null(gruppo)) s$Gruppo <- NULL
    tr_nomi(s)
  }
  nota <- character(0)

  oggetto <- switch(tipo,
    istogramma = {
      L <- lungo()
      nb <- max(5L, grDevices::nclass.Sturges(L$valore))
      p <- ggplot2::ggplot(L, ggplot2::aes(x = valore))
      p <- if (is.null(gruppo))
        p + ggplot2::geom_histogram(bins = nb, fill = col1, colour = "white")
      else p + ggplot2::geom_histogram(ggplot2::aes(fill = gruppo), bins = nb, alpha = 0.55,
                                       position = "identity", colour = NA) + scala_fill(ng) +
        ggplot2::labs(fill = g)
      nota <- .gr_testo(descr(L))
      etichette(p + ggplot2::facet_wrap(~variabile, scales = "free") + tema, tr("Valore"),
                tr("Frequenza"))
    },
    densita = {
      L <- lungo()
      p <- if (is.null(gruppo))
        ggplot2::ggplot(L, ggplot2::aes(x = valore)) +
          ggplot2::geom_density(fill = col1, colour = col1, alpha = 0.3, linewidth = 0.9)
      else ggplot2::ggplot(L, ggplot2::aes(x = valore, colour = gruppo, fill = gruppo)) +
        ggplot2::geom_density(alpha = 0.12, linewidth = 0.9) + scala_fill(ng) + scala_col(ng) +
        ggplot2::labs(fill = g, colour = g)
      nota <- .gr_testo(descr(L))
      etichette(p + ggplot2::facet_wrap(~variabile, scales = "free") + tema, tr("Valore"),
                tr("Densita'"))
    },
    boxplot = , violino = , punti = {
      L <- lungo()
      L$asse <- if (is.null(gruppo)) L$variabile else L$gruppo
      n_col <- if (is.null(gruppo)) length(y) else ng
      p <- ggplot2::ggplot(L, ggplot2::aes(x = asse, y = valore))
      if (tipo == "boxplot")
        p <- p + ggplot2::geom_boxplot(ggplot2::aes(fill = asse), outlier.alpha = 0.7, width = 0.65) +
          ggplot2::stat_summary(fun = mean, geom = "point", shape = 23, size = 2.6, fill = "white",
                                colour = "black")
      else if (tipo == "violino")
        p <- p + ggplot2::geom_violin(ggplot2::aes(fill = asse), alpha = 0.6, trim = FALSE) +
          ggplot2::geom_boxplot(width = 0.12, fill = "white", outlier.shape = NA)
      else
        # jitter with a fixed seed: on screen, in the PDF, in the PNG and in the R
        # code the points are in the same place
        p <- p + ggplot2::geom_point(ggplot2::aes(colour = asse),
                                     position = ggplot2::position_jitter(width = 0.15, height = 0, seed = 1),
                                     alpha = 0.75, size = 2) +
          ggplot2::stat_summary(fun = mean, geom = "crossbar", width = 0.5, linewidth = 0.4,
                                colour = if (scuro) "#e6e9ec" else "black")
      p <- p + scala_fill(n_col) + scala_col(n_col) + tema +
        ggplot2::theme(legend.position = "none")
      if (!is.null(gruppo) && ng > 6L) p <- p + ruota
      if (is.null(gruppo) && length(y) > 1L) p <- p + ggplot2::facet_wrap(~variabile, scales = "free")
      else if (!is.null(gruppo)) p <- p + ggplot2::facet_wrap(~variabile, scales = "free_y")
      nota <- .gr_testo(descr(L))
      etichette(p, if (is.null(gruppo)) "" else g, tr("Valore"))
    },
    barre_medie = , medie_errore = , classifica = {
      cols <- if (tipo == "classifica") y[1] else y
      L <- lungo(cols)
      S <- do.call(rbind, lapply(split(L, list(L$variabile, L$gruppo), drop = TRUE), function(z)
        data.frame(variabile = z$variabile[1], gruppo = z$gruppo[1],
                   t(.gr_riassunto(z$valore, barre)), stringsAsFactors = FALSE)))
      S$asse <- if (is.null(gruppo)) S$variabile else S$gruppo
      ordina <- isTRUE(opz$ordina) || tipo == "classifica"
      if (ordina) {
        primo <- S[S$variabile == cols[1], ]
        livelli <- as.character(primo$asse[order(primo$media, decreasing = tipo != "classifica")])
        S$asse <- factor(as.character(S$asse), levels = unique(c(livelli, as.character(S$asse))))
      }
      n_col <- if (is.null(gruppo)) length(cols) else ng
      con_barre <- barre != "no"
      # the value is written beyond the error bar, not on top of it
      S$pos <- ifelse(con_barre & is.finite(S$alto), pmax(S$media, S$alto), S$media)
      p <- ggplot2::ggplot(S, ggplot2::aes(x = asse, y = media))
      if (tipo == "medie_errore")
        p <- p + ggplot2::geom_point(ggplot2::aes(colour = asse), size = 3.2)
      else if (tipo == "classifica")
        # a ranking reads better with a single colour
        p <- p + ggplot2::geom_col(fill = col1, width = 0.7, colour = if (scuro) NA else "grey25",
                                   linewidth = 0.2)
      else p <- p + ggplot2::geom_col(ggplot2::aes(fill = asse), width = 0.7,
                                      colour = if (scuro) NA else "grey25", linewidth = 0.2)
      if (con_barre)
        p <- p + ggplot2::geom_errorbar(ggplot2::aes(ymin = basso, ymax = alto), width = 0.25,
                                        colour = if (scuro) "#e6e9ec" else "black", na.rm = TRUE)
      if (isTRUE(opz$valori))
        p <- p + ggplot2::geom_text(ggplot2::aes(y = pos, label = format(signif(media, 4))),
                                    vjust = if (tipo == "classifica") 0.5 else -0.6,
                                    hjust = if (tipo == "classifica") -0.2 else 0.5, size = 3.4,
                                    colour = if (scuro) "#e6e9ec" else "black")
      # a little space beyond the bars for the written values
      if (tipo != "medie_errore")
        p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.1)))
      if (tipo == "classifica") {
        p <- p + ggplot2::geom_hline(yintercept = mean(L$valore), linetype = 2,
                                     colour = if (scuro) "#e6e9ec" else "grey30") +
          ggplot2::coord_flip()
      }
      p <- p + scala_fill(n_col) + scala_col(n_col) + tema +
        ggplot2::theme(legend.position = "none")
      if (tipo != "classifica" && !is.null(gruppo) && ng > 6L) p <- p + ruota
      if (length(cols) > 1L) p <- p + ggplot2::facet_wrap(~variabile, scales = "free_y")
      barra_nome <- switch(barre, sd = tr("deviazione standard"), ic = tr("intervallo di confidenza al 95%"),
                           no = "", tr("errore standard"))
      tab <- tr_nomi(data.frame(Colonna = as.character(S$variabile), Gruppo = as.character(S$asse),
                                n = S$n, Media = S$media, Dev_st = S$ds, Errore_st = S$es,
                                stringsAsFactors = FALSE))
      nota <- c(if (con_barre) sprintf(tr("Barre di errore: %s."), barra_nome), .gr_testo(tab))
      etichette(p, if (is.null(gruppo)) "" else g,
                if (tipo == "classifica") cols[1] else tr("Media"))
    },
    linee = , interazione = {
      cols <- if (tipo == "interazione") y[1] else y
      L <- lungo(cols)
      L <- L[!is.na(L$asse_x) & nzchar(trimws(as.character(L$asse_x))), , drop = FALSE]
      if (!nrow(L)) stop(tr("Nessun dato da rappresentare."))
      xnum <- .gr_num(L$asse_x)
      numerica <- all(is.finite(xnum))
      chiave <- if (numerica) xnum else as.character(L$asse_x)
      S <- stats::aggregate(L$valore, by = list(variabile = L$variabile, gruppo = L$gruppo, x = chiave),
                            FUN = mean)
      names(S)[4] <- "media"
      if (!numerica) {
        liv <- unique(as.character(L$asse_x))
        liv <- liv[order(suppressWarnings(as.numeric(liv)), liv)]
        S$x <- factor(S$x, levels = liv)
      }
      S <- S[order(S$variabile, S$gruppo, S$x), ]
      p <- if (is.null(gruppo))
        ggplot2::ggplot(S, ggplot2::aes(x = x, y = media, group = variabile)) +
          ggplot2::geom_line(colour = col1, linewidth = 1) + ggplot2::geom_point(colour = col1, size = 2.6)
      else ggplot2::ggplot(S, ggplot2::aes(x = x, y = media, colour = gruppo, group = gruppo)) +
        ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 2.4) + scala_col(ng) +
        ggplot2::labs(colour = g)
      if (isTRUE(opz$valori))
        p <- p + ggplot2::geom_text(ggplot2::aes(label = format(signif(media, 4))), vjust = -0.8,
                                    size = 3.2, show.legend = FALSE)
      if (length(cols) > 1L) p <- p + ggplot2::facet_wrap(~variabile, scales = "free_y")
      nota <- sprintf(tr("Punti: %d medie, calcolate su %d osservazioni."), nrow(S), nrow(L))
      etichette(p + tema, x, if (length(cols) == 1L) cols else tr("Media"))
    },
    dispersione = {
      L <- lungo()
      L$xv <- .gr_num(L$asse_x)
      L <- L[is.finite(L$xv), , drop = FALSE]
      if (!nrow(L)) stop(tr("Nessun dato da rappresentare."))
      p <- if (is.null(gruppo))
        ggplot2::ggplot(L, ggplot2::aes(x = xv, y = valore)) +
          ggplot2::geom_point(colour = col1, alpha = 0.8, size = 2.2)
      else ggplot2::ggplot(L, ggplot2::aes(x = xv, y = valore)) +
        ggplot2::geom_point(ggplot2::aes(colour = gruppo), alpha = 0.85, size = 2.2) + scala_col(ng) +
        ggplot2::labs(colour = g)
      stat <- do.call(rbind, lapply(split(L, L$variabile, drop = TRUE), function(z) {
        n <- nrow(z)
        if (n < 3L) return(data.frame(variabile = z$variabile[1], n = n, a = NA, b = NA, r = NA,
                                      R2 = NA, p = NA, etichetta = ""))
        m <- stats::lm(valore ~ xv, data = z)
        co <- stats::coef(m); r <- stats::cor(z$xv, z$valore)
        pv <- tryCatch(summary(m)$coefficients[2, 4], error = function(e) NA_real_)
        data.frame(variabile = z$variabile[1], n = n, a = co[1], b = co[2], r = r, R2 = r^2, p = pv,
                   etichetta = sprintf("y = %s %s %s x\nr = %.3f   R2 = %.3f   p = %s",
                                       format(signif(co[1], 4)), if (co[2] < 0) "-" else "+",
                                       format(signif(abs(co[2]), 4)), r, r^2,
                                       format.pval(pv, digits = 2, eps = 1e-4)))
      }))
      if (isTRUE(opz$retta) && any(stat$n >= 3L)) {
        p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                                      colour = if (scuro) "#f0b27a" else "#b03a2e", fill = "grey60",
                                      alpha = 0.25, linewidth = 1) +
          ggplot2::geom_text(data = stat, ggplot2::aes(label = etichetta), x = -Inf, y = Inf,
                             hjust = -0.05, vjust = 1.2, size = 3.4, inherit.aes = FALSE,
                             colour = if (scuro) "#e6e9ec" else "black")
      }
      if (length(y) > 1L) p <- p + ggplot2::facet_wrap(~variabile, scales = "free_y")
      tab <- tr_nomi(data.frame(Colonna = as.character(stat$variabile), n = stat$n,
                                Intercetta = stat$a, Pendenza = stat$b, r = stat$r, R2 = stat$R2,
                                p = stat$p, stringsAsFactors = FALSE))
      nota <- c(tr("Regressione lineare y = a + b x (minimi quadrati):"), .gr_testo(tab))
      etichette(p + tema, x, if (length(y) == 1L) y else tr("Valore"))
    },
    correlazioni = {
      M <- as.data.frame(lapply(y, function(v) .gr_num(d[[v]])), col.names = y, check.names = FALSE)
      r <- suppressWarnings(stats::cor(M, use = "pairwise.complete.obs"))
      n <- crossprod(!is.na(M))
      tt <- abs(r) * sqrt(pmax(n - 2, 1)) / sqrt(pmax(1 - r^2, 1e-12))
      pv <- 2 * stats::pt(tt, pmax(n - 2, 1), lower.tail = FALSE); diag(pv) <- NA
      L <- data.frame(riga = factor(rep(y, times = length(y)), levels = rev(y)),
                      colonna = factor(rep(y, each = length(y)), levels = y),
                      r = as.vector(r), p = as.vector(pv))
      L$etichetta <- ifelse(is.na(L$r), "", paste0(sprintf("%.2f", L$r), .gr_stelle(L$p)))
      p <- ggplot2::ggplot(L, ggplot2::aes(x = colonna, y = riga, fill = r)) +
        ggplot2::geom_tile(colour = "white") +
        ggplot2::geom_text(ggplot2::aes(label = etichetta), size = 3.6,
                           colour = ifelse(!is.na(L$r) & abs(L$r) > 0.6, "white", "black")) +
        ggplot2::scale_fill_gradient2(low = "#2166ac", mid = "#f7f7f7", high = "#b2182b",
                                      limits = c(-1, 1), name = "r") +
        ggplot2::coord_equal() + tema + ruota
      sup <- which(upper.tri(r), arr.ind = TRUE)
      tab <- tr_nomi(data.frame(Colonna_1 = y[sup[, 1]], Colonna_2 = y[sup[, 2]], n = n[sup],
                                r = r[sup], p = pv[sup], stringsAsFactors = FALSE))
      nota <- c(tr("Correlazioni di Pearson sulle coppie di valori presenti; p dal test t con n - 2 gradi di liberta'."),
                .gr_testo(tab))
      etichette(p, "", "")
    },
    qq = {
      L <- lungo()
      sw <- do.call(rbind, lapply(split(L, L$variabile, drop = TRUE), function(z) {
        v <- z$valore
        t <- if (length(v) >= 3L && length(v) <= 5000L && stats::sd(v) > 0)
          tryCatch(stats::shapiro.test(v), error = function(e) NULL) else NULL
        data.frame(variabile = as.character(z$variabile[1]), n = length(v),
                   W = if (is.null(t)) NA_real_ else unname(t$statistic),
                   p = if (is.null(t)) NA_real_ else t$p.value, stringsAsFactors = FALSE)
      }))
      etich <- stats::setNames(sprintf("%s\nShapiro-Wilk W = %s, p = %s", sw$variabile,
                                       ifelse(is.na(sw$W), "-", sprintf("%.3f", sw$W)),
                                       ifelse(is.na(sw$p), "-", format.pval(sw$p, digits = 3, eps = 1e-4))),
                               sw$variabile)
      p <- if (is.null(gruppo))
        ggplot2::ggplot(L, ggplot2::aes(sample = valore)) +
          ggplot2::stat_qq(colour = col1, size = 2) +
          ggplot2::stat_qq_line(colour = if (scuro) "#f0b27a" else "#b03a2e", linewidth = 0.9)
      else ggplot2::ggplot(L, ggplot2::aes(sample = valore, colour = gruppo)) +
        ggplot2::stat_qq(size = 2) + ggplot2::stat_qq_line(linewidth = 0.8) + scala_col(ng) +
        ggplot2::labs(colour = g)
      p <- p + ggplot2::facet_wrap(~variabile, scales = "free",
                                   labeller = ggplot2::as_labeller(etich)) + tema
      tab <- tr_nomi(data.frame(Colonna = sw$variabile, n = sw$n, W = sw$W, p = sw$p,
                                Esito = ifelse(is.na(sw$p), "",
                                               ifelse(sw$p < 0.05, tr("non normale (p < 0,05)"),
                                                      tr("normalita' accettata"))),
                                stringsAsFactors = FALSE))
      nota <- c(tr("Test di Shapiro-Wilk: l'ipotesi e' che i dati vengano da una distribuzione normale; con p < 0,05 si rifiuta."),
                .gr_testo(tab))
      etichette(p, tr("Quantili teorici della normale"), tr("Quantili osservati"))
    },
    frequenze = , torta = {
      v <- trimws(as.character(d[[y[1]]])); v[is.na(v) | !nzchar(v)] <- tr("(mancante)")
      liv <- unique(v); liv <- liv[order(suppressWarnings(as.numeric(liv)), liv)]
      if (tipo == "torta" || is.null(gruppo)) {
        tb <- as.data.frame(table(factor(v, levels = liv)), stringsAsFactors = FALSE)
        names(tb) <- c("livello", "n")
        if (isTRUE(opz$ordina)) tb <- tb[order(-tb$n), ]
        tb$livello <- factor(tb$livello, levels = tb$livello)
        tb$quota <- 100 * tb$n / sum(tb$n)
        if (tipo == "torta") {
          p <- ggplot2::ggplot(tb, ggplot2::aes(x = "", y = n, fill = livello)) +
            ggplot2::geom_col(width = 1, colour = "white") + ggplot2::coord_polar(theta = "y") +
            ggplot2::geom_text(ggplot2::aes(label = sprintf("%.1f%%", quota)),
                               position = ggplot2::position_stack(vjust = 0.5), size = 3.6) +
            scala_fill(nrow(tb)) + ggplot2::labs(fill = y[1]) + tema +
            ggplot2::theme(axis.text = ggplot2::element_blank(), axis.ticks = ggplot2::element_blank(),
                           panel.grid = ggplot2::element_blank(), panel.border = ggplot2::element_blank())
          p <- etichette(p, "", "")
        } else {
          p <- ggplot2::ggplot(tb, ggplot2::aes(x = livello, y = n)) +
            ggplot2::geom_col(fill = col1, width = 0.7) + tema
          if (isTRUE(opz$valori))
            p <- p + ggplot2::geom_text(ggplot2::aes(label = n), vjust = -0.5, size = 3.4,
                                        colour = if (scuro) "#e6e9ec" else "black")
          if (nrow(tb) > 6L) p <- p + ruota
          p <- etichette(p, y[1], tr("Frequenza"))
        }
        nota <- .gr_testo(tr_nomi(data.frame(Valore = as.character(tb$livello), Frequenza = tb$n,
                                              Percento = tb$quota, stringsAsFactors = FALSE)))
        p
      } else {
        ok <- !is.na(gruppo)
        tb <- as.data.frame(table(livello = factor(v[ok], levels = liv), gruppo = gruppo[ok]),
                            stringsAsFactors = FALSE)
        names(tb)[3] <- "n"
        p <- ggplot2::ggplot(tb, ggplot2::aes(x = livello, y = n, fill = gruppo)) +
          ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), width = 0.75) +
          scala_fill(ng) + ggplot2::labs(fill = g) + tema
        if (length(liv) > 6L) p <- p + ruota
        nota <- .gr_testo(tr_nomi(data.frame(Valore = tb$livello, Gruppo = tb$gruppo,
                                              Frequenza = tb$n, stringsAsFactors = FALSE)))
        etichette(p, y[1], tr("Frequenza"))
      }
    },
    pca = {
      M <- as.data.frame(lapply(y, function(v) .gr_num(d[[v]])), col.names = y, check.names = FALSE)
      ok <- stats::complete.cases(M) & (if (is.null(gruppo)) TRUE else !is.na(gruppo))
      M <- M[ok, , drop = FALSE]
      if (nrow(M) < 3L) stop(tr("Servono almeno tre righe con tutte le colonne compilate."))
      costanti <- vapply(M, function(v) stats::sd(v) == 0, logical(1))
      if (any(costanti)) stop(sprintf(tr("Colonne senza variabilita': %s"), paste(y[costanti], collapse = ", ")))
      pc <- stats::prcomp(M, center = TRUE, scale. = TRUE)
      var <- 100 * pc$sdev^2 / sum(pc$sdev^2)
      S <- data.frame(PC1 = pc$x[, 1], PC2 = pc$x[, 2],
                      gruppo = if (is.null(gruppo)) factor("") else droplevels(gruppo[ok]))
      k <- max(abs(S$PC1), abs(S$PC2)) / max(abs(pc$rotation[, 1:2])) * 0.8
      Fr <- data.frame(nome = y, PC1 = pc$rotation[, 1] * k, PC2 = pc$rotation[, 2] * k)
      p <- if (is.null(gruppo))
        ggplot2::ggplot(S, ggplot2::aes(x = PC1, y = PC2)) + ggplot2::geom_point(colour = col1, alpha = 0.8, size = 2.2)
      else ggplot2::ggplot(S, ggplot2::aes(x = PC1, y = PC2)) +
        ggplot2::geom_point(ggplot2::aes(colour = gruppo), alpha = 0.85, size = 2.2) +
        scala_col(nlevels(S$gruppo)) + ggplot2::labs(colour = g)
      freccia <- if (scuro) "#f0b27a" else "#b03a2e"
      p <- p + ggplot2::geom_hline(yintercept = 0, linetype = 3, colour = "grey50") +
        ggplot2::geom_vline(xintercept = 0, linetype = 3, colour = "grey50") +
        ggplot2::geom_segment(data = Fr, ggplot2::aes(x = 0, y = 0, xend = PC1, yend = PC2),
                              arrow = grid::arrow(length = grid::unit(0.18, "cm")), colour = freccia,
                              linewidth = 0.8, inherit.aes = FALSE) +
        ggplot2::geom_text(data = Fr, ggplot2::aes(x = PC1 * 1.1, y = PC2 * 1.1, label = nome),
                           colour = freccia, fontface = "bold", size = 3.6, inherit.aes = FALSE) +
        tema
      nota <- c(sprintf(tr("Componenti principali dei dati standardizzati (%d righe complete): PC1 %.1f%%, PC2 %.1f%% della variabilita'."),
                        nrow(M), var[1], var[2]),
                .gr_testo(tr_nomi(data.frame(Colonna = y, PC1 = pc$rotation[, 1],
                                             PC2 = pc$rotation[, 2], stringsAsFactors = FALSE))))
      etichette(p, sprintf("PC1 (%.1f%%)", var[1]), sprintf("PC2 (%.1f%%)", var[2]))
    },
    matrice_dispersione = {
      M <- as.data.frame(lapply(y, function(v) .gr_num(d[[v]])), col.names = y, check.names = FALSE)
      ok <- if (is.null(gruppo)) rep(TRUE, nrow(M)) else !is.na(gruppo)
      M <- M[ok, , drop = FALSE]
      colp <- if (is.null(gruppo)) col1 else colori[as.integer(gruppo[ok])]
      r <- suppressWarnings(stats::cor(M, use = "pairwise.complete.obs"))
      nota <- c(tr("Sopra la diagonale la correlazione di Pearson di ogni coppia."),
                .gr_testo(as.data.frame(round(r, 3))))
      fg <- if (scuro) "#e6e9ec" else "#222222"
      function() {
        graphics::par(bg = if (scuro) "#1f252c" else "white", fg = fg, col.axis = fg, col.lab = fg,
                      col.main = fg)
        pannello_r <- function(xx, yy, ...) {
          u <- graphics::par("usr"); on.exit(graphics::par(usr = u))
          graphics::par(usr = c(0, 1, 0, 1))
          k <- stats::cor(xx, yy, use = "pairwise.complete.obs")
          graphics::text(0.5, 0.5, sprintf("%.2f", k), cex = 0.9 + 1.6 * abs(k),
                         col = if (is.na(k)) fg else if (k < 0) "#2166ac" else "#b2182b")
        }
        con_legenda <- !is.null(gruppo)
        graphics::pairs(M, pch = 19, col = grDevices::adjustcolor(colp, 0.75), cex = 0.8,
                        upper.panel = pannello_r, gap = 0.4, main = titolo,
                        oma = c(if (con_legenda) 7 else 3, 3, 5, 3))
        if (con_legenda) {
          # the legend under the matrix, on a panel that covers the whole page
          lv <- levels(gruppo)[levels(gruppo) %in% as.character(gruppo[ok])]
          graphics::par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)
          graphics::plot(0, 0, type = "n", bty = "n", xaxt = "n", yaxt = "n", xlab = "", ylab = "")
          graphics::legend("bottom", legend = lv, col = colori[match(lv, levels(gruppo))], pch = 19,
                           bty = "n", cex = 0.8, horiz = length(lv) <= 8L,
                           ncol = if (length(lv) <= 8L) 1L else min(8L, length(lv)),
                           title = g, text.col = fg, title.col = fg)
        }
      }
    })
  list(oggetto = oggetto, nota = paste(nota, collapse = "\n"), tipo = tipo)
}

#' Draws the chart on the open device.
grafici_disegna <- function(g) {
  if (is.function(g$oggetto)) g$oggetto() else print(g$oggetto)
  invisible(NULL)
}

#' The chart in a PDF file.
#' @param formato "a4o" (A4 landscape), "a4v" (A4 portrait), "largo" (16:9)
grafici_pdf <- function(g, file, formato = "a4o") {
  dim <- GRAFICI_FORMATI[[formato %||% "a4o"]] %||% GRAFICI_FORMATI$a4o
  if (isTRUE(capabilities("cairo")))
    grDevices::cairo_pdf(file, width = dim[1], height = dim[2])
  else grDevices::pdf(file, width = dim[1], height = dim[2])
  on.exit(grDevices::dev.off())
  grafici_disegna(g)
  invisible(file)
}

#' The chart in a PNG file at 200 dots per inch.
grafici_png <- function(g, file, formato = "a4o") {
  dim <- GRAFICI_FORMATI[[formato %||% "a4o"]] %||% GRAFICI_FORMATI$a4o
  grDevices::png(file, width = dim[1], height = dim[2], units = "in", res = 200,
                 type = if (isTRUE(capabilities("cairo"))) "cairo" else "windows")
  on.exit(grDevices::dev.off())
  grafici_disegna(g)
  invisible(file)
}

# --- R code of the chart (since 10/12/2026) --------------------------------------
# "Scarica il codice R" (Download the R code): an R script that redraws the
# chart outside the program, on a white background like the PDF, with the
# columns used (the active cases) inside it. The script repeats step by step
# what grafici_crea() does for the same chart type; tests/collaudo_novita.R
# compares the image drawn by the script with the one of the program, byte
# by byte, for all the types. If a chart is changed in grafici_crea(), it
# must be changed here too.

#' An R value written as code (quoted text, number, vector).
.gc_lett <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = " ")

#' A data column written as code, on several lines.
.gc_colonna <- function(v) {
  if (is.factor(v) || inherits(v, c("Date", "POSIXt"))) v <- as.character(v)
  paste(sub(" +$", "", deparse(unname(v), width.cutoff = 90L)), collapse = "\n    ")
}

#' The R script of the chart.
#'
#' @param d,opz as in grafici_crea()
#' @param formato PDF page ("a4o", "a4v", "largo"), for the line that saves it
#' @param origine name of the data file, for the comment at the top
#' @return the text of the script
grafici_codice <- function(d, opz, formato = "a4o", origine = "") {
  # the same checks as the chart on screen; the note goes at the end of the script
  g0 <- grafici_crea(d, opz, scuro = FALSE)
  tipo <- g0$tipo
  y <- intersect(opz$y %||% character(0), names(d))
  x <- opz$x %||% ""; if (!x %in% names(d)) x <- ""
  g <- opz$gruppo %||% ""; if (!g %in% names(d)) g <- ""
  pal <- opz$palette %||% "classica"
  barre <- opz$barre %||% "se"
  L <- .gc_lett
  com <- function(testo) paste("#", testo)
  # the pieces of a ggplot joined with +, one per line
  piu <- function(...) { p <- c(...); paste(p[nzchar(p)], collapse = " +\n  ") }
  gg <- function(...) paste0("grafico <- ", piu(...))

  gruppo <- if (nzchar(g)) {
    v <- trimws(as.character(d[[g]])); v[is.na(v) | !nzchar(v)] <- NA_character_
    factor(v, levels = unique(v[!is.na(v)][order(suppressWarnings(as.numeric(v[!is.na(v)])),
                                                v[!is.na(v)])]))
  } else NULL
  ng <- if (is.null(gruppo)) 1L else nlevels(gruppo)
  col1 <- L(.gr_colori(1L, pal))
  sc_fill <- function(n) paste0("scale_fill_manual(values = ", L(.gr_colori(n, pal)), ", drop = FALSE)")
  sc_col <- function(n) paste0("scale_colour_manual(values = ", L(.gr_colori(n, pal)), ", drop = FALSE)")
  titolo <- trimws(opz$titolo %||% "")
  if (!nzchar(titolo))
    titolo <- paste0(grafici_nome(tipo), ": ", paste(y, collapse = ", "),
                     if (nzchar(g)) paste0(tr(" per "), g) else "")
  etx <- trimws(opz$xlab %||% ""); ety <- trimws(opz$ylab %||% "")
  etichette <- function(xd, yd)
    paste0("labs(title = ", L(titolo), ", x = ", L(if (nzchar(etx)) etx else xd),
           ", y = ", L(if (nzchar(ety)) ety else yd), ")")
  etichetta_g <- function(...) paste0("labs(", paste0(c(...), " = ", L(g), collapse = ", "), ")")
  ruota <- "theme(axis.text.x = element_text(angle = 45, hjust = 1))"
  pagina <- switch(formato %||% "a4o", a4v = tr("A4 verticale"), largo = tr("16:9 (presentazioni)"),
                   tr("A4 orizzontale"))
  dim <- GRAFICI_FORMATI[[formato %||% "a4o"]] %||% GRAFICI_FORMATI$a4o
  file_pdf <- paste0(tr("grafico_"), tipo, ".pdf")

  # ------- header and data ---
  usate <- unique(c(y, if (nzchar(x)) x, if (nzchar(g)) g))
  righe_dati <- vapply(usate, function(cn)
    paste0("  ", deparse(as.name(cn), backtick = TRUE), " = ", .gc_colonna(d[[cn]]), ","), "")
  testa <- c(
    com(sprintf(tr("Codice R del grafico, scritto da CreaStat il %s."), format(Sys.Date(), "%d/%m/%Y"))),
    com(paste0(tr("Tipo di grafico"), ": ", grafici_nome(tipo))),
    com(tr("Rifa' lo stesso grafico del programma, su fondo bianco come il PDF.")),
    com(tr("Serve R con il pacchetto ggplot2 (install.packages(\"ggplot2\")); si esegue tutto lo script (in RStudio: Source).")),
    "",
    "library(ggplot2)",
    "",
    com(paste0(sprintf(tr("Dati: %d righe, le colonne usate dal grafico"), nrow(d)),
               if (nzchar(origine)) paste0(" (", origine, ")") else "")),
    "dati <- data.frame(",
    unname(righe_dati),
    "  check.names = FALSE, stringsAsFactors = FALSE)",
    com(tr("Per usare un altro file con le stesse colonne (read.csv2 per i CSV con il punto e virgola):")),
    com("dati <- read.csv(\"file.csv\", check.names = FALSE)"),
    "")

  # -------- data preparation ---
  prep <- c(
    com(tr("Preparazione dei dati, come nel programma")),
    if (!tipo %in% c("frequenze", "torta")) c(
      com(tr("I numeri scritti come testo, anche con la virgola decimale, diventano numeri")),
      "numero <- function(v) if (is.numeric(v)) as.numeric(v) else",
      "  suppressWarnings(as.numeric(gsub(\",\", \".\", trimws(as.character(v)))))"),
    if (!is.null(gruppo)) c(
      com(tr("I gruppi, nell'ordine del programma: prima i numeri, poi i testi in ordine alfabetico")),
      paste0("gruppo <- trimws(as.character(dati[[", L(g), "]]))"),
      "gruppo[is.na(gruppo) | gruppo == \"\"] <- NA",
      "presenti <- gruppo[!is.na(gruppo)]",
      "gruppo <- factor(gruppo, levels = unique(presenti[order(suppressWarnings(as.numeric(presenti)), presenti)]))"),
    "")
  lungo_cod <- function(cols) c(
    com(tr("Una riga per ogni valore di ogni colonna")),
    paste0("colonne <- ", L(cols)),
    "lungo <- do.call(rbind, lapply(colonne, function(v) data.frame(",
    paste0("  variabile = v, valore = numero(dati[[v]]), gruppo = ",
           if (is.null(gruppo)) "factor(\"\")" else "gruppo", ","),
    paste0("  asse_x = ", if (nzchar(x)) paste0("dati[[", L(x), "]]") else "NA",
           ", stringsAsFactors = FALSE)))"),
    "lungo$variabile <- factor(lungo$variabile, levels = colonne)",
    "lungo <- lungo[is.finite(lungo$valore) & !is.na(lungo$gruppo), , drop = FALSE]")
  tema_cod <- c(
    "",
    com(tr("L'aspetto dei grafici del programma")),
    "tema <- theme_bw(base_size = 13) +",
    "  theme(plot.title = element_text(face = \"bold\"), panel.grid.minor = element_blank(),",
    "        strip.background = element_rect(fill = \"#e3ecf6\", colour = \"#b8c4d0\"),",
    "        strip.text = element_text(face = \"bold\"))",
    "",
    com(tr("Il grafico")))

  # ------- the chart, type by type as in grafici_crea() ---
  corpo <- switch(tipo,
    istogramma = c(lungo_cod(y), tema_cod,
      "classi <- max(5L, nclass.Sturges(lungo$valore))",
      gg("ggplot(lungo, aes(x = valore))",
         if (is.null(gruppo)) paste0("geom_histogram(bins = classi, fill = ", col1, ", colour = \"white\")")
         else c("geom_histogram(aes(fill = gruppo), bins = classi, alpha = 0.55, position = \"identity\", colour = NA)",
                sc_fill(ng), etichetta_g("fill")),
         "facet_wrap(~variabile, scales = \"free\")", "tema", etichette(tr("Valore"), tr("Frequenza")))),
    densita = c(lungo_cod(y), tema_cod,
      gg(if (is.null(gruppo))
           c("ggplot(lungo, aes(x = valore))",
             paste0("geom_density(fill = ", col1, ", colour = ", col1, ", alpha = 0.3, linewidth = 0.9)"))
         else c("ggplot(lungo, aes(x = valore, colour = gruppo, fill = gruppo))",
                "geom_density(alpha = 0.12, linewidth = 0.9)", sc_fill(ng), sc_col(ng),
                etichetta_g("fill", "colour")),
         "facet_wrap(~variabile, scales = \"free\")", "tema", etichette(tr("Valore"), tr("Densita'")))),
    boxplot = , violino = , punti = {
      n_col <- if (is.null(gruppo)) length(y) else ng
      c(lungo_cod(y), paste0("lungo$asse <- lungo$", if (is.null(gruppo)) "variabile" else "gruppo"),
        tema_cod,
        gg("ggplot(lungo, aes(x = asse, y = valore))",
           switch(tipo,
             boxplot = c("geom_boxplot(aes(fill = asse), outlier.alpha = 0.7, width = 0.65)",
                         "stat_summary(fun = mean, geom = \"point\", shape = 23, size = 2.6, fill = \"white\", colour = \"black\")"),
             violino = c("geom_violin(aes(fill = asse), alpha = 0.6, trim = FALSE)",
                         "geom_boxplot(width = 0.12, fill = \"white\", outlier.shape = NA)"),
             c("geom_point(aes(colour = asse), position = position_jitter(width = 0.15, height = 0, seed = 1),\n             alpha = 0.75, size = 2)",
               "stat_summary(fun = mean, geom = \"crossbar\", width = 0.5, linewidth = 0.4, colour = \"black\")")),
           # the program has both scales; here only the one that has a colour to give
           if (tipo == "punti") sc_col(n_col) else sc_fill(n_col),
           "tema", "theme(legend.position = \"none\")",
           if (!is.null(gruppo) && ng > 6L) ruota,
           if (is.null(gruppo) && length(y) > 1L) "facet_wrap(~variabile, scales = \"free\")"
           else if (!is.null(gruppo)) "facet_wrap(~variabile, scales = \"free_y\")",
           etichette(if (is.null(gruppo)) "" else g, tr("Valore"))))
    },
    barre_medie = , medie_errore = , classifica = {
      cols <- if (tipo == "classifica") y[1] else y
      n_col <- if (is.null(gruppo)) length(cols) else ng
      con_barre <- barre != "no"
      barra_nome <- switch(barre, sd = tr("deviazione standard"), ic = tr("intervallo di confidenza al 95%"),
                           no = "", tr("errore standard"))
      ordina <- isTRUE(opz$ordina) || tipo == "classifica"
      mezza_barra <- switch(barre, sd = "s", ic = "if (n > 1L) qt(0.975, n - 1L) * se else NA_real_",
                            no = "NA_real_", "se")
      c(lungo_cod(cols), "",
        com(if (con_barre) sprintf(tr("Media e barra di errore (%s) di ogni gruppo"), barra_nome)
            else tr("Media di ogni gruppo")),
        "riassunto <- function(v) {",
        "  v <- v[is.finite(v)]",
        "  n <- length(v)",
        "  m <- if (n) mean(v) else NA_real_",
        "  s <- if (n > 1L) sd(v) else NA_real_",
        "  se <- s / sqrt(n)",
        paste0("  h <- ", mezza_barra),
        "  c(n = n, media = m, ds = s, es = se, basso = m - h, alto = m + h)",
        "}",
        "medie <- do.call(rbind, lapply(split(lungo, list(lungo$variabile, lungo$gruppo), drop = TRUE),",
        "  function(z) data.frame(variabile = z$variabile[1], gruppo = z$gruppo[1], t(riassunto(z$valore)),",
        "                         stringsAsFactors = FALSE)))",
        paste0("medie$asse <- medie$", if (is.null(gruppo)) "variabile" else "gruppo"),
        if (ordina) c(
          com(if (tipo == "classifica")
                tr("Dalla media minore alla maggiore: con gli assi scambiati la maggiore sta in cima")
              else tr("In ordine dalla media maggiore alla minore")),
          "primo <- medie[medie$variabile == colonne[1], ]",
          paste0("livelli <- as.character(primo$asse[order(primo$media, decreasing = ",
                 if (tipo == "classifica") "FALSE" else "TRUE", ")])"),
          "medie$asse <- factor(as.character(medie$asse), levels = unique(c(livelli, as.character(medie$asse))))"),
        if (isTRUE(opz$valori)) c(
          com(tr("Dove scrivere i valori: oltre la barra di errore")),
          if (con_barre) "medie$pos <- ifelse(is.finite(medie$alto), pmax(medie$media, medie$alto), medie$media)"
          else "medie$pos <- medie$media"),
        tema_cod,
        gg("ggplot(medie, aes(x = asse, y = media))",
           switch(tipo,
             medie_errore = "geom_point(aes(colour = asse), size = 3.2)",
             classifica = paste0("geom_col(fill = ", col1, ", width = 0.7, colour = \"grey25\", linewidth = 0.2)"),
             "geom_col(aes(fill = asse), width = 0.7, colour = \"grey25\", linewidth = 0.2)"),
           if (con_barre)
             "geom_errorbar(aes(ymin = basso, ymax = alto), width = 0.25, colour = \"black\", na.rm = TRUE)",
           if (isTRUE(opz$valori))
             paste0("geom_text(aes(y = pos, label = format(signif(media, 4))), vjust = ",
                    if (tipo == "classifica") "0.5" else "-0.6", ", hjust = ",
                    if (tipo == "classifica") "-0.2" else "0.5", ", size = 3.4, colour = \"black\")"),
           if (tipo != "medie_errore") "scale_y_continuous(expand = expansion(mult = c(0.02, 0.1)))",
           if (tipo == "classifica")
             c("geom_hline(yintercept = mean(lungo$valore), linetype = 2, colour = \"grey30\")", "coord_flip()"),
           # the ranking has a single colour: no colour scale
           switch(tipo, barre_medie = sc_fill(n_col), medie_errore = sc_col(n_col), NULL),
           "tema", "theme(legend.position = \"none\")",
           if (tipo != "classifica" && !is.null(gruppo) && ng > 6L) ruota,
           if (length(cols) > 1L) "facet_wrap(~variabile, scales = \"free_y\")",
           etichette(if (is.null(gruppo)) "" else g, if (tipo == "classifica") cols[1] else tr("Media"))))
    },
    linee = , interazione = {
      cols <- if (tipo == "interazione") y[1] else y
      c(lungo_cod(cols),
        "lungo <- lungo[!is.na(lungo$asse_x) & nzchar(trimws(as.character(lungo$asse_x))), , drop = FALSE]",
        "",
        com(tr("La media per ogni valore dell'asse X (numerico, o di testo nell'ordine del programma)")),
        "xnum <- numero(lungo$asse_x)",
        "numerica <- all(is.finite(xnum))",
        "chiave <- if (numerica) xnum else as.character(lungo$asse_x)",
        "medie <- aggregate(lungo$valore, by = list(variabile = lungo$variabile, gruppo = lungo$gruppo, x = chiave),",
        "                   FUN = mean)",
        "names(medie)[4] <- \"media\"",
        "if (!numerica) {",
        "  livelli <- unique(as.character(lungo$asse_x))",
        "  livelli <- livelli[order(suppressWarnings(as.numeric(livelli)), livelli)]",
        "  medie$x <- factor(medie$x, levels = livelli)",
        "}",
        "medie <- medie[order(medie$variabile, medie$gruppo, medie$x), ]",
        tema_cod,
        gg(if (is.null(gruppo))
             c("ggplot(medie, aes(x = x, y = media, group = variabile))",
               paste0("geom_line(colour = ", col1, ", linewidth = 1)"),
               paste0("geom_point(colour = ", col1, ", size = 2.6)"))
           else c("ggplot(medie, aes(x = x, y = media, colour = gruppo, group = gruppo))",
                  "geom_line(linewidth = 0.9)", "geom_point(size = 2.4)", sc_col(ng), etichetta_g("colour")),
           if (isTRUE(opz$valori))
             "geom_text(aes(label = format(signif(media, 4))), vjust = -0.8, size = 3.2, show.legend = FALSE)",
           if (length(cols) > 1L) "facet_wrap(~variabile, scales = \"free_y\")",
           "tema", etichette(x, if (length(cols) == 1L) cols else tr("Media"))))
    },
    dispersione = c(lungo_cod(y),
      "lungo$xv <- numero(lungo$asse_x)",
      "lungo <- lungo[is.finite(lungo$xv), , drop = FALSE]",
      if (isTRUE(opz$retta)) c(
        "",
        com(tr("Regressione lineare y = a + b x di ogni colonna, con r, R2 e p")),
        "retta <- do.call(rbind, lapply(split(lungo, lungo$variabile, drop = TRUE), function(z) {",
        "  n <- nrow(z)",
        "  if (n < 3L) return(data.frame(variabile = z$variabile[1], n = n, a = NA, b = NA, r = NA,",
        "                                R2 = NA, p = NA, etichetta = \"\"))",
        "  m <- lm(valore ~ xv, data = z)",
        "  co <- coef(m); r <- cor(z$xv, z$valore)",
        "  pv <- tryCatch(summary(m)$coefficients[2, 4], error = function(e) NA_real_)",
        "  data.frame(variabile = z$variabile[1], n = n, a = co[1], b = co[2], r = r, R2 = r^2, p = pv,",
        "             etichetta = sprintf(\"y = %s %s %s x\\nr = %.3f   R2 = %.3f   p = %s\",",
        "                                 format(signif(co[1], 4)), if (co[2] < 0) \"-\" else \"+\",",
        "                                 format(signif(abs(co[2]), 4)), r, r^2,",
        "                                 format.pval(pv, digits = 2, eps = 1e-4)))",
        "}))"),
      tema_cod,
      gg("ggplot(lungo, aes(x = xv, y = valore))",
         if (is.null(gruppo)) paste0("geom_point(colour = ", col1, ", alpha = 0.8, size = 2.2)")
         else c("geom_point(aes(colour = gruppo), alpha = 0.85, size = 2.2)", sc_col(ng), etichetta_g("colour"))),
      if (isTRUE(opz$retta)) c(
        "if (any(retta$n >= 3L))",
        paste0("  grafico <- ", piu("grafico",
          "geom_smooth(method = \"lm\", formula = y ~ x, se = TRUE, colour = \"#b03a2e\", fill = \"grey60\",\n              alpha = 0.25, linewidth = 1)",
          "geom_text(data = retta, aes(label = etichetta), x = -Inf, y = Inf, hjust = -0.05, vjust = 1.2,\n            size = 3.4, inherit.aes = FALSE, colour = \"black\")"))),
      if (length(y) > 1L) "grafico <- grafico + facet_wrap(~variabile, scales = \"free_y\")",
      paste0("grafico <- grafico + tema + ", etichette(x, if (length(y) == 1L) y else tr("Valore")))),
    correlazioni = c(
      paste0("colonne <- ", L(y)),
      "M <- as.data.frame(lapply(colonne, function(v) numero(dati[[v]])), col.names = colonne, check.names = FALSE)",
      "",
      com(tr("Correlazioni di Pearson sulle coppie di valori presenti e loro p (test t con n - 2 gradi di liberta')")),
      "r <- suppressWarnings(cor(M, use = \"pairwise.complete.obs\"))",
      "n <- crossprod(!is.na(M))",
      "tt <- abs(r) * sqrt(pmax(n - 2, 1)) / sqrt(pmax(1 - r^2, 1e-12))",
      "pv <- 2 * pt(tt, pmax(n - 2, 1), lower.tail = FALSE); diag(pv) <- NA",
      "stelle <- function(p) ifelse(is.na(p), \"\", ifelse(p < 0.001, \"***\", ifelse(p < 0.01, \"**\",",
      "                                ifelse(p < 0.05, \"*\", \"\"))))",
      "celle <- data.frame(riga = factor(rep(colonne, times = length(colonne)), levels = rev(colonne)),",
      "                    colonna = factor(rep(colonne, each = length(colonne)), levels = colonne),",
      "                    r = as.vector(r), p = as.vector(pv))",
      "celle$etichetta <- ifelse(is.na(celle$r), \"\", paste0(sprintf(\"%.2f\", celle$r), stelle(celle$p)))",
      tema_cod,
      gg("ggplot(celle, aes(x = colonna, y = riga, fill = r))",
         "geom_tile(colour = \"white\")",
         "geom_text(aes(label = etichetta), size = 3.6,\n            colour = ifelse(!is.na(celle$r) & abs(celle$r) > 0.6, \"white\", \"black\"))",
         "scale_fill_gradient2(low = \"#2166ac\", mid = \"#f7f7f7\", high = \"#b2182b\", limits = c(-1, 1), name = \"r\")",
         "coord_equal()", "tema", ruota, etichette("", ""))),
    qq = c(lungo_cod(y), "",
      com(tr("Test di Shapiro-Wilk di ogni colonna (da 3 a 5000 valori)")),
      "sw <- do.call(rbind, lapply(split(lungo, lungo$variabile, drop = TRUE), function(z) {",
      "  v <- z$valore",
      "  t <- if (length(v) >= 3L && length(v) <= 5000L && sd(v) > 0)",
      "    tryCatch(shapiro.test(v), error = function(e) NULL) else NULL",
      "  data.frame(variabile = as.character(z$variabile[1]), n = length(v),",
      "             W = if (is.null(t)) NA_real_ else unname(t$statistic),",
      "             p = if (is.null(t)) NA_real_ else t$p.value, stringsAsFactors = FALSE)",
      "}))",
      "titoli <- setNames(sprintf(\"%s\\nShapiro-Wilk W = %s, p = %s\", sw$variabile,",
      "                           ifelse(is.na(sw$W), \"-\", sprintf(\"%.3f\", sw$W)),",
      "                           ifelse(is.na(sw$p), \"-\", format.pval(sw$p, digits = 3, eps = 1e-4))),",
      "                   sw$variabile)",
      tema_cod,
      gg(if (is.null(gruppo))
           c("ggplot(lungo, aes(sample = valore))", paste0("stat_qq(colour = ", col1, ", size = 2)"),
             "stat_qq_line(colour = \"#b03a2e\", linewidth = 0.9)")
         else c("ggplot(lungo, aes(sample = valore, colour = gruppo))", "stat_qq(size = 2)",
                "stat_qq_line(linewidth = 0.8)", sc_col(ng), etichetta_g("colour")),
         "facet_wrap(~variabile, scales = \"free\", labeller = as_labeller(titoli))", "tema",
         etichette(tr("Quantili teorici della normale"), tr("Quantili osservati")))),
    frequenze = , torta = {
      liv <- unique(local({
        v <- trimws(as.character(d[[y[1]]])); v[is.na(v) | !nzchar(v)] <- tr("(mancante)"); v
      }))
      solo <- tipo == "torta" || is.null(gruppo)
      c(paste0("valori <- trimws(as.character(dati[[", L(y[1]), "]]))"),
        paste0("valori[is.na(valori) | valori == \"\"] <- ", L(tr("(mancante)"))),
        com(tr("I valori nell'ordine del programma: prima i numeri, poi i testi in ordine alfabetico")),
        "livelli <- unique(valori)",
        "livelli <- livelli[order(suppressWarnings(as.numeric(livelli)), livelli)]",
        "",
        if (solo) c(
          com(tr("Quante volte compare ogni valore e la sua quota")),
          "conteggi <- as.data.frame(table(factor(valori, levels = livelli)), stringsAsFactors = FALSE)",
          "names(conteggi) <- c(\"livello\", \"n\")",
          if (isTRUE(opz$ordina)) "conteggi <- conteggi[order(-conteggi$n), ]",
          "conteggi$livello <- factor(conteggi$livello, levels = conteggi$livello)",
          "conteggi$quota <- 100 * conteggi$n / sum(conteggi$n)")
        else c(
          com(tr("Quante volte compare ogni valore in ogni gruppo")),
          "ok <- !is.na(gruppo)",
          "conteggi <- as.data.frame(table(livello = factor(valori[ok], levels = livelli), gruppo = gruppo[ok]),",
          "                          stringsAsFactors = FALSE)",
          "names(conteggi)[3] <- \"n\""),
        tema_cod,
        if (tipo == "torta")
          gg("ggplot(conteggi, aes(x = \"\", y = n, fill = livello))",
             "geom_col(width = 1, colour = \"white\")", "coord_polar(theta = \"y\")",
             "geom_text(aes(label = sprintf(\"%.1f%%\", quota)), position = position_stack(vjust = 0.5), size = 3.6)",
             sc_fill(length(liv)), paste0("labs(fill = ", L(y[1]), ")"), "tema",
             "theme(axis.text = element_blank(), axis.ticks = element_blank(), panel.grid = element_blank(),\n        panel.border = element_blank())",
             etichette("", ""))
        else if (solo)
          gg("ggplot(conteggi, aes(x = livello, y = n))", paste0("geom_col(fill = ", col1, ", width = 0.7)"), "tema",
             if (isTRUE(opz$valori)) "geom_text(aes(label = n), vjust = -0.5, size = 3.4, colour = \"black\")",
             if (length(liv) > 6L) ruota, etichette(y[1], tr("Frequenza")))
        else
          gg("ggplot(conteggi, aes(x = livello, y = n, fill = gruppo))",
             "geom_col(position = position_dodge(width = 0.8), width = 0.75)", sc_fill(ng), etichetta_g("fill"),
             "tema", if (length(liv) > 6L) ruota, etichette(y[1], tr("Frequenza"))))
    },
    pca = {
      M <- as.data.frame(lapply(y, function(v) .gr_num(d[[v]])), col.names = y, check.names = FALSE)
      ok <- stats::complete.cases(M) & (if (is.null(gruppo)) TRUE else !is.na(gruppo))
      n_g <- if (is.null(gruppo)) 1L else nlevels(droplevels(gruppo[ok]))
      c(paste0("colonne <- ", L(y)),
        "M <- as.data.frame(lapply(colonne, function(v) numero(dati[[v]])), col.names = colonne, check.names = FALSE)",
        paste0("ok <- complete.cases(M)", if (!is.null(gruppo)) " & !is.na(gruppo)" else ""),
        "M <- M[ok, , drop = FALSE]",
        "",
        com(tr("Componenti principali dei dati standardizzati")),
        "pc <- prcomp(M, center = TRUE, scale. = TRUE)",
        "quota <- 100 * pc$sdev^2 / sum(pc$sdev^2)",
        paste0("punti <- data.frame(PC1 = pc$x[, 1], PC2 = pc$x[, 2], gruppo = ",
               if (is.null(gruppo)) "factor(\"\"))" else "droplevels(gruppo[ok]))"),
        com(tr("Le frecce delle colonne, allungate fino ai quattro quinti dei punti piu' lontani")),
        "k <- max(abs(punti$PC1), abs(punti$PC2)) / max(abs(pc$rotation[, 1:2])) * 0.8",
        "frecce <- data.frame(nome = colonne, PC1 = pc$rotation[, 1] * k, PC2 = pc$rotation[, 2] * k)",
        tema_cod,
        gg("ggplot(punti, aes(x = PC1, y = PC2))",
           if (is.null(gruppo)) paste0("geom_point(colour = ", col1, ", alpha = 0.8, size = 2.2)")
           else c("geom_point(aes(colour = gruppo), alpha = 0.85, size = 2.2)", sc_col(n_g), etichetta_g("colour")),
           "geom_hline(yintercept = 0, linetype = 3, colour = \"grey50\")",
           "geom_vline(xintercept = 0, linetype = 3, colour = \"grey50\")",
           "geom_segment(data = frecce, aes(x = 0, y = 0, xend = PC1, yend = PC2), arrow = arrow(length = unit(0.18, \"cm\")),\n               colour = \"#b03a2e\", linewidth = 0.8, inherit.aes = FALSE)",
           "geom_text(data = frecce, aes(x = PC1 * 1.1, y = PC2 * 1.1, label = nome), colour = \"#b03a2e\",\n            fontface = \"bold\", size = 3.6, inherit.aes = FALSE)",
           "tema",
           paste0("labs(title = ", L(titolo),
                  ", x = ", if (nzchar(etx)) L(etx) else "sprintf(\"PC1 (%.1f%%)\", quota[1])",
                  ", y = ", if (nzchar(ety)) L(ety) else "sprintf(\"PC2 (%.1f%%)\", quota[2])", ")")))
    },
    matrice_dispersione = {
      con_leg <- !is.null(gruppo)
      c(paste0("colonne <- ", L(y)),
        "M <- as.data.frame(lapply(colonne, function(v) numero(dati[[v]])), col.names = colonne, check.names = FALSE)",
        paste0("ok <- ", if (con_leg) "!is.na(gruppo)" else "rep(TRUE, nrow(M))"),
        "M <- M[ok, , drop = FALSE]",
        if (con_leg) c(paste0("colori <- ", L(.gr_colori(ng, pal))), "colp <- colori[as.integer(gruppo[ok])]")
        else paste0("colp <- ", col1),
        "",
        com(tr("Il grafico, con la grafica di base di R: sotto la diagonale le coppie di valori, sopra la correlazione di Pearson")),
        "disegna <- function() {",
        "  par(bg = \"white\", fg = \"#222222\", col.axis = \"#222222\", col.lab = \"#222222\", col.main = \"#222222\")",
        "  pannello_r <- function(xx, yy, ...) {",
        "    u <- par(\"usr\"); on.exit(par(usr = u))",
        "    par(usr = c(0, 1, 0, 1))",
        "    k <- cor(xx, yy, use = \"pairwise.complete.obs\")",
        "    text(0.5, 0.5, sprintf(\"%.2f\", k), cex = 0.9 + 1.6 * abs(k),",
        "         col = if (is.na(k)) \"#222222\" else if (k < 0) \"#2166ac\" else \"#b2182b\")",
        "  }",
        "  pairs(M, pch = 19, col = adjustcolor(colp, 0.75), cex = 0.8, upper.panel = pannello_r, gap = 0.4,",
        paste0("        main = ", L(titolo), ", oma = c(", if (con_leg) "7" else "3", ", 3, 5, 3))"),
        if (con_leg) c(
          paste0("  ", com(tr("La legenda dei gruppi sotto la matrice"))),
          "  livelli <- levels(gruppo)[levels(gruppo) %in% as.character(gruppo[ok])]",
          "  par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE)",
          "  plot(0, 0, type = \"n\", bty = \"n\", xaxt = \"n\", yaxt = \"n\", xlab = \"\", ylab = \"\")",
          "  legend(\"bottom\", legend = livelli, col = colori[match(livelli, levels(gruppo))], pch = 19,",
          "         bty = \"n\", cex = 0.8, horiz = length(livelli) <= 8L,",
          "         ncol = if (length(livelli) <= 8L) 1L else min(8L, length(livelli)),",
          paste0("         title = ", L(g), ", text.col = \"#222222\", title.col = \"#222222\")")),
        "}")
    })

  # ---- drawing, saving and numbers of the chart ---
  salva <- com(sprintf(tr("Per salvarlo in PDF (%s), come il pulsante del programma:"), pagina))
  fine <- if (tipo == "matrice_dispersione")
    c("disegna()", "", salva,
      com(sprintf("cairo_pdf(%s, width = %s, height = %s); disegna(); dev.off()", L(file_pdf), dim[1], dim[2])))
  else
    c("print(grafico)", "", salva,
      com(sprintf("ggsave(%s, grafico, width = %s, height = %s, device = cairo_pdf)", L(file_pdf), dim[1], dim[2])))
  nota <- strsplit(g0$nota %||% "", "\n", fixed = TRUE)[[1]]
  coda <- if (length(nota)) c("", com(tr("I numeri che il programma scrive sotto il grafico:")), paste0("#   ", nota))
  paste(c(testa, prep, corpo, fine, coda, ""), collapse = "\n")
}
