# ===========================================================================
#  R/rand_riapri.R
#  Reopening of an existing randomization and Data sheet of the Excel file
#  (the trial layout in the columns of the template; until 10/11/2026 it was
#  called AEX, or MEX in advanced mode). It comes from Crea_Stat_R.
#
#  An RCBD randomization is reopened
#    - from the Excel file exported by the program (sheets Info, Griglia
#      Campo, Matrice Dati), even if made with an earlier version;
#    - from the Excel file of the old program (sheets Tabella1, Tabella2,
#      Info, where the machine and field numbers have an arrow in front);
#    - from the .AEX / .MEX layout alone, giving the base (number of columns).
#  An Alpha-Lattice is reopened from its Excel file (Dati sheet).
#
#  In all cases the source is the field grid: each plot carries machine
#  number, name and field number, and from there the layout is rebuilt
#  without depending on how that version numbered the plots. The data matrix
#  is only used to find the treatment number of each plot.
#
#  It uses the RCBD randomization functions defined in the program:
#  rc_numeri, numeri_macchina, rc_banda, rc_occorrenze, rc_bande.
# ===========================================================================

# ---------------------------------------------------------------------------
#  Tools
# ---------------------------------------------------------------------------

#' File name derived from the trial name: the characters Windows does not
#' accept are removed, and if nothing is left `altrimenti` is used.
rr_nome_file <- function(x, altrimenti = "") {
  x <- as.character(x %||% "")
  if (!length(x) || is.na(x[1])) x <- ""
  x <- gsub("[\\\\/:*?\"<>|[:cntrl:]]+", " ", x[1])
  x <- sub("[. ]+$", "", gsub("\\s+", " ", trimws(x)))
  if (nzchar(x)) x else altrimenti
}

#' The text of a file in UTF-8. The text files of the trials (names, AEX/MEX
#' layouts) come from Windows programs: if the bytes are not valid UTF-8 the
#' encoding is Windows-1252, which besides the accented letters of Italian
#' also has those of names such as Snezana and Natasa with their marks. The
#' few bytes that do not exist in Windows-1252 make it fall back to latin1.
rr_testo <- function(grezzo) {
  grezzo <- grezzo[grezzo != as.raw(0x1A) & grezzo != as.raw(0x00)]
  # the mark that Notepad puts at the start of UTF-8 files
  if (length(grezzo) >= 3L && identical(grezzo[1:3], as.raw(c(0xEF, 0xBB, 0xBF))))
    grezzo <- grezzo[-(1:3)]
  txt <- rawToChar(grezzo)
  if (validUTF8(txt)) { Encoding(txt) <- "UTF-8"; return(txt) }
  utf <- iconv(txt, "CP1252", "UTF-8")
  if (is.na(utf)) utf <- iconv(txt, "latin1", "UTF-8", sub = "?")
  utf
}

#' The lines of a text file, in UTF-8 (see rr_testo).
rr_righe <- function(path) {
  grezzo <- readBin(path, "raw", file.info(path)$size)
  if (!length(grezzo)) return(character(0))
  strsplit(rr_testo(grezzo), "\r\n|\n|\r")[[1]]
}

.rr_intero <- function(x) {
  if (is.null(x) || !length(x)) return(NA_integer_)
  suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(x[1]))))
}

#' Names compared regardless of case and spaces; two names are compatible
#' also when one is the beginning of the other (on the grid of the Excel
#' sheet long names are truncated).
.rr_chiave <- function(x) toupper(gsub("\\s+", " ", trimws(as.character(x))))
.rr_compatibili <- function(a, b) {
  a <- .rr_chiave(a); b <- .rr_chiave(b)
  !is.na(a) & !is.na(b) & (a == b | (nzchar(a) & nzchar(b) & (startsWith(a, b) | startsWith(b, a))))
}

#' A sheet read as it is, all as text, without skipping rows or columns.
.rr_foglio <- function(path, foglio) {
  x <- tryCatch(openxlsx::read.xlsx(path, sheet = foglio, colNames = FALSE,
                                    skipEmptyRows = FALSE, skipEmptyCols = FALSE),
                error = function(e) NULL)
  if (is.null(x) || !nrow(x) || !ncol(x)) return(NULL)
  as.data.frame(lapply(x, as.character), stringsAsFactors = FALSE)
}

#' The sheets with one of the given names, in order of preference.
.rr_trova <- function(fogli, nomi) {
  k <- match(tolower(nomi), tolower(fogli))
  fogli[k[!is.na(k)]]
}

# The names of the sheets of the randomization Excel files: the Italian ones,
# the English ones (program in English) and those of the old program. They
# are all read, whatever the active language.
RR_FOGLI_GRIGLIA <- c("Griglia Campo", "Field Grid", "Tabella2")
RR_FOGLI_MATRICE <- c("Matrice Dati", "Data Matrix", "Tabella1")
RR_FOGLI_ALPHA   <- c("Dati", "Data", "Dati_e_Mappa", "Data_and_Map")
# The RCBD sheet with the trial layout in the columns of the template is
# called "Dati" ("Data" in English). In files made until 10/11/2026 it was
# called AEX (MEX in advanced mode): those are reopened too.
RR_FOGLI_SCHEDA  <- c("Dati", "Data", "AEX", "MEX")

#' The name of the trial data sheet, in the active language.
rr_nome_scheda <- function() tr("Dati")

# The RCBD methods: the internal value and the word that the program in
# English writes in the Info sheet.
RR_METODI <- c(sezioni = "sections", punteggio = "score", sequenziale = "sequential")

#' The method as it is to be written in the Info sheet, in the active language.
rr_metodo_scritto <- function(m) {
  if (lingua_en() && isTRUE(m %in% names(RR_METODI))) RR_METODI[[m]] else m
}

# ---------------------------------------------------------------------------
#  Info sheet
# ---------------------------------------------------------------------------

# The entries of the Info sheet, with the names they have had in the various
# versions, in Italian and in English.
RR_VOCI <- list(
  prova       = c("nome prova", "trial name"),
  data        = c("data", "date"),
  anno        = c("anno valutazione", "evaluation year"),
  codice      = c("codice", "codice prova", "code", "trial code"),
  file        = c("file", "file nomi", "file selezionato", "file genotipi", "names file"),
  posizioni   = c("file schema", "file posizioni", "positions file"),
  larghezza   = c("larghezza", "base schema sperimentale", "base sperimentale", "width",
                  "layout base"),
  altezza     = c("altezza", "height"),
  ripetizioni = c("ripetizioni", "replicazioni", "replicates", "replications"),
  trattamenti = c("trattamenti", "entries", "treatments"),
  metodo      = c("metodo", "method"),
  sezioni     = c("sezioni", "sections"),
  macchina    = c("numeri di macchina", "machine numbers"),
  iniziale    = c("numero iniziale", "starting number"),
  blocco      = c("dimensione blocco", "block size"),
  maschera    = c("maschera", "template"))

#' TRUE when the "Numeri di macchina" entry says that each column starts from
#' the bottom (in Italian or in English).
.rr_dal_basso <- function(x) grepl("basso|bottom", tolower(x %||% ""))

#' Reads the trial data. In the program's files the Info sheet is a
#' Description / Value table; in those of the old program they are
#' "Entry: value" lines, even more than one on the same line, repeated under
#' the grid.
rr_info <- function(path, fogli = openxlsx::getSheetNames(path), griglia = NULL) {
  grezzo <- list()
  metti <- function(k, v) {
    k <- tolower(gsub("\\s+", " ", trimws(as.character(k))))
    if (is.na(v)) v <- ""
    if (nzchar(k) && is.null(grezzo[[k]])) grezzo[[k]] <<- trimws(as.character(v))
  }
  righe <- character(0)
  f <- .rr_trova(fogli, "Info")
  x <- if (length(f)) .rr_foglio(path, f[1]) else NULL
  if (!is.null(x)) {
    if (ncol(x) >= 2L && any(!is.na(x[[2]]))) {
      for (i in seq_len(nrow(x))) if (!is.na(x[i, 1])) metti(x[i, 1], x[i, 2])
    } else righe <- x[[1]][!is.na(x[[1]])]
  }
  if (!length(grezzo) && !length(righe) && !is.null(griglia)) {
    v <- griglia[[1]]
    righe <- v[!is.na(v) & grepl(":", v, fixed = TRUE) & !grepl("\n", v, fixed = TRUE)]
  }
  for (r in righe) {
    r <- gsub("((anno valutazione|evaluation year)\\s*:)", "|\\1", r, ignore.case = TRUE)
    for (p in strsplit(r, "|", fixed = TRUE)[[1]])
      if (grepl(":", p, fixed = TRUE)) metti(sub(":.*$", "", p), sub("^[^:]*:", "", p))
  }
  out <- lapply(RR_VOCI, function(ch) {
    v <- unlist(grezzo[ch], use.names = FALSE)
    if (length(v)) v[[1]] else NULL
  })
  out <- out[!vapply(out, is.null, logical(1))]
  # the old program wrote the date at the end of the trial name
  if (!is.null(out$prova)) {
    m <- regexpr("\\s+[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}\\s*$", out$prova)
    if (m > 0) {
      if (is.null(out$data)) out$data <- trimws(substring(out$prova, m))
      out$prova <- trimws(substring(out$prova, 1, m - 1L))
    }
  }
  # the method written in English goes back to the internal value
  if (!is.null(out$metodo)) {
    k <- match(tolower(out$metodo), RR_METODI)
    if (!is.na(k)) out$metodo <- names(RR_METODI)[k]
  }
  out
}

# ---------------------------------------------------------------------------
#  Field grid and number matrix
# ---------------------------------------------------------------------------

#' A cell of the grid: machine number on the first line, field number on the
#' last, the name in between. In front of the numbers there may be spaces or
#' the arrows of the old program.
.rr_cella <- function(s) {
  r <- strsplit(gsub("\r", "", s, fixed = TRUE), "\n", fixed = TRUE)[[1]]
  n <- length(r)
  if (n < 3L) return(NULL)
  solo_numero <- "^[^0-9]*[0-9]+\\s*$"
  if (!grepl(solo_numero, r[1]) || !grepl(solo_numero, r[n])) return(NULL)
  list(macchina = as.integer(gsub("[^0-9]", "", r[1])),
       campo    = as.integer(gsub("[^0-9]", "", r[n])),
       nome     = trimws(paste(r[-c(1L, n)], collapse = " ")))
}

#' All the plots of a sheet, with row and column of the sheet, and the rows
#' that carry the replicate label.
rr_griglia <- function(x) {
  riga <- colonna <- macchina <- campo <- integer(0); nome <- character(0)
  s_riga <- s_rip <- integer(0)
  for (j in seq_along(x)) {
    v <- x[[j]]
    for (i in which(!is.na(v))) {
      if (grepl("\n", v[i], fixed = TRUE)) {
        cl <- .rr_cella(v[i])
        if (is.null(cl)) next
        riga <- c(riga, i); colonna <- c(colonna, j)
        macchina <- c(macchina, cl$macchina); campo <- c(campo, cl$campo)
        nome <- c(nome, cl$nome)
      } else if (grepl("^\\s*(ripetizione|replicate|replication)\\s+[0-9]+\\s*$", v[i], ignore.case = TRUE)) {
        s_riga <- c(s_riga, i); s_rip <- c(s_rip, .rr_intero(v[i]))
      }
    }
  }
  list(celle = data.frame(riga = riga, colonna = colonna, macchina = macchina,
                          campo = campo, nome = nome, stringsAsFactors = FALSE),
       separatori = data.frame(riga = s_riga, rip = s_rip))
}

#' The number matrix: one genotype per row, with the machine and field
#' numbers of each replicate. The headers change from one version to another
#' (Rip_1_Campo, N.Campo 1), so the columns are recognised from the words
#' "macchina" and "campo" and from the number they carry. Above the table
#' there may be the trial title, in a single cell: the header is the first
#' row with several filled cells and a "campo" column.
.rr_matrice <- function(x) {
  if (is.null(x) || nrow(x) < 2L) return(NULL)
  e_testa <- function(i) {
    v <- tolower(trimws(as.character(unlist(x[i, ])))); v[is.na(v)] <- ""
    sum(nzchar(v)) >= 2L && any(grepl("campo|field", v))
  }
  testa <- which(vapply(seq_len(min(nrow(x), 6L)), e_testa, logical(1)))[1]
  if (is.na(testa) || testa >= nrow(x)) return(NULL)
  h <- tolower(trimws(as.character(unlist(x[testa, ])))); h[is.na(h)] <- ""
  corpo <- x[-seq_len(testa), , drop = FALSE]
  numero <- function(v) suppressWarnings(as.integer(gsub("[^0-9]", "", v)))
  c_cam <- which(grepl("campo|field", h)); c_mac <- which(grepl("macchina|machine", h))
  if (!length(c_cam)) return(NULL)
  c_tr <- which(grepl("^(trattamento|treatment)", h))[1]
  c_nm <- which(grepl("genotipo|genotype|dati file|nome|name|variet", h))[1]
  if (is.na(c_nm)) c_nm <- setdiff(seq_along(h), c(c_tr, c_cam, c_mac))[1]
  per_rip <- function(cols) cols[order(numero(h[cols]))]
  nomi <- if (is.na(c_nm)) rep(NA_character_, nrow(corpo)) else trimws(corpo[[c_nm]])
  list(trattamento = if (is.na(c_tr)) seq_len(nrow(corpo)) else numero(corpo[[c_tr]]),
       nome = nomi,
       campo = lapply(per_rip(c_cam), function(j) numero(corpo[[j]])),
       macchina = lapply(per_rip(c_mac), function(j) numero(corpo[[j]])))
}

#' Puts together a randomization in the form used by the program (the same
#' as rc_costruisci).
.rc_componi <- function(nome, pos, rip, campo, macchina, nomi, ripetizioni,
                        trattamenti, numero_iniziale, dal_basso, altro = list()) {
  senza <- which(is.na(nomi) | !nzchar(trimws(nomi)))
  if (length(senza)) nomi[senza] <- sprintf("(%d)", senza)
  c(list(nome = nome, posizione = pos, rip = rip, occorrenza = rc_occorrenze(pos, campo),
         campo = campo, macchina = macchina, bande = rc_bande(rip), nomi = nomi,
         larghezza = ncol(pos), altezza = nrow(pos),
         ripetizioni = as.integer(ripetizioni), trattamenti = as.integer(trattamenti),
         numeroIniziale = as.integer(numero_iniziale), metodo = "sezioni",
         fuori = 0L, macchinaDalBasso = dal_basso, ora = Sys.time()),
    altro)
}

# ---------------------------------------------------------------------------
#  RCBD: from the Excel file
# ---------------------------------------------------------------------------

#' Reopens an RCBD randomization from its Excel file.
#'
#' @return list with `cap` (the randomization), `info` (trial name, year,
#'   code, mode), `scheda` (the Data sheet of the file, if there is one) and
#'   `avvisi` (what did not add up and how it was resolved)
rc_da_excel <- function(path) {
  fogli <- tryCatch(suppressWarnings(openxlsx::getSheetNames(path)),
                    error = function(e) character(0))
  if (!length(fogli)) stop(tr("il file non si apre come cartella Excel (.xlsx)."))
  avvisi <- character(0)

  # --- the grid --------------------------------------------------------------
  g <- NULL; testo <- NULL
  for (f in unique(c(.rr_trova(fogli, RR_FOGLI_GRIGLIA), fogli))) {
    x <- .rr_foglio(path, f)
    if (is.null(x)) next
    gg <- rr_griglia(x)
    if (nrow(gg$celle) >= 2L) { g <- gg; testo <- x; break }
  }
  if (is.null(g))
    stop(paste(tr("non trovo la griglia di campo: nessun foglio ha parcelle con"),
               tr("numero di macchina, nome e numero di campo.")))
  cel <- g$celle
  if (anyDuplicated(cel$campo))
    stop(paste(tr("nella griglia lo stesso numero di campo compare piu' volte:"),
               tr("se e' un Alpha-Lattice va riaperto dalla scheda RAND ALPHA-LATTICE.")))
  info <- rr_info(path, fogli, testo)

  righe <- sort(unique(cel$riga))
  H <- length(righe)
  ii <- match(cel$riga, righe)
  jj <- cel$colonna - min(cel$colonna) + 1L
  W <- max(jj)
  larg <- .rr_intero(info$larghezza)
  if (!is.na(larg) && larg > W) W <- larg
  nome <- matrix(NA_character_, H, W)
  mac <- cam <- matrix(NA_integer_, H, W)
  nome[cbind(ii, jj)] <- cel$nome
  mac[cbind(ii, jj)] <- cel$macchina
  cam[cbind(ii, jj)] <- cel$campo
  occ <- !is.na(nome)

  # --- field and machine numbers -----------------------------------------------
  n0 <- .rr_intero(info$iniziale)
  if (is.na(n0)) n0 <- min(cam, na.rm = TRUE)
  atteso <- rc_numeri(H, W, n0)$campo
  if (all(cam[occ] == atteso[occ])) campo <- atteso
  else {
    campo <- cam
    avvisi <- c(avvisi, paste(tr("I numeri di campo del file non seguono la serpentina"),
                              tr("del programma: restano quelli del file.")))
  }
  ser <- numeri_macchina(H, W, FALSE); bas <- numeri_macchina(H, W, TRUE)
  e_ser <- all(mac[occ] == ser[occ]); e_bas <- all(mac[occ] == bas[occ])
  dal_basso <- if (e_ser && e_bas) .rr_dal_basso(info$macchina)
               else if (e_bas) TRUE else if (e_ser) FALSE else NA
  macchina <- if (is.na(dal_basso)) mac else if (dal_basso) bas else ser
  if (is.na(dal_basso))
    avvisi <- c(avvisi, paste(tr("I numeri di macchina del file non seguono nessuna delle"),
                              tr("due numerazioni del programma: restano quelli del file,"),
                              tr("finche' non si cambia la casella \"Inverti posizione numeri macchina\".")))

  # --- treatments -----------------------------------------------------------------
  f_m <- .rr_trova(fogli, RR_FOGLI_MATRICE)
  m <- if (length(f_m)) .rr_matrice(.rr_foglio(path, f_m[1])) else NULL
  tratt <- .rr_intero(info$trattamenti)
  rip_n <- .rr_intero(info$ripetizioni)
  pos <- matrix(NA_integer_, H, W)
  nomi <- character(0)
  if (!is.null(m)) {
    valide <- !is.na(m$trattamento) & m$trattamento >= 1L
    nomi[m$trattamento[valide]] <- m$nome[valide]
    # When a name appears several times in the list, the old program wrote
    # the same numbers for all those entries, those of only one of their
    # plots: a field number claimed by several entries therefore does not say
    # whose it is, and those plots are matched later, by name.
    for (v in m$campo) {
      k <- match(v, campo)
      conteso <- v %in% v[duplicated(v) & !is.na(v)]
      ok <- valide & !is.na(v) & !is.na(k) & !conteso
      ok[ok] <- occ[k[ok]] & is.na(pos[k[ok]])
      pos[k[ok]] <- m$trattamento[ok]
    }
  }
  # Plots that the matrix does not cover: they are matched by name. Among
  # several entries with the same name the order is followed: the first entry
  # of the list takes the plot with the lowest field number, the second the
  # next one.
  resto <- which(occ & is.na(pos))
  incerte <- 0L
  if (length(resto)) {
    resto <- resto[order(campo[resto])]
    usi <- tabulate(pos[!is.na(pos)], nbins = length(nomi))
    for (cella in resto) {
      cand <- which(.rr_chiave(nomi) == .rr_chiave(nome[cella]))
      if (!length(cand)) cand <- which(.rr_compatibili(nomi, nome[cella]))
      if (!length(cand)) {
        nomi <- c(nomi, nome[cella]); usi <- c(usi, 0L); cand <- length(nomi)
      } else if (length(cand) > 1L) incerte <- incerte + 1L
      t <- cand[which.min(usi[cand])]
      pos[cella] <- t; usi[t] <- usi[t] + 1L
    }
    if (!is.null(m) && incerte)
      avvisi <- c(avvisi, sprintf(paste(
        tr("%d parcelle portano un nome che nell'elenco compare piu' volte, e il file"),
        tr("non dice a quale voce corrispondono: il numero di trattamento segue"),
        tr("l'ordine dell'elenco (la prima voce ha il numero di campo piu' basso)."),
        tr("Nomi, numeri di macchina e di campo sono quelli del file.")), incerte))
  }
  # The treatments are those declared in the file. The list of names may be
  # longer, when not all the entries went to the field.
  if (is.na(tratt)) tratt <- length(nomi)
  length(nomi) <- max(tratt, pos, na.rm = TRUE)
  # the full name comes from the matrix: on the grid long names are truncated
  k <- which(occ)
  pieno <- nomi[pos[k]]
  vale <- .rr_compatibili(pieno, nome[k])
  nome[k[vale]] <- pieno[vale]
  vuoti <- k[is.na(pieno)]
  if (length(vuoti)) nomi[pos[vuoti]] <- nome[vuoti]
  if (any(!vale & !is.na(pieno)))
    avvisi <- c(avvisi, sprintf(paste(
      tr("%d parcelle hanno sulla griglia un nome diverso da quello della matrice dei"),
      tr("dati: resta quello della griglia.")), sum(!vale & !is.na(pieno))))

  # --- replicates -------------------------------------------------------------------
  sep <- g$separatori
  if (is.na(rip_n))
    rip_n <- if (nrow(sep)) max(sep$rip) else max(1L, round(sum(occ) / tratt))
  rip <- matrix(NA_integer_, H, W)
  sotto <- vapply(righe, function(r) {
    s <- sep[sep$riga > r, , drop = FALSE]
    if (nrow(s)) s$rip[which.min(s$riga)] else NA_integer_
  }, integer(1))
  if (nrow(sep) && !anyNA(sotto)) rip[occ] <- sotto[row(rip)[occ]]
  else rip[occ] <- rc_banda(campo[occ], tratt, rip_n, n0)
  rip_n <- max(rip_n, max(rip, na.rm = TRUE))

  # --- the rest of the data -----------------------------------------------------------
  avanzata <- !is.null(info$posizioni)
  cap <- .rc_componi(nome, pos, rip, campo, macchina, nomi, rip_n, tratt, n0, dal_basso,
                     list(avanzata = avanzata, fileNomi = info$file %||% "",
                          filePosizioni = info$posizioni %||% "",
                          data = info$data, origine = "excel"))
  if (!avanzata) {
    if (isTRUE(info$metodo %in% names(RR_METODI)))
      cap$metodo <- info$metodo
    sez <- .rr_intero(info$sezioni)
    cap$sezioni <- if (is.na(sez)) cap$ripetizioni else sez
  }
  if (sum(occ) != tratt * rip_n)
    avvisi <- c(avvisi, sprintf(
      tr("Nella griglia ci sono %d parcelle, mentre %d trattamenti x %d ripetizioni ne darebbero %d."),
      sum(occ), tratt, rip_n, tratt * rip_n))

  # --- the Data sheet (AEX or MEX in older files), if the file already has it -----------
  scheda <- NULL
  f_s <- .rr_trova(fogli, RR_FOGLI_SCHEDA)
  if (length(f_s)) {
    d <- tryCatch(openxlsx::read.xlsx(path, sheet = f_s[1], sep.names = " ",
                                      skipEmptyCols = FALSE),
                  error = function(e) NULL)
    if (!is.null(d) && ncol(d))
      scheda <- list(dati = d, nome = rr_nome_scheda(),
                     maschera = if (nzchar(info$maschera %||% "")) info$maschera
                                else "quella del file riaperto",
                     origine = "ripresa dal file Excel riaperto")
  }

  prova <- info$prova %||% ""
  codice <- info$codice %||% ""
  # without a name the program writes the code also in the "Nome prova" entry
  if (nzchar(codice) && identical(prova, codice)) prova <- ""
  list(cap = cap,
       info = list(prova = prova, anno = info$anno %||% "", codice = codice,
                   avanzata = avanzata),
       scheda = scheda, avvisi = avvisi)
}

# ---------------------------------------------------------------------------
#  RCBD: from the AEX / MEX layout
# ---------------------------------------------------------------------------

#' Reads an .AEX or .MEX layout: one line per plot with replicate, treatment
#' number, plot number and name, separated by commas.
rr_leggi_aex <- function(path) {
  # the files come from Windows programs: the encoding is fixed by rr_righe
  righe <- rr_righe(path)
  righe <- righe[nzchar(trimws(righe))]
  if (!length(righe)) stop(tr("il file e' vuoto."))
  parti <- strsplit(righe, ",", fixed = TRUE)
  corte <- lengths(parti) < 4L
  if (any(corte))
    stop(sprintf(tr("righe che non hanno i quattro campi di uno schema AEX/MEX: %s"),
                 paste(utils::head(which(corte), 5), collapse = ", ")))
  numero <- function(i) suppressWarnings(as.integer(trimws(vapply(parti, `[`, character(1), i))))
  d <- data.frame(rep = numero(1), trt = numero(2), plot = numero(3),
                  name = trimws(vapply(parti, function(p)
                    paste(p[4:length(p)], collapse = ","), character(1))),
                  stringsAsFactors = FALSE)
  rotte <- !stats::complete.cases(d[1:3])
  if (any(rotte))
    stop(sprintf(tr("righe con ripetizione, trattamento o parcella non numerici: %s"),
                 paste(utils::head(which(rotte), 5), collapse = ", ")))
  if (anyDuplicated(d$plot))
    stop(sprintf(tr("il numero di parcella %d compare piu' di una volta."),
                 d$plot[anyDuplicated(d$plot)]))
  d
}

#' TRUE if a text file is an AEX/MEX layout even if it has another
#' extension: the first line has at least four comma-separated fields and
#' the first three are numbers (a layout has no header line).
.rr_sembra_aex <- function(path) {
  righe <- tryCatch(rr_righe(path), error = function(e) character(0))
  righe <- righe[nzchar(trimws(righe))]
  if (!length(righe)) return(FALSE)
  p <- strsplit(righe[1], ",", fixed = TRUE)[[1]]
  length(p) >= 4L && all(grepl("^\\s*[0-9]+\\s*$", p[1:3]))
}

#' The layout of a trial from a table with the columns of the Data sheet
#' (replicate, treatment number and plot number in the first three columns,
#' the name where rr_colonne_disegno puts it), read from an Excel, CSV or
#' TXT file. The empty rows at the bottom do not count.
rr_schema_da_tabella <- function(d) {
  if (is.null(d) || ncol(d) < 4L)
    stop(tr("servono almeno quattro colonne: ripetizione, numero di trattamento, numero di parcella e nome."))
  k <- rr_colonne_disegno(names(d))
  if (k[["name"]] > ncol(d)) k[["name"]] <- 4L
  numero <- function(v) suppressWarnings(as.numeric(as.character(v)))
  sch <- data.frame(rep = numero(d[[k[["rep"]]]]), trt = numero(d[[k[["trt"]]]]),
                    plot = numero(d[[k[["plot"]]]]),
                    name = trimws(as.character(d[[k[["name"]]]])), stringsAsFactors = FALSE)
  vuote <- is.na(sch$rep) & is.na(sch$trt) & is.na(sch$plot)
  riga <- which(!vuote) + 1L          # the row of the sheet, under the header
  sch <- sch[!vuote, , drop = FALSE]
  if (!nrow(sch))
    stop(tr("nel foglio non ci sono righe con ripetizione, trattamento e parcella."))
  rotte <- !stats::complete.cases(sch[1:3]) |
    apply(sch[1:3], 1, function(v) any(!is.na(v) & v != round(v)))
  if (any(rotte))
    stop(sprintf(tr("righe con ripetizione, trattamento o parcella non numerici: %s"),
                 paste(utils::head(riga[rotte], 5), collapse = ", ")))
  sch$rep <- as.integer(sch$rep); sch$trt <- as.integer(sch$trt); sch$plot <- as.integer(sch$plot)
  if (anyDuplicated(sch$plot))
    stop(sprintf(tr("il numero di parcella %d compare piu' di una volta."),
                 sch$plot[anyDuplicated(sch$plot)]))
  sch$name[is.na(sch$name)] <- ""
  rownames(sch) <- NULL
  sch
}

#' Reads the layout of a trial from an .AEX/.MEX file or from an Excel, CSV
#' or TXT file with the columns of the Data sheet.
#'
#' @param foglio the sheet to read, for Excel files with several sheets
rr_leggi_schema <- function(path, nome = basename(path), foglio = NULL) {
  ext <- tolower(tools::file_ext(nome))
  if (ext %in% c("aex", "mex")) return(rr_leggi_aex(path))
  if (!ext %in% c("xlsx", "xls", "csv", "txt"))
    stop(tr("serve un file AEX o MEX, oppure Excel, CSV o TXT con le colonne dello schema."))
  if (ext %in% c("csv", "txt") && .rr_sembra_aex(path)) return(rr_leggi_aex(path))
  rr_schema_da_tabella(dati_leggi_tabella(path, nome, foglio = if (is.null(foglio)) 1 else foglio))
}

#' Rebuilds the randomization from the layout alone: the plot number gives
#' the cell, once the base (number of columns) is known.
rc_da_schema <- function(sch, larghezza, macchina_dal_basso = FALSE) {
  W <- suppressWarnings(as.integer(larghezza))
  if (is.na(W) || W < 1L) W <- 1L
  n0 <- min(sch$plot)
  H <- as.integer(ceiling((max(sch$plot) - n0 + 1L) / W))
  num <- rc_numeri(H, W, n0, isTRUE(macchina_dal_basso))
  k <- match(sch$plot, num$campo)
  pos <- rip <- matrix(NA_integer_, H, W)
  nome <- matrix(NA_character_, H, W)
  pos[k] <- sch$trt; rip[k] <- sch$rep; nome[k] <- sch$name
  nomi <- rep(NA_character_, max(sch$trt))
  primo <- !duplicated(sch$trt)
  nomi[sch$trt[primo]] <- sch$name[primo]
  .rc_componi(nome, pos, rip, num$campo, num$macchina, nomi, max(sch$rep),
              max(sch$trt), n0, isTRUE(macchina_dal_basso),
              list(fileNomi = "", filePosizioni = "", data = NULL, origine = "aex"))
}

#' Compares an AEX/MEX layout with the open randomization.
rr_confronta_schema <- function(sch, cap) {
  occ <- which(!is.na(cap$nome))
  k <- match(sch$plot, cap$campo)
  dentro <- !is.na(k) & k %in% occ
  vale <- .rr_compatibili(sch$name[dentro], cap$nome[k[dentro]])
  list(file = nrow(sch), griglia = length(occ), comuni = sum(dentro),
       nomi_diversi = sum(!vale),
       uguale = sum(dentro) == nrow(sch) && nrow(sch) == length(occ),
       esempi = utils::head(sprintf(tr("parcella %d: %s / %s"), sch$plot[dentro][!vale],
                                    sch$name[dentro][!vale], cap$nome[k[dentro]][!vale]), 3))
}

#' The AEX/MEX layout is the file that is archived together with the trial:
#' when it matches the open randomization, its treatment numbers and
#' replicates are taken.
rc_adotta_schema <- function(cap, sch) {
  k <- match(sch$plot, cap$campo)
  prima_t <- cap$posizione[k]; prima_r <- cap$rip[k]
  cap$posizione[k] <- sch$trt
  cap$rip[k] <- sch$rep
  tratt <- max(cap$trattamenti, sch$trt)
  nomi <- rep(NA_character_, tratt)
  primo <- !duplicated(sch$trt)
  nomi[sch$trt[primo]] <- cap$nome[k[primo]]
  senza <- which(is.na(nomi))
  if (length(senza)) nomi[senza] <- sprintf("(%d)", senza)
  cap$nomi <- nomi
  cap$trattamenti <- as.integer(tratt)
  cap$ripetizioni <- as.integer(max(cap$ripetizioni, sch$rep))
  cap$occorrenza <- rc_occorrenze(cap$posizione, cap$campo)
  cap$bande <- rc_bande(cap$rip)
  list(cap = cap,
       trattamenti = sum(is.na(prima_t) | prima_t != sch$trt),
       ripetizioni = sum(is.na(prima_r) | prima_r != sch$rep))
}

# ---------------------------------------------------------------------------
#  Template and Data sheet of the Excel file
# ---------------------------------------------------------------------------

# The columns of the layout when there is no template (in English "varie"
# becomes "misc").
RR_COLONNE_SCHEMA <- c("rep", "treatment number", "Plot number", "varie", "variety name")

#' The default template is the one of the Template/ folder:
#' Template_Biomassa_Triticale.xlsx in Italian, Template_Triticum_Biomass.xlsx
#' (the same with translated headers) in English. A maschera.xlsx (Italian)
#' or template.xlsx (English) put in the program folder takes precedence.
#' Failing those of the active language, the ones of the other language are
#' used, then the Crea_Stat_R folder next to the program and the folder that
#' contains it.
rr_maschera_predefinita <- function(app_dir) {
  app_dir <- normalizePath(app_dir, "/", FALSE)
  su <- dirname(app_dir)
  it <- c(file.path(app_dir, "maschera.xlsx"),
          file.path(app_dir, "Template", "Template_Biomassa_Triticale.xlsx"))
  en <- c(file.path(app_dir, "template.xlsx"),
          file.path(app_dir, "Template", "Template_Triticum_Biomass.xlsx"))
  # the active language first
  cand <- unique(c(if (lingua_en()) c(en, it) else c(it, en),
                   file.path(su, "Crea_Stat_R", "maschera.xlsx"),
                   file.path(su, "maschera.xlsx")))
  ok <- cand[file.exists(cand)]
  if (length(ok)) ok[1] else ""
}

#' Reads the template: the headers of the first sheet are the columns of the
#' trial data file.
rr_leggi_maschera <- function(path) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) return(NULL)
  m <- tryCatch(openxlsx::read.xlsx(path, sheet = 1, sep.names = " ",
                                    skipEmptyCols = FALSE),
                error = function(e) NULL)
  if (is.null(m) || !ncol(m)) NULL else m
}

#' The columns of a template where replicate, treatment number, plot number
#' and name go. The first three are always the first three columns.
#' The name goes in the first following column whose header speaks of
#' variety or name ("variety name", "NOME VARIETA'"): in the classic template
#' it is the fifth, because the fourth ("varie") is the service variable of
#' the MSTAT files; in a template without that column it is the fourth.
#' Without a recognisable header: the fifth if the fourth is "varie",
#' otherwise the fourth.
rr_colonne_disegno <- function(colonne) {
  h <- tolower(trimws(as.character(colonne)))
  h[is.na(h)] <- ""
  k <- which(seq_along(h) > 3L & grepl("variet|nome|name", h))[1]
  if (is.na(k)) k <- if (length(h) >= 5L && grepl("^(varie|misc)$", h[4])) 5L else 4L
  c(rep = 1L, trt = 2L, plot = 3L, name = k)
}

#' The Data sheet: the columns of the template with the layout in them, in
#' the columns given by rr_colonne_disegno.
rr_scheda <- function(sch, maschera = NULL) {
  colonne <- if (!is.null(maschera) && ncol(maschera)) names(maschera) else tr(RR_COLONNE_SCHEMA)
  n <- max(nrow(sch), if (is.null(maschera)) 0L else nrow(maschera))
  out <- as.data.frame(stats::setNames(lapply(seq_along(colonne), function(j) {
    if (!is.null(maschera) && nrow(maschera)) { v <- maschera[[j]]; length(v) <- n; v }
    else rep(NA, n)
  }), colonne), check.names = FALSE, stringsAsFactors = FALSE)
  dest <- unname(rr_colonne_disegno(colonne))
  src  <- c("rep", "trt", "plot", "name")
  for (k in seq_along(dest)) {
    j <- dest[k]
    if (j > ncol(out)) next
    v <- sch[[src[k]]]; length(v) <- n
    out[[j]] <- v
  }
  out
}

# ---------------------------------------------------------------------------
#  The Excel file of a randomization as a data file
# ---------------------------------------------------------------------------

#' The layout of a randomization in the four fields of the AEX/MEX files, one
#' row per plot, in order of replicate and field number (the same order as
#' the Data sheet of the Excel file).
rr_schema_da_cap <- function(cap) {
  k <- which(!is.na(cap$posizione))
  d <- data.frame(rep = as.numeric(cap$rip[k]), trt = as.numeric(cap$posizione[k]),
                  plot = as.numeric(cap$campo[k]), name = cap$nome[k],
                  stringsAsFactors = FALSE)
  d <- d[order(d$rep, d$plot), , drop = FALSE]
  rownames(d) <- NULL
  d
}

#' TRUE if the file is an Excel file with the field grid of a randomization
#' ("Griglia Campo" sheet, or "Tabella2" in the files of the old program).
rr_e_randomizzazione <- function(path, nome = basename(path)) {
  if (!grepl("\\.xlsx$", nome, ignore.case = TRUE)) return(FALSE)
  fogli <- tryCatch(suppressWarnings(openxlsx::getSheetNames(path)),
                    error = function(e) character(0))
  length(.rr_trova(fogli, RR_FOGLI_GRIGLIA)) > 0L
}

#' The data of a trial from the Excel file of its randomization: the Data
#' sheet, with the measurements written into it. If the file does not have
#' the sheet yet, the trial layout in the columns of the template, like the
#' sheet the program would write.
#'
#' @return NULL if the file is not the randomization of an RCBD (for example
#'   an Alpha-Lattice, or any Excel file); otherwise a list with `dati`
#'   (data.frame), `nome` (the name of the sheet), `dal_file` (TRUE if the
#'   sheet was already there) and `riapertura` (the result of rc_da_excel,
#'   to reopen the trial also in the RAND RCBD tab).
rr_dati_randomizzazione <- function(path, nome = basename(path), maschera = NULL) {
  if (!rr_e_randomizzazione(path, nome)) return(NULL)
  r <- tryCatch(rc_da_excel(path), error = function(e) NULL)
  if (is.null(r)) return(NULL)
  if (!is.null(r$scheda))
    return(list(dati = r$scheda$dati, nome = r$scheda$nome, dal_file = TRUE,
                riapertura = r))
  if (is.null(maschera) && exists("APP_DIR")) maschera <- rr_maschera_predefinita(APP_DIR)
  list(dati = rr_scheda(rr_schema_da_cap(r$cap), rr_leggi_maschera(maschera)),
       nome = rr_nome_scheda(), dal_file = FALSE,
       riapertura = r)
}

# ---------------------------------------------------------------------------
#  Alpha-Lattice: from the Excel file
# ---------------------------------------------------------------------------

#' Reopens an Alpha-Lattice from its Excel file: the list of plots is needed
#' (Dati sheet; Dati_e_Mappa in the files of the original generator).
al_da_excel <- function(path) {
  fogli <- tryCatch(suppressWarnings(openxlsx::getSheetNames(path)),
                    error = function(e) character(0))
  if (!length(fogli)) stop(tr("il file non si apre come cartella Excel (.xlsx)."))
  d <- NULL
  for (f in unique(c(.rr_trova(fogli, RR_FOGLI_ALPHA), fogli))) {
    x <- tryCatch(openxlsx::read.xlsx(path, sheet = f), error = function(e) NULL)
    if (!is.null(x) && all(c("plots", "block", "replication") %in% names(x))) { d <- x; break }
  }
  if (is.null(d))
    stop(paste(tr("non trovo l'elenco delle parcelle di un Alpha-Lattice (colonne plots,"),
               tr("block, replication): un RCBD va riaperto dalla scheda RAND RCBD.")))
  d <- d[!is.na(d$plots) & !is.na(d$block) & !is.na(d$replication), , drop = FALSE]
  c_trt <- intersect(c("trt", "trt_codes", "trts", "trats"), names(d))[1]
  if (is.na(c_trt) || !nrow(d)) stop(tr("nell'elenco delle parcelle manca il numero dell'entry."))
  trt <- suppressWarnings(as.integer(d[[c_trt]]))
  if (anyNA(trt)) stop(tr("nell'elenco delle parcelle ci sono entries senza numero."))
  book <- data.frame(plots = as.integer(d$plots),
                     cols = if ("cols" %in% names(d)) as.integer(d$cols) else NA_integer_,
                     block = as.integer(d$block), trt = trt,
                     replication = as.integer(d$replication))
  c_nome <- intersect(c("nome", "name", "Entry_Display"), names(d))[1]
  nomi <- NULL
  if (!is.na(c_nome)) {
    primo <- !duplicated(trt)
    nomi <- stats::setNames(as.character(d[[c_nome]][primo]), trt[primo])
  }
  info <- rr_info(path, fogli)
  # direction of the machine numbers: from the Info sheet, otherwise from the
  # grid of the first replication
  dal_basso <- NA
  if (nzchar(info$macchina %||% "")) dal_basso <- .rr_dal_basso(info$macchina)
  else {
    f_g <- .rr_trova(fogli, RR_FOGLI_GRIGLIA[1:2])
    x <- if (length(f_g)) .rr_foglio(path, f_g[1]) else NULL
    g <- if (is.null(x)) NULL else rr_griglia(x)
    if (!is.null(g) && nrow(g$celle) && nrow(g$separatori)) {
      p <- g$celle[g$celle$riga < min(g$separatori$riga), , drop = FALSE]
      if (nrow(p)) {
        rr <- sort(unique(p$riga)); cc <- sort(unique(p$colonna))
        mm <- matrix(NA_integer_, length(rr), length(cc))
        mm[cbind(match(p$riga, rr), match(p$colonna, cc))] <- p$macchina
        if (!anyNA(mm)) {
          if (identical(mm, numeri_macchina(nrow(mm), ncol(mm), TRUE))) dal_basso <- TRUE
          else if (identical(mm, numeri_macchina(nrow(mm), ncol(mm), FALSE))) dal_basso <- FALSE
        }
      }
    }
  }
  list(book = book, nomi = nomi, dal_basso = dal_basso,
       t = length(unique(trt)),
       k = max(table(paste(book$replication, book$block))),
       r = length(unique(book$replication)),
       info = list(prova = info$prova %||% "", anno = info$anno %||% "",
                   codice = info$codice %||% "", file = info$file %||% "",
                   data = info$data))
}

# ---------------------------------------------------------------------------
#  Interface
# ---------------------------------------------------------------------------

#' Panel to reopen an RCBD randomization, at the top of the page.
#' (The help text under the three boxes was removed on 11/12/2026, on request.)
riapri_rcbd_ui <- function() {
  div(class = "panel-box",
      h5(tr("Riapri una randomizzazione gia' fatta")),
      # when the trial is cleared the file boxes become empty again, so the same
      # file can be chosen again (the browser gives no signal if the file the
      # box already has is chosen)
      tags$script(HTML(paste(
        "Shiny.addCustomMessageHandler('rr_azzera_file', function(ids) {",
        "  [].concat(ids).forEach(function(id) {",
        "    var el = document.getElementById(id); if (!el) return;",
        "    el.value = '';",
        "    var g = $(el).closest('.form-group');",
        "    g.find('input[type=text]').val('');",
        "    g.find('.progress').css('visibility', 'hidden');",
        "    g.find('.progress-bar').css('width', '0%').text('');",
        "  });",
        "});", sep = "\n"))),
      fluidRow(
        # the "Svuota" (Clear) button is on the same row as the file box, on the
        # right: [Reopen from Excel] [file name] [Clear]
        column(4, htmltools::tagQuery(
          fileInput("rc_riapri", tr("File Excel della randomizzazione"),
                    accept = ".xlsx", buttonLabel = tr("Riapri da Excel"),
                    placeholder = tr("nessun file")))$find(".input-group")$append(
          tags$span(class = "input-group-btn",
                    actionButton("rc_svuota", tr("Svuota"), class = "btn-danger",
                                 title = tr("Svuota la prova aperta in questa pagina"))))$allTags()),
        column(4, fileInput("rc_aex_file", tr("File AEX / MEX della prova"),
                            accept = c(".aex", ".mex", ".AEX", ".MEX", ".xlsx", ".xls", ".csv", ".txt"),
                            buttonLabel = tr("Inserisci AEX/MEX"), placeholder = tr("nessun file"))),
        column(4, fileInput("rc_maschera_file", tr("Maschera delle colonne (Excel)"),
                            accept = ".xlsx", buttonLabel = tr("Cambia maschera"),
                            placeholder = tr("quella predefinita")))),
      verbatimTextOutput("rc_riapri_stato"))
}

#' Panel at the bottom of the RCBD tab with the preview of the Data sheet.
scheda_aex_ui <- function() {
  div(class = "panel-box",
      h5(tr("Scheda Dati del file Excel")),
      DT::DTOutput("rc_scheda_prev"))
}

#' Alpha-Lattice panel: the trial data and the reopening from Excel.
riapri_alpha_ui <- function() {
  div(class = "panel-box",
      h5(tr("Dati della prova e riapertura")),
      fluidRow(
        column(3, textInput("al_prova", tr("Nome prova"), "")),
        column(2, textInput("al_anno", tr("Anno valutazione"), "")),
        column(2, textInput("al_codice", tr("Codice prova"), "")),
        column(5, fileInput("al_riapri", tr("Riapri una randomizzazione gia' fatta (file Excel)"),
                            accept = ".xlsx", buttonLabel = tr("Riapri da Excel"),
                            placeholder = tr("nessun file")))),
      helpText(tr("I tre campi sono facoltativi. Il nome della prova e' il nome proposto "),
               tr("per il file Excel e, con codice e anno, entra nell'intestazione della "),
               tr("mappa. Riaprendo un file Excel tornano a video la tabella, la mappa e "),
               tr("i dati della prova.")))
}
