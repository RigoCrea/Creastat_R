# ===========================================================================
#  R/lingua.R
#  The language of the program: Italian (the language of the code) or
#  English.
#
#  Every visible text goes through tr(): in Italian it returns it as it is,
#  in English it returns its translation taken from the DIZ_EN dictionary
#  (R/lingua_en.R, key = Italian text). A text without a translation stays
#  in Italian: tests/collaudo_traduzioni.R lists the missing ones.
#
#  The language chosen with the IT / ENG button is written in the lingua.txt
#  file in the program folder: when reopened, the program starts with that
#  language. When the language changes the page reloads (see the server):
#  the language applies to the whole program, so the column names of the
#  results, which are created already translated, stay consistent.
#
#  For the tests: options(creastat.lingua = "en") imposes the language (the
#  one saved in the file does not count); options(creastat.file_lingua =
#  <path>) moves the file, so the tests do not touch the saved choice.
# ===========================================================================

LINGUE <- c(it = "IT", en = "ENG")
.LINGUA <- new.env(parent = emptyenv())

#' The active language: "it" or "en".
lingua <- function() {
  l <- getOption("creastat.lingua")
  if (is.null(l)) l <- .LINGUA$attiva
  if (is.null(l) || !isTRUE(l %in% names(LINGUE))) "it" else l
}
lingua_en <- function() identical(lingua(), "en")

.lingua_file <- function(dir = .LINGUA$dir) {
  f <- getOption("creastat.file_lingua")
  if (!is.null(f)) return(f)
  if (is.null(dir)) "" else file.path(dir, "lingua.txt")
}

#' Reads the language saved in the program folder (at start-up).
lingua_carica <- function(dir) {
  .LINGUA$dir <- dir
  f <- .lingua_file(dir)
  l <- if (nzchar(f) && file.exists(f))
         tryCatch(trimws(readLines(f, n = 1L, warn = FALSE)), error = function(e) "")
       else ""
  .LINGUA$attiva <- if (length(l) && isTRUE(l %in% names(LINGUE))) l else "it"
  invisible(.LINGUA$attiva)
}

#' Changes the language and writes it to the file, so it stays for next time.
lingua_imposta <- function(l, salva = TRUE) {
  if (!isTRUE(l %in% names(LINGUE))) return(invisible(FALSE))
  .LINGUA$attiva <- l
  if (salva) {
    f <- .lingua_file()
    if (nzchar(f)) tryCatch(writeLines(l, f), error = function(e) NULL)
  }
  invisible(TRUE)
}

#' Translates a text (or a vector of texts) into the active language.
#' @param contesto for the few words that are translated in two ways in
#'   English: the dictionary key becomes "contesto|testo"
tr <- function(x, contesto = NULL) {
  if (!lingua_en() || !length(x) || !is.character(x)) return(x)
  y <- x
  libero <- rep(TRUE, length(x))
  if (!is.null(contesto)) {
    k <- match(paste0(contesto, "|", x), names(DIZ_EN))
    y[!is.na(k)] <- unname(DIZ_EN[k[!is.na(k)]])
    libero <- is.na(k)
  }
  k <- match(x, names(DIZ_EN))
  k[!libero] <- NA
  y[!is.na(k)] <- unname(DIZ_EN[k[!is.na(k)]])
  y
}

#' Translates the names of a vector, a list or a table: the labels of the
#' menu choices, the names of the Excel sheets, the headers of the result
#' columns.
tr_nomi <- function(v) {
  if (!is.null(names(v))) names(v) <- tr(names(v))
  v
}

#' Translates the headers of the given columns only: for the tables that
#' combine program columns and data columns, whose names must not be
#' touched.
tr_colonne <- function(df, nomi) {
  k <- names(df) %in% nomi
  names(df)[k] <- tr(names(df)[k])
  df
}

#' One-row table with a message, for the tables that are still empty.
avviso_df <- function(x) tr_nomi(data.frame(Avviso = x))

# The texts composed with sprintf, as templates: they are used to translate
# the already composed texts that the program keeps (for example the origin
# of the AEX/MEX sheet), when they have to be shown.
.modelli_en <- function() {
  if (!is.null(.LINGUA$modelli)) return(.LINGUA$modelli)
  spec <- "%[-+ 0#]*[0-9]*(\\.[0-9]+)?[dsfgieEx]"
  k <- names(DIZ_EN)[grepl(spec, names(DIZ_EN)) & !grepl("%%", names(DIZ_EN), fixed = TRUE) &
                       !grepl("|", names(DIZ_EN), fixed = TRUE)]
  esc <- function(s) gsub("([][{}()+*^$|\\\\.?])", "\\\\\\1", s)
  m <- data.frame(it = k, en = unname(DIZ_EN[k]), stringsAsFactors = FALSE)
  n_it <- lengths(regmatches(m$it, gregexpr(spec, m$it)))
  n_en <- lengths(regmatches(m$en, gregexpr(spec, m$en)))
  m <- m[n_it == n_en, , drop = FALSE]
  m$re <- vapply(m$it, function(s) {
    parti <- strsplit(s, spec)[[1]]
    n <- lengths(regmatches(s, gregexpr(spec, s)))
    if (length(parti) < n + 1L) parti <- c(parti, rep("", n + 1L - length(parti)))
    paste0("^", paste(esc(parti), collapse = "(.*?)"), "$")
  }, "")
  m$fmt <- gsub(spec, "%s", m$en)
  .LINGUA$modelli <- m
  m
}

#' Translates already composed texts: first the dictionary, then the templates.
tr_testo <- function(x) {
  if (!lingua_en() || !length(x)) return(x)
  vapply(as.character(x), function(s) {
    if (is.na(s)) return(s)
    t <- tr(s)
    if (!identical(t, s)) return(t)
    m <- .modelli_en()
    for (i in seq_len(nrow(m))) {
      r <- regmatches(s, regexec(m$re[i], s))[[1]]
      if (length(r)) return(do.call(sprintf, c(list(m$fmt[i]), as.list(r[-1]))))
    }
    s
  }, "", USE.NAMES = FALSE)
}

#' Translates a piece of interface already built (texts, title and
#' placeholder): used for the interface of the original Alpha-Lattice
#' generator, which is built only once when the program starts.
tr_tags <- function(x) {
  if (!lingua_en()) return(x)
  if (inherits(x, "shiny.tag")) {
    x$children <- lapply(x$children, tr_tags)
    for (a in c("placeholder", "title"))
      if (is.character(x$attribs[[a]])) x$attribs[[a]] <- tr(x$attribs[[a]])
    return(x)
  }
  if (is.character(x)) return(tr(x))
  if (is.list(x)) {
    y <- lapply(x, tr_tags)
    attributes(y) <- attributes(x)
    return(y)
  }
  x
}

#' The texts of the browser scripts (print and theme), in the active language.
testi_js <- function()
  sprintf("window.CSR_TESTI = %s;", jsonlite::toJSON(list(
    niente = tr("Non c'e' ancora niente da stampare."),
    prima_schema = tr("Genera prima lo schema: non c'e' ancora niente da stampare."),
    pag = tr("Pag ... "), su = tr(" su ... "),
    tema_chiaro = tr("&#9728; Tema chiaro"), tema_scuro = tr("&#9790; Tema scuro")),
    auto_unbox = TRUE))

#' The two language buttons, next to the theme button: the one of the active
#' language is highlighted.
pulsanti_lingua <- function() {
  div(class = "btn-group csr-lingua", role = "group",
      title = tr("Lingua del programma"),
      lapply(names(LINGUE), function(l)
        tags$button(type = "button", id = paste0("lingua_", l),
                    class = paste("btn btn-sm",
                                  if (identical(l, lingua())) "btn-primary active" else "btn-default"),
                    `aria-pressed` = if (identical(l, lingua())) "true" else "false",
                    onclick = sprintf(
                      "Shiny.setInputValue('lingua_scegli', '%s', {priority: 'event'})", l),
                    LINGUE[[l]])))
}
