# ---------------------------------------------------------------------------
#  elaborazione.R - Calculation engine of the two statistical analyses
#
#  The code of the CALCULATIONS is the original one of the scripts
#     Elaborazione_Dati_Statistica.R
#     Elaborazione_Dati_Statistica+Lattice.R
#  copied here without changes: same formulas, same order, same rounding,
#  same silent tryCatch/try. Only the references to `input$...` have changed,
#  becoming function arguments, because the data no longer come from a
#  fileInput but from the program's active file.
#
#  The "+ Lattice" version is a superset of the simple one: with
#  design = "RCBD" and no incomplete block the `else` branches reproduce
#  exactly the formulas of the script without lattice.
# ---------------------------------------------------------------------------

#' Columns that are candidates to be quantitative traits, with the same
#' automatic filter as the original scripts (plus the English names of the
#' same columns, for the files made with the program in English).
#'
#' @param lattice TRUE to use the exclusion list of the Lattice version
elaborazione_traits <- function(df, lattice = FALSE) {
  cols <- colnames(df)
  escludi_parole <- c("note", "data", "id", "genotipo", "plot", "campo", "spigatura",
                      "notes", "date", "genotype", "field", "heading")
  if (lattice)
    escludi_parole <- c(escludi_parole, "block", "blocco", "rep", "replica",
                        "replicate", "replication")
  colonne_candidate <- cols[!tolower(cols) %in% escludi_parole]

  tratti_validi <- c()
  for (col in colonne_candidate) {
    valori_numerici <- suppressWarnings(as.numeric(gsub(",", ".", df[[col]])))
    if (!all(is.na(valori_numerici))) {
      tratti_validi <- c(tratti_validi, col)
    }
  }
  tratti_validi
}

#' Special value of the code column: the genotype number is not read from a
#' column of the file but derived from the ID, numbering the distinct
#' genotypes progressively in the order in which they appear.
ELAB_CODICE_DA_ID <- "__da_id__"

ELAB_REP_DA_RIGHE <- "__da_righe__"

#' The genotype column, if the file has it ("Genotipo", or "Genotype" in the
#' files made with the program in English).
.elab_col_genotipo <- function(cols) {
  hit <- intersect(c("Genotipo", "Genotype"), cols)
  if (length(hit)) hit[1] else ""
}

#' Detection of the column with the variety name.
#' In the trial files it is normally called "variety name"; in the field CSV
#' files the column with the name is the genotype column itself ("Genotipo" /
#' "ID").
elaborazione_nome_default <- function(cols) {
  pat <- c("variety name", "nome varieta", "nome varieta'", "nome variet\u00e0",
           "varieta", "variet\u00e0", "nome varieta`", "variety", "nome varieta ",
           "nome", "name")
  hit <- cols[tolower(trimws(cols)) %in% pat]
  if (length(hit)) return(hit[1])
  g <- .elab_col_genotipo(cols)
  if (nzchar(g)) return(g)
  if ("ID" %in% cols) return("ID")
  ""
}

#' Detection of the column with the genotype number.
#' It is normally called "treatment number" or "Trattamento": it is the number
#' that must appear next to the variety name (PIETRARSA -> 20). If the file
#' has no recognisable code column, the number is derived from the ID instead
#' of falling back on the first column of the file (which is normally the
#' field number).
elaborazione_codice_default <- function(cols) {
  pat <- c("treatment number", "trattamento", "treatment", "codice", "codice genotipo",
           "code", "genotype code", "cod", "cod.",
           "n.", "n", "n\u00b0", "no.", "numero", "number", "num", "entry", "entry number")
  hit <- cols[tolower(trimws(cols)) %in% pat]
  if (length(hit)) hit[1] else ELAB_CODICE_DA_ID
}

#' Detection of the ID/Genotype column, as in the original scripts.
#' If there is no "Genotipo" or "ID" it falls back on the
#' variety name and then on the genotype number, never on `rep`.
elaborazione_id_default <- function(cols) {
  g <- .elab_col_genotipo(cols)
  if (nzchar(g)) return(g)
  if ("ID" %in% cols) return("ID")
  nm <- elaborazione_nome_default(cols)
  if (nzchar(nm)) return(nm)
  elaborazione_codice_default(cols)
}

#' Detection of the incomplete block columns (up to 4).
elaborazione_block_default <- function(cols, i) {
  pat1 <- paste0("Block", i); pat2 <- paste0("Blocco", i)
  if (pat1 %in% cols) pat1 else if (pat2 %in% cols) pat2 else cols[1]
}

elaborazione_rep_default <- function(cols)
  .pl_trova(cols, PL_COL_REP, ELAB_REP_DA_RIGHE)

.elab_replica <- function(df, rep_col, tesi) {
  if (!identical(rep_col, ELAB_REP_DA_RIGHE)) return(as.factor(.pl_chr(df[[rep_col]])))
  k <- do.call(paste, c(lapply(tesi, function(cc) as.character(df[[cc]])), sep = "\r"))
  as.factor(paste0("R", stats::ave(seq_along(k), k, FUN = seq_along)))
}

.elab_modello <- function(x, fattori = character(0), blocchi = character(0), alfa = 0.05) {
  modello <- function(...) stats::as.formula(paste("y ~", paste(c(...), collapse = " + ")))
  fissi   <- c("RepU", fattori)
  casuali <- if (length(blocchi)) sprintf("(1 | %s)", blocchi)
  lm0 <- stats::lm(modello("Entry", fissi, blocchi), data = x)
  gdl <- stats::df.residual(lm0)
  if (gdl < 1L) stop(tr("non restano gradi di liberta' per l'errore"))
  fm <- if (length(blocchi)) .pl_lmer(modello("Entry", fissi, casuali), x) else lm0
  rm <- .pl_lmer(modello(fissi, "(1 | Entry)", casuali), x)
  b  <- .pl_blue(fm)
  if (anyNA(b$blue) || !is.finite(b$vbar))
    stop(tr("i genotipi si confondono con la ripetizione o con gli altri fattori: le loro medie non si possono stimare"))
  media <- mean(b$blue)
  re  <- lme4::ranef(rm, condVar = TRUE)$Entry
  pv  <- as.vector(attr(re, "postVar"))
  sed_blup <- mean(sqrt(outer(pv, pv, "+")[lower.tri(diag(length(pv)))]))
  tq  <- stats::qt(1 - alfa / 2, gdl)
  s2g <- .pl_vc(rm, "Entry")
  list(blue = b$blue, blup = stats::setNames(media + re[, 1], rownames(re)),
       lsd_blue = tq * sqrt(b$vbar), lsd_blup = tq * sed_blup,
       cv = 100 * stats::sigma(fm) / abs(media),
       h2 = s2g / (s2g + b$vbar / 2))
}

#' Runs the complete statistical analysis.
#'
#' @param df            data.frame of the data (active file: Excel, CSV or TXT)
#' @param id_col        genotype column (ID)
#' @param codice_col    genotype code column
#' @param traits        quantitative traits to analyse
#' @param f2_col,f3_col second and third factor, "" if not used
#' @param design        "RCBD" or "Lattice"
#' @param mapped_blocks columns of the incomplete blocks (only if design = "Lattice")
#' @return list with descr, heritability, blue_blup, anova, traits, transforms
elaborazione_run <- function(df, id_col, codice_col, traits,
                             f2_col = "", f3_col = "",
                             design = "RCBD", mapped_blocks = character(0),
                             rep_col = ELAB_REP_DA_RIGHE) {

  if (!length(traits)) stop(tr("Selezionare almeno un carattere quantitativo."))
  if (is.null(f2_col)) f2_col <- ""
  if (is.null(f3_col)) f3_col <- ""
  if (is.null(rep_col) || !rep_col %in% colnames(df)) rep_col <- ELAB_REP_DA_RIGHE
  fattori <- c(f2_col, f3_col)
  fattori <- fattori[nzchar(fattori)]
  ruoli <- c(id_col, rep_col, if (design == "Lattice") mapped_blocks, fattori)
  if (anyDuplicated(ruoli))
    stop(sprintf(tr("Colonna scelta due volte: %s. Genotipo, ripetizione, blocchi e fattori devono essere colonne diverse."),
                 paste(unique(ruoli[duplicated(ruoli)]), collapse = ", ")))
  note <- character(0)

    # Creation of the mapping dataframe for ID and Genotype Code (integers without .)
    # If no code column was given, the genotype number is derived from the ID by
    # numbering the distinct genotypes progressively: it is the treatment number
    # when the list of names is sorted.
    if (identical(codice_col, ELAB_CODICE_DA_ID) || is.null(codice_col) ||
        !nzchar(codice_col) || !codice_col %in% colnames(df)) {
      livelli <- unique(as.character(df[[id_col]]))
      mappa_codici <- data.frame(livelli, seq_along(livelli), stringsAsFactors = FALSE)
      names(mappa_codici) <- c(id_col, tr("codice genotipo"))
      codice_col <- tr("codice genotipo")
      mappa_codici[[codice_col]] <- as.character(mappa_codici[[codice_col]])
    } else {
      mappa_codici <- unique(df[!is.na(df[[codice_col]]), c(id_col, codice_col), drop = FALSE])
      gen <- as.character(mappa_codici[[id_col]])
      codici <- as.character(mappa_codici[[codice_col]])
      corti <- gsub("\\..*", "", codici) # Removes the decimal point and everything after it
      coppie <- unique(data.frame(gen, corti))
      ripetuti <- gen[gen %in% as.character(df[[id_col]])[duplicated(df[[id_col]])]]
      per_parcella <- length(ripetuti) > 0L && all(table(ripetuti) > 1L) &&
        !anyDuplicated(coppie$gen) && !anyDuplicated(coppie$corti)
      codici <- if (per_parcella) corti else sub("^([0-9]+)\\.0+$", "\\1", codici)
      mappa_codici <- stats::setNames(data.frame(gen, codici), c(id_col, codice_col))
    }

    # We save the original ID as a clean string/character without numeric alterations of decimal points
    genotipi_originali <- as.character(df[[id_col]])
    
    # Creation of the isolated data structure adapted to the rows
    dat1 <- data.frame(
      ID = as.factor(df[[id_col]]),
      replica = .elab_replica(df, rep_col, c(id_col, fattori)),
      riga = as.factor(1:nrow(df)),
      stringsAsFactors = FALSE
    )
    if (identical(rep_col, ELAB_REP_DA_RIGHE)) {
      note <- c(note, tr("Ripetizioni ricavate dall'ordine delle righe: la prima parcella di ogni genotipo e' la R1, la seconda la R2, e cosi' via. Se il file ha la colonna della ripetizione, sceglierla in Colonna Ripetizione."))
    } else if (anyNA(dat1$replica)) {
      note <- c(note, sprintf(tr("%d righe senza la ripetizione: escluse dai calcoli."), sum(is.na(dat1$replica))))
    }
    
    # Integration of the incomplete blocks if Lattice design
    block_names_in_dat1 <- c()
    if(design == "Lattice" && length(mapped_blocks) > 0) {
      for(i in seq_along(mapped_blocks)) {
        col_lbl <- paste0("blocco", i)
        dat1[[col_lbl]] <- as.factor(df[[mapped_blocks[i]]])
        block_names_in_dat1 <- c(block_names_in_dat1, col_lbl)
      }
    }
    
    # Dynamic inclusion of factors 2 and 3 if selected by the user
    
    if(f2_col != "") { dat1[[f2_col]] <- as.factor(df[[f2_col]]) }
    if(f3_col != "") { dat1[[f3_col]] <- as.factor(df[[f3_col]]) }
    
    # Clean conversion of the chosen traits only
    for(tratto in traits) {
      dat1[[tratto]] <- as.numeric(gsub(",", ".", df[[tratto]]))
    }
    
    #################################################
    # DESCRIPTIVE STATISTICS
    #################################################
    res_desc <- tryCatch({
      round(stat.desc(dat1[, traits, drop = FALSE]), 2)
    }, error = function(e) { 
      matrix(NA, nrow=1, ncol=length(traits), dimnames=list(c("Error"), traits)) 
    })
    
    #################################################
    # NORMALIZATION (bestNormalize)
    #################################################
    t_list <- list()
    dat1_trans <- dat1
    
    for(tratto in traits){
      vec <- dat1[[tratto]]
      vec_no_na <- vec[!is.na(vec)]
      if(length(unique(vec_no_na)) < 2) next
      
      try({
        x <- bestNormalize(vec)
        nuova_colonna <- paste0(tratto, "_Trans")
        dat1_trans[[nuova_colonna]] <- predict(x)
        t_list[[tratto]] <- x$chosen_transform
      }, silent = TRUE)
    }
    
    #################################################
    # ANOVA
    #################################################
    anova_list <- list()
    dati_tratto <- list()
    motivi <- character(0)

    for(tratto in traits){
      tmp <- dat1[, c("ID", "replica", "riga", tratto, block_names_in_dat1, fattori)]
      tmp <- droplevels(na.omit(tmp))
      if(length(unique(tmp[[tratto]])) < 2) next
      if(nlevels(tmp$ID) < 2) {
        motivi[[tratto]] <- tr("un genotipo solo: non c'e' niente da confrontare.")
        next
      }
      if(max(tapply(as.character(tmp$replica), tmp$ID, function(v) length(unique(v)))) < 2) {
        motivi[[tratto]] <- tr("ogni genotipo compare in una ripetizione sola: ANOVA, BLUE, BLUP, LSD ed ereditabilita' non si possono calcolare. Controllare la colonna della ripetizione.")
        next
      }
      dati_tratto[[tratto]] <- tmp

      # Formula for ANOVA: correct addition of the multiple nested blocks
      if (design == "Lattice" && length(block_names_in_dat1) > 0) {
        block_terms <- paste(paste0("replica:", block_names_in_dat1), collapse = " + ")
        formula_str <- paste0("`", tratto, "` ~ ID + replica + ", block_terms)
      } else {
        formula_str <- paste0("`", tratto, "` ~ ID + replica")
      }
      
      for(cc in fattori) if(nlevels(tmp[[cc]]) > 1) formula_str <- paste0(formula_str, " + `", cc, "`")
      
      form <- as.formula(formula_str)
      try({
        model <- lm(form, data = tmp)
        anova_list[[tratto]] <- Anova(model)
      }, silent = TRUE)
    }
    
    #################################################
    # HERITABILITY
    #################################################
    modelli <- list()
    for(tratto in names(dati_tratto)){
      tmp <- dati_tratto[[tratto]]
      x <- data.frame(y = tmp[[tratto]], Entry = tmp$ID, RepU = tmp$replica)
      for(cc in fattori) if(nlevels(tmp[[cc]]) > 1) x[[paste0("F", ncol(x))]] <- tmp[[cc]]
      for(cc in block_names_in_dat1) x[[paste0("RB", ncol(x))]] <- interaction(x$RepU, tmp[[cc]], drop = TRUE)
      modelli[[tratto]] <- tryCatch(
        .elab_modello(x, fattori = grep("^F", names(x), value = TRUE),
                      blocchi = grep("^RB", names(x), value = TRUE)),
        error = function(e) { motivi[[tratto]] <<- conditionMessage(e); NULL })
    }

    her_df <- data.frame(trait = character(), heritability = numeric(), stringsAsFactors = FALSE)
    if(length(modelli) > 0){
      her_df <- data.frame(
        trait = names(modelli),
        heritability = unlist(lapply(modelli, "[[", "h2")),
        row.names = NULL
      )
    }
    
    #################################################
    # BLUES AND BLUPS
    #################################################
    # We build the ID based on the clean input of the genotypes
    blues_df <- data.frame(ID = unique(genotipi_originali), stringsAsFactors = FALSE)
    
    lsd_sperimentali <- list()
    cv_sperimentali <- list()
    
    for(tratto in names(modelli)){
      m_mod <- modelli[[tratto]]
      col_name_blue <- paste0(tratto, "_BLUE")
      col_name_blup <- paste0(tratto, "_BLUP")

      # Formula for precision statistics (LSD, CV) with multiple incomplete blocks
      lsd_sperimentali[[col_name_blue]] <- m_mod$lsd_blue
      lsd_sperimentali[[col_name_blup]] <- m_mod$lsd_blup
      cv_sperimentali[[col_name_blue]] <- m_mod$cv
      cv_sperimentali[[col_name_blup]] <- m_mod$cv

      # BLUE (Mixed model: multiple nested blocks as random if Lattice)
      blues_df[[col_name_blue]] <- unname(m_mod$blue[match(blues_df$ID, names(m_mod$blue))])

      # BLUP (Mixed model: multiple nested blocks as random if Lattice)
      blues_df[[col_name_blup]] <- unname(m_mod$blup[match(blues_df$ID, names(m_mod$blup))])
    }
    
    blues_df$ID <- as.character(blues_df$ID)
    
    row_mean <- c(ID = tr("Media"))
    row_msd  <- c(ID = "LSD_5%")
    row_cv   <- c(ID = "CV_%")
    
    for(col in colnames(blues_df)) {
      if(col == "ID") next
      v_col <- blues_df[[col]]
      v_col_clean <- v_col[!is.na(v_col)]
      
      if(length(v_col_clean) > 0) {
        m_val <- mean(v_col_clean)
        row_mean[[col]] <- as.character(round(m_val, 4))
        
        if(!is.null(lsd_sperimentali[[col]])) {
          row_msd[[col]] <- as.character(round(lsd_sperimentali[[col]], 4))
        } else {
          row_msd[[col]] <- NA
        }
        
        if(!is.null(cv_sperimentali[[col]])) {
          row_cv[[col]] <- as.character(round(cv_sperimentali[[col]], 2))
        } else {
          row_cv[[col]] <- NA
        }
        
      } else {
        row_mean[[col]] <- NA
        row_msd[[col]]  <- NA
        row_cv[[col]]   <- NA
      }
    }
    
    blues_df <- rbind(blues_df, row_mean, row_msd, row_cv)
    
    # Mapping of the new "codice genotipo" column based on the correspondence with ID
    blues_df[[tr("codice genotipo")]] <- mappa_codici[[codice_col]][match(blues_df$ID, mappa_codici[[id_col]])]
    
    # Assignment of labels to the final summary rows (leaving the code empty)
    blues_df[[tr("codice genotipo")]][blues_df$ID == tr("Media")] <- ""
    blues_df[[tr("codice genotipo")]][blues_df$ID == "LSD_5%"] <- ""
    blues_df[[tr("codice genotipo")]][blues_df$ID == "CV_%"] <- ""
    
    # Final reordering: first column "codice genotipo", second column "ID" (shifted one to the right)
    blues_df <- blues_df[, c(tr("codice genotipo"), "ID", setdiff(colnames(blues_df), c(tr("codice genotipo"), "ID")))]

  list(
    descr = res_desc,
    heritability = her_df,
    blue_blup = blues_df,
    anova = anova_list,
    traits = traits,
    transforms = t_list,
    note = c(note, vapply(unique(motivi), function(m)
      paste0(paste(names(motivi)[motivi == m], collapse = ", "), ": ", m), "", USE.NAMES = FALSE))
  )
}

# ---------------------------------------------------------------------------
#  Variety name in the BLUE/BLUP table
#
#  Step after the calculations: it is not part of `elaborazione_run`, it only
#  acts on the table already produced. The ID column is replaced by the
#  variety name, so as to get the same layout as the trial reports:
#
#      codice genotipo | nome varieta | PRODUZIONE t/ha_BLUE | ...
#                   20 |    PIETRARSA |                 8.59 | ...
#
#  The genotype code is still the one mapped onto the ID by the calculations,
#  so it stays next to the right name (PIETRARSA -> 20).
#  The final summary rows keep their label (Media, LSD_5%, CV_%).
# ---------------------------------------------------------------------------
elaborazione_nome_varieta <- function(res, df, id_col, nome_col) {
  if (is.null(res) || is.null(nome_col) || is.na(nome_col) || !nzchar(nome_col))
    return(res)
  if (!nome_col %in% colnames(df))
    stop(sprintf(tr("Colonna del nome varieta' non trovata nel file: %s"), nome_col))

  b <- res$blue_blup
  etichette <- c(tr("Media"), "LSD_5%", "CV_%")

  # If the name column coincides with the ID column (the case of the field CSV
  # files, where "Genotipo" is already the name) no mapping is needed.
  if (identical(nome_col, id_col)) {
    nomi <- as.character(b$ID)
  } else {
    mappa_nomi <- unique(data.frame(id = as.character(df[[id_col]]),
                                    nome = as.character(df[[nome_col]]),
                                    stringsAsFactors = FALSE))
    nomi <- mappa_nomi$nome[match(b$ID, mappa_nomi$id)]
  }
  sommario <- b$ID %in% etichette
  nomi[sommario] <- b$ID[sommario]

  b$ID <- NULL
  b[[tr("nome varieta")]] <- nomi
  res$blue_blup <- b[, c(tr("codice genotipo"), tr("nome varieta"),
                         setdiff(colnames(b), c(tr("codice genotipo"), tr("nome varieta"))))]
  res
}

# ---------------------------------------------------------------------------
#  Outputs: the same files produced by the original scripts
# ---------------------------------------------------------------------------

elab_write_descr <- function(res, file)
  write.table(res$descr, file, sep = ",", quote = FALSE, col.names = NA)

elab_write_her <- function(res, file)
  write.table(res$heritability, file, sep = ",", row.names = FALSE, quote = FALSE)

elab_write_blue <- function(res, file)
  write.table(res$blue_blup, file, sep = ",", quote = FALSE, row.names = FALSE)

#' Excel report, with the same three sheets produced by the original scripts.
elab_write_xlsx <- function(res, file) {
  wb <- createWorkbook()
  desc_clean <- tr_colonne(data.frame(Indice = rownames(res$descr), res$descr, row.names = NULL), "Indice")

  addWorksheet(wb, tr("Statistiche Descrittive"))
  writeData(wb, tr("Statistiche Descrittive"), desc_clean)

  addWorksheet(wb, tr("Ereditabilita"))
  writeData(wb, tr("Ereditabilita"), res$heritability)

  addWorksheet(wb, tr("BLUE e BLUP"))
  writeData(wb, tr("BLUE e BLUP"), res$blue_blup)

  saveWorkbook(wb, file, overwrite = TRUE)
}

#' ANOVA preview of the first trait, with the same text as the original script.
elab_anova_preview <- function(res) {
  if (is.null(res)) return(tr("Premere 'ESEGUI ELABORAZIONE'."))
  primo_tratto <- res$traits[1]
  if (!is.null(res$anova[[primo_tratto]])) {
    paste0(tr("--- LOG ANCOVA/ANOVA VARIABILE: "), primo_tratto, " ---\n\n",
           paste(capture.output(print(res$anova[[primo_tratto]])), collapse = "\n"))
  } else {
    tr("Segnale pulito. Nessuna anova instabile estratta dal primo fattore.")
  }
}
