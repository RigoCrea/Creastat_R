# ===========================================================================
#  tests/collaudo_app.R
#  Test of the whole program without a browser: it starts the server with
#  shiny::testServer and goes through all the pages with data built here.
#
#  Usage:   Rscript tests/collaudo_app.R  <program folder>
#  (without an argument the current folder is used)
# ===========================================================================
args <- commandArgs(trailingOnly = TRUE)
DIR <- normalizePath(if (length(args)) args[1] else getwd(), "/")
NOME <- basename(DIR)
suppressMessages(library(shiny))
# program in English, without touching the saved-language file
options(creastat.lingua = "en", creastat.file_lingua = file.path(tempdir(), "lingua.txt"))

esiti <- character(0); errori <- 0L
prova <- function(descr, espr) {
  r <- tryCatch({ v <- force(espr); if (isFALSE(v)) "FAILED" else "ok" },
                error = function(e) paste("ERROR:", conditionMessage(e)))
  if (r != "ok") errori <<- errori + 1L
  esiti <<- c(esiti, sprintf("%-68s %s", descr, r))
  cat(sprintf("%-68s %s\n", descr, r))
}

TMP <- file.path(tempdir(), "test_creastat_en")
dir.create(TMP, showWarnings = FALSE)

# --- test data -------------------------------------------------------------
set.seed(1)
G <- 12; R <- 3
geno <- sprintf("VAR%02d", 1:G)
eg <- setNames(rnorm(G, 0, 2), geno)
fai_prova <- function(anno, loc = "", effetto = 0) {
  d <- expand.grid(Replicate = 1:R, Treatment = 1:G)
  d <- d[order(d$Replicate, d$Treatment), ]
  d$Plot <- seq_len(nrow(d))
  d$Genotype <- geno[d$Treatment]
  d$Yield <- round(60 + effetto + eg[d$Genotype] + rnorm(nrow(d), 0, 1.5), 2)
  d$Height <- round(90 + 2 * eg[d$Genotype] + rnorm(nrow(d), 0, 3), 1)
  rownames(d) <- NULL
  d
}
anni <- c("2023", "2024", "2025")
prove <- lapply(seq_along(anni), function(i) fai_prova(anni[i], effetto = 3 * i))
# three different formats, to test the recognition of the separators
f_csv <- file.path(TMP, "TRIAL_2023.csv")
utils::write.table(prove[[1]], f_csv, sep = ";", dec = ",", row.names = FALSE, quote = FALSE)
f_xlsx <- file.path(TMP, "TRIAL_2024.xlsx")
openxlsx::write.xlsx(prove[[2]], f_xlsx)
f_txt <- file.path(TMP, "TRIAL_2025.txt")
utils::write.table(prove[[3]], f_txt, sep = "\t", row.names = FALSE, quote = FALSE)
caricati <- function(percorsi)
  data.frame(name = basename(percorsi), size = file.size(percorsi),
             type = "", datapath = percorsi, stringsAsFactors = FALSE)
# years and locations crossed: two locations per year
prove_b <- list()
for (a in anni) for (l in c("FI", "CR")) {
  p <- fai_prova(a, l, effetto = if (l == "FI") 0 else 5)
  f <- file.path(TMP, sprintf("%s_%s.csv", l, a))
  utils::write.csv(p, f, row.names = FALSE)
  prove_b[[length(prove_b) + 1L]] <- f
}
f_nomi <- file.path(TMP, "names.txt")
writeLines(geno, f_nomi)
f_pos <- file.path(TMP, "positions.txt")
writeLines(as.character(sample(G * 2)), f_pos)

# --- start -----------------------------------------------------------------
e <- new.env()
app <- NULL
prova("the program loads", {
  app <- source(file.path(DIR, "CreaStat.R"), local = e)$value
  inherits(app, "shiny.appobj")
})
html <- htmltools::renderTags(e$ui_crea())$html
prova("title without subtitle", grepl("<h4>CREASTAT</h4>", html, fixed = TRUE))
prova("dark theme button", grepl("csrCambiaTema()", html, fixed = TRUE))
prova("'Sub-programs' section", grepl(">Sub-programs<", html, fixed = TRUE))
prova("'Trial Analysis' section", grepl(">Trial Analysis<", html, fixed = TRUE) &&
        !grepl("Nazionali", html, fixed = TRUE))
prova("no numbers on the menu buttons", !grepl("menu-num", html, fixed = TRUE))
prova("RAND RCBD without VASE", grepl("RAND RCBD", html, fixed = TRUE) &&
        !grepl("VASE", toupper(html), fixed = TRUE))
prova("no reference to MSTAT, ASCII, DAT",
      !grepl("MSTAT|ASCII|\\.DAT|\\.nom\\b|\\.sch\\b", html))
# the AEX/MEX files only enter the RCBD randomization: the panel to insert
# them and the note on the files where the Data sheet still has that name
prova("AEX and MEX only in the RCBD randomization", {
  k <- gregexpr("AEX|MEX", html)[[1]]
  pagina <- regexpr("Reopen a randomization already made", html, fixed = TRUE)
  fine <- regexpr("Data sheet of the Excel file", html, fixed = TRUE)
  pagina > 0 && fine > pagina && all(k > pagina) && all(k < fine + 900)
})
# a single menu entry for the analysis and one for the randomization: inside
# the page the choice is made with the tabs
prova("menu: one entry for the analysis and one for the randomization",
      grepl('id="go_elab"', html, fixed = TRUE) && grepl('id="go_rand"', html, fixed = TRUE) &&
        !grepl("go_elablat|go_randal|go_randrc", html) &&
        grepl(">RANDOMIZATION<", html, fixed = TRUE))
prova("analysis: four tabs, two with the lattice", {
  v <- c("singola", "anni", "singola_lat", "anni_lat")
  all(vapply(v, function(x) grepl(sprintf('data-value="%s"', x), html, fixed = TRUE), logical(1))) &&
    grepl(sprintf(">%s + Lattice<", e$tr("Singola prova")), html, fixed = TRUE) &&
    regexpr('data-value="singola"', html, fixed = TRUE) < regexpr('data-value="anni"', html, fixed = TRUE) &&
    regexpr('data-value="anni"', html, fixed = TRUE) < regexpr('data-value="singola_lat"', html, fixed = TRUE)
})
prova("randomization: RAND RCBD and RAND ALPHA-LATTICE tabs",
      grepl('data-value="rcbd"', html, fixed = TRUE) && grepl('data-value="alpha"', html, fixed = TRUE) &&
        grepl(">RAND ALPHA-LATTICE<", html, fixed = TRUE))
prova("no .TAB .MDM .MDL .IND .SKT format",
      !grepl("\\.(TAB|MDM|MDL|IND|SKT)\\b", html))
prova("names TXT and positions TXT", grepl("Names TXT file", html, fixed = TRUE) &&
        grepl("Positions TXT file", html, fixed = TRUE))
prova("multi-year analysis tab in both analysis pages",
      grepl("pl1-esegui", html, fixed = TRUE) && grepl("pl2-esegui", html, fixed = TRUE))
prova("years x locations overview", grepl("pl1-col_loc", html, fixed = TRUE))
prova("no Italian left in the interface",
      !grepl("Ripetizion|Tratt|Genotip|Carattere|Elaborazione|Riapri|Svuota|Maschera|Scarica|Salva",
             html))

testServer(e$server, {
  session$setInputs(tema_scuro = TRUE)

  # ---- FILES -------------------------------------------------------------
  session$setInputs(f_csv_sep = "auto", f_csv_dec = "auto",
                    f_upload = caricati(f_csv))
  prova("FILES: CSV with ; and decimal comma", {
    o <- rv$obj
    !is.null(o) && nrow(o$data) == G * R && is.numeric(o$data$Yield) &&
      abs(o$data$Yield[1] - prove[[1]]$Yield[1]) < 1e-9
  })
  prova("active file bar", grepl("TRIAL_2023", output$filebar))
  prova("FILES: information and dictionary", nzchar(output$f_info) && !is.null(output$f_vars))
  session$setInputs(f_dir = TMP, f_go = 1)
  session$setInputs(f_file = basename(f_xlsx), f_open = 1)
  prova("FILES: opening an Excel file from the folder",
        identical(normalizePath(rv$obj$path, "/"), normalizePath(f_xlsx, "/")) &&
          nrow(rv$obj$data) == G * R)
  session$setInputs(f_upload = caricati(f_txt))
  prova("FILES: tab-separated TXT",
        ncol(rv$obj$data) == 6L && is.numeric(rv$obj$data$Height))
  session$setInputs(f_vars_cell_edit = list(row = 3L, col = 2L, value = "TEXT"))
  prova("FILES: change of the type of a variable",
        rv$obj$vars$type[3] == "TEXT" && is.character(rv$obj$data[[3]]))
  session$setInputs(f_nv_name = "New", f_nv_type = "NUMERIC", f_nv_width = 8,
                    f_nv_dec = 1, f_nv_add = 1)
  prova("FILES: new variable", "New" %in% rv$obj$vars$name)
  session$setInputs(f_dv = as.character(nrow(rv$obj$vars)), f_dv_go = 1)
  prova("FILES: variable deleted", !"New" %in% rv$obj$vars$name)

  # ---- data entry, sorting, transformations --------------------------------
  session$setInputs(se_table_cell_edit = list(row = 1L, col = 5L, value = "99,5"))
  prova("Data entry: value with a decimal comma", rv$obj$data$Yield[1] == 99.5)
  session$setInputs(se_nadd = 2, se_add = 1)
  prova("Data entry: cases added", nrow(rv$obj$data) == G * R + 2)
  session$setInputs(se_table_rows_selected = c(G * R + 1, G * R + 2), se_del = 1)
  prova("Data entry: cases deleted", nrow(rv$obj$data) == G * R)
  # the order of each key is chosen from a menu (until 23/11/2026 the "Descend." box)
  session$setInputs(so_k1 = "5", so_d1 = "decrescente", so_run = 1)
  prova("Descending sort", rv$obj$data$Yield[1] == max(rv$obj$data$Yield))
  session$setInputs(so_k1 = "5", so_d1 = "crescente", so_run = 2)
  prova("Ascending sort", rv$obj$data$Yield[1] == min(rv$obj$data$Yield))
  session$setInputs(so_k1 = "3", so_d1 = "crescente", so_run = 3)
  # ---- charts (since 09/12/2026 in place of the transformations) ----------
  session$setInputs(gr_tipo = "boxplot", gr_y = c("5", "6"), gr_x = "", gr_gruppo = "4",
                    gr_palette = "classica", gr_crea = 1)
  prova("Charts: box plot of two columns by genotype",
        !is.null(rv$gr) && identical(rv$gr$opz$y, c("Yield", "Height")) &&
          identical(rv$gr$opz$gruppo, "Genotype") && !is.null(output$gr_plot) &&
          nzchar(output$gr_nota))
  prova("Charts: PDF and PNG", {
    f <- output$gr_pdf; g <- output$gr_png
    file.exists(f) && identical(readBin(f, "raw", 4L), charToRaw("%PDF")) &&
      file.exists(g) && file.size(g) > 1000
  })
  session$setInputs(gr_tipo = "dispersione", gr_y = "6", gr_x = "5", gr_gruppo = "",
                    gr_retta = TRUE, gr_crea = 2)
  prova("Charts: scatter plot with the regression line",
        identical(rv$gr$opz$x, "Yield") && grepl("R2", output$gr_nota, fixed = TRUE))
  prova("no more Mathematical transformations",
        !"calc" %in% vapply(e$PAGES, `[[`, "", "id") && !exists("calc_apply", envir = e))

  # ---- ANOVA ---------------------------------------------------------------
  session$setInputs(fa_design = "7", fa_role_R = "1", fa_role_A = "2",
                    fa_resp = "5", fa_cov = "", fa_miss = FALSE, fa_run = 1)
  prova("ANOVA: report without design number",
        grepl("Design   : RCBD 1 Factor", output$fa_anova, fixed = TRUE))
  session$setInputs(fa_sep_role = "A", fa_sep_test = "LSD", fa_alpha = "0.05", fa_sep = 1)
  prova("ANOVA: mean separation", !is.null(rv$sep_res))
  prova("ANOVA: TXT report", file.exists(output$fa_dl))
  prova("ANOVA: Excel, CSV, TXT tables", {
    all(file.exists(c(output$fa_tab_xlsx, output$fa_tab_csv, output$fa_tab_txt)))
  })

  # ---- listing ---------------------------------------------------------------
  session$setInputs(pr_vars = as.character(1:6), pr_width = "132", pr_lines = 60,
                    pr_case = TRUE, pr_run = 1)
  prova("Listing", grepl("LISTING", output$pr_out, fixed = TRUE))
  prova("Listing in TXT, Excel, CSV, TXT of the data", {
    all(file.exists(c(output$pr_dl, output$pr_xlsx, output$pr_csv, output$pr_txt)))
  })

  # ---- analysis of the single trial ------------------------------------------
  session$setInputs(e1_id = "Genotype", e1_codice = "Treatment", e1_rep = "Replicate",
                    e1_f2 = "", e1_f3 = "", e1_traits = c("Yield", "Height"), e1_run = 1)
  prova("Analysis: BLUE and BLUP", !is.null(rv$elab1) && nrow(rv$elab1$blue_blup) > 0 &&
          identical(names(rv$elab1$blue_blup)[1:2], c("genotype code", "ID")))
  prova("Analysis: CSV, Excel, TXT downloads", {
    all(file.exists(c(output$e1_dl_descr, output$e1_dl_her, output$e1_dl_blue,
                      output$e1_dl_xlsx, output$e1_dl_txt)))
  })

  # ---- save / export ---------------------------------------------------------
  for (fmt in c("xlsx", "csv", "txt")) {
    session$setInputs(ex_dir = TMP, ex_name = "saved", ex_fmt = fmt,
                      ex_csv_sep = ";", ex_csv_dec = ",",
                      ex_save = which(c("xlsx", "csv", "txt") == fmt))
    prova(sprintf("Save to disk in .%s and read back", fmt), {
      p <- file.path(TMP, paste0("saved.", fmt))
      o <- e$dati_leggi(p)
      file.exists(p) && nrow(o$data) == G * R &&
        abs(sum(o$data$Yield) - sum(rv$obj$data$Yield)) < 1e-6
    })
  }
  prova("Saved Excel: the dictionary restores the types", {
    o <- e$dati_leggi(file.path(TMP, "saved.xlsx"))
    o$vars$type[3] == "TEXT" && is.character(o$data[[3]])
  })
  prova("Download Excel, CSV, TXT", {
    all(file.exists(c(output$ex_xlsx, output$ex_csv, output$ex_txt)))
  })

  # ---- RCBD randomization -----------------------------------------------------
  session$setInputs(useMultipleMethods = FALSE, fileGen1 = caricati(f_nomi),
                    nomProva1 = "Trial", valutazione1 = "2026", codice1 = "T1",
                    larghezza1 = 6, ripetizioni1 = 2, trattamenti1 = G,
                    numeroIniziale1 = 1, rc_metodo = "sezioni", rc_sezioni = 0,
                    genera1 = 1)
  prova("Standard RCBD: matrix of the numbers", {
    m <- rc_matrice()
    nrow(m) == G && all(c("Rep_1_Machine", "Rep_2_Machine", "Rep_1_Field", "Rep_2_Field") %in% names(m))
  })
  prova("RCBD: plot list", {
    el <- rc_elenco()
    nrow(el) == 2 * G && setequal(el$Plot, 1:(2 * G))
  })
  prova("RCBD: Excel, CSV, TXT downloads (sidebar)", {
    x <- output$downloadExcel1; cs <- output$downloadCsv1; tx <- output$downloadTxt1
    fogli <- openxlsx::getSheetNames(x)
    all(c("Field Grid", "Data Matrix", "Plot list") %in% fogli) &&
      nrow(utils::read.csv(cs)) == 2 * G &&
      nrow(utils::read.delim(tx)) == 2 * G
  })
  session$setInputs(rx_tab = "matrice", rx_name = "trial_layout")
  prova("RCBD: export panel", {
    all(file.exists(c(output$rx_dl_xlsx, output$rx_dl_csv, output$rx_dl_txt))) &&
      nrow(utils::read.csv(output$rx_dl_csv)) == G
  })
  session$setInputs(rx_dir = TMP, rx_fmt = "txt", rx_tab = "elenco", rx_save = 1)
  prova("RCBD: save to disk", file.exists(file.path(TMP, "trial_layout.txt")))
  prova("RCBD: field book with TRIAL CODE", {
    r <- as.character(output$rc_registro_ui$html)
    grepl("TRIAL CODE: T1", r, fixed = TRUE)
  })
  session$setInputs(useMultipleMethods = TRUE, fileGen2 = caricati(f_nomi),
                    fileGen3 = caricati(f_pos), nomProva2 = "Trial", valutazione2 = "2026",
                    codice2 = "T2", larghezza2 = 6, ripetizioni2 = 2, trattamenti2 = G,
                    numeroIniziale2 = 1, genera2 = 1)
  prova("Advanced RCBD: the positions come from the TXT", {
    pos <- as.integer(readLines(f_pos))
    el <- rc_elenco()
    # genotype g, replicate r -> line (g - 1) * 2 + r of the file
    all(vapply(seq_len(G), function(g)
      all(el$Plot[el$Treatment == g] %in% pos[(g - 1) * 2 + 1:2]), logical(1)))
  })
  prova("Advanced RCBD: Excel with the positions file", {
    info <- openxlsx::read.xlsx(output$downloadExcel2, sheet = "Info")
    "Positions file" %in% info$Description
  })

  # ---- trial analysis -----------------------------------------------------------
  session$setInputs(ip_upload = caricati(c(f_csv, f_xlsx, f_txt)))
  prova("Trial Analysis: three trials loaded", length(rv$int_raw) == 3L)
  session$setInputs(ip_rep = "Replicate", ip_trt = "Treatment", ip_nome = "Genotype",
                    ip_vars = c("Yield", "Height"), ip_run = 1)
  prova("Trial Analysis: ANOVA of each trial", length(rv$int_prove) == 3L)
  prova("Trial Analysis: overview in Excel, CSV, TXT", {
    all(file.exists(c(output$ip_prosp_xlsx, output$ip_prosp_csv, output$ip_prosp_txt,
                      output$ip_dati_xlsx, output$ip_dati_csv, output$ip_dati_txt)))
  })
  session$setInputs(inttab_vars = c("Yield", "Height"), inttab_ord = "Yield",
                    inttab_tit = "Table", inttab_run = 1)
  session$setInputs(intmed_vars = c("Yield", "Height"), intmed_tit = "Means", intmed_run = 1)
  session$setInputs(intmedl_var = "Yield", intmedl_tit = "Means by loc", intmedl_run = 1)
  session$setInputs(intind_var = "Yield", intind_tit = "Indices", intind_run = 1)
  session$setInputs(intskt_vars = "Yield", intskt_tit = "SK", intskt_alpha = "0.05",
                    intskt_gen = geno, intskt_run = 1)
  for (id in c("inttab", "intmed", "intmedl", "intind", "intskt")) local({
    i <- id
    prova(sprintf("Trial Analysis, %s: report and TXT, Excel, CSV downloads", i), {
      testo <- output[[paste0(i, "_txt")]]
      fl <- c(output[[paste0(i, "_dl")]], output[[paste0(i, "_xlsx")]],
              output[[paste0(i, "_csv")]])
      nzchar(testo) && !grepl("-9999", testo, fixed = TRUE) && all(file.exists(fl)) &&
        all(grepl("\\.(txt|xlsx|csv)$", fl))
    })
  })

  # ---- analysis over several years (basic page) -----------------------------------
  session$setInputs(`pl1-upload` = caricati(c(f_csv, f_xlsx, f_txt)))
  prova("Several years: years proposed from the file names", {
    q <- as.character(output$`pl1-quadro`$html)
    all(vapply(anni, grepl, logical(1), x = q, fixed = TRUE))
  })
  session$setInputs(`pl1-col_gen` = "Genotype", `pl1-col_rep` = "Replicate",
                    `pl1-da_colonne` = FALSE,
                    `pl1-tratti` = c("Yield", "Height"), `pl1-anni` = "casuali",
                    `pl1-loc` = "casuali", `pl1-gruppi` = TRUE,
                    `pl1-soglia` = 0, `pl1-alfa` = "0.05", `pl1-cor_car` = TRUE)
  # the location is needed too: the three trials are three years of the same
  # location
  prova("Several years and locations: location assigned to the trials", {
    session$setInputs(`pl1-prove_tab_rows_selected` = 1:3, `pl1-set_anno` = "",
                      `pl1-set_loc` = "FI", `pl1-assegna` = 1)
    TRUE
  })
  session$setInputs(`pl1-esegui` = 1)
  prova("Several years: summary of the analysis",
        grepl("Environments: 3", output$`pl1-riepilogo`, fixed = TRUE))
  # the trait to show is chosen by the user after the analysis
  session$setInputs(`pl1-r_tratto` = "Yield", `pl1-r_tipo` = "rG")
  prova("Several years: result tables", {
    tb <- c("t_genotipi", "t_ambienti", "t_stat", "t_var", "t_corr", "t_coppie",
            "t_stab", "t_carat", "t_lungo")
    for (t in tb) output[[paste0("pl1-", t)]]
    TRUE
  })
  prova("Several years: plots", {
    for (g in c("g_var", "g_corr", "g_dendro", "g_biplot", "g_gxe", "g_box"))
      output[[paste0("pl1-", g)]]
    TRUE
  })
  prova("Several years: Excel, CSV, TXT downloads", {
    fl <- c(output$`pl1-dl_xlsx`, output$`pl1-dl_csv`, output$`pl1-dl_txt`)
    fogli <- openxlsx::getSheetNames(fl[1])
    all(file.exists(fl)) && "Combined BLUE BLUP" %in% fogli
  })
  session$setInputs(`pl1-dl_tab` = "Combined BLUE BLUP")
  prova("Several years: download of a single table in CSV",
        nrow(utils::read.csv(output$`pl1-dl_csv`, check.names = FALSE)) == G + 4)

  # ---- years and locations --------------------------------------------------------
  session$setInputs(`pl2-upload` = caricati(unlist(prove_b)))
  session$setInputs(`pl2-col_gen` = "Genotype", `pl2-col_rep` = "Replicate",
                    `pl2-disegno` = "RCBD", `pl2-da_colonne` = FALSE,
                    `pl2-tratti` = "Yield", `pl2-anni` = "casuali", `pl2-loc` = "casuali",
                    `pl2-gruppi` = TRUE, `pl2-soglia` = 0, `pl2-alfa` = "0.05",
                    `pl2-cor_car` = FALSE)
  # the locations are not in the files: they are assigned from the table
  for (i in seq_along(prove_b)) {
    loc <- sub("_.*$", "", basename(prove_b[[i]]))
    session$setInputs(`pl2-prove_tab_cell_edit` = list(row = i, col = 2L, value = loc))
  }
  prova("Years and locations: visual overview", {
    q <- as.character(output$`pl2-quadro`$html)
    grepl("pl-griglia", q, fixed = TRUE) && grepl("crossed", q, fixed = TRUE)
  })
  session$setInputs(`pl2-esegui` = 1)
  prova("Years and locations: crossed model", {
    grepl("Genotype:Year:Location", output$`pl2-riepilogo`, fixed = TRUE)
  })
  session$setInputs(`pl2-r_tratto` = "Yield", `pl2-r_livello` = "loc", `pl2-r_tipo` = "rG")
  prova("Years and locations: correlations between locations", !is.null(output$`pl2-t_corr`))
  session$setInputs(`pl2-r_livello` = "anni")
  prova("Years and locations: correlations between years and plots", {
    output$`pl2-g_corr`; output$`pl2-g_biplot`
    !is.null(output$`pl2-t_coppie`)
  })

  # ---- closing the file ---------------------------------------------------------
  session$setInputs(file_chiudi = 1, file_chiudi_ok = 1)
  prova("Closing the active file", is.null(rv$obj))
})

cat(sprintf("\n%s: %d checks, %d failed\n", NOME, length(esiti), errori))
if (errori) quit(status = 1)
