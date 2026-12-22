library(shiny)
library(DT)
library(dplyr)
library(tidyr)
library(ggplot2)
library(openxlsx)
library(agricolae)
library(pastecs)
library(bestNormalize)
library(car)
library(lme4)
library(emmeans)

options(shiny.maxRequestSize = 30 * 1024^2)

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

APP_NOME <- "CREASTAT"
# Version, author and license
APP_VERSIONE <- "1.0"
APP_ANNO     <- "2026"
APP_AUTORE   <- "Andrea Rigato"
APP_EMAIL    <- "andrea.rigato@crea.gov.it"

# Finds the program folder whether it was started with runApp() or source()
APP_DIR <- local({
  cand <- character(0)
  for (k in seq_len(sys.nframe())) {
    of <- tryCatch(sys.frame(k)$ofile, error = function(e) NULL)
    if (!is.null(of)) cand <- c(cand, dirname(normalizePath(of, "/", FALSE)))
  }
  cand <- c(cand, getwd(), file.path(getwd(), "Crea_stat_V2"))
  hit <- cand[file.exists(file.path(cand, "R", "dati_io.R"))]
  if (length(hit)) hit[1] else getwd()
})

for (modulo in c("lingua.R", "lingua_en.R", "dati_io.R", "dati_tabelle.R", "grafici.R",
                 "anova_factor.R", "elaborazione.R", "analisi_prove.R",
                 "analisi_pluriennale.R", "modulo_pluriennale.R", "rand_riapri.R",
                 "inserimento_dati.R"))
  source(file.path(APP_DIR, "R", modulo), local = environment())
rm(modulo)

lingua_carica(APP_DIR)

# --- the Alpha-Lattice generator ---------------------------------------------
rand_alpha <- new.env(parent = globalenv())
sys.source(file.path(APP_DIR, "rand", "Rand_AplhaLattice", "app.R"), envir = rand_alpha)

PAGES <- list(
  list(id = "home",   name = "Menu principale"),
  list(id = "files",  name = "FILES"),
  list(id = "sedit",  name = "Immissione e correzione dei dati"),
  list(id = "sort",   name = "Ordinamento dei casi su piu' chiavi"),
  list(id = "grafici", name = "Creazione grafici"),
  list(id = "factor", name = "ANOVA fattoriale e split-plot"),
  list(id = "prlist", name = "Listato del file dati"),
  list(id = "elab",   name = "ELABORAZIONE DATI STATISTICA",
       desc = "Singola prova e analisi su piu' anni e localita', anche con i blocchi incompleti del disegno alpha-lattice"),
  list(id = "rand",   name = "RANDOMIZZAZIONE",    desc = "Generatori RCBD e Alpha-Lattice, export Excel, CSV, TXT"),
  list(id = "inserimento", name = "INSERIMENTO DATI",
       desc = "Scheda Dati della prova: vuota da compilare, controllo dei dati inseriti, file completo"),
  list(id = "export", name = "SALVA / ESPORTA",    desc = "Excel, CSV, TXT"),
  # --- analysis across several trials ----------------------------------------
  list(id = "intprove", name = "PROVE DA ANALIZZARE",
       desc = "Scelta dei file, ruoli delle colonne e ANOVA di ogni prova"),
  list(id = "inttab",   name = "TABELLE",
       desc = "Tabella dei caratteri prova per prova, con d.m.s. e C.V."),
  list(id = "intmed",   name = "MEDIE",
       desc = "Medie pluri-localita' di piu' caratteri"),
  list(id = "intmedl",  name = "MEDIE PER LOCALITA'",
       desc = "Un carattere, varieta' per localita'"),
  list(id = "intind",   name = "INDICI",
       desc = "Indici percentuali sulla media di ogni campo"),
  list(id = "intskt",   name = "SCOTT-KNOTT",
       desc = "Raggruppamento delle medie in classi separate"))

CSS <- "
/* --- colours of the two themes -------------------------------------------
   All the colours of the page go through these variables: the theme button
   adds or removes the .tema-scuro class on the body. */
:root {
  --sfondo:#f4f5f7; --pannello:#ffffff; --pannello-2:#f7f9fb; --bordo:#d6dbe1;
  --testo:#222222; --testo-tenue:#667788; --barra:#1b3a5c; --barra-testo:#ffffff;
  --accento:#1b3a5c; --hover:#e8f0f8; --input:#ffffff; --input-bordo:#cccccc;
  --chip:#e3ecf6; --chip-testo:#1b3a5c; --cella-piena:#eef4fa; --link:#23527c;
}
body.tema-scuro {
  --sfondo:#15191e; --pannello:#1f252c; --pannello-2:#262d35; --bordo:#3a434d;
  --testo:#e6e9ec; --testo-tenue:#a9b4bf; --barra:#0d2238; --barra-testo:#e6e9ec;
  --accento:#8fb8e6; --hover:#2a3440; --input:#262d35; --input-bordo:#4a5561;
  --chip:#2d4460; --chip-testo:#dbe8f7; --cella-piena:#23303d; --link:#8fb8e6;
}
body { background:var(--sfondo); color:var(--testo); }
/* scroll bars and native browser controls in the theme colour */
body.tema-scuro { color-scheme:dark; }
a { color:var(--link); }
.msbar { background:var(--barra); color:var(--barra-testo); padding:10px 16px; margin-bottom:12px; }
.msbar h4 { margin:0; font-weight:600; letter-spacing:1px; line-height:30px; }
.msbar .btn { margin-left:6px; }
/* the two language buttons stick together, like a switch */
.msbar .csr-lingua { margin-left:6px; vertical-align:top; }
.msbar .csr-lingua .btn { margin-left:0; min-width:44px; font-weight:600; }
.menu-btn { width:100%; text-align:left; margin-bottom:8px; padding:12px 14px;
            border:1px solid var(--bordo); background:var(--pannello);
            color:var(--testo); border-radius:4px; white-space:normal; }
.menu-btn:hover, .menu-btn:focus { background:var(--hover); border-color:var(--accento);
                                   color:var(--testo); }
.menu-name { font-weight:600; }
.menu-desc { color:var(--testo-tenue); font-size:12px; }
.filebar { background:var(--pannello); border:1px solid var(--bordo); padding:8px 12px;
           margin-bottom:10px; font-family:Consolas,monospace; font-size:12px; }
pre.out { background:var(--pannello); color:var(--testo); border:1px solid var(--bordo);
          padding:10px; font-family:Consolas,monospace; font-size:12px; max-height:600px; }
.panel-box { background:var(--pannello); border:1px solid var(--bordo); padding:14px;
             margin-bottom:12px; }
.text-muted, .help-block { color:var(--testo-tenue); }

/* --- analysis across years: overview of the trials ---------------------- */
.pl-sorgenti { background:var(--pannello-2); border:1px solid var(--bordo);
               border-radius:4px; padding:10px; }
.pl-anni { display:flex; flex-wrap:wrap; gap:10px; }
.pl-anno { flex:0 0 200px; border:1px solid var(--bordo); border-top:4px solid var(--accento);
           border-radius:4px; background:var(--pannello-2); padding:8px 10px; }
.pl-anno.pl-manca { border-top-color:#c0392b; }
.pl-anno-tit { font-weight:700; font-size:17px; margin-bottom:6px; }
.pl-anno-piede { color:var(--testo-tenue); font-size:11px; margin-top:6px; }
.pl-chip { display:inline-block; background:var(--chip); color:var(--chip-testo);
           border-radius:12px; padding:2px 9px; margin:2px; font-size:12px; }
.pl-chip-n { opacity:.75; margin-left:6px; font-size:11px; }
table.pl-griglia { border-collapse:collapse; margin-bottom:6px; }
table.pl-griglia th, table.pl-griglia td { border:1px solid var(--bordo); padding:6px 9px;
                                           text-align:center; vertical-align:middle; }
table.pl-griglia th { background:var(--pannello-2); }
table.pl-griglia td.pl-vuota { color:var(--testo-tenue); }
table.pl-griglia td.pl-piena { background:var(--cella-piena); }
table.pl-griglia td.pl-tot { font-weight:700; }
table.pl-comuni { border-collapse:collapse; font-size:11px; }
table.pl-comuni th, table.pl-comuni td { border:1px solid var(--bordo); padding:3px 6px;
                                         text-align:center; }
table.pl-comuni th { background:var(--pannello-2); white-space:nowrap; }
table.pl-comuni td.pl-poche { color:#c0392b; font-weight:700; }

/* --- factorial ANOVA: what the design is for ---------------------------- */
.fa-uso { font-size:12px; margin-top:8px; padding:7px 9px; background:var(--pannello-2);
          border-left:3px solid var(--accento); }
details.fa-guida > summary { cursor:pointer; font-weight:600; }
details.fa-guida ul { margin:10px 0 8px 0; padding-left:20px; font-size:12px; }
table.fa-tabella { font-size:12px; margin-bottom:0; }
table.fa-tabella td:first-child { white-space:nowrap; text-align:right; }
table.fa-tabella td:nth-child(2) { white-space:nowrap; font-weight:600; }

/* --- license, copyright and author, at the bottom of the main menu ------- */
.licenza { font-size:12px; color:var(--testo-tenue); }
.licenza h4 { color:var(--testo); margin-top:0; }
.licenza p { margin-bottom:8px; }
.licenza .licenza-titolo { color:var(--testo); font-size:13px; }
pre.licenza-testo { font-family:Consolas,monospace; font-size:11px; white-space:pre-wrap;
                    background:var(--pannello-2); color:var(--testo-tenue);
                    border:1px solid var(--bordo); padding:10px; margin:10px 0 0 0; }

/* --- program closed with Exit: only the notice remains (CHIUSURA_JS) ---- */
body.csr-chiuso > *:not(.csr-chiuso-avviso) { display:none !important; }
.csr-chiuso-avviso { max-width:520px; margin:80px auto; padding:24px; text-align:center;
                     font-size:16px; background:var(--pannello); color:var(--testo);
                     border:1px solid var(--bordo); border-radius:6px; }

/* --- dark theme: Bootstrap, selectize and DataTables components --------- */
body.tema-scuro .form-control, body.tema-scuro input, body.tema-scuro select,
body.tema-scuro textarea, body.tema-scuro .selectize-input,
body.tema-scuro .selectize-input input, body.tema-scuro .input-group-addon {
  background:var(--input) !important; color:var(--testo) !important;
  border-color:var(--input-bordo) !important; }
body.tema-scuro .selectize-input.full { background:var(--input) !important; }
body.tema-scuro .selectize-dropdown, body.tema-scuro .selectize-dropdown-content,
body.tema-scuro .dropdown-menu { background:var(--pannello-2); color:var(--testo);
                                 border-color:var(--bordo); }
body.tema-scuro .selectize-dropdown .active, body.tema-scuro .dropdown-menu > li > a:hover {
  background:var(--hover); color:var(--testo); }
body.tema-scuro .selectize-control.single .selectize-input .item { background:transparent;
                                                                   color:var(--testo); }
body.tema-scuro .selectize-control.multi .selectize-input > div {
  background:var(--chip); color:var(--chip-testo); border-color:var(--bordo); }
body.tema-scuro select option { background:var(--input); color:var(--testo); }
/* shiny puts btn-default on all buttons: the colours apply only to those
   that do not have another Bootstrap colour */
body.tema-scuro .btn-default:not(.btn-primary):not(.btn-success):not(.btn-info):not(.btn-warning):not(.btn-danger) {
  background:var(--pannello-2); color:var(--testo); border-color:var(--input-bordo); }
body.tema-scuro .btn-default:not(.btn-primary):not(.btn-success):not(.btn-info):not(.btn-warning):not(.btn-danger):hover,
body.tema-scuro .btn-default:not(.btn-primary):not(.btn-success):not(.btn-info):not(.btn-warning):not(.btn-danger):focus {
  background:var(--hover); color:var(--testo); }
body.tema-scuro .well { background:var(--pannello-2); border-color:var(--bordo); }
body.tema-scuro hr { border-top-color:var(--bordo); }
body.tema-scuro pre, body.tema-scuro code { background:var(--pannello-2); color:var(--testo);
                                            border-color:var(--bordo); }
body.tema-scuro .nav-tabs { border-bottom-color:var(--bordo); }
body.tema-scuro .nav-tabs > li > a { color:var(--testo-tenue); }
body.tema-scuro .nav-tabs > li > a:hover { background:var(--hover); border-color:var(--bordo);
                                           color:var(--testo); }
body.tema-scuro .nav-tabs > li.active > a, body.tema-scuro .nav-tabs > li.active > a:hover,
body.tema-scuro .nav-tabs > li.active > a:focus {
  background:var(--pannello); color:var(--testo); border-color:var(--bordo);
  border-bottom-color:transparent; }
body.tema-scuro .table, body.tema-scuro table.dataTable { color:var(--testo);
                                                          background:var(--pannello); }
body.tema-scuro .table > thead > tr > th, body.tema-scuro .table > tbody > tr > td,
body.tema-scuro .table > tbody > tr > th, body.tema-scuro .table-bordered,
body.tema-scuro .table-bordered > thead > tr > th, body.tema-scuro .table-bordered > tbody > tr > td {
  border-color:var(--bordo); }
body.tema-scuro .table-striped > tbody > tr:nth-of-type(odd) { background:var(--pannello-2); }
body.tema-scuro table.dataTable tbody tr, body.tema-scuro table.dataTable tbody tr > * {
  background-color:var(--pannello) !important; color:var(--testo) !important;
  box-shadow:none !important; }
body.tema-scuro table.dataTable.stripe tbody tr.odd > *,
body.tema-scuro table.dataTable.display tbody tr.odd > * {
  background-color:var(--pannello-2) !important; }
body.tema-scuro table.dataTable.hover tbody tr:hover > *,
body.tema-scuro table.dataTable.display tbody tr:hover > * {
  background-color:var(--hover) !important; }
body.tema-scuro table.dataTable tbody tr.selected > * {
  background-color:#2f5d8a !important; color:#ffffff !important; }
body.tema-scuro table.dataTable thead th, body.tema-scuro table.dataTable tfoot th {
  color:var(--testo); border-color:var(--bordo) !important; background:var(--pannello); }
body.tema-scuro table.dataTable td, body.tema-scuro table.dataTable th {
  border-color:var(--bordo) !important; }
body.tema-scuro .dataTables_wrapper, body.tema-scuro .dataTables_wrapper .dataTables_info,
body.tema-scuro .dataTables_wrapper .dataTables_length,
body.tema-scuro .dataTables_wrapper .dataTables_filter,
body.tema-scuro .dataTables_wrapper .dataTables_paginate { color:var(--testo) !important; }
body.tema-scuro .dataTables_wrapper .dataTables_paginate .paginate_button,
body.tema-scuro .dataTables_wrapper .dt-paging .dt-paging-button {
  color:var(--testo) !important; background:transparent; }
body.tema-scuro .dataTables_wrapper .dataTables_paginate .paginate_button.current,
body.tema-scuro .dataTables_wrapper .dt-paging .dt-paging-button.current {
  background:var(--hover) !important; color:var(--testo) !important;
  border-color:var(--bordo) !important; }
body.tema-scuro .dataTables_wrapper .dataTables_paginate .paginate_button.disabled,
body.tema-scuro .dataTables_wrapper .dt-paging .dt-paging-button.disabled {
  color:var(--testo-tenue) !important; }
body.tema-scuro table.dataTable td input { background:var(--input); color:var(--testo); }
body.tema-scuro .modal-content { background:var(--pannello); color:var(--testo);
                                 border-color:var(--bordo); }
body.tema-scuro .modal-header, body.tema-scuro .modal-footer { border-color:var(--bordo); }
body.tema-scuro .close { color:var(--testo); opacity:.7; }
body.tema-scuro .shiny-notification { background:var(--pannello-2); color:var(--testo);
                                      border-color:var(--bordo); }
body.tema-scuro .shiny-notification-message { border-left-color:#5b9bd5; }
body.tema-scuro .shiny-notification-warning { background:#3d3320; color:#f4e3b5; }
body.tema-scuro .shiny-notification-error { background:#4a2323; color:#f6caca; }
body.tema-scuro .shiny-progress-notification .progress { background:var(--hover); }
body.tema-scuro .text-info { color:#8fc3ea; }
body.tema-scuro .text-warning { color:#e6c06e; }
body.tema-scuro .text-danger { color:#f08c84; }
body.tema-scuro .irs-line, body.tema-scuro .irs--shiny .irs-line { background:var(--hover); }
body.tema-scuro .shiny-output-error { color:#f08c84; }
body.tema-scuro .btn-file { color:var(--testo); }
body.tema-scuro .progress { background:var(--hover); }
body.tema-scuro img.shiny-image-output, body.tema-scuro .shiny-plot-output img { background:transparent; }

/* --- field book, the copy of the grid made for printing ------------------
   It is not visible on screen (it is outside the page) but it is really
   laid out, so the print button can measure it. It reproduces the field
   book: trial header, cells with the machine number at the top left, the
   name in the centre and the field number at the bottom right, replicate
   label under each block.
   The plot is a fixed number of characters wide: the grid is not stretched
   to fill the page, and the font size drops only if the columns would not
   fit in the width. All the measures are in em or ch, so everything scales
   together.
   The header appears on the first block of each page (class .reg-pagina,
   set by the print button when it decides how to distribute the blocks).
   The field book is always black on white, also with the dark theme. */
.registro { position:absolute; left:-20000px; top:0; width:900px;
            font-family:\"Courier New\",Courier,monospace; font-size:14px;
            color:#000; background:#fff; }
.registro .reg-blocco { width:fit-content; max-width:100%; }
.registro table { border-collapse:collapse; width:auto; table-layout:fixed;
                  margin:0; }
.registro td { width:13ch; border:1px solid #000; padding:.15em .4em;
               vertical-align:top; color:#000; background:#fff; }
.reg-testata { line-height:1.35; margin:0 0 .55em 0; }
.reg-tit  { text-align:center; letter-spacing:.12em; margin-bottom:.45em; }
.reg-cella { display:flex; flex-direction:column;
             justify-content:space-between; min-height:4em; }
.reg-mac  { text-align:left; }
.reg-nome { text-align:center; flex:1 1 auto; display:flex;
            word-break:break-word; }
.reg-cam  { text-align:right; }
.reg-rip  { text-align:center; letter-spacing:.25em; padding:.35em 0;
            border-top:1px solid #000; border-bottom:1px solid #000;
            margin:0 0 .8em 0; }
.registro .reg-testata { display:none; }
.registro .reg-pagina > .reg-testata { display:block; }

/* --- printing -----------------------------------------------------------
   When printing, only the part marked with .in-stampa goes on paper: the
   rest of the page (menu, buttons, bars) disappears. The class is set and
   removed by the print button, so the same mechanism works for the results
   tables, for the reports and for the field grid.
   On paper the print is always black on white, whatever the theme. */
@media print {
  body * { visibility:hidden; }
  body, body.tema-scuro { background:#fff !important; }
  .in-stampa, .in-stampa * { visibility:visible; }
  .in-stampa { position:absolute; left:0; top:0; width:100%;
               transform-origin:top left; }
  body.tema-scuro .in-stampa, body.tema-scuro .in-stampa * {
    color:#000 !important; background-color:#fff !important;
    border-color:#999 !important; box-shadow:none !important; }
  .in-stampa pre.out { max-height:none; border:none; padding:0;
                       white-space:pre; overflow:visible; }
  .in-stampa .dataTables_wrapper .dataTables_info,
  .in-stampa .dataTables_wrapper .dataTables_paginate,
  .in-stampa .dataTables_wrapper .dataTables_length,
  .in-stampa .dataTables_wrapper .dataTables_filter { display:none; }
  .in-stampa table { page-break-inside:auto; }
  .in-stampa tr    { page-break-inside:avoid; page-break-after:auto; }
  /* the field book goes back to the top of the page; each block marked
     .reg-pagina starts a new page */
  .registro.in-stampa { left:0; }
  .registro .reg-pagina { page-break-before:always; }
  .registro .reg-blocco:first-child { page-break-before:auto; }
}
.titolo-prova { text-align:center; font-weight:700; font-size:18px;
                margin:0 0 10px 0; letter-spacing:1px; }
"

# Print script. Marks the chosen element, sets the paper format and opens the
# browser's print dialog; when printing is done it puts everything back.

STAMPA_JS <- "
window.csrStampa = function(sel, formato, orientamento, adatta) {
  var el = document.querySelector(sel);
  if (!el) { alert(CSR_TESTI.niente); return; }
  var vecchio = document.getElementById('csr-formato');
  if (vecchio) vecchio.remove();
  var st = document.createElement('style');
  st.id = 'csr-formato';
  var css = '@page { size: ' + formato + ' ' + orientamento + '; margin: 10mm; }';
  if (adatta) {
    var mm = { A4: [210, 297], A3: [297, 420], Letter: [216, 279] }[formato] || [210, 297];
    var largMM = (orientamento === 'landscape' ? mm[1] : mm[0]) - 20;
    var largPX = largMM / 25.4 * 96;
    var largEl = el.scrollWidth || el.getBoundingClientRect().width;
    var k = largEl > 0 ? largPX / largEl : 1;
    if (k > 1) k = 1;
    if (k < 0.45) k = 0.45;   /* below this threshold it can no longer be read */
    css += ' @media print { .in-stampa { transform: scale(' + k.toFixed(3) + '); ' +
           'width: ' + (100 / k).toFixed(2) + '%; } }';
  }
  st.appendChild(document.createTextNode(css));
  document.head.appendChild(st);
  el.classList.add('in-stampa');
  var pulisci = function () {
    el.classList.remove('in-stampa');
    var s = document.getElementById('csr-formato'); if (s) s.remove();
    window.removeEventListener('afterprint', pulisci);
  };
  window.addEventListener('afterprint', pulisci);
  window.print();
  setTimeout(pulisci, 3000);
};

/* Printing of the field book. The criterion is that of the field books
   typed by the dot-matrix printer: the plot has a fixed width in characters
   and the text stays large. Therefore
     - the grid is not stretched from one margin of the page to the other;
     - the font size drops only if the columns, at their natural width,
       would not fit in the width;
     - in height it does not shrink: pages are added, distributing the
       replicates in equal parts, and the smallest number of pages that
       keeps the text at a size still comfortable to read is chosen.
   Each page carries its header and its page number. */
window.csrStampaCampo = function(sel, formato, orientamento) {
  var el = document.querySelector(sel);
  if (!el || !el.querySelector('.reg-blocco')) {
    alert(CSR_TESTI.prima_schema);
    return;
  }
  var vecchio = document.getElementById('csr-formato');
  if (vecchio) vecchio.remove();
  if (!formato) formato = 'A4';
  if (!orientamento) orientamento = 'portrait';
  var mm = { A4: [210, 297], A3: [297, 420], Letter: [216, 279] }[formato] || [210, 297];
  var oriz = (orientamento === 'landscape');
  var largPX = ((oriz ? mm[1] : mm[0]) - 20) / 25.4 * 96;
  /* two millimetres of reserve in height: the rounding of the browser or of
     the printer is enough to make the last row slip onto an extra, empty
     page */
  var altPX  = ((oriz ? mm[0] : mm[1]) - 22) / 25.4 * 96;
  var base = 14, comodo = 10, minimo = 6;
  var blocchi = el.querySelectorAll('.reg-blocco'), nb = blocchi.length, i;

  /* distributes the blocks `quanti` per page and returns the height taken
     by the fullest page */
  var impagina = function (quanti) {
    for (var k = 0; k < nb; k++)
      blocchi[k].classList.toggle('reg-pagina', k % quanti === 0);
    var alto = 0;
    for (var a = 0; a < nb; a += quanti) {
      var b = Math.min(a + quanti, nb) - 1;
      alto = Math.max(alto, blocchi[b].getBoundingClientRect().bottom -
                            blocchi[a].getBoundingClientRect().top);
    }
    return alto;
  };

  /* Natural width of the grid, measured with plenty of room: the container
     is widened enormously for an instant, otherwise the block stops at the
     edge of the page and the columns would come out squeezed. */
  el.style.width = '20000px';
  el.style.fontSize = base + 'px';
  impagina(nb);
  var largNat = el.querySelector('.reg-blocco table').getBoundingClientRect().width;
  el.style.width = Math.floor(largPX) + 'px';
  /* the maximum size is the one at which the columns fit in the width */
  var massimo = largNat > largPX
    ? Math.floor(base * largPX / largNat * 2) / 2 : base;
  if (massimo < minimo) massimo = minimo;

  /* The smallest number of pages that keeps the size above the comfort
     threshold; if the width alone already forces going below that
     threshold, the threshold becomes the maximum size and the gain is in
     filling rather than in size. */
  var soglia = Math.min(comodo, massimo), scelta = null, corpo;
  for (var n = 1; n <= nb && !scelta; n++) {
    var quanti = Math.ceil(nb / n);
    for (corpo = massimo; corpo >= soglia; corpo -= 0.5) {
      el.style.fontSize = corpo + 'px';
      if (impagina(quanti) <= altPX) { scelta = { quanti: quanti, corpo: corpo }; break; }
    }
  }
  if (!scelta) {                 /* huge layout: one replicate per page */
    for (corpo = massimo; corpo > minimo; corpo -= 0.5) {
      el.style.fontSize = corpo + 'px';
      if (impagina(1) <= altPX) break;
    }
    scelta = { quanti: 1, corpo: corpo };
  }
  el.style.fontSize = scelta.corpo + 'px';
  impagina(scelta.quanti);
  var npag = Math.ceil(nb / scelta.quanti), pag = 0;
  for (i = 0; i < nb; i++) {
    if (!blocchi[i].classList.contains('reg-pagina')) continue;
    pag += 1;
    var s = blocchi[i].querySelector('.reg-pag');
    if (s) s.textContent = CSR_TESTI.pag + pag + CSR_TESTI.su + npag;
  }
  var st = document.createElement('style');
  st.id = 'csr-formato';
  st.appendChild(document.createTextNode(
    '@page { size: ' + formato + ' ' + orientamento + '; margin: 10mm; }'));
  document.head.appendChild(st);
  el.classList.add('in-stampa');
  var pulisci = function () {
    el.classList.remove('in-stampa');
    el.style.width = ''; el.style.fontSize = '';
    var s = document.getElementById('csr-formato'); if (s) s.remove();
    window.removeEventListener('afterprint', pulisci);
  };
  window.addEventListener('afterprint', pulisci);
  window.print();
  setTimeout(pulisci, 3000);
};
"

# Theme button.
TEMA_JS <- "
(function () {
  var CHIAVE = 'creastat_tema';
  var leggi = function () {
    try { return window.localStorage.getItem(CHIAVE) === 'scuro'; } catch (e) { return false; }
  };
  var scrivi = function (scuro) {
    try { window.localStorage.setItem(CHIAVE, scuro ? 'scuro' : 'chiaro'); } catch (e) {}
  };
  var etichetta = function (scuro) {
    var b = document.getElementById('tema_btn');
    if (!b) return;
    b.innerHTML = scuro ? CSR_TESTI.tema_chiaro : CSR_TESTI.tema_scuro;
    b.setAttribute('aria-pressed', scuro ? 'true' : 'false');
  };
  var avvisa = function (scuro) {
    if (window.Shiny && Shiny.setInputValue)
      Shiny.setInputValue('tema_scuro', scuro, { priority: 'event' });
  };
  window.csrApplicaTema = function (scuro) {
    document.body.classList.toggle('tema-scuro', !!scuro);
    etichetta(!!scuro);
    avvisa(!!scuro);
  };
  window.csrCambiaTema = function () {
    var scuro = !document.body.classList.contains('tema-scuro');
    scrivi(scuro);
    window.csrApplicaTema(scuro);
  };
  document.addEventListener('DOMContentLoaded', function () {
    document.body.classList.toggle('tema-scuro', leggi());
    etichetta(leggi());
    if (window.jQuery)
      jQuery(document).on('shiny:connected', function () {
        avvisa(document.body.classList.contains('tema-scuro'));
      });
  });
})();
"

# Close Button
CHIUSURA_JS <- "
(function () {
  var incorporato = (navigator.userAgent || '').indexOf('Electron/') >= 0;
  try { if (window.top !== window.self) incorporato = true; } catch (e) { incorporato = true; }
  var collegato = false, libero = false, posta = 0;
  window.addEventListener('beforeunload', function (ev) {
    if (incorporato || libero || !collegato || Date.now() - posta < 2000) return undefined;
    ev.preventDefault();
    ev.returnValue = '';
    return '';
  });
  document.addEventListener('click', function (ev) {
    var a = ev.target && ev.target.closest ? ev.target.closest('a[href^=mailto]') : null;
    if (a) posta = Date.now();
  }, true);
  document.addEventListener('DOMContentLoaded', function () {
    if (!window.jQuery) return;
    jQuery(document).on('shiny:connected', function () { collegato = true; });
    jQuery(document).on('shiny:disconnected', function () { collegato = false; });
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return;
    /* Shiny wants handlers with exactly one argument, even if unused */
    Shiny.addCustomMessageHandler('csr_senza_avviso', function (x) { libero = true; });
    /* Exit: the program has stopped, the page says so and tries to close
       itself (the browser allows it only for tabs opened on purpose) */
    Shiny.addCustomMessageHandler('csr_chiuso', function (testo) {
      libero = true;
      var d = document.createElement('div');
      d.className = 'csr-chiuso-avviso';
      d.textContent = testo;
      document.body.appendChild(d);
      document.body.classList.add('csr-chiuso');
      window.close();
    });
  });
})();
"

#' Colours of the ggplot charts for the dark theme (nothing changes with the light one).
tema_ggplot <- function(scuro) {
  if (!isTRUE(scuro)) return(ggplot2::theme())
  ggplot2::theme(
    plot.background  = ggplot2::element_rect(fill = "#1f252c", colour = NA),
    panel.background = ggplot2::element_rect(fill = "#1f252c", colour = NA),
    panel.grid       = ggplot2::element_line(colour = "#3a434d"),
    text             = ggplot2::element_text(colour = "#e6e9ec"),
    axis.text        = ggplot2::element_text(colour = "#e6e9ec"),
    plot.title       = ggplot2::element_text(colour = "#e6e9ec"))
}

#' Print button plus the choice of the paper format.
#'
#' @param id prefix of the controls (creates <id>_formato and <id>_orient)
#' @param selettore CSS selector of what is to be printed
#' @param adatta whether to shrink the content to make it fit the width
#' @param campo whether to print with the field book layout
bottone_stampa <- function(id, selettore, etichetta = tr("Stampa"),
                           adatta = TRUE, orizzontale = FALSE, campo = FALSE) {
  chiamata <- if (campo)
    sprintf("csrStampaCampo('%s', $('#%s_formato').val(), $('#%s_orient').val())",
            selettore, id, id)
  else
    sprintf("csrStampa('%s', $('#%s_formato').val(), $('#%s_orient').val(), %s)",
            selettore, id, id, if (adatta) "true" else "false")
  tagList(
    div(style = "display:inline-block; margin-right:8px; vertical-align:bottom",
        selectInput(paste0(id, "_formato"), tr("Foglio", "carta"),
                    c("A4" = "A4", "A3" = "A3", "Letter" = "Letter"), width = "90px")),
    div(style = "display:inline-block; margin-right:8px; vertical-align:bottom",
        selectInput(paste0(id, "_orient"), tr("Verso"),
                    tr_nomi(c("orizzontale" = "landscape", "verticale" = "portrait")),
                    selected = if (orizzontale) "landscape" else "portrait",
                    width = "120px")),
    div(style = "display:inline-block; vertical-align:bottom; margin-bottom:15px",
        tags$button(type = "button", class = "btn btn-default", onclick = chiamata,
                    tags$span(class = "glyphicon glyphicon-print"), " ", etichetta)))
}

# ===========================================================================
#  The field grid on the Excel sheet
# ===========================================================================

XL_LARG <- 18     
XL_COL  <- 18.5   
XL_ALT  <- 54     

xl_cella_campo <- function(macchina, nome, campo, larg = XL_LARG) {
  nome <- substr(trimws(as.character(nome), whitespace = "[\\h\\v]"), 1, larg)
  campo <- as.character(campo)
  spazi <- function(n) if (n > 0) strrep(" ", n) else ""
  paste0(as.character(macchina), "\n",
         spazi((larg - nchar(nome)) %/% 2), nome, "\n",
         spazi(larg - nchar(campo)), campo)
}

#' Writes the field grid on a new sheet of the workbook.
#'
#' @param celle matrix of ready-made strings (see xl_cella_campo)
#' @param testata header lines of the trial, written above the grid
#' @param separatori indices of the rows of `celle` that carry the replicate
#'   label instead of the plots
xl_griglia <- function(wb, foglio, celle, testata = character(0),
                       separatori = integer(0), larg = XL_COL) {
  openxlsx::modifyBaseFont(wb, fontSize = 10, fontName = "Courier New")
  openxlsx::addWorksheet(wb, foglio, gridLines = FALSE)
  nc <- ncol(celle)
  if (length(testata)) {
    openxlsx::writeData(wb, foglio, matrix(testata, ncol = 1),
                        startRow = 1, startCol = 1, colNames = FALSE)
    openxlsx::addStyle(wb, foglio, openxlsx::createStyle(
      fontName = "Courier New", fontSize = 11, textDecoration = "bold"),
      rows = seq_along(testata), cols = 1, gridExpand = TRUE)
  }
  st_cella <- openxlsx::createStyle(
    fontName = "Courier New", fontSize = 10, halign = "left",
    valign = "center", wrapText = TRUE, borderStyle = "medium",
    border = "TopBottomLeftRight")
  st_rip <- openxlsx::createStyle(
    fontName = "Courier New", fontSize = 11, textDecoration = "bold",
    halign = "center", valign = "center", borderStyle = "medium",
    border = "TopBottomLeftRight", fgFill = "#D9D9D9")
  r0 <- length(testata) + 2L
  for (i in seq_len(nrow(celle))) {
    r <- r0 + i - 1L
    if (i %in% separatori) {
      openxlsx::writeData(wb, foglio, celle[i, 1], startRow = r, startCol = 1,
                          colNames = FALSE)
      if (nc > 1) openxlsx::mergeCells(wb, foglio, cols = seq_len(nc), rows = r)
      openxlsx::addStyle(wb, foglio, st_rip, rows = r, cols = seq_len(nc),
                         gridExpand = TRUE)
      openxlsx::setRowHeights(wb, foglio, rows = r, heights = 24)
    } else {
      openxlsx::writeData(wb, foglio, matrix(celle[i, ], nrow = 1),
                          startRow = r, startCol = 1, colNames = FALSE)
      openxlsx::addStyle(wb, foglio, st_cella, rows = r, cols = seq_len(nc),
                         gridExpand = TRUE)
      openxlsx::setRowHeights(wb, foglio, rows = r, heights = XL_ALT)
    }
  }
  openxlsx::setColWidths(wb, foglio, cols = seq_len(nc), widths = larg)
  invisible(wb)
}

xl_matrice <- function(wb, m, titolo = "", foglio = tr("Matrice Dati")) {
  openxlsx::addWorksheet(wb, foglio)
  riga <- 1L
  if (nzchar(trimws(titolo %||% ""))) {
    openxlsx::writeData(wb, foglio, trimws(titolo), startRow = 1, startCol = 1)
    openxlsx::addStyle(wb, foglio, openxlsx::createStyle(
      fontName = "Courier New", fontSize = 11, textDecoration = "bold"),
      rows = 1, cols = 1)
    riga <- 3L
  }
  openxlsx::writeData(wb, foglio, m, startRow = riga)
  openxlsx::addStyle(wb, foglio, openxlsx::createStyle(
    border = "TopBottomLeftRight", borderStyle = "thin", borderColour = "#000000"),
    rows = riga + 0:nrow(m), cols = seq_along(m), gridExpand = TRUE)
  larg <- vapply(seq_along(m), function(j) {
    v <- as.character(m[[j]]); v <- v[!is.na(v)]
    as.numeric(max(nchar(names(m)[j]), nchar(v), 0L)) + 2
  }, numeric(1))
  openxlsx::setColWidths(wb, foglio, cols = seq_along(m), widths = larg)
  invisible(wb)
}

# ===========================================================================
#  RCBD randomization
# ===========================================================================

numeri_macchina <- function(altezza, larghezza, dal_basso = FALSE) {
  macchina <- matrix(0L, altezza, larghezza)
  v <- 1L
  for (cc in seq_len(larghezza)) {
    righe <- if (dal_basso || cc %% 2L == 1L) rev(seq_len(altezza))
             else seq_len(altezza)
    for (r in righe) { macchina[r, cc] <- v; v <- v + 1L }
  }
  macchina
}

rc_numeri <- function(altezza, larghezza, numero_iniziale = 1L,
                      macchina_dal_basso = FALSE) {
  campo <- matrix(0L, altezza, larghezza)
  h <- as.integer(numero_iniziale)
  for (r in rev(seq_len(altezza))) {
    cols <- if ((altezza - r) %% 2L == 0L) seq_len(larghezza)
    else rev(seq_len(larghezza))
    for (cc in cols) { campo[r, cc] <- h; h <- h + 1L }
  }
  list(campo = campo,
       macchina = numeri_macchina(altezza, larghezza, macchina_dal_basso))
}

casella_macchina <- function(id) {
  div(class = "panel-box",
      checkboxInput(id, strong(tr("Inverti posizione numeri macchina")), FALSE),
      helpText(tr("Senza spunta ogni colonna parte dal basso: arrivati in cima a una colonna, la numerazione riprende dalla prima parcella in basso della colonna successiva. "),
               tr("Con la spunta i numeri di macchina vanno a serpentina: la prima colonna dal basso verso l'alto, la seconda dall'alto verso il basso, e cosi' via. "),
               tr("I numeri di campo non cambiano. La scelta vale anche per uno schema gia' generato: griglia, stampa ed esportazioni si aggiornano da soli.")))
}

casella_dal_basso <- function(spuntata) !isTRUE(spuntata)

rc_ordine_celle <- function(altezza, larghezza) {
  righe <- rev(seq_len(altezza))
  do.call(rbind, lapply(seq_along(righe), function(i)
    cbind(riga = righe[i],
          colonna = if ((i - 1L) %% 2L == 0L) seq_len(larghezza) else rev(seq_len(larghezza)))))
}

rc_sezioni <- function(n_nomi, altezza, larghezza, sezioni, ripetizioni = sezioni) {
  pos <- matrix(NA_integer_, altezza, larghezza)
  celle <- rc_ordine_celle(altezza, larghezza)
  n <- min(nrow(celle), n_nomi * max(1L, as.integer(ripetizioni)))
  sezioni <- max(1L, as.integer(sezioni))
  per_sezione <- max(1L, n %/% sezioni)
  da <- 1L
  for (s in seq_len(sezioni)) {
    if (da > n) break
    a <- if (s == sezioni) n else min(da + per_sezione - 1L, n)
    m <- a - da + 1L
    mescolati <- unlist(lapply(seq_len(ceiling(m / n_nomi)),
                               function(i) sample.int(n_nomi)))
    pos[celle[da:a, , drop = FALSE]] <- mescolati[seq_len(m)]
    da <- a + 1L
  }
  pos
}

rc_sequenziale <- function(n_nomi, altezza, larghezza, ripetizioni) {
  pos <- matrix(NA_integer_, altezza, larghezza)
  completo <- rep(seq_len(n_nomi), times = ripetizioni)
  k <- 0L
  for (r in seq_len(altezza)) for (cc in seq_len(larghezza)) {
    k <- k + 1L
    if (k <= length(completo)) pos[r, cc] <- completo[k]
  }
  pos
}

rc_punteggio <- function(n_nomi, altezza, larghezza, ripetizioni) {
  pos <- matrix(NA_integer_, altezza, larghezza)
  y <- row(pos) - 1L; x <- col(pos) - 1L      
  d_min <- sqrt(larghezza * altezza) / (ripetizioni + 1)
  completo <- rep(seq_len(n_nomi), times = ripetizioni)
  completo <- utils::head(completo, altezza * larghezza)
  occ <- vector("list", n_nomi)
  for (g in completo) {
    n <- if (is.null(occ[[g]])) 0L else nrow(occ[[g]])
    if (n == 0L) {
      s <- (altezza - y) * 100 + (larghezza - x) * 100
    } else {
      p <- (n + 1L) / (ripetizioni + 1)
      s <- -sqrt((y - altezza * (1 - p))^2 + (x - larghezza * p)^2) * 100
      for (i in seq_len(n))
        s <- s - pmax(0, d_min - sqrt((x - occ[[g]][i, 2])^2 +
                                        (y - occ[[g]][i, 1])^2)) * 200
    }
    s <- s + stats::runif(length(s)) * 10
    s[!is.na(pos)] <- -Inf
    if (!any(is.finite(s))) next
    cand <- which(is.finite(s) & abs(s - max(s)) < 0.001)
    k <- if (length(cand) == 1L) cand else sample(cand, 1L)
    pos[k] <- g
    occ[[g]] <- rbind(occ[[g]], c(y[k], x[k]))
  }
  pos
}

rc_schema <- function(schema, n_nomi, ripetizioni, campo, numero_iniziale = 1L) {
  pos <- matrix(NA_integer_, nrow(campo), ncol(campo))
  dove <- stats::setNames(seq_along(campo), as.character(as.vector(campo)))
  k <- 0L; fuori <- 0L
  for (g in seq_len(n_nomi)) for (r in seq_len(ripetizioni)) {
    k <- k + 1L
    if (k > length(schema)) next
    j <- dove[as.character(schema[k] + numero_iniziale - 1L)]
    if (is.na(j)) { fuori <- fuori + 1L; next }
    pos[j] <- g
  }
  attr(pos, "fuori") <- fuori
  pos
}

rc_banda <- function(campo, trattamenti, ripetizioni, numero_iniziale = 1L) {
  b <- ((campo - numero_iniziale) %/% trattamenti) + 1L
  pmin(pmax(b, 1L), ripetizioni)
}

rc_occorrenze <- function(pos, campo = NULL) {
  occ <- matrix(NA_integer_, nrow(pos), ncol(pos))
  if (is.null(campo)) {
    rb <- nrow(pos) - row(pos) + 1L
    campo <- (rb - 1L) * ncol(pos) +
      ifelse(rb %% 2L == 1L, col(pos), ncol(pos) - col(pos) + 1L)
  }
  for (g in sort(unique(as.vector(pos)))) {
    k <- which(pos == g)
    occ[k[order(campo[k])]] <- seq_along(k)
  }
  occ
}

rc_bande <- function(rip) {
  if (!nrow(rip)) return(NULL)
  per_riga <- apply(rip, 1, function(v) {
    u <- unique(v[!is.na(v)])
    if (length(u) == 1L) u else NA_integer_
  })
  if (anyNA(per_riga)) NULL else as.integer(per_riga)
}

rc_costruisci <- function(nomi, larghezza, ripetizioni, trattamenti,
                          numero_iniziale = 1L, metodo = "sezioni",
                          sezioni = NULL, schema = NULL,
                          macchina_dal_basso = FALSE) {
  length(nomi) <- trattamenti
  senza <- which(is.na(nomi) | !nzchar(trimws(nomi)))
  if (length(senza)) nomi[senza] <- sprintf("(%d)", senza)
  altezza <- ceiling((ripetizioni * trattamenti) / larghezza)
  num <- rc_numeri(altezza, larghezza, numero_iniziale, macchina_dal_basso)
  pos <- if (!is.null(schema))
    rc_schema(schema, trattamenti, ripetizioni, num$campo, numero_iniziale)
  else switch(metodo,
              punteggio   = rc_punteggio(trattamenti, altezza, larghezza, ripetizioni),
              sequenziale = rc_sequenziale(trattamenti, altezza, larghezza, ripetizioni),
              rc_sezioni(trattamenti, altezza, larghezza,
                         if (is.null(sezioni) || sezioni < 1L) ripetizioni else sezioni,
                         ripetizioni))
  k <- which(!is.na(pos))
  rip <- matrix(NA_integer_, altezza, larghezza)
  rip[k] <- rc_banda(num$campo[k], trattamenti, ripetizioni, numero_iniziale)
  nome <- matrix(NA_character_, altezza, larghezza)
  nome[k] <- nomi[pos[k]]
  list(nome = nome, posizione = pos, rip = rip, occorrenza = rc_occorrenze(pos, num$campo),
       campo = num$campo, macchina = num$macchina, bande = rc_bande(rip),
       nomi = nomi, larghezza = larghezza, altezza = altezza,
       ripetizioni = ripetizioni, trattamenti = trattamenti,
       numeroIniziale = numero_iniziale, metodo = metodo,
       sezioni = sezioni, fuori = attr(pos, "fuori") %||% 0L,
       macchinaDalBasso = isTRUE(macchina_dal_basso), ora = Sys.time())
}

registro_testata <- function(prova, genotipi, base, rip, tratt, codice, anno = NULL) {
  vuoto <- function(x) !nzchar(trimws(as.character(x %||% "")))
  righe <- c(paste0(tr("PROVA:  "), prova),
             paste0(tr("        FILE GENOTIPI= "), genotipi),
             sprintf(tr("BASE SCHEMA SPERIMENTALE: %s  RIPETIZIONI: %s  TRATTAMENTI: %s"),
                     base, rip, tratt),
             paste0(tr("CODICE PROVA: "), codice))
  if (vuoto(genotipi)) righe <- righe[-2]
  if (vuoto(codice))   righe <- righe[-length(righe)]
  if (!vuoto(anno)) righe <- c(righe, paste0(tr("ANNO VALUTAZIONE: "), trimws(anno)))
  righe
}

page_by_id <- function(id) PAGES[[which(vapply(PAGES, `[[`, character(1), "id") == id)]]
menu_group <- function(...) lapply(c(...), page_by_id)
page_header <- function(id) {
  p <- page_by_id(id)
  tagList(h4(tr(p$name)),
          if (!is.null(p$desc)) tags$p(class = "text-muted", tr(p$desc)), hr())
}
show_when <- function(id) sprintf("output.page == '%s'", id)

menu_bottoni <- function(...)
  lapply(menu_group(...), function(p)
    actionButton(paste0("go_", p$id), class = "menu-btn",
                 label = HTML(paste0(
                   "<span class='menu-name'>", tr(p$name), "</span>",
                   if (!is.null(p$desc)) paste0("<div class='menu-desc'>", tr(p$desc), "</div>")))))

licenza_ui <- function() {
  f <- file.path(APP_DIR, "LICENSE")
  testo <- if (file.exists(f)) paste(readLines(f, warn = FALSE), collapse = "\n") else
    paste0("MIT License\n\nCopyright (c) ", APP_ANNO, " ", APP_AUTORE, " <", APP_EMAIL, ">")
  posta <- tags$a(href = paste0("mailto:", APP_EMAIL), APP_EMAIL, .noWS = "outside")
  # for the citation: "Rigato Andrea"
  citato <- paste0(sub(".* ", "", APP_AUTORE), " ", substr(APP_AUTORE, 1, 1), ".")
  pacchetti <- paste("shiny, DT, dplyr, tidyr, ggplot2, openxlsx, readxl, agricolae, pastecs,",
                     "bestNormalize, car, lme4, emmeans")
  div(class = "panel-box licenza",
      h4(tr("Licenza, copyright e diritti d'autore")),
      p(tags$b(class = "licenza-titolo", sprintf(tr("CreaStat, versione %s"), APP_VERSIONE)), br(),
        paste("Copyright", intToUtf8(169L), APP_ANNO, APP_AUTORE), br(),
        tr("Autore: "), paste0(APP_AUTORE, " ("), posta, ")"),
      p(tr("CreaStat e' software libero e open source, distribuito con la licenza MIT: chiunque puo', "),
        tr("gratuitamente, usarlo, copiarlo, modificarlo, unirlo ad altri programmi, pubblicarlo, "),
        tr("distribuirlo, concederlo in sublicenza e venderlo, purche' la nota di copyright e il testo "),
        tr("della licenza restino in tutte le copie e in ogni parte sostanziale del programma, comprese "),
        tr("le versioni modificate e i fork.")),
      p(tr("La licenza concede dei permessi ma non trasferisce il diritto d'autore, che resta all'autore "),
        tr("insieme al diritto di esserne riconosciuto tale. Il programma e' fornito \"cosi' com'e'\", "),
        tr("senza garanzie di alcun tipo: l'autore non risponde di danni derivanti dal suo uso. "),
        tr("Questa e' una sintesi: vale il testo originale della licenza, qui sotto.")),
      p(tr("Componenti di terze parti: CreaStat e' scritto in R e usa i pacchetti "),
        tags$span(pacchetti, .noWS = "outside"),
        tr(". R e i pacchetti hanno ognuno la propria licenza (GNU GPL o MIT), non fanno parte del "),
        tr("programma e si installano a parte, da CRAN.")),
      p(tr("Se usi CreaStat per analisi pubblicate, per favore citalo: "),
        tags$i(sprintf(tr("%s (%s). CreaStat: gestione e analisi statistica delle prove varietali. Versione %s."),
                       citato, APP_ANNO, APP_VERSIONE))),
      tags$pre(class = "licenza-testo", testo))
}

bottoni_export <- function(prefisso, testo = "") {
  lab <- function(f) if (nzchar(testo)) paste(testo, f) else f
  div(style = "display:inline-block",
      downloadButton(paste0(prefisso, "_xlsx"), lab("Excel"), class = "btn-sm btn-success"),
      downloadButton(paste0(prefisso, "_csv"),  lab("CSV"),   class = "btn-sm btn-primary"),
      downloadButton(paste0(prefisso, "_txt"),  lab("TXT"),   class = "btn-sm btn-info"))
}

int_pagina <- function(id, singolo, extra = NULL) {
  conditionalPanel(show_when(id),
                   page_header(id),
                   div(class = "panel-box",
                       verbatimTextOutput(paste0(id, "_stato")),
                       fluidRow(
                         column(7, if (singolo)
                           selectInput(paste0(id, "_var"), tr("Carattere"), choices = character(0))
                           else
                             selectInput(paste0(id, "_vars"),
                                         tr("Caratteri, nell'ordine in cui vanno incolonnati"),
                                         choices = character(0), multiple = TRUE)),
                         column(5, textInput(paste0(id, "_tit"), tr("Intestazione del tabulato"), ""))),
                       extra,
                       actionButton(paste0(id, "_run"), tr("Genera il tabulato"), class = "btn-success"),
                       br(), br(),
                       p(strong(tr("Scarica il tabulato: ")),
                         downloadButton(paste0(id, "_dl"), tr("Tabulato di testo (TXT)"),
                                        class = "btn-sm btn-info"),
                         downloadButton(paste0(id, "_xlsx"), tr("Tabella Excel"), class = "btn-sm btn-success"),
                         downloadButton(paste0(id, "_csv"),  tr("Tabella CSV"), class = "btn-sm btn-primary")),
                       hr(),
                       bottone_stampa(paste0(id, "_st"), paste0("#", id, "_stampa"),
                                      tr("Stampa il tabulato"), orizzontale = TRUE)),
                   div(class = "panel-box", id = paste0(id, "_stampa"),
                       tags$pre(class = "out", style = "max-height:700px",
                                textOutput(paste0(id, "_txt")))))
}

# ===========================================================================
#  UI
# ===========================================================================
# The interface is built each time the page is opened, in the active
# language: when the language changes, the page reloads and is rebuilt.
ui_crea <- function() fluidPage(
  title = APP_NOME,
  tags$head(tags$style(HTML(CSS)), tags$script(HTML(testi_js())),
            tags$script(HTML(STAMPA_JS)), tags$script(HTML(TEMA_JS)),
            tags$script(HTML(CHIUSURA_JS))),
  div(class = "msbar",
      fluidRow(
        column(6, h4(APP_NOME)),
        column(6, align = "right",
               actionButton("nav_home", tr("Menu principale"), class = "btn-sm btn-default"),
               tags$button(id = "tema_btn", type = "button", class = "btn btn-sm btn-default",
                           onclick = "csrCambiaTema()", `aria-pressed` = "false",
                           title = tr("Passa dal tema chiaro a quello scuro e viceversa"),
                           HTML(tr("&#9790; Tema scuro"))),
               pulsanti_lingua(),
               actionButton("app_esci", tr("Esci"), class = "btn-sm btn-default",
                            title = tr("Chiude il programma"))))),
  div(class = "filebar",
      fluidRow(
        column(10, textOutput("filebar", inline = TRUE)),
        column(2, align = "right",
               actionButton("file_chiudi", tr("Chiudi il file"), class = "btn-xs btn-warning")))),

  # ---------------------------------------------------------------- HOME ----
  conditionalPanel(show_when("home"),
                   fluidRow(
                     column(6,
                            h4(tr("Sottoprogrammi")),
                            menu_bottoni("files", "sedit", "sort", "grafici", "factor", "prlist"),
                            h4(tr("Elaborazione dati"), style = "margin-top:18px"),
                            menu_bottoni("elab")),
                     column(6,
                            h4(tr("Randomizzazione e uscita dati")),
                            menu_bottoni("rand", "inserimento", "export"),
                            div(class = "panel-box", style = "margin-top:20px",
                                h5(tr("Formati gestiti")),
                                tags$ul(
                                  tags$li(tags$b("Excel"), " (.xlsx, .xls), ", tags$b("CSV"), tr(" e "),
                                          tags$b("TXT"), tr(" in lettura e scrittura: il separatore "),
                                          tr("delle colonne e quello dei decimali vengono riconosciuti da soli")),
                                  tags$li(tags$b(tr("TXT dei nomi")), tr(" per le randomizzazioni: un genotipo per riga")),
                                  tags$li(tags$b(tr("TXT delle posizioni")), tr(" per la randomizzazione RCBD avanzata: "),
                                          tr("il numero di campo di ogni parcella, un numero per riga")),
                                  tags$li(tr("Tutti i risultati si scaricano in "), tags$b("Excel"), ", ",
                                          tags$b("CSV"), tr(" e "), tags$b("TXT")))))
                   ),
                   hr(),
                   fluidRow(
                     column(12,
                            h4(tr("Analisi Prove")),
                            p(class = "text-muted",
                              tr("Tabelle che lavorano su un gruppo di prove invece che su una sola. "),
                              tr("Le medie di ogni prova e l'ANOVA da cui escono C.V. e d.m.s. vengono "),
                              tr("calcolate qui, partendo dai file scelti in "), tags$b(tr("PROVE DA ANALIZZARE")), ".")),
                     column(6, menu_bottoni("intprove", "inttab", "intmed")),
                     column(6, menu_bottoni("intmedl", "intind", "intskt"))
                   ),
                   # license, copyright and author, at the bottom of the menu (licenza_ui)
                   hr(),
                   licenza_ui()),

  # --------------------------------------------------------------- FILES ----
  conditionalPanel(show_when("files"),
                   page_header("files"),
                   fluidRow(
                     column(4,
                            div(class = "panel-box",
                                h5(tr("Apri da disco")),
                                fileInput("f_upload", tr("Sfoglia... (Excel, CSV o TXT)"),
                                          accept = c(".xlsx", ".xls", ".csv", ".txt"),
                                          buttonLabel = tr("Sfoglia"), placeholder = tr("nessun file")),
                                fluidRow(
                                  column(6, selectInput("f_csv_sep", tr("Separatore (CSV e TXT)"),
                                                        tr_nomi(c("automatico" = "auto", "virgola" = ",",
                                                          "punto e virgola" = ";",
                                                          "tabulazione" = "\t", "spazi" = "")))),
                                  column(6, selectInput("f_csv_dec", tr("Decimali"),
                                                        tr_nomi(c("automatico" = "auto", "punto" = ".",
                                                          "virgola" = ","))))),
                                tags$hr(),
                                h5(tr("Oppure naviga nelle cartelle")),
                                textInput("f_dir", tr("Cartella"), value = path.expand("~")),
                                fluidRow(column(6, actionButton("f_go", tr("Vai"), class = "btn-sm btn-primary")),
                                         column(6, actionButton("f_up", tr("Cartella superiore"), class = "btn-sm"))),
                                br(),
                                selectInput("f_sub", tr("Sottocartelle"), choices = character(0)),
                                actionButton("f_enter", tr("Entra"), class = "btn-sm"),
                                br(), br(),
                                selectInput("f_file", tr("File presenti (.xlsx, .xls, .csv, .txt)"),
                                            choices = character(0)),
                                actionButton("f_open", tr("Apri file"), class = "btn-success"),
                                tags$hr(),
                                actionButton("f_new", tr("Nuovo file vuoto"), class = "btn-sm btn-warning"))),
                     column(8,
                            div(class = "panel-box",
                                h5(tr("Informazioni sul file")),
                                verbatimTextOutput("f_info"),
                                fluidRow(
                                  column(9, textInput("f_title", tr("Titolo del file"), width = "100%")),
                                  column(3, br(), actionButton("f_apply_hdr", tr("Applica"), class = "btn-sm btn-primary")))),
                            div(class = "panel-box",
                                h5(tr("Selezione dei casi attivi")),
                                fluidRow(
                                  column(4, numericInput("f_case1", tr("Primo caso"), value = 1, min = 1)),
                                  column(4, numericInput("f_case2", tr("Ultimo caso"), value = 1, min = 1)),
                                  column(4, br(), actionButton("f_allcases", tr("Tutti i casi"), class = "btn-sm")))),
                            div(class = "panel-box",
                                h5(tr("Definizione delle variabili")),
                                p(class = "text-muted",
                                  tr("Modificare direttamente nome, tipo (NUMERIC o TEXT), larghezza e "),
                                  tr("decimali con un doppio clic sulla cella. Larghezza e decimali "),
                                  tr("servono per il listato; il tipo decide se la colonna entra nei calcoli.")),
                                DT::DTOutput("f_vars"),
                                br(),
                                fluidRow(
                                  column(4, textInput("f_nv_name", tr("Nome nuova variabile"), "")),
                                  column(3, selectInput("f_nv_type", tr("Tipo"), c("NUMERIC", "TEXT"))),
                                  column(2, numericInput("f_nv_width", tr("Larghezza"), 6, min = 1)),
                                  column(1, numericInput("f_nv_dec", "Dec.", 0, min = 0)),
                                  column(2, br(), actionButton("f_nv_add", tr("Aggiungi"), class = "btn-sm btn-primary"))),
                                fluidRow(
                                  column(4, selectInput("f_dv", tr("Elimina variabile"), choices = character(0))),
                                  column(3, br(), actionButton("f_dv_go", tr("Elimina"), class = "btn-sm btn-danger")))))
                   )),
  
  # ------------------------------------------- DATA ENTRY AND EDITING ----
  conditionalPanel(show_when("sedit"),
                   page_header("sedit"),
                   div(class = "panel-box",
                       fluidRow(
                         column(3, numericInput("se_nadd", tr("Casi vuoti da aggiungere"), 1, min = 1)),
                         column(2, br(), actionButton("se_add", tr("Aggiungi casi"), class = "btn-sm btn-primary")),
                         column(3, br(), actionButton("se_del", tr("Elimina casi selezionati"), class = "btn-sm btn-danger")),
                         column(4, br(), helpText(tr("Fare doppio clic su una cella per modificarla.")))
                       )),
                   div(class = "panel-box", DT::DTOutput("se_table"))),
  
  # ------------------------------------------------------------- SORTING ----
  conditionalPanel(show_when("sort"),
                   page_header("sort"),
                   fluidRow(
                     column(4, div(class = "panel-box",
                                   h5(tr("Chiavi di ordinamento")),
                                   uiOutput("so_keys"),
                                   actionButton("so_run", tr("Ordina"), class = "btn-success"),
                                   br(), br(),
                                   helpText(tr("L'ordinamento agisce sul file attivo; per renderlo permanente "),
                                            tr("salvare da SALVA / ESPORTA.")))),
                     column(8, div(class = "panel-box", DT::DTOutput("so_preview"))))),
  
  # -------------------------------------------------------------- CHARTS ----
  # The options that apply only to some chart types appear when needed.
  conditionalPanel(show_when("grafici"),
                   page_header("grafici"),
                   fluidRow(
                     column(4, div(class = "panel-box",
                                   selectInput("gr_tipo", tr("Tipo di grafico"),
                                               stats::setNames(GRAFICI_TIPI$id, tr(GRAFICI_TIPI$nome)),
                                               selected = "boxplot"),
                                   uiOutput("gr_aiuto"),
                                   selectizeInput("gr_y", tr("Colonne da rappresentare"), choices = NULL,
                                                  multiple = TRUE,
                                                  options = list(placeholder = tr("una o piu' colonne del file attivo"))),
                                   conditionalPanel("['linee','dispersione','interazione'].indexOf(input.gr_tipo) >= 0",
                                                    selectInput("gr_x", tr("Colonna dell'asse X"),
                                                                choices = character(0))),
                                   selectInput("gr_gruppo", tr("Raggruppa per (facoltativo)"),
                                               choices = character(0)),
                                   textInput("gr_titolo", tr("Titolo (vuoto = automatico)"), ""),
                                   fluidRow(
                                     column(6, textInput("gr_xlab", tr("Etichetta dell'asse X"), "")),
                                     column(6, textInput("gr_ylab", tr("Etichetta dell'asse Y"), ""))),
                                   selectInput("gr_palette", tr("Colori"), tr_nomi(GRAFICI_PALETTE)),
                                   conditionalPanel("['barre_medie','medie_errore','classifica'].indexOf(input.gr_tipo) >= 0",
                                                    selectInput("gr_barre", tr("Barre di errore"),
                                                                tr_nomi(c("Errore standard" = "se",
                                                                          "Deviazione standard" = "sd",
                                                                          "Intervallo di confidenza al 95%" = "ic",
                                                                          "Nessuna" = "no")))),
                                   conditionalPanel("input.gr_tipo == 'dispersione'",
                                                    checkboxInput("gr_retta", tr("Retta di regressione con equazione, r e R2"),
                                                                  TRUE)),
                                   conditionalPanel("['barre_medie','medie_errore','classifica','linee','interazione','frequenze'].indexOf(input.gr_tipo) >= 0",
                                                    checkboxInput("gr_valori", tr("Scrivi i valori sul grafico"), FALSE)),
                                   conditionalPanel("['barre_medie','medie_errore','frequenze'].indexOf(input.gr_tipo) >= 0",
                                                    checkboxInput("gr_ordina", tr("In ordine dal valore maggiore al minore"),
                                                                  FALSE)),
                                   actionButton("gr_crea", tr("Crea il grafico"), class = "btn-success"),
                                   hr(),
                                   selectInput("gr_formato", tr("Pagina"),
                                               tr_nomi(c("A4 orizzontale" = "a4o", "A4 verticale" = "a4v",
                                                         "16:9 (presentazioni)" = "largo"))),
                                   downloadButton("gr_pdf", tr("Scarica il PDF"), class = "btn-primary"),
                                   downloadButton("gr_png", tr("Scarica PNG"), class = "btn-sm btn-info"),
                                   downloadButton("gr_codice", tr("Scarica il codice R"), class = "btn-sm btn-default"),
                                   helpText(tr("I dati sono i casi attivi del file aperto da FILES. Il PDF e il PNG escono su fondo bianco anche con il tema scuro."),
                                            tr("Il codice R rifa' lo stesso grafico, con i dati dentro: si apre in R o in RStudio.")))),
                     column(8, div(class = "panel-box",
                                   plotOutput("gr_plot", height = "600px"),
                                   verbatimTextOutput("gr_nota"))))),
  
  # -------------------------------------------------------------- FACTOR ----
  conditionalPanel(show_when("factor"),
                   page_header("factor"),
                   fluidRow(
                     column(4, div(class = "panel-box",
                                   selectInput("fa_design", tr("Disegno sperimentale"),
                                               choices = setNames(FACTOR_DESIGNS$id,
                                                                  FACTOR_DESIGNS$label),
                                               selected = 7),
                                   div(class = "text-muted", style = "font-size:12px", textOutput("fa_desc")),
                                   uiOutput("fa_uso"),
                                   hr(),
                                   uiOutput("fa_roles"),
                                   conditionalPanel("input.fa_design == 35",
                                                    textInput("fa_custom", tr("Modello (sintassi R)"), "y ~ R + A")),
                                   selectInput("fa_resp", tr("Variabile risposta"), choices = character(0)),
                                   selectInput("fa_cov", tr("Covariata (analisi della covarianza)"),
                                               choices = tr_nomi(c("(nessuna)" = ""))),
                                   checkboxInput("fa_miss", tr("Stima i valori mancanti"), FALSE),
                                   actionButton("fa_run", tr("Esegui ANOVA"), class = "btn-success"),
                                   hr(),
                                   h5(tr("Separazione delle medie")),
                                   selectInput("fa_sep_role", tr("Fattore"), choices = character(0)),
                                   selectInput("fa_sep_test", "Test", c("LSD", "Duncan", "SNK", "Tukey")),
                                   selectInput("fa_alpha", tr("Livello"), c("0.05" = 0.05, "0.01" = 0.01)),
                                   actionButton("fa_sep", tr("Calcola"), class = "btn-primary"))),
                     column(8,
                            div(class = "panel-box",
                                tabsetPanel(
                                  tabPanel("ANOVA", br(), tags$pre(class = "out", textOutput("fa_anova")),
                                           p(downloadButton("fa_dl", tr("Tabulato (TXT)"), class = "btn-sm btn-info"), bottoni_export("fa_tab", tr("Tabella")))),
                                  tabPanel(tr("Medie"), br(), DT::DTOutput("fa_means")),
                                  tabPanel(tr("Separazione medie"), br(),
                                           verbatimTextOutput("fa_sep_lab"), DT::DTOutput("fa_sep_tab")),
                                  tabPanel(tr("Grafico"), br(), plotOutput("fa_plot", height = "460px")))))),
                   # all the designs, with what they are for and when to use them
                   div(class = "panel-box",
                       tags$details(class = "fa-guida",
                                    tags$summary(tr("I 35 disegni: a che cosa servono e quando usarli")),
                                    tags$ul(lapply(FACTOR_GUIDA, function(s) tags$li(tr(s)))),
                                    div(style = "overflow-x:auto",
                                        tags$table(class = "table table-condensed table-striped fa-tabella",
                                                   tags$thead(tags$tr(tags$th("N."), tags$th(tr("Disegno")),
                                                                      tags$th(tr("Descrizione")),
                                                                      tags$th(tr("Quando usarlo")))),
                                                   tags$tbody(lapply(seq_len(nrow(FACTOR_DESIGNS)), function(i)
                                                     tags$tr(tags$td(FACTOR_DESIGNS$id[i]),
                                                             tags$td(FACTOR_DESIGNS$label[i]),
                                                             tags$td(tr(FACTOR_DESIGNS$desc[i])),
                                                             tags$td(tr(FACTOR_DESIGNS$uso[i])))))))))),
  
  # ----------------------------------------------------- DATA ANALYSIS ------
  conditionalPanel(show_when("elab"),
                   page_header("elab"),
                   tabsetPanel(
                     id = "elab_modo",
                     tabPanel(tr("Singola prova"), value = "singola", br(),
                   div(class = "panel-box",
                       h5(tr("1. Dati da elaborare")),
                       p(class = "text-muted",
                         tr("Viene usato il file attivo del programma: aprirlo da FILES "),
                         tr("(Excel, CSV o TXT).")),
                       verbatimTextOutput("e1_src")),
                   div(class = "panel-box",
                       h5(tr("2. Configurazione analisi")),
                       fluidRow(
                         column(4, selectInput("e1_codice", tr("Colonna Codice Genotipi:"),
                                               choices = tr_nomi(c("[Numerazione dai genotipi]" = ELAB_CODICE_DA_ID)))),
                         column(4, selectInput("e1_id", tr("Colonna Genotipo (ID):"), choices = character(0))),
                         column(4, selectInput("e1_rep", tr("Colonna Ripetizione:"),
                                               choices = tr_nomi(c("[Dall'ordine delle righe]" = ELAB_REP_DA_RIGHE))))),
                       fluidRow(
                         column(4, selectInput("e1_f2", tr("Secondo Fattore (Opzionale):"), choices = tr_nomi(c("[Nessuno]" = "")))),
                         column(4, selectInput("e1_f3", tr("Terzo Fattore (Opzionale):"), choices = tr_nomi(c("[Nessuno]" = ""))))),
                       hr(),
                       p(strong(tr("Spunta i caratteri quantitativi su cui eseguire i calcoli:"))),
                       checkboxGroupInput("e1_traits", NULL, choices = character(0), inline = TRUE),
                       actionButton("e1_run", tr("ESEGUI ELABORAZIONE"), class = "btn-success btn-lg")),
                   div(class = "panel-box",
                       h5(tr("3. Risultati")),
                       p(strong(tr("Scarica: ")),
                         downloadButton("e1_dl_descr", tr("Statistiche Descrittive (CSV)"), class = "btn-sm btn-info"),
                         downloadButton("e1_dl_her",   tr("Ereditabilita' (CSV)"), class = "btn-sm btn-warning"),
                         downloadButton("e1_dl_blue",  "BLUE & BLUP (CSV)", class = "btn-sm btn-danger"),
                         downloadButton("e1_dl_xlsx",  tr("Tutto in Excel (.xlsx)"), class = "btn-sm btn-success"),
                         downloadButton("e1_dl_txt",   tr("Tutto in TXT"), class = "btn-sm btn-primary")),
                       # the tab being viewed is printed, as it is on screen
                       bottone_stampa("e1_st", "#e1_risultati", tr("Stampa i risultati")),
                       br(),
                       div(id = "e1_risultati",
                           tabsetPanel(
                             tabPanel(tr("BLUE e BLUP"), br(), DT::DTOutput("e1_blue")),
                             tabPanel(tr("Statistiche descrittive"), br(), DT::DTOutput("e1_descr")),
                             tabPanel(tr("Ereditabilita'"), br(), DT::DTOutput("e1_her")),
                             tabPanel(tr("Anteprima ANOVA"), br(),
                                      tags$pre(class = "out", textOutput("e1_anova"))))))),
                     tabPanel(tr(PL_TITOLO), value = "anni", br(), plUI("pl1", lattice = FALSE)),

                     # ---- the same two, with the incomplete blocks of the lattice ----
                     tabPanel(paste(tr("Singola prova"), "+ Lattice"), value = "singola_lat", br(),
                   div(class = "panel-box",
                       h5(tr("1. Dati da elaborare")),
                       p(class = "text-muted",
                         tr("Viene usato il file attivo del programma: aprirlo da FILES "),
                         tr("(Excel, CSV o TXT).")),
                       verbatimTextOutput("e2_src")),
                   div(class = "panel-box",
                       h5(tr("2. Configurazione analisi")),
                       fluidRow(
                         column(3, selectInput("e2_design", tr("Disegno Sperimentale:"),
                                               choices = c("RCBD (Randomized Complete Block)" = "RCBD",
                                                           "Lattice (Alpha-Lattice Design)" = "Lattice"),
                                               selected = "RCBD")),
                         column(3, conditionalPanel("input.e2_design == 'Lattice'",
                                                    numericInput("e2_nblocks", tr("Numero di Colonne Blocco Incompleto (1-4):"),
                                                                 value = 1, min = 1, max = 4, step = 1)))),
                       conditionalPanel("input.e2_design == 'Lattice'", uiOutput("e2_blocks")),
                       hr(),
                       fluidRow(
                         column(4, selectInput("e2_codice", tr("Colonna Codice Genotipi:"),
                                               choices = tr_nomi(c("[Numerazione dai genotipi]" = ELAB_CODICE_DA_ID)))),
                         column(4, selectInput("e2_id", tr("Colonna Genotipo (ID):"), choices = character(0))),
                         column(4, selectInput("e2_rep", tr("Colonna Ripetizione:"),
                                               choices = tr_nomi(c("[Dall'ordine delle righe]" = ELAB_REP_DA_RIGHE))))),
                       fluidRow(
                         column(4, selectInput("e2_f2", tr("Secondo Fattore (Opzionale):"), choices = tr_nomi(c("[Nessuno]" = "")))),
                         column(4, selectInput("e2_f3", tr("Terzo Fattore (Opzionale):"), choices = tr_nomi(c("[Nessuno]" = ""))))),
                       hr(),
                       p(strong(tr("Spunta i caratteri quantitativi su cui eseguire i calcoli:"))),
                       checkboxGroupInput("e2_traits", NULL, choices = character(0), inline = TRUE),
                       actionButton("e2_run", tr("ESEGUI ELABORAZIONE"), class = "btn-success btn-lg")),
                   div(class = "panel-box",
                       h5(tr("3. Risultati")),
                       p(strong(tr("Scarica: ")),
                         downloadButton("e2_dl_descr", tr("Statistiche Descrittive (CSV)"), class = "btn-sm btn-info"),
                         downloadButton("e2_dl_her",   tr("Ereditabilita' (CSV)"), class = "btn-sm btn-warning"),
                         downloadButton("e2_dl_blue",  "BLUE & BLUP (CSV)", class = "btn-sm btn-danger"),
                         downloadButton("e2_dl_xlsx",  tr("Tutto in Excel (.xlsx)"), class = "btn-sm btn-success"),
                         downloadButton("e2_dl_txt",   tr("Tutto in TXT"), class = "btn-sm btn-primary")),
                       bottone_stampa("e2_st", "#e2_risultati", tr("Stampa i risultati")),
                       br(),
                       div(id = "e2_risultati",
                           tabsetPanel(
                             tabPanel(tr("BLUE e BLUP"), br(), DT::DTOutput("e2_blue")),
                             tabPanel(tr("Statistiche descrittive"), br(), DT::DTOutput("e2_descr")),
                             tabPanel(tr("Ereditabilita'"), br(), DT::DTOutput("e2_her")),
                             tabPanel(tr("Anteprima ANOVA"), br(),
                                      tags$pre(class = "out", textOutput("e2_anova"))))))),
                     tabPanel(paste(tr(PL_TITOLO), "+ Lattice"), value = "anni_lat", br(),
                              plUI("pl2", lattice = TRUE)))),

  # ------------------------------------------------------------- LISTING ----
  conditionalPanel(show_when("prlist"),
                   page_header("prlist"),
                   fluidRow(
                     column(3, div(class = "panel-box",
                                   selectInput("pr_vars", tr("Variabili"), choices = character(0), multiple = TRUE),
                                   actionButton("pr_all", tr("Tutte"), class = "btn-sm"),
                                   hr(),
                                   selectInput("pr_width", tr("Larghezza pagina"), tr_nomi(c("132 colonne" = 132, "80 colonne" = 80))),
                                   numericInput("pr_lines", tr("Righe per pagina (0 = continuo)"), 60, min = 0),
                                   checkboxInput("pr_case", tr("Numero del caso"), TRUE),
                                   actionButton("pr_run", tr("Genera listato"), class = "btn-success"),
                                   hr(),
                                   p(strong(tr("Salva il listato"))),
                                   downloadButton("pr_dl", tr("Listato (TXT)"), class = "btn-sm btn-info"),
                                   br(), br(),
                                   p(strong(tr("Salva i dati elencati"))),
                                   bottoni_export("pr"))),
                     column(9, div(class = "panel-box", tags$pre(class = "out", textOutput("pr_out")))))),

  
  # -------------------------------------------------- RANDOMIZATIONS --------
  conditionalPanel(show_when("rand"),
                   page_header("rand"),
                   tabsetPanel(
                     id = "rand_modo",
                     # ---------------------------------------------------- RCBD ----
                     tabPanel("RAND RCBD", value = "rcbd", br(),
                   casella_macchina("rc_inverti_macchina"),
                   riapri_rcbd_ui(),
                   div(class = "panel-box",
                       h3(tr("Generatore Schema Sperimentale Random")),
                       sidebarLayout(
                         sidebarPanel(
                           h4(tr("Configurazione")),
                           checkboxInput("useMultipleMethods",
                                         tr("Usa modalita' avanzata (posizioni da file)"), value = FALSE),
                           # standard mode
                           conditionalPanel(
                             condition = "!input.useMultipleMethods",
                             h5(tr("Modalita' standard")),
                             fileInput("fileGen1", tr("File TXT dei nomi (un genotipo per riga)"),
                                       accept = c(".txt", "text/plain"), buttonLabel = tr("Sfoglia"), placeholder = tr("nessun file")),
                             textInput("nomProva1", tr("Nome prova")),
                             textInput("valutazione1", tr("Anno valutazione")),
                             textInput("codice1", tr("Codice prova")),
                             numericInput("larghezza1", tr("Base sperimentale"), value = 1, min = 1),
                             numericInput("ripetizioni1", tr("Ripetizioni"), value = 1, min = 1),
                             numericInput("trattamenti1", tr("Trattamenti"), value = 1, min = 1),
                             numericInput("numeroIniziale1", tr("Numero iniziale orizzontale"), value = 1),
                             actionButton("genera1", tr("Genera Tabelle"), class = "btn-primary"),
                             hr(),
                             p(strong(tr("Esporta lo schema"))),
                             downloadButton("downloadExcel1", "Excel", class = "btn-sm btn-success"),
                             downloadButton("downloadCsv1", "CSV", class = "btn-sm btn-primary"),
                             downloadButton("downloadTxt1", "TXT", class = "btn-sm btn-info")),
                           # advanced mode: the positions come from a file
                           conditionalPanel(
                             condition = "input.useMultipleMethods",
                             h5(tr("Modalita' con posizioni")),
                             fileInput("fileGen2", tr("File TXT dei nomi (un genotipo per riga)"),
                                       accept = c(".txt", "text/plain"), buttonLabel = tr("Sfoglia"), placeholder = tr("nessun file")),
                             fileInput("fileGen3", tr("File TXT delle posizioni (numeri di campo)"),
                                       accept = c(".txt", "text/plain"), buttonLabel = tr("Sfoglia"), placeholder = tr("nessun file")),
                             helpText(tr("Nel file delle posizioni ogni riga porta il numero di campo "),
                                      tr("di una parcella. Le righe si leggono a gruppi grandi quanto "),
                                      tr("le ripetizioni, un gruppo per genotipo nell'ordine del file "),
                                      tr("dei nomi: le prime righe sono le parcelle del primo genotipo, "),
                                      tr("le successive quelle del secondo e cosi' via.")),
                             textInput("nomProva2", tr("Nome prova")),
                             textInput("valutazione2", tr("Anno valutazione")),
                             textInput("codice2", tr("Codice prova")),
                             numericInput("larghezza2", tr("Base sperimentale"), value = 1, min = 1),
                             numericInput("ripetizioni2", tr("Ripetizioni"), value = 1, min = 1),
                             numericInput("trattamenti2", tr("Trattamenti"), value = 1, min = 1),
                             numericInput("numeroIniziale2", tr("Numero iniziale orizzontale"), value = 1),
                             actionButton("genera2", tr("Genera Tabelle"), class = "btn-primary"),
                             hr(),
                             p(strong(tr("Esporta lo schema"))),
                             downloadButton("downloadExcel2", "Excel", class = "btn-sm btn-success"),
                             downloadButton("downloadCsv2", "CSV", class = "btn-sm btn-primary"),
                             downloadButton("downloadTxt2", "TXT", class = "btn-sm btn-info"))),
                         mainPanel(
                           tabsetPanel(
                             tabPanel(tr("Griglia Campo"),
                                      h3(tr("Tabella Quadrati (Griglia Campo)")),
                                      htmlOutput("tabella2Display"),
                                      style = "overflow-x: auto;"),
                             tabPanel(tr("Matrice Dati"),
                                      h3(tr("Matrice Distribuzioni")),
                                      tableOutput("tabella1")),
                             tabPanel("Info",
                                      h3(tr("Informazioni")),
                                      verbatimTextOutput("infoText"),
                                      br(),
                                      verbatimTextOutput("infoDetails")))))),
                   div(class = "panel-box",
                       h5(tr("Metodo di randomizzazione (modalita' standard)")),
                       fluidRow(
                         column(5, selectInput("rc_metodo", tr("Metodo"),
                                               tr_nomi(c("a sezioni" = "sezioni",
                                                 "a punteggio" = "punteggio",
                                                 "sequenziale" = "sequenziale")))),
                         column(5, numericInput("rc_sezioni",
                                                tr("Numero di sezioni (0 = quante le ripetizioni)"),
                                                value = 0, min = 0)))),
                   div(class = "panel-box",
                       h5(tr("Stampa della griglia di campo")),
                       bottone_stampa("rc_st", "#rc_registro", tr("Stampa la griglia"),
                                      orizzontale = TRUE, campo = TRUE)),
                   div(id = "rc_registro", class = "registro", uiOutput("rc_registro_ui")),
                   div(class = "panel-box",
                       h5(tr("Esportazione dello schema")),
                       fluidRow(
                         column(3, selectInput("rx_tab", tr("Tabella per CSV e TXT"),
                                               tr_nomi(c("Elenco delle parcelle" = "elenco",
                                                 "Matrice dei numeri" = "matrice")))),
                         column(3, textInput("rx_name", tr("Nome del file (senza estensione)"), "")),
                         column(6, br(), bottoni_export("rx_dl"))),
                       fluidRow(
                         column(6, textInput("rx_dir", tr("Oppure salva direttamente nella cartella"), "")),
                         column(3, selectInput("rx_fmt", tr("Formato"),
                                               c("Excel (.xlsx)" = "xlsx", "CSV (.csv)" = "csv",
                                                 "TXT (.txt)" = "txt"))),
                         column(3, br(), actionButton("rx_save", tr("Salva su disco"), class = "btn-success"))),
                       verbatimTextOutput("rx_status"),
                       DT::DTOutput("rx_prev")),
                   scheda_aex_ui()),
                     # ------------------------------------------- ALPHA-LATTICE ----
                     tabPanel("RAND ALPHA-LATTICE", value = "alpha", br(),
                   casella_macchina("al_inverti_macchina"),
                   riapri_alpha_ui(),
                   div(class = "panel-box", tr_tags(rand_alpha$ui)),
                   div(class = "panel-box",
                       h5(tr("Esportazione del disegno")),
                       bottoni_export("al_dl")),
                   div(class = "panel-box",
                       h5(tr("Stampa della mappa di campo")),
                       bottone_stampa("al_st", "#al_registro", tr("Stampa la mappa"),
                                      orizzontale = TRUE, campo = TRUE)),
                   div(id = "al_registro", class = "registro", uiOutput("al_registro_ui"))))),

  # ---------------------------------------------------------- DATA ENTRY ----
  conditionalPanel(show_when("inserimento"),
                   page_header("inserimento"),
                   fluidRow(
                     column(5,
                            div(class = "panel-box",
                                h5(tr("1. File della randomizzazione")),
                                fileInput("id_rand", tr("File Excel della prova randomizzata (.xlsx)"),
                                          accept = ".xlsx", buttonLabel = tr("Sfoglia"),
                                          placeholder = tr("nessun file")),
                                verbatimTextOutput("id_rand_info"),
                                h6(strong(tr("Scarica la scheda Dati vuota"))),
                                fluidRow(
                                  column(4, selectInput("id_v_fmt", tr("Formato"),
                                                        c("Excel (.xlsx)" = "xlsx", "CSV (.csv)" = "csv"))),
                                  column(4, conditionalPanel("input.id_v_fmt == 'csv'",
                                                             selectInput("id_v_sep", tr("Separatore CSV"),
                                                                         tr_nomi(ID_SEP_CSV), selected = id_sep_proposto()))),
                                  column(4, conditionalPanel("input.id_v_fmt == 'csv'",
                                                             selectInput("id_v_dec", tr("Decimali"),
                                                                         tr_nomi(ID_DEC_CSV), selected = id_dec_proposto())))),
                                downloadButton("id_vuota", tr("Scarica la scheda vuota"), class = "btn-sm btn-success")),
                            div(class = "panel-box",
                                h5(tr("2. Scheda Dati compilata")),
                                fileInput("id_comp", tr("La stessa scheda con i dati inseriti (Excel, CSV o TXT)"),
                                          accept = c(".xlsx", ".xls", ".csv", ".txt"),
                                          buttonLabel = tr("Sfoglia"), placeholder = tr("nessun file")),
                                conditionalPanel("output.id_comp_testo",
                                                 fluidRow(
                                                   column(6, selectInput("id_in_sep", tr("Separatore (CSV e TXT)"),
                                                                         tr_nomi(c("automatico" = "auto", "virgola" = ",",
                                                                                   "punto e virgola" = ";",
                                                                                   "tabulazione" = "\t", "spazi" = "")))),
                                                   column(6, selectInput("id_in_dec", tr("Decimali"),
                                                                         tr_nomi(c("automatico" = "auto", "punto" = ".",
                                                                                   "virgola" = ",")))))),
                                conditionalPanel("output.id_comp_fogli",
                                                 selectInput("id_foglio", tr("Foglio"), choices = character(0))),
                                verbatimTextOutput("id_esito")),
                            div(class = "panel-box",
                                h5(tr("3. File completo")),
                                fluidRow(
                                  column(4, selectInput("id_c_fmt", tr("Formato"),
                                                        c("Excel (.xlsx)" = "xlsx", "CSV (.csv)" = "csv"))),
                                  column(4, conditionalPanel("input.id_c_fmt == 'csv'",
                                                             selectInput("id_c_sep", tr("Separatore CSV"),
                                                                         tr_nomi(ID_SEP_CSV), selected = id_sep_proposto()))),
                                  column(4, conditionalPanel("input.id_c_fmt == 'csv'",
                                                             selectInput("id_c_dec", tr("Decimali"),
                                                                         tr_nomi(ID_DEC_CSV), selected = id_dec_proposto())))),
                                downloadButton("id_completo", tr("Scarica i dati completi"), class = "btn-sm btn-success"),
                                br(), br(),
                                downloadButton("id_cartella", tr("Scarica tutto il file della randomizzazione con i dati"),
                                               class = "btn-sm btn-warning"),
                                br(), br(),
                                actionButton("id_attivo", tr("Usa come file attivo"), class = "btn-sm btn-info"))),
                     column(7,
                            div(class = "panel-box",
                                tabsetPanel(id = "id_schede",
                                            tabPanel(tr("Scheda Dati"), value = "vuota", br(),
                                                     DT::DTOutput("id_prev_vuota")),
                                            tabPanel(tr("Controllo"), value = "controllo", br(),
                                                     tableOutput("id_controllo")),
                                            tabPanel(tr("Dati completi"), value = "completi", br(),
                                                     DT::DTOutput("id_prev_completi"))))))),

  # -------------------------------------------------------------- EXPORT ----
  conditionalPanel(show_when("export"),
                   page_header("export"),
                   fluidRow(
                     column(6, div(class = "panel-box",
                                   h5(tr("Salva su disco")),
                                   p(class = "text-muted",
                                     tr("In Excel il file porta anche il foglio con il dizionario delle "),
                                     tr("variabili (tipo, larghezza, decimali), che FILES rilegge quando "),
                                     tr("lo si riapre. CSV e TXT contengono i soli dati.")),
                                   textInput("ex_dir", tr("Cartella di destinazione"), ""),
                                   textInput("ex_name", tr("Nome del file (senza estensione)"), ""),
                                   selectInput("ex_fmt", tr("Formato"),
                                               c("Excel (.xlsx)" = "xlsx", "CSV (.csv)" = "csv",
                                                 "TXT (.txt)" = "txt")),
                                   actionButton("ex_save", tr("Salva su disco"), class = "btn-success"),
                                   br(), br(),
                                   verbatimTextOutput("ex_status"))),
                     column(6, div(class = "panel-box",
                                   h5(tr("Scarica")),
                                   fluidRow(
                                     column(6, selectInput("ex_csv_sep", tr("Separatore CSV"),
                                                           tr_nomi(c("virgola" = ",", "punto e virgola" = ";",
                                                             "tabulazione" = "\t")))),
                                     column(6, selectInput("ex_csv_dec", tr("Decimali (CSV e TXT)"),
                                                           tr_nomi(c("punto" = ".", "virgola" = ","))))),
                                   bottoni_export("ex"),
                                   hr(),
                                   h5(tr("Anteprima dei dati esportati")),
                                   DT::DTOutput("ex_prev"))))),

  # ------------------------------------------- TRIAL ANALYSIS: the trials --
  conditionalPanel(show_when("intprove"),
                   page_header("intprove"),
                   fluidRow(
                     column(5, div(class = "panel-box",
                                   h5(tr("1. Da dove prendere le prove")),
                                   p(class = "text-muted",
                                     tr("Ogni prova e' un file di dati (Excel, CSV o TXT) con una riga "),
                                     tr("per parcella.")),
                                   textInput("ip_dir", tr("Cartella"), value = path.expand("~")),
                                   fluidRow(
                                     column(6, actionButton("ip_go", tr("Aggiorna elenco"), class = "btn-sm btn-primary")),
                                     column(6, actionButton("ip_up", tr("Cartella superiore"), class = "btn-sm"))),
                                   br(),
                                   selectInput("ip_files", tr("File presenti (.xlsx, .xls, .csv, .txt)"),
                                               choices = character(0),
                                               multiple = TRUE, selectize = FALSE, size = 12),
                                   actionButton("ip_add", tr("Aggiungi le prove selezionate"), class = "btn-success"),
                                   hr(),
                                   fileInput("ip_upload", tr("Oppure carica i file delle prove"),
                                             multiple = TRUE, buttonLabel = tr("Sfoglia"),
                                             placeholder = tr("nessun file"),
                                             accept = c(".xlsx", ".xls", ".csv", ".txt")),
                                   actionButton("ip_add_mem", tr("Aggiungi il file attivo del programma"),
                                                class = "btn-sm btn-primary"),
                                   hr(),
                                   actionButton("ip_clear", tr("Svuota l'elenco"), class = "btn-sm btn-danger"))),
                     column(7, div(class = "panel-box",
                                   h5(tr("2. Prove in elenco")),
                                   p(class = "text-muted",
                                     tr("L'ordine e' quello con cui le colonne compaiono nei tabulati e nella "),
                                     tr("legenda in fondo.")),
                                   DT::DTOutput("ip_tab"),
                                   br(),
                                   fluidRow(
                                     column(5, selectInput("ip_sel", tr("Prova su cui agire"), choices = character(0))),
                                     column(7, br(),
                                            actionButton("ip_su",     tr("Sposta su"),   class = "btn-sm"),
                                            actionButton("ip_giu",    tr("Sposta giu'"), class = "btn-sm"),
                                            actionButton("ip_del_go", tr("Togli"),       class = "btn-sm btn-danger"))),
                                   hr(),
                                   h5(tr("3. Ruolo delle colonne")),
                                   fluidRow(
                                     column(4, selectInput("ip_rep",  tr("Ripetizione"), choices = character(0))),
                                     column(4, selectInput("ip_trt",  tr("Numero di trattamento"), choices = character(0))),
                                     column(4, selectInput("ip_nome", tr("Nome della varieta'"), choices = character(0)))),
                                   helpText(tr("L'ANOVA di ogni prova e' quella a blocchi randomizzati a un "),
                                            tr("fattore (la stessa della pagina FACTOR): da li' escono la media "),
                                            tr("generale, il C.V. e la d.m.s. al 5%. Le varieta' vengono "),
                                            tr("agganciate fra prove diverse con il nome, non con il numero di "),
                                            tr("trattamento.")),
                                   hr(),
                                   h5(tr("4. Caratteri da elaborare")),
                                   p(class = "text-muted", tr("Sono le variabili numeriche presenti in tutte le prove scelte.")),
                                   checkboxGroupInput("ip_vars", NULL, choices = character(0), inline = TRUE),
                                   fluidRow(
                                     column(3, actionButton("ip_all",  tr("Tutti"),   class = "btn-sm")),
                                     column(3, actionButton("ip_none", tr("Nessuno"), class = "btn-sm"))),
                                   hr(),
                                   actionButton("ip_run", tr("Esegui le ANOVA e prepara le tabelle"),
                                                class = "btn-success btn-lg"),
                                   br(), br(),
                                   verbatimTextOutput("ip_stato")))),
                   div(class = "panel-box",
                       tabsetPanel(
                         tabPanel(tr("Prospetto delle ANOVA"), br(),
                                  p(class = "text-muted",
                                    tr("Media generale, varianza d'errore, gradi di liberta', ripetizioni, "),
                                    tr("C.V. e d.m.s. di ogni prova e di ogni carattere: sono i valori da "),
                                    tr("cui vengono ricavate tutte le tabelle delle altre pagine.")),
                                  DT::DTOutput("ip_prosp"), br(),
                                  p(strong(tr("Scarica il prospetto: ")), bottoni_export("ip_prosp"))),
                         tabPanel(tr("Tutti i dati"), br(),
                                  p(class = "text-muted",
                                    tr("Tutti i casi di tutte le prove selezionate in una tabella sola, "),
                                    tr("con davanti il codice della prova.")),
                                  DT::DTOutput("ip_dati"), br(),
                                  p(strong(tr("Scarica i dati: ")), bottoni_export("ip_dati"))),
                         tabPanel(tr("ANOVA di una prova"), br(),
                                  fluidRow(
                                    column(5, selectInput("ip_rp_prova", tr("Prova"), choices = character(0))),
                                    column(5, selectInput("ip_rp_var",   tr("Carattere"), choices = character(0)))),
                                  tags$pre(class = "out", textOutput("ip_report")))))),

  int_pagina("inttab",  singolo = FALSE,
             extra = fluidRow(
               column(7, selectInput("inttab_ord",
                                     tr("Carattere su cui ordinare le varieta'"),
                                     choices = character(0))))),
  int_pagina("intmed",  singolo = FALSE),
  int_pagina("intmedl", singolo = TRUE),
  int_pagina("intind",  singolo = TRUE),
  int_pagina("intskt",  singolo = FALSE,
             extra = tagList(
               fluidRow(
                 column(4, selectInput("intskt_alpha", tr("Livello del test"),
                                       c("0.05" = 0.05, "0.01" = 0.01)))),
               helpText(tr("Le medie vengono divise in gruppi che non si "),
                        tr("sovrappongono (Scott e Knott, 1974). La varianza "),
                        tr("d'errore comune e' la media pesata sui gradi di "),
                        tr("liberta' delle varianze d'errore delle singole prove. "),
                        tr("Con piu' caratteri esce una pagina per carattere: il "),
                        tr("raggruppamento e' diverso per ognuno.")),
               hr(),
               h5(tr("Varieta' da mettere a confronto")),
               p(class = "text-muted",
                 tr("I nomi vengono letti dalle prove caricate. Con prove di annate "),
                 tr("diverse non tutte le varieta' compaiono dappertutto: la media "),
                 tr("di ciascuna e' calcolata sulle prove in cui c'e', e il numero "),
                 tr("di prove e' riportato nella tabella dei risultati.")),
               fluidRow(
                 column(3, actionButton("intskt_tutte", tr("Tutte"), class = "btn-sm")),
                 column(3, actionButton("intskt_nessuna", tr("Nessuna"), class = "btn-sm")),
                 column(6, actionButton("intskt_comuni",
                                        tr("Solo quelle presenti in tutte le prove"),
                                        class = "btn-sm btn-primary"))),
               br(),
               selectInput("intskt_gen", NULL, choices = character(0),
                           multiple = TRUE, width = "100%"),
               hr())),
  conditionalPanel(show_when("intskt"),
                   div(class = "panel-box",
                       h5(tr("Come e' stato calcolato")),
                       verbatimTextOutput("intskt_riepilogo")),
                   div(class = "panel-box",
                       h5(tr("Passi della suddivisione")),
                       p(class = "text-muted",
                         tr("Per ogni divisione tentata: il lambda calcolato e il valore di chi "),
                         tr("quadro con cui viene confrontato.")),
                       DT::DTOutput("intskt_passi"))),

  tags$script(HTML(sprintf(
    "$(function(){ document.title = '%s'; });", APP_NOME)))
)
ui <- function(req) ui_crea()

PARCHEGGIO <- new.env(parent = emptyenv())
PARCHEGGIO_CAMPI <- list(
  testo = c("nomProva1", "nomProva2", "valutazione1", "valutazione2", "codice1", "codice2",
            "al_prova", "al_anno", "al_codice", "f_dir", "ip_dir", "ex_dir", "ex_name",
            "rx_dir", "rx_name"),
  numero = c("larghezza1", "larghezza2", "ripetizioni1", "ripetizioni2", "trattamenti1",
             "trattamenti2", "numeroIniziale1", "numeroIniziale2", "rc_sezioni",
             "n_trt", "k_size", "n_rep"),
  casella = c("useMultipleMethods", "rc_inverti_macchina", "al_inverti_macchina"),
  scelta = c("rc_metodo"),
  scheda = c("elab_modo", "rand_modo"))


# ===========================================================================
#  SERVER
# ===========================================================================
server <- function(input, output, session) {

  # Stores of the active RCBD layout and Alpha-Lattice design: they are filled
  # by the generation buttons and by reopening from file. The server of the
  # original Alpha-Lattice app is not started: table, map and Excel are
  # defined here, because they must also show a design reopened from file.
  session$userData$rcbd_capture  <- reactiveVal(NULL)
  session$userData$alpha_capture <- reactiveVal(NULL)

  rv <- reactiveValues(page = "home", obj = NULL, msg = "",
                       prlist = "", elab1 = NULL, elab2 = NULL,
                       factor_res = NULL, sep_res = NULL)

  output$page <- reactive(rv$page)
  outputOptions(output, "page", suspendWhenHidden = FALSE)

  goto <- function(p) rv$page <- p
  observeEvent(input$nav_home, goto("home"))
  for (p in PAGES[-1]) local({
    pid <- p$id
    observeEvent(input[[paste0("go_", pid)]], goto(pid))
  })

  tema_scuro <- reactive(isTRUE(input$tema_scuro))

  # ---- language ------------------------------------------------------------
  lingua_cambia <- function(nuova) {
    PARCHEGGIO$stato <- list(
      ora = Sys.time(), page = rv$page, obj = rv$obj,
      rcbd = session$userData$rcbd_capture(), alpha = session$userData$alpha_capture(),
      rc_scheda = rv$rc_scheda, rc_aex = rv$rc_aex, rc_maschera = rv$rc_maschera,
      campi = lapply(PARCHEGGIO_CAMPI, function(id)
        Filter(Negate(is.null), stats::setNames(lapply(id, function(k) input[[k]]), id))))
    lingua_imposta(nuova)
    session$sendCustomMessage("csr_senza_avviso", TRUE)
    session$reload()
  }
  observeEvent(input$lingua_scegli, {
    nuova <- input$lingua_scegli
    if (!isTRUE(nuova %in% names(LINGUE)) || identical(nuova, lingua())) return()
    risultati <- !is.null(rv$elab1) || !is.null(rv$elab2) || !is.null(rv$factor_res) ||
      length(rv$int_raw) > 0L
    if (!risultati) return(lingua_cambia(nuova))
    showModal(modalDialog(
      title = tr("Cambiare lingua?"),
      p(tr("Il programma si ricarica nella nuova lingua. Il file attivo, le randomizzazioni e la loro configurazione restano; i risultati delle elaborazioni, dell'ANOVA e di Analisi Prove vanno rifatti.")),
      footer = tagList(modalButton(tr("Annulla")),
                       actionButton("lingua_ok", tr("Cambia lingua"), class = "btn-primary"))))
    rv$lingua_attesa <- nuova
  })
  observeEvent(input$lingua_ok, {
    removeModal()
    if (!is.null(rv$lingua_attesa)) lingua_cambia(rv$lingua_attesa)
  })

  lingua_ripristina <- function(s) isolate({
    if (!is.null(s$obj)) set_obj(s$obj, "")
    session$userData$rcbd_capture(s$rcbd)
    session$userData$alpha_capture(s$alpha)
    rv$rc_scheda <- s$rc_scheda; rv$rc_aex <- s$rc_aex; rv$rc_maschera <- s$rc_maschera
    for (k in names(s$campi$testo)) updateTextInput(session, k, value = s$campi$testo[[k]])
    for (k in names(s$campi$numero)) updateNumericInput(session, k, value = s$campi$numero[[k]])
    for (k in names(s$campi$casella)) updateCheckboxInput(session, k, value = s$campi$casella[[k]])
    for (k in names(s$campi$scelta)) updateSelectInput(session, k, selected = s$campi$scelta[[k]])
    for (k in names(s$campi$scheda)) updateTabsetPanel(session, k, selected = s$campi$scheda[[k]])
    rv$page <- s$page %||% "home"
  })

  # ---- exit ----------------------------------------------------------------
  observeEvent(input$app_esci, {
    showModal(modalDialog(
      title = tr("Chiudere il programma?"),
      p(tr("Vuoi davvero chiudere CreaStat? I dati e i risultati che non hai salvato andranno persi.")),
      footer = tagList(modalButton(tr("Annulla")),
                       actionButton("app_esci_ok", tr("Chiudi il programma"), class = "btn-danger")),
      easyClose = TRUE))
  })
  observeEvent(input$app_esci_ok, {
    removeModal()
    session$sendCustomMessage("csr_chiuso", tr("CreaStat e' chiuso: puoi chiudere questa finestra."))
    stopApp()
  })

  nome_file <- function(o) if (is.null(o) || is.na(o$path)) tr("(in memoria)") else basename(o$path)

  # ---- status bar ----------------------------------------------------------
  output$filebar <- renderText({
    o <- rv$obj
    if (is.null(o)) return(tr("Nessun file attivo - aprire un file da FILES"))
    sprintf(tr("File attivo: %s | %s | %d casi, %d variabili%s"),
            nome_file(o), o$title, nrow(o$data), nrow(o$vars),
            if (nzchar(rv$msg)) paste0("   >>> ", rv$msg) else "")
  })

  need_obj <- function() {
    if (is.null(rv$obj)) {
      showNotification(tr("Aprire prima un file dati (FILES)."), type = "warning")
      return(FALSE)
    }
    TRUE
  }

  # Removes the file from memory. 
  observeEvent(input$file_chiudi, {
    if (is.null(rv$obj)) {
      showNotification(tr("Non c'e' nessun file attivo."), type = "warning"); return()
    }
    o <- rv$obj
    showModal(modalDialog(
      title = tr("Chiudere il file?"),
      p(tr("Sta per essere tolto dalla memoria:")),
      tags$ul(tags$li(tags$b(nome_file(o))), tags$li(o$title),
              tags$li(sprintf(tr("%d casi, %d variabili"), nrow(o$data), nrow(o$vars)))),
      # the file on disk is not touched: only what has not been saved is lost
      if (is.na(o$path))
        p(class = "text-danger",
          strong(tr("Attenzione: questo file non e' mai stato salvato su disco.")),
          tr(" Chiudendolo si perde tutto."))
      else
        p(class = "text-muted",
          tr("Il file su disco resta dov'e'; si perdono solo le modifiche non "),
          tr("ancora salvate da SALVA / ESPORTA.")),
      footer = tagList(modalButton(tr("Annulla")),
                       actionButton("file_chiudi_ok", tr("Chiudi il file"),
                                    class = "btn-warning"))))
  })

  observeEvent(input$file_chiudi_ok, {
    removeModal()
    if (is.null(rv$obj)) return()
    nome <- nome_file(rv$obj)
    rv$obj <- NULL; rv$msg <- ""
    rv$prlist <- ""
    rv$factor_res <- NULL; rv$sep_res <- NULL; rv$gr <- NULL
    for (nm in c("f_dv", "gr_y", "gr_x", "gr_gruppo", "fa_resp", "fa_cov", "pr_vars"))
      updateSelectInput(session, nm, choices = character(0))
    updateTextInput(session, "f_title", value = "")
    showNotification(sprintf(tr("File %s tolto dalla memoria."), nome), type = "message")
  })

  var_choices <- reactive({
    o <- rv$obj; if (is.null(o)) return(character(0))
    setNames(seq_len(nrow(o$vars)), sprintf("%2d. %s", seq_len(nrow(o$vars)), o$vars$name))
  })
  num_choices <- reactive({
    o <- rv$obj; if (is.null(o)) return(character(0))
    i <- which(o$vars$type == "NUMERIC")
    setNames(i, sprintf("%2d. %s", i, o$vars$name[i]))
  })
  active_cases <- reactive({
    o <- rv$obj; if (is.null(o) || !nrow(o$data)) return(integer(0))
    a <- max(1L, min(nrow(o$data), as.integer(input$f_case1 %||% 1)))
    b <- max(a,  min(nrow(o$data), as.integer(input$f_case2 %||% nrow(o$data))))
    seq.int(a, b)
  })

  set_obj <- function(o, msg = "") {
    rv$obj <- dati_sync(o); rv$msg <- msg
    updateTextInput(session, "f_title", value = o$title)
    updateNumericInput(session, "f_case1", value = 1, max = nrow(o$data))
    updateNumericInput(session, "f_case2", value = nrow(o$data), max = nrow(o$data))
    updateSelectInput(session, "f_dv",   choices = var_choices())
    # the columns of the charts page: those still present remain selected
    vc <- unname(var_choices())
    tieni <- function(id) { v <- isolate(input[[id]]); v[v %in% vc] }
    updateSelectizeInput(session, "gr_y", choices = var_choices(), selected = tieni("gr_y"))
    updateSelectInput(session, "gr_x", choices = tr_nomi(c("(nessuna)" = "", var_choices())),
                      selected = tieni("gr_x"))
    updateSelectInput(session, "gr_gruppo", choices = tr_nomi(c("(nessuno)" = "", var_choices())),
                      selected = tieni("gr_gruppo"))
    updateSelectInput(session, "fa_resp", choices = num_choices())
    updateSelectInput(session, "fa_cov",  choices = tr_nomi(c("(nessuna)" = "", num_choices())))
    updateSelectInput(session, "pr_vars", choices = var_choices(),
                      selected = head(unname(var_choices()), 12))
    if (!is.na(o$path)) {
      updateTextInput(session, "ex_dir", value = dirname(o$path))
      updateTextInput(session, "ex_name",
                      value = tools::file_path_sans_ext(basename(o$path)))
    }
  }

  # The active file for the analyses across several trials: the active cases,
  # with the file name.
  attivo_prova <- reactive({
    o <- rv$obj
    if (is.null(o) || !nrow(o$data)) return(NULL)
    list(nome = if (is.na(o$path)) (if (nzchar(o$title)) o$title else tr("file attivo"))
                else tools::file_path_sans_ext(basename(o$path)),
         file = if (is.na(o$path)) tr("(in memoria)") else o$path,
         d = dati_as_dataframe(o, cases = active_cases()))
  })
  plServer("pl1", attivo_prova, lattice = FALSE, scuro = tema_scuro)
  plServer("pl2", attivo_prova, lattice = TRUE,  scuro = tema_scuro)

  
  # ============================================================== FILES =====
  observe({
    input$f_go
    d <- input$f_dir
    if (is.null(d) || !dir.exists(d)) return()
    updateSelectInput(session, "f_sub", choices = list.dirs(d, recursive = FALSE, full.names = FALSE))
    updateSelectInput(session, "f_file", choices = list.files(d, pattern = DATI_PATTERN))
  })
  observeEvent(input$f_go, {
    if (!dir.exists(input$f_dir)) showNotification(tr("Cartella inesistente."), type = "error")
  })
  observeEvent(input$f_up, {
    updateTextInput(session, "f_dir", value = dirname(normalizePath(input$f_dir, "/", FALSE)))
  })
  observeEvent(input$f_enter, {
    req(nzchar(input$f_sub %||% ""))
    updateTextInput(session, "f_dir",
                    value = file.path(normalizePath(input$f_dir, "/", FALSE), input$f_sub))
  })

  # Opening an Excel, CSV or TXT file: it is converted into the internal
  # format, so all pages and analyses work the same way whatever the origin of
  # the data.
  apri_file <- function(path, nome, foglio = NULL) {
    tryCatch({
      rnd <- if (is.null(foglio)) rc_dati_da_excel(path, nome) else NULL
      list(o = dati_leggi(path, nome, sep = input$f_csv_sep %||% "auto",
                          dec = input$f_csv_dec %||% "auto", rnd = rnd, foglio = foglio),
           rnd = rnd)
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 12)
      NULL
    })
  }
  apri_finito <- function(a, nome, msg) {
    rnd <- a$rnd
    set_obj(a$o, if (is.null(rnd)) msg
                 else sprintf(tr("%s, scheda %s della randomizzazione"), msg, rnd$nome))
    if (is.null(rnd)) return()
    rc_riapri_risultato(rnd$riapertura, nome, da_files = TRUE)
    if (!rnd$dal_file)
      showNotification(sprintf(paste(
        tr("%s non ha la scheda Dati: il file attivo e' lo schema della prova"),
        tr("nelle colonne della maschera, senza rilievi.")), nome),
        type = "warning", duration = 12)
    # saving from SAVE / EXPORT must not overwrite the randomization file with
    # the data alone
    updateTextInput(session, "ex_name",
                    value = paste0(tools::file_path_sans_ext(nome), tr("_dati")))
  }

  # Opens the file and makes it the active file. Opened from the folder, the
  # file has a path; uploaded with Browse only its name is known, not the
  # folder: a copy stays in memory, to be saved with SAVE / EXPORT.
  f_completa <- function(path, nome, da_cartella, foglio = NULL) {
    a <- apri_file(path, nome, foglio)
    if (is.null(a)) return(invisible())
    msg <- if (da_cartella) sprintf(tr("aperto %s"), nome)
           else sprintf(tr("caricato %s (copia in memoria)"), nome)
    if (!is.null(foglio)) msg <- sprintf(tr("%s, foglio %s"), msg, foglio)
    if (da_cartella) a$o$path <- path
    else updateTextInput(session, "ex_name", value = tools::file_path_sans_ext(nome))
    apri_finito(a, nome, msg)
  }
  # An Excel file with several sheets: first the sheet to open is chosen
  # (dati_chiedi_foglio, in R/dati_tabelle.R).
  rv$f_attesa <- NULL
  f_apri_o_chiedi <- function(path, nome, da_cartella) {
    attesa <- tryCatch(dati_file_da_chiedere(path, nome), error = function(e) list())
    if (!length(attesa)) return(f_completa(path, nome, da_cartella))
    rv$f_attesa <- list(path = path, nome = nome, da_cartella = da_cartella, attesa = attesa)
    showModal(dati_finestra_fogli(attesa, prefisso = "f_foglio_", id_ok = "f_fogli_ok"))
  }
  observeEvent(input$f_fogli_ok, {
    a <- rv$f_attesa; req(a)
    removeModal(); rv$f_attesa <- NULL
    foglio <- dati_fogli_scelti(1L, a$attesa, function(k) input[[paste0("f_foglio_", k)]])[[1]]
    f_completa(a$path, a$nome, a$da_cartella, foglio)
  })

  observeEvent(input$f_open, {
    req(nzchar(input$f_file %||% ""))
    p <- file.path(normalizePath(input$f_dir, "/", FALSE), input$f_file)
    f_apri_o_chiedi(p, basename(p), da_cartella = TRUE)
  })
  observeEvent(input$f_upload, {
    f <- input$f_upload; req(f)
    if (!grepl(DATI_PATTERN, f$name[1])) {
      showNotification(tr("Selezionare un file Excel (.xlsx, .xls), CSV o TXT."), type = "error")
      return()
    }
    f_apri_o_chiedi(f$datapath[1], f$name[1], da_cartella = FALSE)
  })
  observeEvent(input$f_new, set_obj(dati_new(), tr("nuovo file vuoto")))

  observeEvent(input$f_apply_hdr, {
    if (!need_obj()) return()
    o <- rv$obj
    o$title <- input$f_title
    set_obj(o, tr("titolo aggiornato"))
  })
  observeEvent(input$f_allcases, {
    if (!need_obj()) return()
    updateNumericInput(session, "f_case1", value = 1)
    updateNumericInput(session, "f_case2", value = nrow(rv$obj$data))
  })

  output$f_info <- renderText({
    if (is.null(rv$obj)) tr("Nessun file attivo.") else dati_info(rv$obj)
  })

  output$f_vars <- DT::renderDT({
    o <- rv$obj; req(o)
    tr_nomi(data.frame(N = seq_len(nrow(o$vars)), Nome = o$vars$name, Tipo = o$vars$type,
                       Larghezza = o$vars$width, Decimali = o$vars$decimals,
                       stringsAsFactors = FALSE))
  }, selection = "none", rownames = FALSE,
  editable = list(target = "cell", disable = list(columns = 0)),
  options = list(pageLength = 25, dom = "tip"))

  observeEvent(input$f_vars_cell_edit, {
    if (!need_obj()) return()
    e <- input$f_vars_cell_edit; o <- rv$obj
    r <- e$row; cl <- e$col; v <- trimws(as.character(e$value))
    fld <- c("N", "name", "type", "width", "decimals")[cl + 1]
    if (fld == "name") {
      if (!nzchar(v)) { showNotification(tr("Il nome non puo' essere vuoto."), type = "warning"); return() }
      o$vars$name[r] <- v
    }
    if (fld == "type") {
      tp <- toupper(v)
      if (!tp %in% c("NUMERIC", "TEXT")) {
        showNotification(tr("Il tipo deve essere NUMERIC oppure TEXT."), type = "warning"); return()
      }
      if (tp != o$vars$type[r]) {
        x <- o$data[[r]]
        if (tp == "TEXT") {
          o$data[[r]] <- ifelse(is.na(x), NA_character_, as.character(x))
        } else {
          n <- suppressWarnings(as.numeric(gsub(",", ".", trimws(x))))
          persi <- sum(is.na(n) & !is.na(x) & nzchar(trimws(x)))
          if (persi)
            showNotification(sprintf(tr("%d valori non numerici sono diventati mancanti."), persi),
                             type = "warning", duration = 10)
          o$data[[r]] <- n
          o$vars$decimals[r] <- .guess_decimals(n)
        }
        o$vars$type[r] <- tp
      }
    }
    if (fld == "width")    o$vars$width[r]    <- max(1L, suppressWarnings(as.integer(v)) %||% 1L)
    if (fld == "decimals") o$vars$decimals[r] <- max(0L, suppressWarnings(as.integer(v)) %||% 0L)
    set_obj(o, tr("definizione variabile aggiornata"))
  })

  observeEvent(input$f_nv_add, {
    if (!need_obj()) return()
    req(nzchar(input$f_nv_name))
    o <- tryCatch(dati_add_var(rv$obj, input$f_nv_name, input$f_nv_type,
                               as.integer(input$f_nv_width), as.integer(input$f_nv_dec)),
                  error = function(e) { showNotification(conditionMessage(e),
                                                         type = "error", duration = 12); NULL })
    if (!is.null(o)) { set_obj(o, tr("variabile aggiunta"))
      updateTextInput(session, "f_nv_name", value = "") }
  })
  observeEvent(input$f_dv_go, {
    if (!need_obj()) return()
    req(nzchar(input$f_dv %||% ""))
    set_obj(dati_drop_var(rv$obj, as.integer(input$f_dv)), tr("variabile eliminata"))
  })

  # ============================================= DATA ENTRY AND EDITING =====
  output$se_table <- DT::renderDT({
    o <- rv$obj; req(o)
    d <- o$data; names(d) <- sprintf("%d. %s", seq_len(ncol(d)), o$vars$name)
    d
  }, selection = "multiple", rownames = TRUE,
  editable = list(target = "cell"),
  options = list(pageLength = 25, scrollX = TRUE))

  observeEvent(input$se_table_cell_edit, {
    if (!need_obj()) return()
    e <- input$se_table_cell_edit; o <- rv$obj
    j <- e$col; if (j < 1 || j > ncol(o$data)) return()
    val <- as.character(e$value)
    if (o$vars$type[j] == "TEXT") {
      o$data[[j]][e$row] <- if (nzchar(trimws(val))) val else NA_character_
    } else {
      v <- suppressWarnings(as.numeric(gsub(",", ".", val)))
      o$data[[j]][e$row] <- if (is.na(v) && nzchar(trimws(val))) {
        showNotification(tr("Valore non numerico: impostato come mancante."), type = "warning")
        NA_real_ } else v
    }
    rv$obj <- o; rv$msg <- tr("dato modificato")
  })

  observeEvent(input$se_add, {
    if (!need_obj()) return()
    set_obj(dati_add_cases(rv$obj, as.integer(input$se_nadd)), tr("casi aggiunti"))
  })
  observeEvent(input$se_del, {
    if (!need_obj()) return()
    sel <- input$se_table_rows_selected
    if (!length(sel)) { showNotification(tr("Selezionare le righe da eliminare."),
                                         type = "warning"); return() }
    o <- rv$obj
    o$data <- o$data[-sel, , drop = FALSE]; o$flags <- o$flags[-sel]
    rownames(o$data) <- NULL
    set_obj(o, sprintf(tr("%d casi eliminati"), length(sel)))
  })

  
  # ============================================================ SORTING =====
  output$so_keys <- renderUI({
    ch <- tr_nomi(c("(nessuna)" = "", var_choices()))
    ordini <- tr_nomi(c("Crescente (dal minore al maggiore)" = "crescente",
                        "Decrescente (dal maggiore al minore)" = "decrescente"))
    lapply(1:8, function(i) fluidRow(
      column(6, selectInput(paste0("so_k", i), paste(tr("Chiave"), i), choices = ch)),
      column(6, selectInput(paste0("so_d", i), tr("Ordine"), choices = ordini,
                            selectize = FALSE))))
  })
  observeEvent(input$so_run, {
    if (!need_obj()) return()
    keys <- integer(0); desc <- logical(0)
    for (i in 1:8) {
      k <- input[[paste0("so_k", i)]]
      if (!is.null(k) && nzchar(k)) {
        o <- input[[paste0("so_d", i)]]
        keys <- c(keys, as.integer(k))
        desc <- c(desc, identical(o, "decrescente") || isTRUE(o))
      }
    }
    if (!length(keys)) { showNotification(tr("Indicare almeno una chiave."), type = "warning"); return() }
    set_obj(dati_sort(rv$obj, keys, desc),
            sprintf(tr("ordinato su %d chiavi"), length(keys)))
  })
  output$so_preview <- DT::renderDT({
    o <- rv$obj; req(o)
    d <- o$data; names(d) <- o$vars$name; d
  }, selection = "none", options = list(pageLength = 15, scrollX = TRUE))
  
  # ============================================================= CHARTS =====
  # The chart is built with "Create the chart" (R/grafici.R) 
  output$gr_aiuto <- renderUI(helpText(grafici_aiuto(input$gr_tipo %||% "boxplot")))
  rv$gr <- NULL
  gr_nomi <- function(idx) {
    o <- rv$obj
    if (is.null(o)) return(character(0))
    i <- suppressWarnings(as.integer(idx))
    o$vars$name[i[!is.na(i) & i >= 1L & i <= nrow(o$vars)]]
  }
  gr_nome1 <- function(idx) { n <- gr_nomi(idx); if (length(n)) n[1] else "" }
  gr_opzioni <- function()
    list(tipo = input$gr_tipo %||% "boxplot", y = gr_nomi(input$gr_y),
         x = gr_nome1(input$gr_x), gruppo = gr_nome1(input$gr_gruppo),
         titolo = input$gr_titolo %||% "", xlab = input$gr_xlab %||% "",
         ylab = input$gr_ylab %||% "", palette = input$gr_palette %||% "classica",
         barre = input$gr_barre %||% "se", valori = isTRUE(input$gr_valori),
         retta = !isFALSE(input$gr_retta), ordina = isTRUE(input$gr_ordina))
  observeEvent(input$gr_crea, {
    if (!need_obj()) return()
    opz <- gr_opzioni()
    d <- dati_as_dataframe(rv$obj, cases = active_cases())
    g <- tryCatch(grafici_crea(d, opz), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 12)
      NULL
    })
    if (is.null(g)) return()
    rv$gr <- list(d = d, opz = opz, nota = g$nota)
  })
  output$gr_plot <- renderPlot({
    s <- rv$gr
    validate(need(!is.null(s),
                  tr("Scegliere il tipo di grafico e le colonne, poi premere 'Crea il grafico'.")))
    grafici_disegna(grafici_crea(s$d, s$opz, scuro = tema_scuro()))
  }, res = 96)
  output$gr_nota <- renderText({
    s <- rv$gr
    if (is.null(s)) "" else s$nota
  })
  # the chart for the files: the one created or, if none yet, the current choices
  gr_scelte <- function() {
    s <- rv$gr
    if (is.null(s)) {
      req(rv$obj)
      s <- list(d = dati_as_dataframe(rv$obj, cases = active_cases()), opz = gr_opzioni())
    }
    s
  }
  gr_per_file <- function() {
    s <- gr_scelte()
    grafici_crea(s$d, s$opz, scuro = FALSE)
  }
  gr_file <- function(ext)
    paste0(tr("grafico_"), gsub("[^A-Za-z0-9]+", "_", (rv$gr$opz$tipo %||% input$gr_tipo) %||% ""),
           "_", Sys.Date(), ext)
  output$gr_pdf <- downloadHandler(
    filename = function() gr_file(".pdf"), contentType = "application/pdf",
    content = function(file) grafici_pdf(gr_per_file(), file, input$gr_formato %||% "a4o"))
  output$gr_png <- downloadHandler(
    filename = function() gr_file(".png"), contentType = "image/png",
    content = function(file) grafici_png(gr_per_file(), file, input$gr_formato %||% "a4o"))
  # the R script that redraws the chart (since 10/12/2026): same data, same choices
  output$gr_codice <- downloadHandler(
    filename = function() gr_file(".R"), contentType = "text/plain",
    content = function(file) {
      s <- gr_scelte()
      testo <- grafici_codice(s$d, s$opz, input$gr_formato %||% "a4o",
                              origine = if (is.null(rv$obj)) "" else nome_file(rv$obj))
      con <- base::file(file, open = "w", encoding = "UTF-8")
      on.exit(close(con))
      writeLines(testo, con)
    })
  
  # ===================================================== DATA ANALYSIS ======
  # The two analyses work directly on the program's active file, the one
  # opened from FILES (Excel, CSV or TXT). The calculation engine is in
  # R/elaborazione.R and is the original code of the scripts.
  
  elab_df <- reactive({
    o <- rv$obj; if (is.null(o) || !nrow(o$data)) return(NULL)
    dati_as_dataframe(o, cases = active_cases())
  })
  
  elab_var_idx <- function(o, lattice = FALSE) {
    escludi <- c("note", "data", "id", "genotipo", "plot", "campo", "spigatura")
    if (lattice) escludi <- c(escludi, "block", "blocco", "rep", "replica")
    which(o$vars$type == "NUMERIC" & !tolower(o$vars$name) %in% escludi)
  }
  elab_n_valori <- function(o, idx, cases)
    vapply(idx, function(j) sum(!is.na(o$data[[j]][cases])), integer(1))
  
  elab_choices <- function(o, cases, lattice = FALSE) {
    idx <- elab_var_idx(o, lattice)
    if (!length(idx)) return(character(0))
    nm <- o$vars$name[idx]
    n  <- elab_n_valori(o, idx, cases)
    setNames(nm, ifelse(n > 0, sprintf(tr("%s  [%d valori]"), nm, n),
                        sprintf(tr("%s  [VUOTA]"), nm)))
  }
  
  src_text <- function() {
    o <- rv$obj
    if (is.null(o)) return(tr("Nessun file attivo: aprirne uno da FILES."))
    d <- elab_df()
    cs  <- active_cases()
    idx <- elab_var_idx(o)
    n   <- elab_n_valori(o, idx, cs)
    base <- sprintf(tr("File   : %s\nTitolo : %s\nRighe elaborate: %d di %d   Colonne: %d\nCaratteri quantitativi con dati: %d su %d"),
                    nome_file(o),
                    o$title, nrow(d), nrow(o$data), ncol(d), sum(n > 0), length(idx))
    if (length(idx) && !any(n > 0))
      base <- paste0(base,
                     tr("\n\nATTENZIONE: nel file i rilievi non sono ancora stati inseriti.\n"),
                     tr("Le variabili numeriche sono tutte vuote, quindi non c'e' nulla da\n"),
                     tr("elaborare. Inserire i dati da 'Immissione e correzione dei dati' oppure\n"),
                     tr("aprire da FILES il file con i rilievi prima di lanciare l'elaborazione."))
    base
  }
  output$e1_src <- renderText(src_text())
  output$e2_src <- renderText(src_text())
  
  # filling the drop-down menus at every change of the active file
  observeEvent(elab_df(), {
    d <- elab_df(); req(d)
    cols <- colnames(d)
    sel_id     <- elaborazione_id_default(cols)
    sel_codice <- elaborazione_codice_default(cols)
    for (p in c("e1", "e2")) {
      updateSelectInput(session, paste0(p, "_codice"),
                        choices = tr_nomi(c("[Numerazione dai genotipi]" = ELAB_CODICE_DA_ID, cols)),
                        selected = sel_codice)
      updateSelectInput(session, paste0(p, "_id"),     choices = cols, selected = sel_id)
      updateSelectInput(session, paste0(p, "_rep"),
                        choices = tr_nomi(c("[Dall'ordine delle righe]" = ELAB_REP_DA_RIGHE, cols)),
                        selected = elaborazione_rep_default(cols))
      updateSelectInput(session, paste0(p, "_f2"), choices = tr_nomi(c("[Nessuno]" = "", cols)), selected = "")
      updateSelectInput(session, paste0(p, "_f3"), choices = tr_nomi(c("[Nessuno]" = "", cols)), selected = "")
    }
    updateCheckboxGroupInput(session, "e1_traits",
                             choices = elab_choices(rv$obj, active_cases(), lattice = FALSE),
                             selected = character(0))
    updateCheckboxGroupInput(session, "e2_traits",
                             choices = elab_choices(rv$obj, active_cases(), lattice = TRUE),
                             selected = character(0))
  }, ignoreNULL = TRUE)
  
  output$e2_blocks <- renderUI({
    d <- elab_df(); req(d)
    cols <- colnames(d)
    n <- max(1L, min(4L, as.integer(input$e2_nblocks %||% 1)))
    fluidRow(lapply(seq_len(n), function(i)
      column(3, selectInput(paste0("e2_block", i),
                            sprintf(tr("Blocco Incompleto %d:"), i), choices = cols,
                            selected = elaborazione_block_default(cols, i)))))
  })
  
  run_elab <- function(prefix, lattice) {
    d <- elab_df()
    if (is.null(d)) { showNotification(tr("Aprire prima un file dati (FILES)."),
                                       type = "warning"); return(NULL) }
    traits <- input[[paste0(prefix, "_traits")]]
    if (!length(traits)) { showNotification(tr("Selezionare almeno un carattere."),
                                            type = "warning"); return(NULL) }
    # Without this check, with traits that have no data the analysis ended by
    # announcing "Analysis completed successfully" and returned a table with
    # only the genotype code and ID columns, without explaining why.
    vuoti <- traits[vapply(traits, function(t) all(is.na(d[[t]])), logical(1))]
    if (length(vuoti) == length(traits)) {
      showNotification(HTML(paste0(
        tr("<b>Nessun dato nei caratteri selezionati.</b><br>"),
        tr("Nel file attivo queste variabili sono vuote:<br><i>"),
        paste(vuoti, collapse = ", "), "</i><br><br>",
        tr("Inserire i rilievi da <b>Immissione e correzione dei dati</b> oppure aprire "),
        tr("da <b>FILES</b> il file che li contiene, poi ripetere l'elaborazione."))),
        type = "error", duration = NULL)
      return(NULL)
    }
    if (length(vuoti))
      showNotification(paste(tr("Caratteri senza dati, ignorati nei calcoli:"),
                             paste(vuoti, collapse = ", ")),
                       type = "warning", duration = 12)
    design <- if (lattice) (input$e2_design %||% "RCBD") else "RCBD"
    mapped_blocks <- character(0)
    if (lattice && identical(design, "Lattice")) {
      n <- max(1L, min(4L, as.integer(input$e2_nblocks %||% 1)))
      for (i in seq_len(n)) {
        b <- input[[paste0("e2_block", i)]]
        if (!is.null(b) && b %in% colnames(d)) mapped_blocks <- c(mapped_blocks, b)
      }
    }
    id_notif <- showNotification(tr("Elaborazione matematica in corso..."), duration = NULL,
                                 closeButton = FALSE, type = "message")
    on.exit(removeNotification(id_notif), add = TRUE)
    
    res <- tryCatch(
      elaborazione_run(d,
                       id_col = input[[paste0(prefix, "_id")]],
                       codice_col = input[[paste0(prefix, "_codice")]],
                       traits = traits,
                       f2_col = input[[paste0(prefix, "_f2")]] %||% "",
                       f3_col = input[[paste0(prefix, "_f3")]] %||% "",
                       design = design, mapped_blocks = mapped_blocks,
                       rep_col = input[[paste0(prefix, "_rep")]]),
      error = function(e) { showNotification(conditionMessage(e), type = "error",
                                             duration = 15); NULL })
    if (is.null(res)) return(NULL)
    
    for (n in res$note) showNotification(n, type = "warning", duration = 15)
    if (nrow(res$heritability))
      showNotification(tr("Analisi terminata correttamente senza interruzioni!"),
                       type = "message", duration = 5)
    elab_5_cifre(res)
  }
  
  .cinque_cifre <- function(x) {
    if (is.numeric(x)) return(signif(x, 5))
    if (!is.character(x)) return(x)
    n <- suppressWarnings(as.numeric(x))
    ok <- !is.na(n) & !is.na(x)
    x[ok] <- vapply(n[ok], function(v)
      format(signif(v, 5), trim = TRUE, scientific = FALSE), character(1))
    x
  }
  elab_5_cifre <- function(res) {
    if (is.null(res)) return(res)
    if (!is.null(res$blue_blup)) {
      b <- res$blue_blup
      tenere <- c(tr("codice genotipo"), "ID")
      for (j in setdiff(names(b), tenere)) b[[j]] <- .cinque_cifre(b[[j]])
      res$blue_blup <- b
    }
    if (!is.null(res$heritability) && nrow(res$heritability))
      res$heritability$heritability <- .cinque_cifre(res$heritability$heritability)
    if (!is.null(res$descr)) res$descr <- .cinque_cifre(res$descr)
    res
  }
  
  observeEvent(input$e1_run, rv$elab1 <- run_elab("e1", lattice = FALSE))
  observeEvent(input$e2_run, rv$elab2 <- run_elab("e2", lattice = TRUE))
  
  elab_outputs <- function(prefix, store) {
    res_of <- function() rv[[store]]
    output[[paste0(prefix, "_blue")]] <- DT::renderDT({
      req(res_of()); res_of()$blue_blup
    }, selection = "none", rownames = FALSE, options = list(pageLength = 25, scrollX = TRUE))
    output[[paste0(prefix, "_descr")]] <- DT::renderDT({
      req(res_of())
      tr_colonne(data.frame(Indice = rownames(res_of()$descr), res_of()$descr, row.names = NULL,
                            check.names = FALSE), "Indice")
    }, selection = "none", rownames = FALSE, options = list(pageLength = 20, scrollX = TRUE))
    output[[paste0(prefix, "_her")]] <- DT::renderDT({
      req(res_of()); res_of()$heritability
    }, selection = "none", rownames = FALSE)
    output[[paste0(prefix, "_anova")]] <- renderText(elab_anova_preview(res_of()))
    
    output[[paste0(prefix, "_dl_descr")]] <- downloadHandler(
      filename = function() "descriptive_stat.csv",
      content = function(file) { req(res_of()); elab_write_descr(res_of(), file) })
    output[[paste0(prefix, "_dl_her")]] <- downloadHandler(
      filename = function() "heritability.csv",
      content = function(file) { req(res_of()); elab_write_her(res_of(), file) })
    output[[paste0(prefix, "_dl_blue")]] <- downloadHandler(
      filename = function() "BLUE_BLUP_results.csv",
      content = function(file) { req(res_of()); elab_write_blue(res_of(), file) })
    output[[paste0(prefix, "_dl_xlsx")]] <- downloadHandler(
      filename = function() paste0(tr("Report_Completo_Dati_"), Sys.Date(), ".xlsx"),
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      content = function(file) { req(res_of()); elab_write_xlsx(res_of(), file) })
    output[[paste0(prefix, "_dl_txt")]] <- downloadHandler(
      filename = function() paste0(tr("Report_Completo_Dati_"), Sys.Date(), ".txt"),
      content = function(file) {
        req(res_of()); r <- res_of()
        tab_scrivi_txt_multi(tr_nomi(list(
          "Statistiche descrittive" = tr_colonne(data.frame(Indice = rownames(r$descr), r$descr,
                                                            row.names = NULL, check.names = FALSE),
                                                 "Indice"),
          "Ereditabilita'" = r$heritability,
          "BLUE e BLUP" = r$blue_blup)), file)
      })
  }
  elab_outputs("e1", "elab1")
  elab_outputs("e2", "elab2")
  
  # ============================================================= FACTOR =====
  output$fa_desc <- renderText({
    tr(FACTOR_DESIGNS$desc[FACTOR_DESIGNS$id == as.integer(input$fa_design)])
  })
  output$fa_uso <- renderUI({
    u <- FACTOR_DESIGNS$uso[FACTOR_DESIGNS$id == as.integer(input$fa_design)]
    if (!length(u) || is.na(u)) return(NULL)
    div(class = "fa-uso", strong(tr("Quando usarlo:")), " ", tr(u))
  })
  output$fa_roles <- renderUI({
    roles <- factor_design_roles(as.integer(input$fa_design))
    ch <- var_choices()
    lapply(roles, function(r)
      selectInput(paste0("fa_role_", r), tr(FACTOR_ROLE_LABEL[[r]]), choices = ch))
  })
  observeEvent(input$fa_design, {
    roles <- factor_design_roles(as.integer(input$fa_design))
    fr <- setdiff(roles, "R")
    updateSelectInput(session, "fa_sep_role",
                      choices = setNames(fr, vapply(fr, function(r) tr(FACTOR_ROLE_LABEL[[r]]),
                                                    character(1))))
  })
  
  observeEvent(input$fa_run, {
    if (!need_obj()) return()
    o <- rv$obj
    did <- as.integer(input$fa_design)
    roles <- factor_design_roles(did)
    rvars <- setNames(lapply(roles, function(r) {
      i <- input[[paste0("fa_role_", r)]]
      if (is.null(i) || !nzchar(i)) NULL else as.integer(i)
    }), roles)
    if (any(vapply(rvars, is.null, logical(1)))) {
      showNotification(tr("Assegnare una variabile a ogni ruolo."), type = "error"); return() }
    sub <- o; sub$data <- o$data[active_cases(), , drop = FALSE]
    res <- tryCatch(factor_run(sub, did, rvars,
                                     response = as.integer(input$fa_resp),
                                     covariate = if (nzchar(input$fa_cov %||% "")) as.integer(input$fa_cov) else NULL,
                                     custom_model = input$fa_custom,
                                     estimate_missing = isTRUE(input$fa_miss)),
                    error = function(e) { showNotification(conditionMessage(e),
                                                           type = "error", duration = 15); NULL })
    rv$factor_res <- res; rv$sep_res <- NULL
  })
  
  output$fa_anova <- renderText({
    if (is.null(rv$factor_res)) tr("Impostare il disegno e premere 'Esegui ANOVA'.")
    else factor_report(rv$factor_res)
  })
  output$fa_dl <- downloadHandler(
    filename = function() sprintf("ANOVA_%s.txt", format(Sys.Date(), "%Y%m%d")),
    content = function(file) writeLines(factor_report(rv$factor_res), file))
  fa_tabelle <- function() {
    res <- rv$factor_res
    validate(need(!is.null(res), tr("Eseguire prima l'ANOVA.")))
    r <- input$fa_sep_role
    if (is.null(r) || !nzchar(r)) r <- setdiff(res$roles, "R")[1]
    tr_nomi(list(ANOVA = res$table, Medie = factor_means(res, r)))
  }
  fa_nome <- function(ext) sprintf("ANOVA_%s.%s", format(Sys.Date(), "%Y%m%d"), ext)
  output$fa_tab_xlsx <- downloadHandler(
    filename = function() fa_nome("xlsx"),
    content = function(file) tab_scrivi_xlsx(fa_tabelle(), file))
  output$fa_tab_csv <- downloadHandler(
    filename = function() fa_nome("csv"),
    content = function(file) tab_scrivi_csv_multi(fa_tabelle(), file))
  output$fa_tab_txt <- downloadHandler(
    filename = function() fa_nome("txt"),
    content = function(file) tab_scrivi_txt_multi(fa_tabelle(), file))
  
  output$fa_means <- DT::renderDT({
    res <- rv$factor_res; req(res)
    r <- input$fa_sep_role
    if (is.null(r) || !nzchar(r)) r <- setdiff(res$roles, "R")[1]
    m <- factor_means(res, r)
    k <- names(m) %in% tr(c("Media", "Media corretta"))
    m[k] <- round(m[k], 4); m
  }, selection = "none", rownames = FALSE, options = list(pageLength = 25))
  
  observeEvent(input$fa_sep, {
    res <- rv$factor_res
    if (is.null(res)) { showNotification(tr("Eseguire prima l'ANOVA."), type = "warning"); return() }
    rv$sep_res <- tryCatch(factor_mean_separation(res, input$fa_sep_role,
                                                 input$fa_sep_test, as.numeric(input$fa_alpha)),
                           error = function(e) { showNotification(conditionMessage(e),
                                                                  type = "error", duration = 12); NULL })
  })
  output$fa_sep_lab <- renderText({
    if (is.null(rv$sep_res)) "" else rv$sep_res$label })
  output$fa_sep_tab <- DT::renderDT({
    req(rv$sep_res)
    g <- rv$sep_res$groups; g[[tr("Media")]] <- round(g[[tr("Media")]], 4); g
  }, selection = "none", rownames = FALSE, options = list(pageLength = 30))
  
  output$fa_plot <- renderPlot({
    res <- rv$factor_res; req(res)
    r <- input$fa_sep_role
    if (is.null(r) || !nzchar(r)) r <- setdiff(res$roles, "R")[1]
    d <- res$data
    ggplot(d, aes(x = .data[[r]], y = .data$y)) +
      geom_boxplot(fill = "#cfe0f0", colour = "#1b3a5c", outlier.colour = "#b03a2e") +
      stat_summary(fun = mean, geom = "point", shape = 18, size = 3, colour = "#b03a2e") +
      labs(x = res$role_vars[[r]], y = res$response,
           title = sprintf(tr("%s per %s"), res$response, res$role_vars[[r]])) +
      theme_minimal(base_size = 13) + tema_ggplot(tema_scuro())
  })
  
  # ================================================ RCBD RANDOMIZATION ======
  # The list of plots, derived from the field grid. It is the only source:
  # number matrix, CSV/TXT exports and Excel sheet all read from here, so they
  # cannot disagree with what is seen on the grid.
  rc_parcelle <- reactive({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap)) return(NULL)
    k <- which(!is.na(cap$posizione))
    if (!length(k)) return(NULL)
    d <- data.frame(rip = cap$rip[k], trattamento = cap$posizione[k],
                    nome = cap$nome[k], macchina = cap$macchina[k],
                    campo = cap$campo[k], occorrenza = cap$occorrenza[k],
                    stringsAsFactors = FALSE)
    d[order(d$rip, d$campo), , drop = FALSE]
  })
  
  rc_blocchi <- reactive({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap) || !cap$altezza) return(NULL)
    b <- cap$bande
    if (is.null(b))
      return(list(list(righe = seq_len(cap$altezza), etichetta = NULL)))
    fine <- c(which(diff(b) != 0L), length(b))
    inizio <- c(1L, utils::head(fine, -1) + 1L)
    lapply(seq_along(fine), function(i)
      list(righe = inizio[i]:fine[i], etichetta = b[fine[i]]))
  })
  
  rc_elenco <- reactive({
    d <- rc_parcelle()
    if (is.null(d)) return(NULL)
    tr_nomi(data.frame(Ripetizione = as.integer(d$rip), Trattamento = as.integer(d$trattamento),
                       Parcella = as.integer(d$campo), Macchina = as.integer(d$macchina),
                       Genotipo = d$nome, stringsAsFactors = FALSE))
  })

  aex_schema <- reactive({
    d <- rc_parcelle()
    if (is.null(d)) return(NULL)
    data.frame(rep = as.numeric(d$rip), trt = as.numeric(d$trattamento),
               plot = as.numeric(d$campo), name = d$nome,
               stringsAsFactors = FALSE)
  })
  
  # ---- Data Matrix --------------------------------------------------------
  # One line per entry of the names file, with the machine number and the
  # field number it has in each replicate. The treatment number is the
  # position in the file, and distinguishes the repeated checks.
  rc_matrice <- reactive({
    d <- rc_parcelle(); cap <- session$userData$rcbd_capture()
    if (is.null(d) || is.null(cap)) return(NULL)
    m <- tr_nomi(data.frame(Trattamento = seq_along(cap$nomi), Genotipo = cap$nomi,
                            stringsAsFactors = FALSE))
    mac <- list(); cam <- list()
    for (r in sort(unique(d$occorrenza))) {
      s <- d[d$occorrenza == r & !is.na(d$trattamento), , drop = FALSE]
      vm <- rep(NA_integer_, nrow(m)); vc <- rep(NA_integer_, nrow(m))
      dentro <- s$trattamento >= 1 & s$trattamento <= nrow(m)
      vm[s$trattamento[dentro]] <- s$macchina[dentro]
      vc[s$trattamento[dentro]] <- s$campo[dentro]
      mac[[paste0(tr("Rip_"), r, tr("_Macchina"))]] <- vm
      cam[[paste0(tr("Rip_"), r, tr("_Campo"))]]    <- vc
    }
    for (nm in names(mac)) m[[nm]] <- mac[[nm]]
    for (nm in names(cam)) m[[nm]] <- cam[[nm]]
    m
  })
  
  rc_tabella_html <- function(m) {
    al <- ifelse(vapply(m, is.numeric, logical(1)), "text-align: right;", "text-align: left;")
    val <- lapply(m, function(v) { s <- as.character(v); s[is.na(v)] <- ""; s })
    tags$table(
      class = "table shiny-table table- table-bordered spacing-s", style = "width:auto;",
      tags$thead(tags$tr(lapply(seq_along(m), function(j) tags$th(style = al[j], names(m)[j])))),
      tags$tbody(lapply(seq_len(nrow(m)), function(i)
        tags$tr(lapply(seq_along(m), function(j) tags$td(style = al[j], val[[j]][i]))))))
  }
  output$tabella1 <- renderUI({
    m <- rc_matrice()
    if (is.null(m)) return(NULL)
    tit <- nome_prova_corrente()
    tagList(if (nzchar(tit)) div(class = "titolo-prova", tit), rc_tabella_html(m))
  })
  
  # ---- the two "Generate Tables" buttons ----------------------------------
  rc_ferma <- function(msg) {
    showNotification(msg, type = "error", duration = 12); NULL
  }
  
  rc_leggi_nomi <- function(f, tratt) {
    v <- tryCatch(rr_righe(f$datapath[[1]]), error = function(e) NULL)
    if (is.null(v)) return(NULL)
    v <- trimws(v, whitespace = "[\\h\\v]")
    v <- v[nzchar(v)]
    if (!length(v)) return(NULL)
    if (length(v) > tratt)
      showNotification(sprintf(
        tr("Il file dei nomi ha %d righe: si usano le prime %d."),
        length(v), tratt), type = "warning")
    if (length(v) < tratt)
      showNotification(sprintf(paste(
        tr("Il file dei nomi ha %d righe ma i trattamenti sono %d: i trattamenti"),
        tr("da %d a %d restano senza nome e sulla griglia portano il loro numero"),
        tr("fra parentesi. Probabilmente e' il file di un'altra annata.")),
        length(v), tratt, length(v) + 1L, tratt),
        type = "warning", duration = 20)
    length(v) <- tratt          # shortens or lengthens with NA
    v
  }
  
  #' Warns when the layout is not a randomized block, i.e. when in a replicate
  #' the same treatment appears more than once (and therefore does not appear
  #' at all in another one).
  rc_avvisa_blocchi <- function(cap) {
    k <- !is.na(cap$posizione)
    if (!any(k)) return(invisible(NULL))
    t <- table(cap$posizione[k], cap$rip[k])
    if (all(t == 1L)) return(invisible(NULL))
    showNotification(sprintf(paste(
      tr("Attenzione: %d trattamenti non compaiono una volta sola in ogni"),
      tr("ripetizione. Lo schema non e' un blocco randomizzato.")),
      sum(apply(t, 1, function(v) any(v != 1L)))),
      type = "warning", duration = 12)
  }
  
  #' Checks common to the two buttons. Returns the error message, or NULL if
  #' everything is fine.
  rc_controlla <- function(larghezza, rip, tratt) {
    if (is.na(larghezza) || larghezza < 1L) return(tr("La base sperimentale deve essere almeno 1."))
    if (is.na(rip) || rip < 1L)   return(tr("Le ripetizioni devono essere almeno 1."))
    if (is.na(tratt) || tratt < 1L) return(tr("I trattamenti devono essere almeno 1."))
    NULL
  }
  
  #' If the base does not divide the plots, the top row stays incomplete: it
  #' is not an error, but the replicates no longer fall on whole rows.
  rc_avvisa_base <- function(larghezza, rip, tratt) {
    if ((rip * tratt) %% larghezza == 0L) return(invisible(NULL))
    d <- which((rip * tratt) %% seq_len(rip * tratt) == 0)
    showNotification(sprintf(paste(
      tr("La base sperimentale (%d) non divide le %d parcelle: la fila in cima"),
      tr("resta incompleta. Basi che tornano: %s.")),
      larghezza, rip * tratt,
      paste(utils::head(d[d <= 30], 12), collapse = ", ")),
      type = "warning", duration = 12)
  }
  
  observeEvent(input$genera1, {
    if (is.null(input$fileGen1)) return(rc_ferma(tr("Manca il file dei nomi.")))
    larghezza <- as.integer(input$larghezza1 %||% 1L)
    rip       <- as.integer(input$ripetizioni1 %||% 1L)
    tratt     <- as.integer(input$trattamenti1 %||% 1L)
    n0        <- as.integer(input$numeroIniziale1 %||% 1L)
    if (is.na(n0)) n0 <- 1L
    err <- rc_controlla(larghezza, rip, tratt)
    if (!is.null(err)) return(rc_ferma(err))
    nomi <- rc_leggi_nomi(input$fileGen1, tratt)
    if (is.null(nomi)) return(rc_ferma(tr("Il file dei nomi e' vuoto o non si riesce a leggere.")))
    rc_avvisa_base(larghezza, rip, tratt)
    
    metodo  <- input$rc_metodo %||% "sezioni"
    sezioni <- suppressWarnings(as.integer(input$rc_sezioni %||% 0L))
    if (is.na(sezioni) || sezioni < 1L) sezioni <- rip
    cap <- rc_costruisci(nomi, larghezza, rip, tratt, n0, metodo, sezioni,
                         macchina_dal_basso = casella_dal_basso(input$rc_inverti_macchina))
    cap <- rc_dati_prova(cap, input$fileGen1)
    session$userData$rcbd_capture(cap)
    rc_avvisa_blocchi(cap)
    showNotification(sprintf(
      tr("Randomizzazione %s: %d parcelle, %d ripetizioni%s."),
      switch(metodo, punteggio = tr("a punteggio"), sequenziale = tr("sequenziale"),
             tr("a sezioni")),
      rip * tratt, rip,
      if (identical(metodo, "sezioni")) sprintf(tr(", %d sezioni"), sezioni) else ""),
      type = "message")
  })
  
  # In advanced mode the positions are decided by the TXT positions file:
  # each row carries the field number of a plot, and the rows are read in
  # groups as large as the replicates, one group per genotype in the order of
  # the names file.
  observeEvent(input$genera2, {
    if (is.null(input$fileGen2)) return(rc_ferma(tr("Manca il file TXT dei nomi.")))
    if (is.null(input$fileGen3)) return(rc_ferma(tr("Manca il file TXT delle posizioni.")))
    larghezza <- as.integer(input$larghezza2 %||% 1L)
    rip       <- as.integer(input$ripetizioni2 %||% 1L)
    tratt     <- as.integer(input$trattamenti2 %||% 1L)
    n0        <- as.integer(input$numeroIniziale2 %||% 1L)
    if (is.na(n0)) n0 <- 1L
    err <- rc_controlla(larghezza, rip, tratt)
    if (!is.null(err)) return(rc_ferma(err))
    nomi <- rc_leggi_nomi(input$fileGen2, tratt)
    if (is.null(nomi)) return(rc_ferma(tr("Il file dei nomi e' vuoto o non si riesce a leggere.")))
    
    sch <- suppressWarnings(as.integer(unlist(strsplit(
      tryCatch(readLines(input$fileGen3$datapath[[1]], warn = FALSE),
               error = function(e) character(0)), "[ \t;,]+"))))
    sch <- sch[!is.na(sch)]
    atteso <- rip * tratt
    if (!length(sch))
      return(rc_ferma(tr("Il file delle posizioni e' vuoto, non contiene numeri o non si riesce a leggere.")))
    if (anyDuplicated(sch))
      return(rc_ferma(sprintf(
        tr("Nel file delle posizioni il numero %d compare piu' di una volta."),
        sch[anyDuplicated(sch)])))
    # If the numbers do not add up, it does not stop: it says what is missing
    # and places what is there. The original programs did this, and it happens
    # to have a positions file for a trial with more or fewer replicates than
    # those given.
    if (length(sch) != atteso) {
      msg <- sprintf(paste(tr("Il file delle posizioni ha %d numeri, ma con %d trattamenti"),
                           tr("e %d ripetizioni ne servirebbero %d")),
                     length(sch), tratt, rip, atteso)
      if (length(sch) %% rip == 0L)
        msg <- sprintf(tr("%s: queste posizioni sono di una prova a %d trattamenti."),
                       msg, length(sch) %/% rip)
      else if (length(sch) %% tratt == 0L)
        msg <- sprintf(tr("%s: queste posizioni sono di una prova a %d ripetizioni."),
                       msg, length(sch) %/% tratt)
      else msg <- paste0(msg, ".")
      showNotification(msg, type = "warning", duration = 20)
    }
    rc_avvisa_base(larghezza, rip, tratt)
    
    cap <- rc_costruisci(nomi, larghezza, rip, tratt, n0, schema = sch,
                         macchina_dal_basso = casella_dal_basso(input$rc_inverti_macchina))
    cap <- rc_dati_prova(cap, input$fileGen2, input$fileGen3)
    session$userData$rcbd_capture(cap)
    if (cap$fuori)
      showNotification(sprintf(
        tr("%d numeri delle posizioni cadono fuori dalla griglia e sono stati saltati."),
        cap$fuori), type = "warning", duration = 12)
    rc_avvisa_blocchi(cap)
    showNotification(sprintf(tr("Posizioni applicate: %d parcelle, %d ripetizioni."),
                             sum(!is.na(cap$posizione)), rip), type = "message")
  })
  
  # The "Reverse machine number position" check box changes only the machine
  # numbers: genotype positions and field numbers stay those of the
  # randomization already made, so the layout does not have to be generated
  # again. Grid, matrix, plot list, field book and exports all read from here
  # and update by themselves.
  observeEvent(input$rc_inverti_macchina, {
    cap <- session$userData$rcbd_capture()
    dal_basso <- casella_dal_basso(input$rc_inverti_macchina)
    if (is.null(cap) || identical(cap$macchinaDalBasso, dal_basso)) return()
    cap$macchina <- numeri_macchina(cap$altezza, cap$larghezza, dal_basso)
    cap$macchinaDalBasso <- dal_basso
    session$userData$rcbd_capture(cap)
  }, ignoreInit = TRUE)

  # in a trial reopened from a file that numbered the machines in another
  # way, the numbers stay those of the file, and the direction is neither of
  # the two
  rc_verso_macchina <- function(cap)
    if (isTRUE(is.na(cap$macchinaDalBasso))) tr("come nel file riaperto")
    else if (isTRUE(cap$macchinaDalBasso)) tr("ogni colonna dal basso") else tr("a serpentina")

  output$infoText <- renderText({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap)) return("")
    i <- rc_info()
    avanzata <- isTRUE(input$useMultipleMethods)
    paste0(
      tr("Nome prova: "), i$prova, " ", i$data,
      tr(" | Anno valutazione: "), i$anno, "\n",
      tr("Codice prova: "), i$codice, "\n",
      tr("File genotipi: "), i$file, "\n",
      if (avanzata) paste0(tr("File posizioni: "), i$posizioni, "\n")
      else paste0(
        tr("Metodo: "), switch(cap$metodo %||% "sezioni",
                           punteggio = tr("a punteggio"), sequenziale = tr("sequenziale"),
                           tr("a sezioni")),
        if (identical(cap$metodo, "sezioni"))
          paste0(" (", cap$sezioni %||% cap$ripetizioni, tr(" sezioni)")) else "",
        "\n"),
      tr("Schema: "), cap$larghezza, "\n",
      tr("Ripetizioni: "), cap$ripetizioni, "\n",
      tr("Trattamenti: "), cap$trattamenti, "\n",
      tr("Numeri di macchina: "), rc_verso_macchina(cap))
  })
  output$infoDetails <- renderText({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap)) return("")
    sprintf(tr("Larghezza: %s | Altezza: %s | Ripetizioni: %s | Trattamenti: %s"),
            cap$larghezza, cap$altezza, cap$ripetizioni, cap$trattamenti)
  })
  
  # ---- field grid ----------------------------------------------------------
  # The grid on screen, with the trial name above the table. In each plot:
  #
  #   machine number   top left
  #   variety name     in the centre
  #   field number     bottom right
  
  griglia_stile <- paste(
    "border:4px solid #000; padding:0; height:130px; vertical-align:top;",
    "word-wrap:break-word; font-weight:bold; font-size:16px;",
    "background-color:#fff; color:#000; line-height:1.2;")
  
  cella_campo <- function(macchina, nome, campo) {
    div(style = paste("display:flex; flex-direction:column;",
                      "justify-content:space-between; height:130px;",
                      "box-sizing:border-box; padding:4px 6px;"),
        div(style = "text-align:left;  font-size:15px", macchina),
        div(style = "text-align:center; flex:1 1 auto; display:flex;",
            div(style = "margin:auto", nome)),
        div(style = "text-align:right; font-size:15px", campo))
  }
  
  nome_prova_corrente <- reactive({
    avanzata <- isTRUE(input$useMultipleMethods)
    nome <- if (avanzata) input$nomProva2 %||% "" else input$nomProva1 %||% ""
    cod  <- if (avanzata) input$codice2  %||% "" else input$codice1  %||% ""
    parti <- c(trimws(cod), trimws(nome))
    paste(parti[nzchar(parti)], collapse = " - ")
  })
  
  output$tabella2Display <- renderUI({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap))
      return(p(tr("Carica un file e fai clic su 'Genera Tabelle'"), class = "text-muted"))
    bl <- rc_blocchi()
    if (is.null(bl)) return(p(tr("Nessuno schema da mostrare.")))
    nc <- cap$larghezza
    riga_parcelle <- function(r) tags$tr(lapply(seq_len(nc), function(cc) {
      if (is.na(cap$nome[r, cc])) return(tags$td("", style = griglia_stile))
      tags$td(style = griglia_stile,
              cella_campo(cap$macchina[r, cc], cap$nome[r, cc], cap$campo[r, cc]))
    }))
    etichetta <- function(n) tags$tr(tags$td(
      paste(tr("Ripetizione"), n), colspan = nc,
      style = paste("border:4px solid #000; padding:15px; text-align:center;",
                    "height:45px; vertical-align:middle;",
                    "background-color:#c0c0c0; color:#000; font-weight:bold;",
                    "font-size:13px; letter-spacing:2px;")))
    righe <- unlist(lapply(bl, function(b) c(
      lapply(b$righe, riga_parcelle),
      if (!is.null(b$etichetta)) list(etichetta(b$etichetta)) else NULL)),
      recursive = FALSE)
    
    tit <- nome_prova_corrente()
    tagList(
      if (nzchar(tit)) div(class = "titolo-prova", tit),
      tags$table(righe,
                 style = "border-collapse:collapse; width:100%; background-color:#fff;"))
  })
  
  # ---- Alpha-Lattice map --------------------------------------------------
  alpha_mappa <- reactive({
    cap <- session$userData$alpha_capture()
    if (is.null(cap)) return(NULL)
    df <- cap$book
    names(df)[names(df) %in% c("trt", "trts", "trats")] <- "trt"
    # the names of the entries, with the same mapping as the original app
    nomi <- if (!is.null(input$file_txt))
      tryCatch(trimws(rr_righe(input$file_txt$datapath[[1]]), whitespace = "[\\h\\v]"),
               error = function(e) NULL) else NULL
    n_trt <- suppressWarnings(as.integer(input$n_trt %||% 0))
    df$trt <- as.character(df$trt)
    # a design reopened from file carries the names it had
    df$nome <- if (!is.null(cap$nomi)) unname(cap$nomi[df$trt])
    else if (!is.null(nomi) && length(nomi) >= n_trt && n_trt > 0)
      nomi[as.integer(df$trt)] else df$trt
    df <- df[order(df$replication, df$block, df$plots), ]
    df$pos <- ave(seq_len(nrow(df)), df$replication, df$block, FUN = seq_along)
    df
  })
  
  #' One replication of the alpha-lattice laid out as it goes in the field:
  #' the blocks are the rows, the positions within the block the columns, and
  #' the bottom row is the last block. Returns name, machine number and field
  #' number of each plot.
  alpha_blocco <- function(df, rp, dal_basso = casella_dal_basso(input$al_inverti_macchina)) {
    d <- df[df$replication == rp, , drop = FALSE]
    blocchi <- sort(unique(d$block))
    nc <- max(d$pos); nr <- length(blocchi)
    mac <- numeri_macchina(nr, nc, dal_basso)
    cam <- matrix(0L, nr, nc)
    h <- 1L
    for (rb in seq_len(nr)) {
      rr <- nr - rb + 1L
      cols <- if ((rb - 1L) %% 2L == 0L) seq_len(nc) else rev(seq_len(nc))
      for (cc in cols) { cam[rr, cc] <- h; h <- h + 1L }
    }
    nome <- matrix(NA_character_, nr, nc)
    for (i in seq_len(nr)) for (j in seq_len(nc)) {
      k <- which(d$block == blocchi[i] & d$pos == j)
      if (length(k)) nome[i, j] <- d$nome[k[1]]
    }
    list(nome = nome, mac = mac, cam = cam, nr = nr, nc = nc)
  }
  
  output$preview_maps <- renderUI({
    df <- alpha_mappa()
    if (is.null(df)) return(NULL)
    lapply(sort(unique(df$replication)), function(rp) {
      b <- alpha_blocco(df, rp)
      righe <- lapply(seq_len(b$nr), function(i) {
        tags$tr(lapply(seq_len(b$nc), function(j) {
          if (is.na(b$nome[i, j])) return(tags$td("", style = griglia_stile))
          tags$td(style = griglia_stile,
                  cella_campo(b$mac[i, j], b$nome[i, j], b$cam[i, j]))
        }))
      })
      tagList(
        h5(paste(tr("Replicazione"), rp)),
        tags$table(righe,
                   style = "border-collapse:collapse; width:100%; background-color:#fff;"),
        hr())
    })
  })
  
  # ---- the field book for printing ----------------------------------------
  reg_cella <- function(macchina, nome, campo) {
    div(class = "reg-cella",
        div(class = "reg-mac", macchina),
        div(class = "reg-nome", div(style = "margin:auto", nome)),
        div(class = "reg-cam", campo))
  }
  
  reg_testata <- function(righe) {
    div(class = "reg-testata",
        div(class = "reg-tit", tr("REGISTRO DI CAMPO "),
            tags$span(class = "reg-pag", tr("Pag ... 1 su ... 1"))),
        lapply(righe, function(r) div(r)))
  }
  
  reg_blocco <- function(testata, righe, ripetizione) {
    div(class = "reg-blocco",
        reg_testata(testata),
        tags$table(righe),
        if (!is.null(ripetizione))
          div(class = "reg-rip",
              paste0(tr("RIP N\u00b0"), " ", ripetizione)))
  }
  
  # header data, taken from the active generator
  rc_info <- reactive({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap)) return(NULL)
    av <- isTRUE(input$useMultipleMethods)
    f <- if (av) input$fileGen2 else input$fileGen1
    nome <- trimws(if (av) input$nomProva2 %||% "" else input$nomProva1 %||% "")
    list(prova = if (nzchar(nome)) nome else nome_prova_corrente(),
         anno  = if (av) input$valutazione2 %||% "" else input$valutazione1 %||% "",
         codice = if (av) input$codice2 %||% "" else input$codice1 %||% "",
         file  = if (!is.null(cap$fileNomi)) cap$fileNomi
                 else if (is.null(f)) "" else sub("\\.[^.]*$", "", basename(f$name)),
         posizioni = if (!is.null(cap$filePosizioni)) cap$filePosizioni
                     else if (is.null(input$fileGen3)) "" else basename(input$fileGen3$name),
         data = cap$data %||% as.character(Sys.Date()),
         base = cap$larghezza, rip = cap$ripetizioni, tratt = cap$trattamenti)
  })
  
  output$rc_registro_ui <- renderUI({
    cap <- session$userData$rcbd_capture()
    if (is.null(cap)) return(NULL)
    bl <- rc_blocchi()
    if (is.null(bl)) return(NULL)
    i <- rc_info()
    testata <- registro_testata(i$prova, i$file, i$base, i$rip, i$tratt, i$codice)
    lapply(bl, function(b) {
      righe <- lapply(b$righe, function(r) {
        tags$tr(lapply(seq_len(cap$larghezza), function(cc) {
          if (is.na(cap$nome[r, cc])) tags$td("")
          else tags$td(reg_cella(cap$macchina[r, cc], cap$nome[r, cc],
                                 cap$campo[r, cc]))
        }))
      })
      reg_blocco(testata, righe, b$etichetta)
    })
  })
  outputOptions(output, "rc_registro_ui", suspendWhenHidden = FALSE)
  
  al_testata <- function(con_anno = FALSE) {
    i <- al_info()
    registro_testata(if (nzchar(i$prova)) i$prova else "ALPHA-LATTICE",
                     i$file, i$k, i$r, i$t, i$codice,
                     anno = if (con_anno) i$anno)
  }
  
  output$al_registro_ui <- renderUI({
    df <- alpha_mappa()
    if (is.null(df)) return(NULL)
    testata <- al_testata()
    lapply(sort(unique(df$replication)), function(rp) {
      b <- alpha_blocco(df, rp)
      righe <- lapply(seq_len(b$nr), function(i) {
        tags$tr(lapply(seq_len(b$nc), function(j) {
          if (is.na(b$nome[i, j])) return(tags$td(""))
          tags$td(reg_cella(b$mac[i, j], b$nome[i, j], b$cam[i, j]))
        }))
      })
      reg_blocco(testata, righe, rp)
    })
  })
  outputOptions(output, "al_registro_ui", suspendWhenHidden = FALSE)
  
  # ---- the field grid on the Excel sheet -----------------------------------
  # The grid sheet looks like the printed grid: one plot per cell. The
  # "Download to Excel" button of the Alpha-Lattice is also defined here, with
  # the same mechanism.
  # the cells of the sheet, with the label row under each band
  rc_celle_xl <- reactive({
    cap <- session$userData$rcbd_capture(); bl <- rc_blocchi()
    if (is.null(cap) || is.null(bl)) return(NULL)
    nc <- cap$larghezza
    celle <- NULL; sep <- integer(0)
    for (b in bl) {
      m <- matrix("", length(b$righe) + !is.null(b$etichetta), nc)
      for (i in seq_along(b$righe)) for (cc in seq_len(nc)) {
        r <- b$righe[i]
        if (!is.na(cap$nome[r, cc]))
          m[i, cc] <- xl_cella_campo(cap$macchina[r, cc], cap$nome[r, cc],
                                     cap$campo[r, cc])
      }
      if (!is.null(b$etichetta)) {
        m[nrow(m), 1] <- paste0(tr("RIPETIZIONE "), b$etichetta)
        sep <- c(sep, (if (is.null(celle)) 0L else nrow(celle)) + nrow(m))
      }
      celle <- rbind(celle, m)
    }
    list(celle = celle, separatori = sep)
  })
  
  rc_excel <- function(file, avanzata) {
    cap <- session$userData$rcbd_capture()
    validate(need(!is.null(cap), paste(tr("Generare prima lo schema con 'Genera Tabelle',"),
                                       tr("oppure riaprire una randomizzazione gia' fatta."))))
    i <- rc_info(); xl <- rc_celle_xl(); scheda <- rc_scheda()
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "Info")
    # the Info sheet carries everything needed to reopen the trial
    voci <- c(tr("Nome prova"), tr("Data"), tr("Anno valutazione"), tr("Codice"), "File",
              tr("Larghezza"), tr("Altezza"), tr("Ripetizioni"), tr("Trattamenti"), tr("Numero iniziale"))
    val  <- c(i$prova, i$data, i$anno, i$codice, i$file,
              cap$larghezza, cap$altezza, cap$ripetizioni, cap$trattamenti,
              cap$numeroIniziale %||% 1L)
    if (avanzata) {
      voci <- c(voci, tr("File posizioni"))
      val  <- c(val, i$posizioni)
    } else {
      voci <- c(voci, tr("Metodo"), tr("Sezioni"))
      val  <- c(val, rr_metodo_scritto(cap$metodo %||% "sezioni"),
                if (identical(cap$metodo, "sezioni"))
                  as.character(cap$sezioni %||% cap$ripetizioni) else "")
    }
    voci <- c(voci, tr("Numeri di macchina"), tr("Maschera"))
    val  <- c(val, rc_verso_macchina(cap), tr_testo(scheda$maschera %||% ""))
    openxlsx::writeData(wb, "Info",
                        tr_nomi(data.frame(Descrizione = voci, Valore = as.character(val))))
    openxlsx::setColWidths(wb, "Info", cols = 1:2, widths = "auto")
    xl_griglia(wb, tr("Griglia Campo"), xl$celle,
               testata = c(registro_testata(i$prova, i$file, i$base, i$rip,
                                            i$tratt, i$codice, anno = i$anno), ""),
               separatori = xl$separatori)
    xl_matrice(wb, rc_matrice(), nome_prova_corrente())
    openxlsx::addWorksheet(wb, tr("Elenco parcelle"))
    openxlsx::writeData(wb, tr("Elenco parcelle"), rc_elenco())
    openxlsx::setColWidths(wb, tr("Elenco parcelle"),
                           cols = seq_len(ncol(rc_elenco())), widths = "auto")
    if (!is.null(scheda)) {
      f_scheda <- rr_nome_scheda()
      openxlsx::addWorksheet(wb, f_scheda)
      openxlsx::writeData(wb, f_scheda, scheda$dati)
      openxlsx::addStyle(wb, f_scheda, openxlsx::createStyle(textDecoration = "bold"),
                         rows = 1, cols = seq_len(ncol(scheda$dati)), gridExpand = TRUE)
      openxlsx::setColWidths(wb, f_scheda, cols = seq_len(ncol(scheda$dati)),
                             widths = "auto")
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  }

  # the file takes the name of the trial (failing that, the code)
  output$downloadExcel1 <- downloadHandler(
    filename = function() paste0(rc_nome_predefinito(1), ".xlsx"),
    content  = function(file) rc_excel(file, FALSE))
  output$downloadExcel2 <- downloadHandler(
    filename = function() paste0(rc_nome_predefinito(2), ".xlsx"),
    content  = function(file) rc_excel(file, TRUE))

  al_excel <- function(file) {
    df <- alpha_mappa()
    validate(need(!is.null(df), tr("Generare prima il disegno, oppure riaprire un file Excel.")))
    i <- al_info()
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, "Info")
    openxlsx::writeData(wb, "Info", tr_nomi(data.frame(
      Descrizione = c(tr("Nome prova"), tr("Data"), tr("Anno valutazione"), tr("Codice"), "File",
                      "Entries", tr("Dimensione blocco"), tr("Replicazioni"),
                      tr("Numeri di macchina")),
      Valore = as.character(c(
        i$prova, i$data, i$anno, i$codice, i$file, i$t, i$k, i$r,
        if (casella_dal_basso(input$al_inverti_macchina)) tr("ogni colonna dal basso")
        else tr("a serpentina"))))))
    openxlsx::setColWidths(wb, "Info", cols = 1:2, widths = "auto")
    # the plot list, with the name header in the active language
    dx <- tr_colonne(df, "nome")
    openxlsx::addWorksheet(wb, tr("Dati"))
    openxlsx::writeData(wb, tr("Dati"), dx)
    openxlsx::setColWidths(wb, tr("Dati"), cols = seq_len(ncol(dx)), widths = "auto")
    # the replications one below the other, separated by their label
    celle <- NULL; sep <- integer(0)
    for (rp in sort(unique(df$replication))) {
      b <- alpha_blocco(df, rp)
      m <- matrix("", b$nr + 1L, b$nc)
      for (i in seq_len(b$nr)) for (j in seq_len(b$nc))
        if (!is.na(b$nome[i, j]))
          m[i, j] <- xl_cella_campo(b$mac[i, j], b$nome[i, j], b$cam[i, j])
      m[b$nr + 1L, 1] <- paste0(tr("RIPETIZIONE "), rp)
      sep <- c(sep, (if (is.null(celle)) 0L else nrow(celle)) + b$nr + 1L)
      celle <- rbind(celle, m)
    }
    xl_griglia(wb, tr("Griglia Campo"), celle,
               testata = c(al_testata(con_anno = TRUE), ""), separatori = sep)
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  }

  output$downloadData <- downloadHandler(
    filename = function() paste0(al_nome_predefinito(), ".xlsx"),
    content  = al_excel)
  
  # ---- export of the layout in CSV and TXT ---------------------------------
  # Excel carries the complete layout (rc_excel); CSV and TXT a single table,
  # the one chosen in the export panel (normally the plot list).
  rc_tabella <- function(quale = input$rx_tab %||% "elenco") {
    tb <- if (identical(quale, "matrice")) rc_matrice() else rc_elenco()
    validate(need(!is.null(tb), tr("Generare prima lo schema con 'Genera Tabelle'.")))
    tb
  }
  # without a name written by hand the file takes the trial's name
  rc_nome_file <- function() {
    n <- gsub("[\\\\/:*?\"<>|]+", "_", trimws(input$rx_name %||% ""))
    if (nzchar(n)) return(n)
    rc_nome_predefinito()
  }
  rc_scrivi <- function(file, formato) {
    switch(formato,
           xlsx = rc_excel(file, isTRUE(input$useMultipleMethods)),
           csv  = tab_scrivi_csv(rc_tabella(), file),
           txt  = tab_scrivi_txt(rc_tabella(), file))
  }
  for (k in 1:2) local({
    kk <- k
    output[[paste0("downloadCsv", kk)]] <- downloadHandler(
      filename = function() paste0(rc_nome_predefinito(kk), ".csv"),
      content = function(file) tab_scrivi_csv(rc_tabella(), file))
    output[[paste0("downloadTxt", kk)]] <- downloadHandler(
      filename = function() paste0(rc_nome_predefinito(kk), ".txt"),
      content = function(file) tab_scrivi_txt(rc_tabella(), file))
  })
  for (f in c("xlsx", "csv", "txt")) local({
    formato <- f
    output[[paste0("rx_dl_", formato)]] <- downloadHandler(
      filename = function() paste0(rc_nome_file(), ".", formato),
      content = function(file) rc_scrivi(file, formato))
  })

  output$rx_prev <- DT::renderDT({
    tb <- if (identical(input$rx_tab, "matrice")) rc_matrice() else rc_elenco()
    if (is.null(tb)) tb <- avviso_df(tr("Generare prima lo schema con 'Genera Tabelle'."))
    tb
  }, selection = "none", rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))

  observeEvent(input$rx_save, {
    if (is.null(rc_elenco())) {
      showNotification(tr("Generare prima lo schema con 'Genera Tabelle'."), type = "warning"); return() }
    d <- trimws(input$rx_dir %||% "")
    if (!nzchar(d)) { showNotification(tr("Indicare la cartella."), type = "error"); return() }
    if (!dir.exists(d)) { showNotification(tr("Cartella inesistente."), type = "error"); return() }
    path <- file.path(d, paste0(rc_nome_file(), ".", input$rx_fmt))
    if (file.exists(path)) {
      showModal(modalDialog(title = tr("Sovrascrivere?"),
                            sprintf(tr("Il file %s esiste gia'. Vuoi sovrascriverlo?"), basename(path)),
                            footer = tagList(modalButton(tr("Annulla")),
                                             actionButton("rx_confirm", tr("Sovrascrivi"), class = "btn-danger"))))
    } else .rc_salva(path)
  })
  observeEvent(input$rx_confirm, {
    removeModal()
    .rc_salva(file.path(trimws(input$rx_dir), paste0(rc_nome_file(), ".", input$rx_fmt)))
  })
  .rc_salva <- function(path) {
    r <- tryCatch({ rc_scrivi(path, tools::file_ext(path)); TRUE },
                  error = function(e) { showNotification(conditionMessage(e),
                                                         type = "error", duration = 15); FALSE })
    if (r) {
      el <- rc_elenco()
      output$rx_status <- renderText(sprintf(tr("Salvato: %s\n%d parcelle, %d ripetizioni"),
                                             path, nrow(el), length(unique(el[[1]]))))
      showNotification(sprintf(tr("File %s salvato."), basename(path)), type = "message")
    }
  }

  # ---- export of the Alpha-Lattice design ----------------------------------
  al_tabella <- function() {
    df <- alpha_mappa()
    validate(need(!is.null(df), tr("Generare prima il disegno, oppure riaprire un file Excel.")))
    tr_colonne(df, "nome")
  }
  output$al_dl_xlsx <- downloadHandler(
    filename = function() paste0(al_nome_predefinito(), ".xlsx"),
    content  = al_excel)
  output$al_dl_csv <- downloadHandler(
    filename = function() paste0(al_nome_predefinito(), ".csv"),
    content  = function(file) tab_scrivi_csv(al_tabella(), file))
  output$al_dl_txt <- downloadHandler(
    filename = function() paste0(al_nome_predefinito(), ".txt"),
    content  = function(file) tab_scrivi_txt(al_tabella(), file))

  # ============================================================ LISTING =====
  observeEvent(input$pr_all,
               updateSelectInput(session, "pr_vars", selected = unname(var_choices())))
  observeEvent(input$pr_run, {
    if (!need_obj()) return()
    v <- as.integer(input$pr_vars)
    if (!length(v)) { showNotification(tr("Selezionare almeno una variabile."),
                                       type = "warning"); return() }
    rv$prlist <- dati_prlist(rv$obj, vars = v, cases = active_cases(),
                             page_width = as.integer(input$pr_width),
                             lines_per_page = as.integer(input$pr_lines),
                             case_numbers = isTRUE(input$pr_case))
  })
  output$pr_out <- renderText({
    if (!nzchar(rv$prlist)) tr("Premere 'Genera listato'.") else rv$prlist })
  output$pr_dl <- downloadHandler(
    filename = function() sprintf(tr("LISTATO_%s.txt"), format(Sys.Date(), "%Y%m%d")),
    content = function(file) {
      con <- file(file, open = "w", encoding = "UTF-8"); on.exit(close(con))
      writeLines(rv$prlist, con)
    })
  pr_dati <- function() {
    validate(need(!is.null(rv$obj), tr("Aprire prima un file dati.")))
    v <- as.integer(input$pr_vars)
    if (!length(v)) v <- seq_len(nrow(rv$obj$vars))
    dati_prlist_df(rv$obj, v, active_cases(), isTRUE(input$pr_case))
  }
  pr_nome <- function(ext) sprintf(tr("LISTATO_%s.%s"), format(Sys.Date(), "%Y%m%d"), ext)
  output$pr_xlsx <- downloadHandler(
    filename = function() pr_nome("xlsx"),
    content = function(file) tab_scrivi_xlsx(tr_nomi(list(Listato = pr_dati())), file))
  output$pr_csv <- downloadHandler(
    filename = function() pr_nome("csv"),
    content = function(file) tab_scrivi_csv(pr_dati(), file))
  output$pr_txt <- downloadHandler(
    filename = function() pr_nome("txt"),
    content = function(file) tab_scrivi_txt(pr_dati(), file))

  
  # ====================================================== SAVE / EXPORT =====
  output$ex_prev <- DT::renderDT({
    o <- rv$obj; req(o)
    dati_as_dataframe(o, cases = active_cases())
  }, selection = "none", options = list(pageLength = 12, scrollX = TRUE))

  # =========================================================== DATA ENTRY ====
  # The trial from the randomization file, the filled-in sheet and their
  # merge (R/inserimento_dati.R). A reading or merging error stays as an
  # "id_errore" object, which the outputs show.
  idv <- reactiveValues(prova = NULL, path = NULL, nome = NULL)
  id_errore <- function(m) structure(list(messaggio = m), class = "id_errore")
  id_base <- function() rr_nome_file(tools::file_path_sans_ext(idv$nome %||% ""), tr("prova"))

  observeEvent(input$id_rand, {
    f <- input$id_rand
    p <- tryCatch(id_leggi_prova(f$datapath, f$name), error = function(e) {
      showNotification(paste(tr("File della randomizzazione:"), conditionMessage(e)),
                       type = "error", duration = 12)
      NULL
    })
    idv$prova <- p
    idv$path <- if (is.null(p)) NULL else f$datapath
    idv$nome <- if (is.null(p)) NULL else f$name
    if (!is.null(p)) updateTabsetPanel(session, "id_schede", selected = "vuota")
  })

  output$id_rand_info <- renderText({
    p <- idv$prova
    if (is.null(p)) return(tr("Caricare il file Excel della randomizzazione."))
    r <- id_riepilogo(p)
    origine <- if (!nzchar(p$foglio))
      tr("costruita dallo schema della randomizzazione (il file non l'aveva)")
    else if (identical(p$foglio, rr_nome_scheda())) sprintf(tr("dal foglio %s"), p$foglio)
    else sprintf(tr("dal foglio %s, che diventa %s"), p$foglio, rr_nome_scheda())
    paste(c(sprintf(tr("Prova: %s"), p$prova),
            sprintf(tr("Scheda %s: %s"), rr_nome_scheda(), origine),
            sprintf(tr("Parcelle: %d   ripetizioni: %s   trattamenti: %s"), r$parcelle,
                    .id_testo(r$ripetizioni), .id_testo(r$trattamenti)),
            sprintf(tr("Colonne: %d, di cui %d per i rilievi"), r$colonne, r$rilievi),
            if (!p$completo) tr("Il file ha la sola scheda: non c'e' la griglia di campo da riscaricare.")),
          collapse = "\n")
  })
  output$id_prev_vuota <- DT::renderDT({
    p <- idv$prova; req(p)
    id_scheda_vuota(p)
  }, selection = "none", options = list(pageLength = 15, scrollX = TRUE))
  output$id_vuota <- downloadHandler(
    filename = function() paste0(id_base(), tr("_scheda_vuota"), ".", input$id_v_fmt %||% "xlsx"),
    content = function(file) {
      p <- idv$prova
      validate(need(!is.null(p), tr("Caricare prima il file Excel della randomizzazione.")))
      d <- id_scheda_vuota(p)
      if (identical(input$id_v_fmt, "csv"))
        id_scrivi_csv(d, file, input$id_v_sep %||% id_sep_proposto(), input$id_v_dec %||% id_dec_proposto())
      else id_scrivi_xlsx(d, file)
    })

  # --- the filled-in sheet ---
  output$id_comp_testo <- reactive({
    f <- input$id_comp
    !is.null(f) && tolower(tools::file_ext(f$name)) %in% c("csv", "txt")
  })
  outputOptions(output, "id_comp_testo", suspendWhenHidden = FALSE)
  id_comp_fogli <- reactive({
    f <- input$id_comp
    if (is.null(f)) character(0) else id_fogli(f$datapath, f$name)
  })
  output$id_comp_fogli <- reactive(length(id_comp_fogli()) > 1L)
  outputOptions(output, "id_comp_fogli", suspendWhenHidden = FALSE)
  observeEvent(input$id_comp, {
    fg <- id_comp_fogli()
    if (length(fg)) updateSelectInput(session, "id_foglio", choices = fg,
                                      selected = id_foglio_proposto(fg))
    updateTabsetPanel(session, "id_schede", selected = "controllo")
  })
  id_compilata <- reactive({
    f <- input$id_comp
    req(f)
    fg <- id_comp_fogli()
    foglio <- input$id_foglio
    if (!length(fg) || is.null(foglio) || !foglio %in% fg) foglio <- NULL
    tryCatch(id_leggi_compilata(f$datapath, f$name, sep = input$id_in_sep %||% "auto",
                                dec = input$id_in_dec %||% "auto", foglio = foglio),
             error = function(e) id_errore(conditionMessage(e)))
  })
  id_unito <- reactive({
    d <- id_compilata(); p <- idv$prova
    if (inherits(d, "id_errore")) return(d)
    if (is.null(p)) return(id_errore(tr("Caricare prima il file Excel della randomizzazione.")))
    tryCatch(id_unisci(p, d), error = function(e) id_errore(conditionMessage(e)))
  })
  output$id_esito <- renderText({
    if (is.null(input$id_comp)) return(tr("Caricare la scheda con i dati inseriti."))
    u <- id_unito()
    if (inherits(u, "id_errore")) return(paste(tr("Errore:"), u$messaggio))
    paste(c(sprintf(tr("Parcelle ritrovate: %d su %d   valori inseriti: %d"),
                    u$ritrovate, u$parcelle, u$valori),
            if (u$ok) tr("Tutto torna con la randomizzazione.")
            else tr("Ci sono differenze con la randomizzazione: vedere la scheda Controllo.")),
          collapse = "\n")
  })
  output$id_controllo <- renderTable({
    req(input$id_comp)
    u <- id_unito()
    if (inherits(u, "id_errore")) return(stats::setNames(data.frame(u$messaggio), tr("Errore")))
    u$controlli
  }, striped = TRUE, bordered = TRUE)
  output$id_prev_completi <- DT::renderDT({
    u <- id_unito()
    req(!inherits(u, "id_errore"))
    u$dati
  }, selection = "none", options = list(pageLength = 15, scrollX = TRUE))

  # --- the complete file ---
  id_dati_completi <- function() {
    validate(need(!is.null(input$id_comp), tr("Caricare prima la scheda con i dati inseriti.")))
    u <- id_unito()
    validate(need(!inherits(u, "id_errore"), if (inherits(u, "id_errore")) u$messaggio else ""))
    u$dati
  }
  output$id_completo <- downloadHandler(
    filename = function() paste0(id_base(), tr("_dati_completi"), ".", input$id_c_fmt %||% "xlsx"),
    content = function(file) {
      d <- id_dati_completi()
      if (identical(input$id_c_fmt, "csv"))
        id_scrivi_csv(d, file, input$id_c_sep %||% id_sep_proposto(), input$id_c_dec %||% id_dec_proposto())
      else id_scrivi_xlsx(d, file)
    })
  output$id_cartella <- downloadHandler(
    filename = function() paste0(id_base(), tr("_con_dati"), ".xlsx"),
    content = function(file) {
      p <- idv$prova
      validate(need(!is.null(p) && isTRUE(p$completo),
                    tr("Serve il file della randomizzazione con la griglia di campo.")))
      id_scrivi_cartella(idv$path, id_dati_completi(), file, p)
    })
  observeEvent(input$id_attivo, {
    if (is.null(idv$prova) || is.null(input$id_comp)) {
      showNotification(tr("Caricare prima il file della randomizzazione e la scheda compilata."),
                       type = "warning")
      return()
    }
    u <- id_unito()
    if (inherits(u, "id_errore")) {
      showNotification(u$messaggio, type = "error", duration = 12)
      return()
    }
    set_obj(dati_from_dataframe(u$dati, title = idv$prova$prova),
            sprintf(tr("scheda completa della prova %s"), idv$prova$prova))
    updateTextInput(session, "ex_name", value = paste0(id_base(), tr("_dati")))
    showNotification(paste(tr("La scheda completa e' il file attivo: si elabora da ELABORAZIONE DATI"),
                           tr("e si salva da SALVA / ESPORTA.")), type = "message", duration = 8)
  })

  ex_percorso <- function()
    file.path(input$ex_dir, paste0(input$ex_name, ".", input$ex_fmt %||% "xlsx"))

  observeEvent(input$ex_save, {
    if (!need_obj()) return()
    d <- input$ex_dir; n <- input$ex_name
    if (!nzchar(d %||% "") || !nzchar(n %||% "")) {
      showNotification(tr("Indicare cartella e nome del file."), type = "error"); return() }
    if (!dir.exists(d)) { showNotification(tr("Cartella inesistente."), type = "error"); return() }
    path <- ex_percorso()
    if (file.exists(path)) {
      showModal(modalDialog(title = tr("Sovrascrivere?"),
                            sprintf(tr("Il file %s esiste gia'. Vuoi sovrascriverlo?"), basename(path)),
                            footer = tagList(modalButton(tr("Annulla")),
                                             actionButton("ex_confirm", tr("Sovrascrivi"), class = "btn-danger"))))
    } else .do_save(path)
  })
  observeEvent(input$ex_confirm, {
    removeModal()
    .do_save(ex_percorso())
  })
  .do_save <- function(path) {
    fmt <- tools::file_ext(path)
    r <- tryCatch({
      switch(fmt,
             csv = dati_scrivi_csv(rv$obj, path, sep = input$ex_csv_sep, dec = input$ex_csv_dec),
             txt = dati_scrivi_txt(rv$obj, path, dec = input$ex_csv_dec),
             dati_scrivi_xlsx(rv$obj, path))
      TRUE
    }, error = function(e) { showNotification(conditionMessage(e),
                                              type = "error", duration = 15); FALSE })
    if (r) {
      o <- rv$obj; o$path <- path; rv$obj <- o
      rv$msg <- sprintf(tr("salvato %s"), basename(path))
      output$ex_status <- renderText(sprintf(tr("Salvato:\n  %s\n(%d casi, %d variabili)"),
                                             path, nrow(o$data), nrow(o$vars)))
      showNotification(sprintf(tr("File %s salvato."), basename(path)), type = "message")
    }
  }

  ex_nome <- function(ext) paste0(if (nzchar(input$ex_name %||% "")) input$ex_name else tr("DATI"), ext)
  output$ex_xlsx <- downloadHandler(
    filename = function() ex_nome(".xlsx"),
    content = function(file) dati_scrivi_xlsx(rv$obj, file, cases = active_cases()))
  output$ex_csv <- downloadHandler(
    filename = function() ex_nome(".csv"),
    content = function(file) dati_scrivi_csv(rv$obj, file, cases = active_cases(),
                                             sep = input$ex_csv_sep, dec = input$ex_csv_dec))
  output$ex_txt <- downloadHandler(
    filename = function() ex_nome(".txt"),
    content = function(file) dati_scrivi_txt(rv$obj, file, cases = active_cases(),
                                             dec = input$ex_csv_dec))

  
  # ============================================= TRIAL ANALYSIS ==============
  # The five pages all work on the same group of trials, prepared only once:
  # reading the files and computing the treatment means and the ANOVA of each
  # trial is the slow part, the reports are then just layout.
  rv$int_raw   <- list()      
  rv$int_prove <- NULL        
  rv$int_vars  <- character(0)
  rv$int_out   <- list()     

  observe({
    input$ip_go
    d <- input$ip_dir
    if (is.null(d) || !dir.exists(d)) return()
    updateSelectInput(session, "ip_files", choices = list.files(d, pattern = DATI_PATTERN))
  })
  observeEvent(input$ip_go, {
    if (!dir.exists(input$ip_dir)) showNotification(tr("Cartella inesistente."), type = "error")
  })
  observeEvent(input$ip_up,
               updateTextInput(session, "ip_dir",
                               value = dirname(normalizePath(input$ip_dir, "/", FALSE))))

  #' A trial read from a file: data, print decimals and types.
  #' @param foglio the chosen sheet, for Excel files with several sheets
  int_da_file <- function(path, nome = basename(path), foglio = NULL) {
    o <- dati_leggi(path, nome, foglio = foglio)
    list(codice = tools::file_path_sans_ext(nome), titolo = o$title,
         origine = if (is.null(foglio)) "file" else sprintf(tr("file, foglio %s"), foglio),
         path = path, foglio = foglio, d = dati_as_dataframe(o),
         dec = setNames(as.integer(o$vars$decimals), o$vars$name),
         tipi = setNames(o$vars$type, o$vars$name), prova = NULL)
  }

  int_aggiungi <- function(nuove) {
    if (!length(nuove)) return()
    r <- rv$int_raw
    gia <- vapply(r, `[[`, character(1), "codice")
    for (x in nuove) {
      # another sheet of a file already in the list: the code takes the sheet name
      if (x$codice %in% gia && !is.null(x$foglio)) x$codice <- paste0(x$codice, "_", x$foglio)
      if (!x$codice %in% gia) { r[[length(r) + 1L]] <- x; gia <- c(gia, x$codice) }
    }
    rv$int_raw <- r
    rv$int_prove <- NULL; rv$int_out <- list()
  }

  rv$ip_attesa <- NULL
  int_leggi_tutte <- function(percorsi, nomi, fogli = NULL) {
    if (is.null(fogli)) {
      attesa <- tryCatch(dati_file_da_chiedere(percorsi, nomi), error = function(e) list())
      if (length(attesa)) {
        rv$ip_attesa <- list(percorsi = percorsi, nomi = nomi, attesa = attesa)
        showModal(dati_finestra_fogli(attesa, prefisso = "ip_foglio_", id_ok = "ip_fogli_ok"))
        return(invisible())
      }
      fogli <- rep(list(NULL), length(percorsi))
    }
    nuove <- list()
    for (i in seq_along(percorsi)) {
      x <- tryCatch(int_da_file(percorsi[i], nomi[i], fogli[[i]]), error = function(e) {
        showNotification(sprintf("%s: %s", nomi[i], conditionMessage(e)),
                         type = "error", duration = 12); NULL })
      if (!is.null(x)) nuove[[length(nuove) + 1L]] <- x
    }
    int_aggiungi(nuove)
    if (length(nuove)) showNotification(sprintf(tr("%d prove aggiunte."), length(nuove)),
                                        type = "message")
  }
  observeEvent(input$ip_fogli_ok, {
    a <- rv$ip_attesa; req(a)
    removeModal(); rv$ip_attesa <- NULL
    int_leggi_tutte(a$percorsi, a$nomi,
                    dati_fogli_scelti(length(a$percorsi), a$attesa,
                                      function(k) input[[paste0("ip_foglio_", k)]]))
  })

  observeEvent(input$ip_add, {
    f <- input$ip_files
    if (!length(f)) { showNotification(tr("Selezionare almeno un file."), type = "warning"); return() }
    dir <- normalizePath(input$ip_dir, "/", FALSE)
    int_leggi_tutte(file.path(dir, f), f)
  })
  observeEvent(input$ip_upload, {
    f <- input$ip_upload; req(f)
    int_leggi_tutte(f$datapath, f$name)
  })

  observeEvent(input$ip_add_mem, {
    if (!need_obj()) return()
    o <- rv$obj
    int_aggiungi(list(list(
      codice = if (is.na(o$path)) tr("MEMORIA") else
        tools::file_path_sans_ext(basename(o$path)),
      titolo = o$title, origine = tr("file attivo"), path = o$path,
      d = dati_as_dataframe(o, cases = active_cases()),
      dec = setNames(as.integer(o$vars$decimals), o$vars$name),
      tipi = setNames(o$vars$type, o$vars$name), prova = NULL)))
    showNotification(tr("File attivo aggiunto all'elenco delle prove."), type = "message")
  })

  
  observeEvent(input$ip_clear, {
    rv$int_raw <- list(); rv$int_prove <- NULL; rv$int_out <- list()
  })
  observeEvent(input$ip_del_go, {
    k <- input$ip_sel
    if (is.null(k) || !nzchar(k)) return()
    r <- rv$int_raw
    rv$int_raw <- r[vapply(r, `[[`, character(1), "codice") != k]
    rv$int_prove <- NULL; rv$int_out <- list()
  })
  
  # The order of the list is the order of the columns in the reports and of
  # the legend at the bottom: it is decided by the operator, not by the
  # alphabetical order of the files.
  int_sposta <- function(passo) {
    k <- input$ip_sel
    r <- rv$int_raw
    if (is.null(k) || !nzchar(k) || !length(r)) return()
    i <- match(k, vapply(r, `[[`, character(1), "codice"))
    j <- i + passo
    if (is.na(i) || j < 1L || j > length(r)) return()
    r[c(i, j)] <- r[c(j, i)]
    rv$int_raw <- r
    rv$int_prove <- NULL; rv$int_out <- list()
  }
  observeEvent(input$ip_su,  int_sposta(-1L))
  observeEvent(input$ip_giu, int_sposta(+1L))
  
  output$ip_tab <- DT::renderDT({
    r <- rv$int_raw
    if (!length(r)) return(avviso_df(tr("Nessuna prova in elenco.")))
    tr_nomi(data.frame(N = seq_along(r),
               Prova  = vapply(r, `[[`, character(1), "codice"),
               Titolo = vapply(r, `[[`, character(1), "titolo"),
               Origine = vapply(r, `[[`, character(1), "origine"),
               Casi = vapply(r, function(x) if (is.null(x$d)) NA_integer_ else nrow(x$d),
                             integer(1)),
               Variabili = vapply(r, function(x) length(x$tipi), integer(1)),
               stringsAsFactors = FALSE, check.names = FALSE))
  }, selection = "none", rownames = FALSE, options = list(pageLength = 10, dom = "tip"))
  
  # columns common to all the trials
  int_colonne <- reactive({
    r <- Filter(function(x) !is.null(x$d), rv$int_raw)
    if (!length(r)) return(character(0))
    Reduce(intersect, lapply(r, function(x) names(x$d)))
  })
  int_caratteri <- reactive({
    r <- rv$int_raw
    if (!length(r)) return(character(0))
    con_dati <- Filter(function(x) !is.null(x$d), r)
    nm <- if (length(con_dati))
      Reduce(intersect, lapply(con_dati, function(x)
        names(x$tipi)[x$tipi == "NUMERIC"]))
    else Reduce(intersect, lapply(r, function(x) names(x$tipi)))
    setdiff(nm, c(input$ip_rep %||% "", input$ip_trt %||% "", input$ip_nome %||% ""))
  })
  
  observeEvent(rv$int_raw, {
    cols <- int_colonne()
    if (length(cols)) {
      r <- Filter(function(x) !is.null(x$d), rv$int_raw)[[1]]
      ru <- prove_ruoli_default(cols, unname(r$tipi[cols]))
      updateSelectInput(session, "ip_rep",  choices = cols, selected = ru$rep)
      updateSelectInput(session, "ip_trt",  choices = cols, selected = ru$trt)
      updateSelectInput(session, "ip_nome", choices = cols, selected = ru$nome)
    }
    cod <- vapply(rv$int_raw, `[[`, character(1), "codice")
    updateSelectInput(session, "ip_sel", choices = cod,
                      selected = if (isTRUE(input$ip_sel %in% cod)) input$ip_sel else NULL)
    updateSelectInput(session, "ip_rp_prova", choices = cod)
  }, ignoreNULL = FALSE)
  
  observe(updateCheckboxGroupInput(session, "ip_vars", choices = int_caratteri(),
                                   selected = isolate(input$ip_vars)))
  observeEvent(input$ip_all,
               updateCheckboxGroupInput(session, "ip_vars", choices = int_caratteri(),
                                        selected = int_caratteri()))
  observeEvent(input$ip_none,
               updateCheckboxGroupInput(session, "ip_vars", choices = int_caratteri(),
                                        selected = character(0)))
  
  observeEvent(input$ip_run, {
    r <- rv$int_raw
    if (!length(r)) { showNotification(tr("Aggiungere almeno una prova."), type = "warning"); return() }
    vars <- input$ip_vars
    if (!length(vars)) { showNotification(tr("Selezionare almeno un carattere."),
                                          type = "warning"); return() }
    nota <- showNotification(tr("Calcolo delle ANOVA di ogni prova..."), duration = NULL,
                             closeButton = FALSE, type = "message")
    on.exit(removeNotification(nota), add = TRUE)
    prove <- list()
    for (x in r) {
      p <- if (!is.null(x$prova)) x$prova else
        tryCatch(prove_prova(x$d, input$ip_rep, input$ip_trt, input$ip_nome, vars,
                                decimali = x$dec, codice = x$codice, titolo = x$titolo,
                                origine = x$origine),
                 error = function(e) { showNotification(
                   sprintf("%s: %s", x$codice, conditionMessage(e)),
                   type = "error", duration = 15); NULL })
      if (!is.null(p)) prove[[length(prove) + 1L]] <- p
    }
    if (!length(prove)) return()
    rv$int_prove <- prove
    rv$int_vars  <- vars
    rv$int_out   <- list()
    # pages with several traits: all are offered; pages with a single trait:
    # the first one. Scott-Knott accepts several traits and starts from the
    # first.
    for (id in c("inttab", "intmed")) {
      updateSelectInput(session, paste0(id, "_vars"), choices = vars, selected = vars)
      updateTextInput(session, paste0(id, "_tit"), value = rv$obj$title %||% "")
    }
    updateSelectInput(session, "intskt_vars", choices = vars, selected = vars[1])
    for (id in c("intmedl", "intind"))
      updateSelectInput(session, paste0(id, "_var"), choices = vars, selected = vars[1])
    updateSelectInput(session, "ip_rp_var", choices = vars, selected = vars[1])
    showNotification(sprintf(tr("%d prove pronte, %d caratteri."), length(prove), length(vars)),
                     type = "message", duration = 6)
  })
  
  int_stato <- function() {
    p <- rv$int_prove
    if (is.null(p))
      return(paste(tr("Nessuna elaborazione pronta: andare in PROVE DA ANALIZZARE,"),
                   tr("scegliere i file e premere 'Esegui le ANOVA'.")))
    sprintf(tr("%d prove: %s\n%d caratteri: %s"), length(p),
            paste(vapply(p, `[[`, character(1), "codice"), collapse = ", "),
            length(rv$int_vars), paste(rv$int_vars, collapse = ", "))
  }
  output$ip_stato <- renderText(int_stato())
  for (id in c("inttab", "intmed", "intmedl", "intind", "intskt"))
    local({ i <- id; output[[paste0(i, "_stato")]] <- renderText(int_stato()) })
  
  int_prospetto <- function() {
    validate(need(!is.null(rv$int_prove), tr("Eseguire prima le ANOVA.")))
    prove_prospetto(rv$int_prove)
  }
  output$ip_prosp <- DT::renderDT({
    p <- rv$int_prove
    if (is.null(p)) return(avviso_df(tr("Eseguire prima le ANOVA.")))
    d <- prove_prospetto(p)
    for (j in c(tr("Media"), "MSE", "C.V. %", tr("d.m.s. 5%"))) d[[j]] <- signif(d[[j]], 5)
    d
  }, selection = "none", rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  output$ip_prosp_xlsx <- downloadHandler(
    filename = function() tr("ANOVA_prove.xlsx"),
    content = function(file) tab_scrivi_xlsx(list(ANOVA = int_prospetto()), file))
  output$ip_prosp_csv <- downloadHandler(
    filename = function() tr("ANOVA_prove.csv"),
    content = function(file) tab_scrivi_csv(int_prospetto(), file))
  output$ip_prosp_txt <- downloadHandler(
    filename = function() tr("ANOVA_prove.txt"),
    content = function(file) tab_scrivi_txt(int_prospetto(), file))

  int_dati <- reactive({
    p <- rv$int_prove; req(p)
    prove_dati_lunghi(Filter(function(x) !is.null(x$dati), p))
  })
  output$ip_dati <- DT::renderDT({
    p <- rv$int_prove
    if (is.null(p)) return(avviso_df(tr("Eseguire prima le ANOVA.")))
    int_dati()
  }, selection = "none", rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE))
  output$ip_dati_xlsx <- downloadHandler(
    filename = function() tr("Dati_prove.xlsx"),
    contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    content = function(file)
      tab_scrivi_xlsx(tr_nomi(list(Dati = int_dati(), ANOVA = int_prospetto())), file))
  output$ip_dati_csv <- downloadHandler(
    filename = function() tr("Dati_prove.csv"),
    content = function(file) tab_scrivi_csv(int_dati(), file))
  output$ip_dati_txt <- downloadHandler(
    filename = function() tr("Dati_prove.txt"),
    content = function(file) tab_scrivi_txt(int_dati(), file))
  
  observeEvent(input$ip_rp_prova, {
    p <- rv$int_prove; if (is.null(p)) return()
    k <- match(input$ip_rp_prova, vapply(p, `[[`, character(1), "codice"))
    if (!is.na(k)) updateSelectInput(session, "ip_rp_var",
                                     choices = names(p[[k]]$report),
                                     selected = input$ip_rp_var)
  })
  output$ip_report <- renderText({
    p <- rv$int_prove
    if (is.null(p)) return(tr("Eseguire prima le ANOVA."))
    k <- match(input$ip_rp_prova %||% "", vapply(p, `[[`, character(1), "codice"))
    if (is.na(k)) return("")
    r <- p[[k]]$report[[input$ip_rp_var %||% ""]]
    if (is.null(r) || !nzchar(paste(r, collapse = "")))
      tr("Per questa prova non c'e' un tabulato ANOVA (dati insufficienti per l'analisi).")
    else paste(r, collapse = "\n")
  })
  
  # --- generation of the five reports --------------------------------------
  # Each page produces the text report and the same table as a data.frame for
  # Excel and CSV.
  int_collega <- function(id, testo, tabella) {
    observeEvent(input[[paste0(id, "_run")]], {
      if (is.null(rv$int_prove)) {
        showNotification(tr("Preparare prima le prove da PROVE DA ANALIZZARE."),
                         type = "warning"); return()
      }
      res <- tryCatch(list(txt = testo(), df = tabella()),
                      error = function(e) { showNotification(conditionMessage(e),
                                                             type = "error", duration = 15); NULL })
      if (is.null(res)) return()
      out <- rv$int_out; out[[id]] <- res; rv$int_out <- out
    })
    output[[paste0(id, "_txt")]] <- renderText({
      o <- rv$int_out[[id]]
      if (is.null(o)) tr("Premere 'Genera il tabulato'.")
      else prove_testo(o$txt)
    })
    generato <- function() {
      o <- rv$int_out[[id]]
      validate(need(!is.null(o), tr("Generare prima il tabulato.")))
      o
    }
    output[[paste0(id, "_dl")]] <- downloadHandler(
      filename = function() paste0(int_nome_file(id), ".txt"),
      content = function(file) prove_scrivi(generato()$txt, file))
    output[[paste0(id, "_xlsx")]] <- downloadHandler(
      filename = function() paste0(int_nome_file(id), ".xlsx"),
      contentType = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
      content = function(file) {
        o <- generato()
        tab_scrivi_xlsx(tr_nomi(list(
          Tabella = o$df,
          Prove = tr_nomi(data.frame(
            N = seq_along(rv$int_prove),
            Prova  = vapply(rv$int_prove, `[[`, character(1), "codice"),
            Titolo = vapply(rv$int_prove, `[[`, character(1), "titolo"),
            stringsAsFactors = FALSE)),
          ANOVA = prove_prospetto(rv$int_prove))), file)
      })
    output[[paste0(id, "_csv")]] <- downloadHandler(
      filename = function() paste0(int_nome_file(id), ".csv"),
      content = function(file) tab_scrivi_csv(generato()$df, file))
  }
  int_nome_file <- function(id) {
    t <- input[[paste0(id, "_tit")]] %||% ""
    t <- gsub("[^A-Za-z0-9_-]+", "_", trimws(t))
    t <- sub("^_+|_+$", "", t)
    if (nzchar(t)) substr(t, 1, 40) else toupper(sub("^int", "", id))
  }

  int_collega("inttab",
              testo   = function() prove_tab(rv$int_prove, input$inttab_vars, input$inttab_ord),
              tabella = function() prove_tab_df(rv$int_prove, input$inttab_vars, input$inttab_ord))
  observeEvent(input$inttab_vars, {
    v <- input$inttab_vars
    if (length(v)) updateSelectInput(session, "inttab_ord", choices = v,
                                     selected = if (isTRUE(input$inttab_ord %in% v))
                                       input$inttab_ord else v[1])
  })
  int_collega("intmed",
              testo   = function() prove_mdm(rv$int_prove, input$intmed_vars, input$intmed_tit %||% ""),
              tabella = function() prove_mdm_df(rv$int_prove, input$intmed_vars))
  int_collega("intmedl",
              testo   = function() prove_mdl(rv$int_prove, input$intmedl_var, input$intmedl_tit %||% ""),
              tabella = function() prove_mdl_df(rv$int_prove, input$intmedl_var))
  int_collega("intind",
              testo   = function() prove_ind(rv$int_prove, input$intind_var, input$intind_tit %||% ""),
              tabella = function() prove_ind_df(rv$int_prove, input$intind_var))
  int_collega("intskt",
              testo   = function() prove_skt(rv$int_prove, input$intskt_vars,
                                             input$intskt_tit %||% "",
                                             as.numeric(input$intskt_alpha %||% 0.05),
                                             input$intskt_gen),
              tabella = function() prove_skt_df(rv$int_prove, input$intskt_vars,
                                                as.numeric(input$intskt_alpha %||% 0.05),
                                                input$intskt_gen))

  
  # --- choice of the varieties for Scott-Knott -----------------------------
  # The names are taken from the trials already prepared, not from the file:
  # so they hold even when the trials come from different years.
  int_varieta <- reactive({
    p <- rv$int_prove
    if (is.null(p)) character(0) else prove_varieta(p)
  })
  observeEvent(rv$int_prove, {
    v <- int_varieta()
    updateSelectInput(session, "intskt_gen", choices = v, selected = v)
  }, ignoreNULL = FALSE)
  observeEvent(input$intskt_tutte,
               updateSelectInput(session, "intskt_gen", choices = int_varieta(),
                                 selected = int_varieta()))
  observeEvent(input$intskt_nessuna,
               updateSelectInput(session, "intskt_gen", choices = int_varieta(),
                                 selected = character(0)))
  observeEvent(input$intskt_comuni, {
    p <- rv$int_prove
    if (is.null(p)) return()
    v <- input$intskt_vars
    if (!length(v)) { showNotification(tr("Scegliere prima almeno un carattere."),
                                       type = "warning"); return() }
    pres <- prove_presenze(p, v[1])
    sel  <- names(pres)[pres == length(p)]
    updateSelectInput(session, "intskt_gen", choices = int_varieta(), selected = sel)
    showNotification(sprintf(tr("%d varieta' presenti in tutte e %d le prove."),
                             length(sel), length(p)), type = "message")
  })
  
  # The steps of the partition, one block per trait: with several traits the
  # groupings are independent and are to be read separately.
  output$intskt_passi <- DT::renderDT({
    p <- rv$int_prove
    if (is.null(p) || is.null(rv$int_out[["intskt"]]))
      return(avviso_df(tr("Generare prima il tabulato.")))
    vars <- input$intskt_vars
    if (!length(vars)) return(avviso_df(tr("Nessun carattere scelto.")))
    d <- do.call(rbind, lapply(vars, function(v) {
      r <- tryCatch(prove_skt_calcola(p, v, as.numeric(input$intskt_alpha %||% 0.05),
                                         input$intskt_gen), error = function(e) NULL)
      if (is.null(r) || is.null(r$passi)) return(NULL)
      tr_colonne(cbind(Carattere = v, r$passi), "Carattere")
    }))
    if (is.null(d)) return(avviso_df(tr("Nessuna divisione da mostrare.")))
    d$Lambda <- signif(d$Lambda, 5); d[[tr("Chi quadro")]] <- signif(d[[tr("Chi quadro")]], 5)
    d
  }, selection = "none", rownames = FALSE, options = list(pageLength = 15))
  
  output$intskt_riepilogo <- renderText({
    p <- rv$int_prove
    if (is.null(p)) return("")
    vars <- input$intskt_vars
    if (!length(vars)) return("")
    tot <- length(int_varieta())
    r <- tryCatch(prove_skt_calcola(p, vars[1],
                                       as.numeric(input$intskt_alpha %||% 0.05), input$intskt_gen),
                  error = function(e) NULL)
    if (is.null(r)) return("")
    sprintf(paste0(tr("Varieta' a confronto: %d su %d\n"),
                   tr("Prove: %d   varianza d'errore comune: %s (%d gdl)\n"),
                   tr("Osservazioni per media: %d%s")),
            length(r$nomi), tot, length(p), signif(r$mse, 5), as.integer(r$df),
            as.integer(r$n),
            if (length(r$esclusi))
              sprintf(tr("\nEscluse dalla scelta: %s"),
                      paste(head(r$esclusi, 12), collapse = ", ")) else "")
  })

  source(file.path(APP_DIR, "rand", "rand_riapri_server.R"), local = TRUE)

  # after a language change: the work of the previous page is taken back
  # (only if the change has just happened, not from an old session)
  s <- PARCHEGGIO$stato
  PARCHEGGIO$stato <- NULL
  # (an error here must not close the program: it starts again from scratch)
  if (!is.null(s) && difftime(Sys.time(), s$ora, units = "secs") < 120)
    session$onFlushed(function() tryCatch(lingua_ripristina(s), error = function(e)
      showNotification(paste(tr("Il lavoro di prima non si e' potuto riprendere:"),
                             conditionMessage(e)), type = "warning", duration = NULL)),
      once = TRUE)
}

shinyApp(ui = ui, server = server)
