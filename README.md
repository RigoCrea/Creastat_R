# CreaStat

R + Shiny program for variety trials, derived from Crea_Stat_R: data file
management, charts, ANOVA, statistical analyses, randomizations,
analysis of several trials and **analysis across several years and several
locations**. The program is in **Italian and English**: you switch from one
language to the other with the **IT / ENG** button (see *Language*).

Data are read and written only in **Excel** (`.xlsx`, `.xls`), **CSV** and
**TXT**; every result can be downloaded in Excel, CSV and TXT.

## Getting started

```r
shiny::runApp("path/to/Creastat_R")
```

where `path/to/Creastat_R` is the folder of this repository. Alternatively,
open `app.R` in RStudio/Positron and press **Run App**.

Required packages: `shiny`, `DT`, `dplyr`, `tidyr`, `ggplot2`, `openxlsx`,
`agricolae`, `pastecs`, `bestNormalize`, `car`, `lme4`, `emmeans`; `readxl`
is needed only to open old `.xls` files.

## Structure

The main file contains the list of pages (`PAGES`), the UI and the server.
The calculations are in `R/`:

| Module | |
|---|---|
| `lingua.R`              | the active language, the IT / ENG button, the `tr()` function that translates the texts |
| `lingua_en.R`           | the Italian -> English dictionary (`DIZ_EN`) |
| `dati_io.R`             | the data file in memory (table + dictionary of the variables) |
| `dati_tabelle.R`        | reading of Excel/CSV/TXT, listing, sorting, writing to Excel/CSV/TXT |
| `grafici.R`             | the 17 chart types of the Charts page, in PDF and PNG |
| `anova_factor.R`        | the 35 designs of the ANOVA page, with what each one is for and when to use it |
| `elaborazione.R`        | the analysis of the single trial (tables of the original scripts, models of the analysis across years) |
| `analisi_prove.R`       | the five tables of Trial Analysis |
| `analisi_pluriennale.R` | the engine of the combined analysis of several trials |
| `modulo_pluriennale.R`  | its interface, inserted in two tabs of the analysis page |
| `rand_riapri.R`         | reopening of a randomization from Excel or from an AEX/MEX layout, template and Data sheet of the Excel file |
| `inserimento_dati.R`    | the DATA ENTRY page: empty Data sheet, filled-in sheet, check and complete file |

`rand/Rand_AplhaLattice/app.R` is the original Alpha-Lattice generator: its
interface is used without modifying it. The RCBD generator is written in the
main file. `rand/rand_riapri_server.R` is the part of the randomization
server shared with Crea_Stat_R; it is outside `R/` because Shiny loads all the
files of that folder by itself at start-up.

## Menu

At the top right there are **Main menu**, the **theme** button (light/dark),
the **IT / ENG** language buttons and **Exit**. The theme choice is stored in
the browser; printing always comes out black on white.

**Closing** (since 17/12/2026). **Exit** asks for confirmation ("Any data and
results you have not saved will be lost"), then stops the program (in RStudio
the console becomes free again) and the page says that the program is closed.
When the browser tab or window is closed, or the page is reloaded, the browser
asks for confirmation with its own dialog (the text is the browser's and
cannot be changed); the warning appears only if the page has been used and
the program is still connected, and not on a language change. In RStudio and
Positron windows (also in the Viewer) this warning does not appear: RStudio
stops the program as soon as its window is closed, before asking the page,
and a page that refused to close would block the window without saying
anything. There, use **Exit**; to get the warning on the X as well, open the
program in the browser (Run App > Run External).

- **Sub-programs**: FILES, Data entry and editing, Sorting, Charts, Factorial
  and split-plot ANOVA, Listing. Until 09/12/2026 the Mathematical
  transformations (formulas on the variables) were in place of Charts; they
  were removed on request.
- **Data analysis**: a single entry, STATISTICAL DATA ANALYSIS. At the top of
  the page four tabs: *Single trial*, *Analysis across years and locations*,
  and the same two in the *+ Lattice* version (with the incomplete blocks of
  the alpha-lattice design).
- **Randomization and data output**: RANDOMIZATION (one page with the tabs
  *RAND RCBD* and *RAND ALPHA-LATTICE*), DATA ENTRY (since 15/12/2026) and
  SAVE / EXPORT.

In the **Factorial and split-plot ANOVA** page, under the choice of the
design, the *When to use it* box says what the design is for and in which
trials it is used; at the bottom of the page the table of all 35 designs can
be opened (texts in `FACTOR_USO` and `FACTOR_GUIDA` of `R/anova_factor.R`,
since 15/12/2026).
- **Trial Analysis**: trials to analyse, tables, means, means by location,
  indices, Scott-Knott.

## Language (IT / ENG)

The **IT / ENG** button switches the whole program from Italian to English
and back: menus, pages, messages, reports, table headers and the sheets of the
downloaded Excel files. The active language is the highlighted one.

- The chosen language is written in the `lingua.txt` file in the program
  folder: when reopened, the program starts in the language it was left in.
  Without the file it starts in Italian.
- When the language changes, the page reloads already translated and takes
  back the active file, the RCBD and Alpha-Lattice randomizations with their
  configuration, the Data sheet and the template, and the open page. The
  results of the analyses, of the ANOVA and of Trial Analysis have to be redone
  (their tables have the headers in the language they were computed in): if
  there are any, the program asks for confirmation before changing.
- Files reopen in both languages: an Excel file written in Italian (sheets
  `Griglia Campo`, `Matrice Dati`, `Dizionario`...) also opens with the program
  in English and vice versa; when exported again it comes out in the active
  language.
- The default template of the Data sheet is
  `Template/Template_Triticum_Biomass.xlsx` in English and
  `Template/Template_Biomassa_Triticale.xlsx` in Italian (see *Reopening a
  randomization, Data sheet*).

### Translations

The interface texts are written in Italian in the code. Every visible text goes
through `tr()`: in Italian it returns it as it is, in English it takes its
translation from the dictionary `R/lingua_en.R` (key = Italian text). For
table headers there are `tr_nomi()` (the names of a `data.frame`, a list or a
vector) and `tr_colonne()` (only some columns). The few words that are
translated in two ways in English have a context: `tr("Foglio", "carta")`
looks up the key `"carta|Foglio"`.

When a text is added or changed:

1. write it inside `tr()` (or `tr_nomi()` / `tr_colonne()` for headers);
2. add the translation to `R/lingua_en.R`;
3. run `tests/collaudo_traduzioni.R`: it lists the texts without a
   translation, checks that the English interface contains no Italian words
   and, as a reminder, shows the texts that look Italian but do not go through
   `tr()`.

A text without a translation stays in Italian; it does not block the program.

## Data files

FILES opens `.xlsx`, `.xls`, `.csv` and `.txt`. Column and decimal separators
are detected automatically (they can also be forced). The file in memory has
a dictionary of the variables (name, NUMERIC/TEXT type, print width and
decimals) that can be edited from the FILES table.

An Excel file with several sheets (since 23/11/2026): before opening it, the
program shows the sheets, with rows and columns of each one, and the user
chooses the one with the data. The sheet called `Dati` (or `Data`, `AEX`,
`MEX`) is already selected or, if there is none, the one with the largest
table. This applies in FILES, in TRIALS TO ANALYSE, in the analysis across
years and locations and for the layout of the RCBD randomization. The question
is not asked for the program's own files, where the data are known to be: the
Excel file of a randomization (Data sheet) and the data file saved with its
*Dizionario* (Dictionary, first sheet). Previously the first sheet was always
read. CSV and TXT files have a single table.

**Sorting**: up to 8 keys; for each one the *Order* menu offers ascending
(from the smallest to the largest, for texts from A to Z) or descending (from
the largest to the smallest). Until 23/11/2026 there was the *Decresc.* check
box.

SAVE / EXPORT writes to Excel, CSV or TXT. The Excel file also contains the
*Dizionario* (Dictionary) and *Info* sheets: when it is reopened from FILES,
types and decimals come back as they were (for example a code made only of
digits stays text).

## Charts

Since 09/12/2026, in place of the Mathematical transformations. You choose the
chart type, one or more columns of the active file (the active cases of FILES)
and, if needed, the column of the X axis and the grouping column; then *Create
the chart*. The chart can be downloaded in **PDF** (A4 landscape or portrait,
16:9) or in PNG, always on a white background; on screen it follows the
theme. Under the chart are the numbers that go with it (means, correlations,
regression, Shapiro-Wilk test).

The 17 types: histogram, density curve, box plot, violin plot, individual
points, bars of the means with error bars (standard error, standard deviation
or 95% confidence interval), means with error bars, horizontal bar ranking,
line chart, scatter plot with regression line, scatter plot matrix,
correlation map, normal Q-Q plot with the Shapiro-Wilk test, interaction plot,
frequency bars, pie chart, principal component biplot. They are made with
`ggplot2` (`R/grafici.R`), except the scatter plot matrix.

Since 10/12/2026 the **Download the R code** button downloads an R script
(`grafici_codice()`) that redraws the same chart outside the program: it
contains the columns used (the active cases), the data preparation as in the
program, the chart with ggplot2 and, as a comment, the line to save it in PDF
and the numbers of the note. The comments follow the language of the program.
`tests/collaudo_novita.R` compares the image drawn by the script with the one
of the program, byte by byte, for all the types: if a chart is changed in
`grafici_crea()`, the script must be changed too. In the individual points
chart the jitter has a fixed seed, so the points are in the same place on
screen, in the PDF, in the PNG and in the script.

## Documentation

`Guida_Guide/` contains the **user guide**, with screenshots of the program,
and the **technical specification** with all the formulas used in the
calculations, in PDF, in Italian and in English:

| File | |
|---|---|
| `Guida_CreaStat.pdf`                   | user guide, in Italian |
| `User_guide_CreaStat.pdf`              | user guide, in English |
| `Capitolato_tecnico_CreaStat.pdf`      | technical specification, in Italian |
| `Technical_specification_CreaStat.pdf` | technical specification, in English |

`Dataset_Esempio_Dataset_Example/` contains example data to try the program:
a single trial (`Esempio_singolo_ambiente_e_anno.csv`) and a group of trials
over several years and locations, with year and location in the columns
(`Esempio_multipli_ambienti_e_anni (2).csv`). The genotypes are identified by
codes (G01-G30) and the locations by letters. The `Example_...` files are the
same two files under English names (the column headers are in Italian).

`Template/` contains the templates of the Data sheet (see *Reopening a
randomization, Data sheet*).

## Randomizations

RAND RCBD uses two text files:

- **names TXT**: one genotype per line, in the order of the treatment numbers;
- **positions TXT** (advanced mode): one field number per line. The lines are
  read in groups as large as the replicates, one group per genotype in the
  order of the names file.

The layout is exported to Excel (information, field grid with one plot per
cell, number matrix, plot list), to CSV and to TXT (the plot list or the
matrix). The plot list - replicate, treatment, plot, machine, genotype - can
be opened from FILES as the trial file. The Alpha-Lattice design can also be
downloaded in Excel, CSV and TXT.

In the **sections** method (the RCBD default) the bands follow the field
numbers: with as many sections as replicates, each replicate (field numbers
1-T, T+1-2T, ...) contains each genotype only once, even when it ends halfway
along a row. Until 22/10/2026 the bands were counted from left to right in
each row while the field numbers run in a serpentine: with replicates ending
halfway along a row (for example 22 treatments on base 6) some genotypes
appeared twice in the same replicate, and those randomizations must be redone.
The Rip_1, Rip_2, ... columns of the Data Matrix now follow the field numbers
too.

At the top of the two tabs there is the **Reverse machine number position**
check box. Unticked, which is the default in both, each column starts from the
bottom; ticked, the machine numbers run in a serpentine (the first column goes
up, the second goes down, ...). It changes only the machine numbers, not the
positions or the field numbers, and it also works after the layout has been
generated. Until 10/11/2026 it was the other way round (unticked meant
serpentine) and in the RCBD the default was the serpentine; when a file made
back then is reopened, the check box sets itself as needed to get back the
numbers of the file.

### Reopening a randomization, Data sheet

Under the check box there is the **Reopen a randomization already made** panel.

- **Reopen from Excel**: loading the Excel file of a randomization brings back
  on screen the configuration (name, year, code, base, replicates, treatments,
  starting number, method, direction of the machine numbers), the field grid,
  the data matrix, the plot list and the print field book. The files of this
  program and of Crea_Stat_R open, also from earlier versions, and so do those
  of the old program (sheets `Tabella1`, `Tabella2`, `Info`). The source is
  always the grid: machine number, name and field number of each cell.
- **Insert AEX/MEX**: for already randomized trials whose Excel file has no
  Data sheet. Loaded after reopening the Excel file, the file is added to the
  trial; loaded on its own it rebuilds the layout with the base written in the
  configuration, and changing the base redraws the grid. If the file belongs
  to another trial, confirmation is asked. Since 23/11/2026 the layout can also
  be given in an Excel, CSV or TXT file with the columns of the Data sheet
  (replicate, treatment and plot in the first three, the name as in the
  template); for an Excel file with several sheets the sheet is chosen.
  Standard or advanced mode: from the `.AEX`/`.MEX` extension or from the sheet
  name (`AEX`/`MEX`), otherwise the one chosen in the page.
- **Change template**: the template decides the columns of the Data sheet; the
  one chosen here lasts until the program is closed. The default one is in
  `Template/`: `Template_Biomassa_Triticale.xlsx` in Italian and
  `Template_Triticum_Biomass.xlsx` (the same with English headers) in English.
  The other two, `Template_Orzo.xlsx` (Italian) and `Template_Barley.xlsx`
  (English), can be chosen with this button. To use another template by
  default, put it in the program folder as `maschera.xlsx` (Italian) or
  `template.xlsx` (English): these take precedence. Without any template the
  Data sheet has the basic columns `rep`, `treatment number`, `Plot number`,
  `varie` (`misc` in English) and `variety name`. Replicate, treatment and
  plot go in the first three columns; the name in the column whose header
  speaks of variety or name (`variety name`, fifth, in the Biomassa/Biomass
  templates; `NOME VARIETA'` / `VARIETY NAME`, fourth, in the Orzo/Barley
  ones).

The text files (names of the randomizations, AEX/MEX layouts) are read in
Windows-1252, the encoding of the original programs, or in UTF-8 if they were
saved that way. The spaces around the names are removed: in the old
fixed-width files they moved the name off centre in the grid of the Excel
file.

The Excel file takes the **trial name** as proposed name (failing that, the
code), and so do the CSV and TXT files. On the `Griglia Campo` (Field Grid)
sheet, under `CODICE PROVA`, there is the `ANNO VALUTAZIONE` (evaluation year)
line. At the end of the file there is the **`Dati`** sheet (`Data` in
English), in standard and advanced mode: the trial layout - replicate,
treatment number, plot number, name - already arranged in the columns of the
template. When a file that already has the sheet is reopened, the sheet is
kept as it is, with any measurements already written in it. Until 10/11/2026
the sheet was called `AEX` (`MEX` in advanced mode): those files reopen all
the same, with their measurements, and when they are exported again the sheet
takes the name `Dati`. Above the Data Matrix, on screen and on the Excel
sheet, there is the trial title (code - name), as above the field grid; on the
Excel sheet the table, header included, has all thin borders.

The Excel file of a randomization can also be opened from **FILES**: the
active file becomes its Data sheet, with the measurements written there, and
the trial is also reopened in the RAND RCBD tab. From there it is used by the
sub-programs, data analysis and Trial Analysis; it is closed with "Close the
file". Trial Analysis and the analysis across years also read the Data sheet
when the file of a randomization is loaded from disk. If the file does not
have the sheet yet, the data are the layout in the columns of the template,
without measurements. To avoid overwriting the randomization file, SAVE /
EXPORT proposes the file name with `_dati` at the end.

**Clear**, next to "Reopen from Excel", removes the open trial from the RAND
RCBD tab and brings the configuration back to its initial values, after a
confirmation. The file on disk and the active file stay.

In the Alpha-Lattice, trial name, year and code are optional: they go into the
header and into the `Info` sheet of the Excel file, from which the design is
reopened with **Reopen from Excel**.

## Data entry

The DATA ENTRY page (since 15/12/2026, `R/inserimento_dati.R`) takes the trial
from the randomization to the data to analyse:

1. the Excel file of the randomization is loaded: only its **Dati** (Data)
   sheet is taken (AEX or MEX in older files, which becomes Dati; if it is
   missing it is built from the layout in the columns of the template). The
   Alpha-Lattice files (plot list, key `plots`) and the files with the sheet
   alone are also read;
2. the sheet is downloaded **empty** (measurement columns emptied) in Excel or
   in CSV, choosing separator (semicolon, comma, tab) and decimals (comma or
   point);
3. the **filled-in** sheet is uploaded (Excel, CSV or TXT with automatic or
   chosen separator and decimals; also the whole randomization file with the
   filled-in sheet inside). The rows are matched by plot number; replicate,
   treatment and name stay those of the randomization, and the differences
   and the missing, extraneous or repeated plots are listed in the *Check*
   tab; new columns are added at the end;
4. the **complete data** are downloaded (Excel or CSV), or again the **whole
   randomization file** with the filled-in Data sheet in place of the empty one
   (the other sheets stay as they are); *Use as active file* brings it into the
   program's active file.

## Analysis across years and locations

Two tabs of the STATISTICAL DATA ANALYSIS page: the simple one and the
*+ Lattice* one, where the incomplete block column can be given.

1. **Trials**: the active file, uploaded files or files chosen from a folder
   are added. The year is proposed from the file name (`N36_2024_25` -> 2024)
   or from the year column and is corrected by double-clicking the table or
   with *Assign to the selected trials*; the same for the location. If the
   files already contain several environments, the year and location columns
   are given.
2. **Overview of the trials**: a locations x years grid with the trials of
   each environment, the type of model that follows from it and the matrix of
   the genotypes in common between the environments.
3. **Columns and model**: genotype, replicate, traits, covariates (optional)
   and traits to adjust, fixed or random environment effect, heritability
   threshold, LSD level, genetic correlations and covariances between traits
   (in the combined analysis and in each environment), combined analysis of
   each year and each location.
4. **Results**: combined BLUEs and BLUPs, analysis of the single environments,
   variance components and heritability (with the LSD of the BLUEs and of the
   BLUPs), analysis of each year and each location, genetic and phenotypic
   correlations with colour map, dendrogram, biplot and principal components,
   stability and adaptability (Wricke, Shukla, Finlay-Wilkinson), data
   distribution, correlations between traits, BLUEs by environment. All the
   tables, or a single one, can be downloaded in Excel, CSV and TXT; the
   correlation charts (maps, dendrograms, biplots) in a PDF.

Additions of 09/12/2026, the parts of META-R that were missing (compared with
META-R on the same data: the same numbers):

- **LSD of the BLUPs** also in the combined analysis (mean standard error of
  the differences between BLUPs, from the posterior variances, times
  Student's t);
- **combined analysis of each year** (over its locations) **and of each
  location** (over its years), META-R's "Combined by Management": sheets
  *Combinata per localita' e anno* and *BLUE BLUP per localita' e anno*;
- **correlations between traits within each environment** and **genetic
  covariances** (in the units of the traits and on the standardized data, as
  META-R writes them): sheets *Correlazioni caratteri* and *Corr caratteri per
  ambiente*;
- **principal components** of the genetic correlation matrices (sheets
  *Componenti principali* and *Autovalori*) and the **PDF of the charts**
  (*Charts in PDF* button).

Since 15/12/2026 the **covariates**, the last part of META-R that was missing:
one or more columns measured on the plots (plant stand, heading date...) enter
as a linear fixed effect, centred and scaled, in all the models of the chosen
traits (single environment, combined, each year and each location,
correlations between traits). The BLUEs are the means adjusted to the mean
value of the covariate; for each covariate the coefficient (column
`b_<covariate>`) and the test in the model of the BLUEs and of the BLUPs
(`p_<covariate>_BLUE`, `p_<covariate>_BLUP`) are reported. The plots without
the covariate stay out of the adjusted trait; a covariate that is constant in
an environment or confounded with the genotype is not used, with a note.
Comparison with the META-R code on its example data (yield and height
adjusted with heading date): BLUEs, BLUPs, variances, heritability, means, CV,
LSD of the BLUPs and F of the covariate are equal (relative differences below
1e-5) in the single environment and in the combined analysis with fixed and
random locations. Two different choices, on purpose: the genotype test is the
one of the adjusted means (META-R uses the sequential ANOVA with the genotype
before the covariate), and the degrees of freedom of the covariate test are
those of the error of the model that contains it. Without covariates the
results are identical, bit for bit, to those of before (six analyses
compared).

### The method

The approach is that of **META-R** (CIMMYT):

- each environment is analysed on its own with the genotype fixed (BLUE,
  model `y ~ Genotipo + Ripetizione`) and random (BLUP, `y ~ Ripetizione +
  (1|Genotipo)`), with heritability, LSD, CV and genotype test (F for the
  fixed model, likelihood ratio for the random one);
- the environments with heritability not above the threshold are left out;
- the remaining environments are analysed together with a REML mixed model;
- genetic correlation between environments = correlation of the BLUEs /
  square root of the product of the heritabilities; between traits from the
  variance of the sum.

Additional choices compared with META-R, for reliable results also with
unbalanced data:

- the replicate is always nested in the trial and in the environment
  (replicate 1 of one year is not that of another), even when all the
  environments are in a single file and year and location are read from its
  columns. Until 10/11/2026, with a single file the combined analysis saw the
  same replicates in all the environments, and the block effect of each
  environment ended up in the error. The BLUEs do not change; error variance,
  CV, heritability, LSD and BLUPs change the more, the more the blocks weigh
  (almost nothing if they do not weigh, as in `merge_anni_localita.csv`; with
  marked blocks the error variance came out more than double). The combined
  analyses made back then from a single file with several environments must be
  redone; those made with one file per environment were already right;
- if lme4 reports that the estimation of a model did not reach convergence
  (it happens with few years or few locations, where the likelihood is almost
  flat), the estimation restarts from the point reached with a second
  optimizer; the warning stays in the Notes column only if it is still there;
- the heritability used for the threshold and the correlations is the
  generalized one of Piepho and Moehring (2007), `H2 = s2G / (s2G + v/2)`,
  with `v` the mean variance of the differences between BLUEs; with balanced
  data it coincides with the classical one, which stays in the table anyway;
- with crossed years and locations (at least one location repeated over the
  years) the model separates the genotype x year, genotype x location and
  genotype x year x location interactions:
  `y ~ (1|G) + (1|A) + (1|L) + (1|A:L) + (1|Rip) + (1|G:A) + (1|G:L) + (1|G:A:L)`;
  if each year has different locations the model becomes hierarchical
  (`G:A` and `G:location within year`);
- besides the correlations between environments, those between years and
  between locations are computed, each one on the combined analysis of the
  group;
- the traits are compared only on the rows where both are present;
- the stability indices are added.

Checks (`tests/collaudo_motore.R`): on one environment the values coincide
with those of META-R (201 out of 204 on its example data; the other three are
the genotype test in the environments where some variety does not have one
plot in each replicate, which META-R does not adjust); with balanced data
the variance components and the heritability coincide with those of the
classical ANOVA, both with years only and with crossed years and locations; a
single file with year and location in the columns gives the same results as
one file per environment.

On 11/11/2026 all the calculations were redone independently on the file
`merge_anni_localita.csv` (3 years x 3 locations, 30 genotypes, 2 replicates,
5 traits): ANOVA written by hand for each environment and for the combined
analysis, REML from `mgcv` for the variance components, `nlme` for the
likelihood ratio test, `lm()` for Finlay-Wilkinson. On 196 comparisons
(means, BLUEs and BLUPs, variances, heritability, LSD, CV, p values,
correlations between environments, between years, between locations and
between traits, stability indices) the values of the program coincide with
the recomputation.

## Tests

```
Rscript tests/collaudo_motore.R           <program folder>
Rscript tests/collaudo_app.R              <program folder>
Rscript tests/collaudo_numeri_macchina.R  <program folder>
Rscript tests/collaudo_riapri.R           <program folder>
Rscript tests/collaudo_ripetizioni.R      <program folder>
Rscript tests/collaudo_lingua.R           <program folder>
Rscript tests/collaudo_traduzioni.R       <program folder>
Rscript tests/collaudo_fogli.R            <program folder> [it|en]
Rscript tests/collaudo_novita.R           <program folder> [it|en]
Rscript tests/collaudo_inserimento.R      <program folder> [it|en]
Rscript tests/collaudo_covariate.R        <program folder> [it|en]
Rscript tests/collaudo_correzioni.R       <program folder> [it|en]
Rscript tests/collaudo_licenza.R          <program folder>
python -I tests/collaudo_chiusura.py      <program folder>
```

`collaudo_fogli.R` tests the choice of the sheet of Excel files, the
randomization layout from Excel/CSV and the sorting; `collaudo_novita.R` the
additions of 09/12/2026: the 17 charts, the LSD of the BLUPs, the analysis by
year and location, the correlations between traits by environment with the
covariances, the principal components and the PDF of the charts, the R code
of the charts and the use of the 35 ANOVA designs. `collaudo_inserimento.R`
goes through DATA ENTRY with a real randomization (empty sheet in Excel and
CSV, filled-in sheet in Excel, CSV, TXT and inside the whole file,
differences, complete file, files with the MEX or AEX sheet or without a
sheet, Alpha-Lattice); `collaudo_covariate.R` the covariates (META-R values,
classical analysis of covariance, edge cases, page); `collaudo_correzioni.R`
the replicates of the single trial, the ANOVA with estimated missing values,
the separation of means and the genotype test, against `lm()` and `emmeans`;
`collaudo_licenza.R` the `LICENSE` file and the license section at the bottom
of the menu, in Italian and in English. `collaudo_chiusura.py` (Python, no
extra packages) tests the closing warning and the Exit button in a real
browser: it starts the program, opens it in Edge without windows and checks
reload, closing the tab, e-mail, downloads, language change, the RStudio
windows, Exit with Cancel and confirmed, program stopped from outside (14
checks, about 3 minutes).

The second one starts the server without a browser and goes through all the
pages with data built on the spot: opening of the three formats, edits,
ANOVA, listing, analysis, saving, randomizations, Trial Analysis and analysis
across years, with all the downloads. The third, the fourth and the fifth
concern the randomizations: the machine numbers check box, and reopening, file
name, evaluation year, Data sheet and template. `collaudo_lingua.R` tests the
IT / ENG button (saved choice, reopening, work taken back after the change),
`collaudo_traduzioni.R` the English dictionary.

These tests run the program in Italian. In `tests/inglese/` there are the same
five tests with the program in English (they are run the same way,
`Rscript tests/inglese/collaudo_app.R <program folder>`): they also check that
texts, reports and Excel sheets come out in English and that the files written
in Italian reopen. No test touches the language saved in `lingua.txt`.

`tests/verifica_calcoli.R` is not an everyday test: it redoes independently
all the calculations of the analysis across years and locations on the file
`merge_anni_localita.csv` (not included in the repository) and compares them
with those of the program (see *The method*). It is run with
`Rscript tests/verifica_calcoli.R <program folder> <path of the csv>`
and takes about twenty minutes.

## Note

The Word guide of Crea_Stat_R still describes the MSTAT formats and does not
apply to this program. Old `.DAT` files are converted by opening them with
Crea_Stat_R and saving them in Excel. Of the Crea_Stat_R formats only the
`.AEX`/`.MEX` layout remains here as input, in the RAND RCBD tab, to bring
already randomized trials into the Excel file.

## License

CreaStat is released under the **MIT license** (`LICENSE` file).
Copyright (c) 2026 Andrea Rigato (andrea.rigato@crea.gov.it).

Anyone may use, copy, modify and redistribute the program, also in a fork,
provided that they keep the copyright notice and the text of the license. The
same information, with the request for citation, is at the bottom of the main
menu (`licenza_ui()` in `CreaStat.R`). Version, year, author and e-mail are in
the constants `APP_VERSIONE`, `APP_ANNO`, `APP_AUTORE` and `APP_EMAIL`, to be
kept equal to the copyright line of `LICENSE`; the license text shown in the
program is read from that file.

R and the packages used have their own licenses (GNU GPL or MIT) and are
installed separately from CRAN.
