# ===========================================================================
#  R/lingua_en.R
#  Italian -> English dictionary of all the texts of the program. The key is
#  the Italian text written in the code (inside tr()); for the few words that
#  are translated in two ways the key is "contesto|testo" (context|text).
#  When a text is added or changed in the code, its translation must be
#  added here: tests/collaudo_traduzioni.R lists the missing ones.
# ===========================================================================

DIZ_EN <- c(
  "--- LOG ANCOVA/ANOVA VARIABILE: " =
    "--- ANCOVA/ANOVA LOG, VARIABLE: ",
  "          Media" =
    "          Mean",
  "        A N A L I S I   D E L L A   V A R I A N Z A" =
    "        A N A L Y S I S   O F   V A R I A N C E",
  "        FILE GENOTIPI= " =
    "        GENOTYPES FILE= ",
  "       d.m.s.  5%" =
    "       LSD     5%",
  "       Media" =
    "       Mean",
  "      d.m.s." =
    "      LSD",
  "      Media" =
    "      Mean",
  "     Media" =
    "     Mean",
  "    Nome Variet\u00e0" =
    "    Variety Name",
  "   analisi combinata non eseguita: %s" =
    "   combined analysis not run: %s",
  "   covariata %s: coefficiente %s, p %s (BLUE) e %s (BLUP)" =
    "   covariate %s: coefficient %s, p %s (BLUE) and %s (BLUP)",
  "   media %s   H2 %s   LSD dei BLUE %s   LSD dei BLUP %s   CV %s%%" =
    "   mean %s   H2 %s   LSD of BLUEs %s   LSD of BLUPs %s   CV %s%%",
  "   modello: %s" =
    "   model: %s",
  "   Nome prova:   %s   %s" =
    "   Trial name:   %s   %s",
  "  (predefinita)" =
    "  (default)",
  "  Casi esclusi per fattori mancanti: %d" =
    "  Cases excluded for missing factors: %d",
  "  Disegno  : " =
    "  Design   : ",
  "  Media generale : %12.4f" =
    "  Grand mean     : %12.4f",
  "  Modello  : " =
    "  Model    : ",
  "  Valori mancanti stimati: %d (GL dell'errore ridotti di altrettanto)" =
    "  Missing values estimated: %d (error DF reduced by as many)",
  "  Variabile: " =
    "  Variable : ",
  "  Varianza errore: %12.4f   (GL = %d)" =
    "  Error variance : %12.4f   (DF = %d)",
  " (al posto della prova che c'era)" =
    " (replacing the trial that was there)",
  " (fra parentesi il numero di valori presenti)" =
    " (in brackets the number of values present)",
  " |  MEDIA" =
    " |  MEAN",
  " | Anno valutazione: " =
    " | Evaluation year: ",
  " Chiudendolo si perde tutto." =
    " Closing it loses everything.",
  " e " =
    " and ",
  " e altre %d" =
    " and %d more",
  " Il nome della prova di prima e' stato tolto e il codice e' ora " =
    " The name of the previous trial was removed and the code is now ",
  " in lettura e scrittura: il separatore " =
    " for reading and writing: the column ",
  " Nome variet\u00e0" =
    " Variety name",
  " per " =
    " by ",
  " per la randomizzazione RCBD avanzata: " =
    " for the advanced RCBD randomization: ",
  " per le randomizzazioni: un genotipo per riga" =
    " for the randomizations: one genotype per line",
  " sezioni)" =
    " sections)",
  " su ... " =
    " of ... ",
  "\n\nATTENZIONE: nel file i rilievi non sono ancora stati inseriti.\n" =
    "\n\nWARNING: the measurements have not been entered in the file yet.\n",
  "\nEscluse dalla scelta: %s" =
    "\nExcluded from the choice: %s",
  "\nServono almeno tre unita' con correlazioni complete" =
    "\nAt least three units with complete correlations are needed",
  "% della varianza totale" =
    "% of the total variance",
  "%d %s, %d genotipi" =
    "%d %s, %d genotypes",
  "%d casi   %d variabili (%d numeriche, %d di testo)\n" =
    "%d cases   %d variables (%d numeric, %d text)\n",
  "%d casi eliminati" =
    "%d cases deleted",
  "%d casi, %d variabili" =
    "%d cases, %d variables",
  "%d numeri delle posizioni cadono fuori dalla griglia e sono stati saltati." =
    "%d position numbers fall outside the grid and were skipped.",
  "%d parcelle hanno nel file un nome diverso da quello della griglia (%s): resta quello della griglia." =
    "%d plots have in the file a name different from the one on the grid (%s): the grid one is kept.",
  "%d parcelle hanno sulla griglia un nome diverso da quello della matrice dei" =
    "%d plots have on the grid a name different from the one in the data",
  "%d parcelle portano un nome che nell'elenco compare piu' volte, e il file" =
    "%d plots carry a name that appears several times in the list, and the file",
  "%d parcelle senza il valore della covariata: escluse" =
    "%d plots without the covariate value: excluded",
  "%d prove aggiunte." =
    "%d trials added.",
  "%d prove pronte, %d caratteri." =
    "%d trials ready, %d traits.",
  "%d prove: %s\n%d caratteri: %s" =
    "%d trials: %s\n%d traits: %s",
  "%d righe senza la ripetizione: escluse dai calcoli." =
    "%d rows without the replicate: excluded from the calculations.",
  "%d valori non numerici sono diventati mancanti." =
    "%d non-numeric values have become missing.",
  "%d varieta' presenti in tutte e %d le prove." =
    "%d varieties present in all %d trials.",
  "%s - analisi combinata" =
    "%s - combined analysis",
  "%s - correlazioni" =
    "%s - correlations",
  "%s - correlazioni per gruppi" =
    "%s - correlations by group",
  "%s  (righe: %d, colonne: %d)" =
    "%s  (rows: %d, columns: %d)",
  "%s  (vuoto)" =
    "%s  (empty)",
  "%s  [%d valori]" =
    "%s  [%d values]",
  "%s  [VUOTA]" =
    "%s  [EMPTY]",
  "%s %s: %d parcelle, %d ripetizioni, %d trattamenti%s%s." =
    "%s %s: %d plots, %d replicates, %d treatments%s%s.",
  "%s (%s). CreaStat: gestione e analisi statistica delle prove varietali. Versione %s." =
    "%s (%s). CreaStat: management and statistical analysis of variety trials. Version %s.",
  "%s aggiunto alla prova: %d parcelle. %s" =
    "%s added to the trial: %d plots. %s",
  "%s ha %d parcelle, la prova aperta ne ha %d; quelle con lo stesso numero di campo sono %d%s." =
    "%s has %d plots, the open trial has %d; those with the same field number are %d%s.",
  "%s non ha la scheda Dati: il file attivo e' lo schema della prova" =
    "%s has no Data sheet: the active file is the trial layout",
  "%s non si legge come maschera: serve un file Excel (.xlsx) con le" =
    "%s cannot be read as a template: an Excel file (.xlsx) with the column",
  "%s per %s" =
    "%s by %s",
  "%s per ambiente" =
    "%s by environment",
  "%s riaperto: %d entries, blocchi da %d, %d replicazioni." =
    "%s reopened: %d entries, blocks of %d, %d replications.",
  "%s, analisi combinata: %s" =
    "%s, combined analysis: %s",
  "%s, foglio %s" =
    "%s, sheet %s",
  "%s, scheda %s della randomizzazione" =
    "%s, %s sheet of the randomization",
  "%s: %d ambienti inclusi su %d" =
    "%s: %d environments included out of %d",
  "%s: %d righe" =
    "%s: %d rows",
  "%s: nessun dato." =
    "%s: no data.",
  "%s: nessuna varieta' con dati fra quelle scelte." =
    "%s: no variety with data among the chosen ones.",
  "%s: queste posizioni sono di una prova a %d ripetizioni." =
    "%s: these positions belong to a trial with %d replicates.",
  "%s: queste posizioni sono di una prova a %d trattamenti." =
    "%s: these positions belong to a trial with %d treatments.",
  "&#9728; Tema chiaro" =
    "&#9728; Light theme",
  "&#9790; Tema scuro" =
    "&#9790; Dark theme",
  "(%d)  Indice medio della %s" =
    "(%d)  Mean index of the variety",
  "(%d)  Indice medio della variet\u00e0" =
    "(%d)  Mean index of the variety",
  "(%d)  Numero campi con indice >= 100" =
    "(%d)  Number of fields with index >= 100",
  "(da indicare)" =
    "(to be given)",
  "(Excel, CSV o TXT)." =
    "(Excel, CSV or TXT).",
  "(in memoria)" =
    "(in memory)",
  "(mancante)" =
    "(missing)",
  "(memoria)" =
    "(memory)",
  "(nessuna)" =
    "(none)",
  "(nessuno)" =
    "(none)",
  "(non salvato)" =
    "(not saved)",
  "(tutti i caratteri)" =
    "(all traits)",
  ", %d sezioni" =
    ", %d sections",
  ", e in %d il nome e' diverso" =
    ", and in %d the name is different",
  ". R e i pacchetti hanno ognuno la propria licenza (GNU GPL o MIT), non fanno parte del " =
    ". R and the packages each have their own license (GNU GPL or MIT); they are not part of the ",
  ": le prove da mettere insieme" =
    ": the trials to put together",
  ": riscrivere il nome se serve." =
    ": write the name again if needed.",
  "; il file non ha ancora la scheda Dati" =
    "; the file does not have the Data sheet yet",
  "[Dall'ordine delle righe]" =
    "[From the row order]",
  "[Nessuno]" =
    "[None]",
  "[Numerazione dai genotipi]" =
    "[Numbering from the genotypes]",
  "^ *(treatment|trattamento|n\\. *trattamento|genotip)" =
    "^ *(treatment|trattamento|n\\. *trattamento|genotip|genotyp)",
  "_ambienti" =
    "_environments",
  "_Campo" =
    "_Field",
  "_con_dati" =
    "_with_data",
  "_dati" =
    "_data",
  "_dati_completi" =
    "_complete_data",
  "_grafici_" =
    "_charts_",
  "_Macchina" =
    "_Machine",
  "_scheda_vuota" =
    "_empty_sheet",
  "<b>Nessun dato nei caratteri selezionati.</b><br>" =
    "<b>No data in the selected traits.</b><br>",
  "1. Da dove prendere le prove" =
    "1. Where to take the trials from",
  "1. Dati da elaborare" =
    "1. Data to analyse",
  "1. File della randomizzazione" =
    "1. Randomization file",
  "132 colonne" =
    "132 columns",
  "16:9 (presentazioni)" =
    "16:9 (presentations)",
  "2. Configurazione analisi" =
    "2. Analysis settings",
  "2. Prove in elenco" =
    "2. Trials in the list",
  "2. Quadro delle prove per anno" =
    "2. Overview of the trials by year",
  "2. Quadro delle prove per anno e localita'" =
    "2. Overview of the trials by year and location",
  "2. Scheda Dati compilata" =
    "2. Filled-in Data sheet",
  "3. Colonne e modello" =
    "3. Columns and model",
  "3. File completo" =
    "3. Complete file",
  "3. Risultati" =
    "3. Results",
  "3. Ruolo delle colonne" =
    "3. Role of the columns",
  "4. Caratteri da elaborare" =
    "4. Traits to analyse",
  "4. Risultati" =
    "4. Results",
  "80 colonne" =
    "80 columns",
  "A" =
    "To",
  "A ogni prova si assegna l'anno: ogni anno e' un ambiente. " =
    "Each trial gets a year: every year is an environment. ",
  "A ogni prova si assegnano l'anno e la localita': ogni combinazione anno - localita' e' un ambiente. " =
    "Each trial gets a year and a location: every year - location combination is an environment. ",
  "a punteggio" =
    "by score",
  "a serpentina" =
    "serpentine",
  "a sezioni" =
    "by sections",
  "A4 orizzontale" =
    "A4 landscape",
  "A4 verticale" =
    "A4 portrait",
  "Adattabilita' dei genotipi (Finlay e Wilkinson)" =
    "Adaptability of the genotypes (Finlay and Wilkinson)",
  "agganciate fra prove diverse con il nome, non con il numero di " =
    "linked between different trials by name, not by treatment ",
  "Aggiorna" =
    "Refresh",
  "Aggiorna elenco" =
    "Refresh list",
  "Aggiungere almeno una prova." =
    "Add at least one trial.",
  "Aggiungere le prove: qui compare il quadro." =
    "Add the trials: the overview appears here.",
  "Aggiungere prima le prove." =
    "Add the trials first.",
  "Aggiungi" =
    "Add",
  "Aggiungi casi" =
    "Add cases",
  "Aggiungi i file scelti" =
    "Add the chosen files",
  "Aggiungi il file attivo" =
    "Add the active file",
  "Aggiungi il file attivo del programma" =
    "Add the program's active file",
  "Aggiungi le prove selezionate" =
    "Add the selected trials",
  "Alcuni file contengono piu' fogli" =
    "Some files contain several sheets",
  "Almeno due colonne numeriche: la correlazione di Pearson di ogni coppia, a colori, con il valore e gli asterischi di significativita' (* 5%, ** 1%, *** 0,1%)." =
    "At least two numeric columns: the Pearson correlation of each pair, in colour, with the value and the significance stars (* 5%, ** 1%, *** 0.1%).",
  "Almeno due colonne numeriche: le osservazioni sui primi due assi delle componenti principali dei dati standardizzati, con le frecce delle colonne. Con il raggruppamento i punti sono colorati per gruppo." =
    "At least two numeric columns: the observations on the first two principal component axes of the standardized data, with the arrows of the columns. With grouping the points are coloured by group.",
  "Almeno due colonne numeriche: ogni coppia in un riquadro, con il coefficiente di correlazione di Pearson." =
    "At least two numeric columns: each pair in a panel, with the Pearson correlation coefficient.",
  "Altezza" =
    "Height",
  "Ambiente" =
    "Environment",
  "ambienti" =
    "environments",
  "Ambienti" =
    "Environments",
  "ambienti (qui %d genotipi completi su %d ambienti)" =
    "environments are needed (here %d complete genotypes in %d environments)",
  "ambienti difficili), deviazioni dalla regressione (s2d) e R2." =
    "difficult environments), deviations from the regression (s2d) and R2.",
  "ambienti utilizzabili: %d, ne servono almeno 2" =
    "usable environments: %d, at least 2 are needed",
  "Ambienti: %d  (%s)" =
    "Environments: %d  (%s)",
  "analisi combinata" =
    "combined analysis",
  "Analisi combinata di" =
    "Combined analysis of",
  "Analisi combinata di ogni anno e di ogni localita', con le correlazioni fra anni e fra localita'" =
    "Combined analysis of each year and of each location, with the correlations between years and between locations",
  "Analisi combinata non disponibile" =
    "Combined analysis not available",
  "Analisi di ogni ambiente e motivo dell'eventuale esclusione." =
    "Analysis of each environment and reason for any exclusion.",
  "analisi non disponibile" =
    "analysis not available",
  "Analisi per anno e per localita' non disponibile: servono anni e localita' incrociati e la casella della sezione 3." =
    "Analysis by year and by location not available: crossed years and locations and the box in section 3 are needed.",
  "Analisi Prove" =
    "Trial Analysis",
  "Analisi su piu' anni" =
    "Analysis over several years",
  "Analisi su piu' anni e localita'" =
    "Analysis over several years and locations",
  "Analisi terminata correttamente senza interruzioni!" =
    "Analysis completed without interruptions!",
  "Analisi terminata: %d ambienti, %d caratteri combinati su %d." =
    "Analysis finished: %d environments, %d traits combined out of %d.",
  "Analisi_anni" =
    "Analysis_years",
  "Analisi_anni_localita" =
    "Analysis_years_locations",
  "anch'esso: si chiude con 'Chiudi il file'." =
    "stays too: it is closed with 'Close the file'.",
  "ancora salvate da SALVA / ESPORTA." =
    "saved from SAVE / EXPORT are lost.",
  "Anni" =
    "Years",
  "anni" =
    "years",
  "Anni e localita' incrociati: il modello separa le interazioni genotipo x anno, " =
    "Years and locations crossed: the model separates the genotype x year, ",
  "Anno" =
    "Year",
  "Anno da indicare" =
    "Year to be given",
  "Anno e localita' si leggono da colonne dei file (file che contengono piu' ambienti)" =
    "Year and location are read from columns of the files (files that hold several environments)",
  "Anno valutazione" =
    "Evaluation year",
  "ANNO VALUTAZIONE: " =
    "EVALUATION YEAR: ",
  "Anno x Localita'" =
    "Year x Location",
  "Annulla" =
    "Cancel",
  "ANOVA di una prova" =
    "ANOVA of one trial",
  "ANOVA fattoriale e split-plot" =
    "Factorial and split-plot ANOVA",
  "ANOVA_prove.csv" =
    "ANOVA_trials.csv",
  "ANOVA_prove.txt" =
    "ANOVA_trials.txt",
  "ANOVA_prove.xlsx" =
    "ANOVA_trials.xlsx",
  "Anteprima ANOVA" =
    "ANOVA preview",
  "Anteprima dei dati esportati" =
    "Preview of the exported data",
  "Anteprima Mappa 2D" =
    "2D Map Preview",
  "aperto %s" =
    "opened %s",
  "Applica" =
    "Apply",
  "Apri da disco" =
    "Open from disk",
  "Apri file" =
    "Open file",
  "Apri il foglio scelto" =
    "Open the chosen sheet",
  "aprire da FILES il file con i rilievi prima di lanciare l'elaborazione." =
    "open from FILES the file with the measurements before running the analysis.",
  "Aprire prima un file dati (FILES)." =
    "Open a data file first (FILES).",
  "Aprire prima un file dati." =
    "Open a data file first.",
  "Asse X: una colonna (numerica o di testo, per esempio l'anno); asse Y: una o piu' colonne numeriche. Per ogni valore di X si unisce la media; con il raggruppamento una linea per gruppo." =
    "X axis: a column (numeric or text, for example the year); Y axis: one or more numeric columns. For each value of X the mean is joined; with grouping one line per group.",
  "Asse X: una colonna numerica; asse Y: una o piu' colonne numeriche. Con la retta di regressione si leggono l'equazione, r e R2." =
    "X axis: a numeric column; Y axis: one or more numeric columns. With the regression line the equation, r and R2 are shown.",
  "Assegna alle prove selezionate" =
    "Assign to the selected trials",
  "Assegnare una variabile a ogni ruolo richiesto dal disegno." =
    "Assign a variable to every role the design needs.",
  "Assegnare una variabile a ogni ruolo." =
    "Assign a variable to every role.",
  "assegnati nella tabella delle prove." =
    "assigned in the trials table.",
  "Attenzione: %d trattamenti non compaiono una volta sola in ogni" =
    "Warning: %d treatments do not appear exactly once in every",
  "Attenzione: questo file non e' mai stato salvato su disco." =
    "Warning: this file has never been saved to disk.",
  "automatico" =
    "automatic",
  "Autore: " =
    "Author: ",
  "Autovalore" =
    "Eigenvalue",
  "Autovalori" =
    "Eigenvalues",
  "Avvisi:" =
    "Warnings:",
  "Avviso" =
    "Notice",
  "Barre delle frequenze" =
    "Frequency bar chart",
  "Barre delle medie con barre di errore" =
    "Bar chart of means with error bars",
  "Barre di errore" =
    "Error bars",
  "Barre di errore: %s." =
    "Error bars: %s.",
  "BASE SCHEMA SPERIMENTALE: %s  RIPETIZIONI: %s  TRATTAMENTI: %s" =
    "LAYOUT BASE: %s  REPLICATES: %s  TREATMENTS: %s",
  "Base sperimentale" =
    "Layout base (plots per row)",
  "Bilanciamento Repliche:" =
    "Replicate balancing:",
  "Biplot delle componenti principali" =
    "Principal component biplot",
  "Biplot: %s\n%s" =
    "Biplot: %s\n%s",
  "Blocchi incompleti" =
    "Incomplete blocks",
  "Blocchi randomizzati a due fattori combinati su localita' (o su anni)" =
    "Randomized blocks with two factors combined over locations (or years)",
  "Blocchi randomizzati a un fattore combinati su localita' (o su anni)" =
    "Randomized blocks with one factor combined over locations (or years)",
  "Blocchi randomizzati completi a due fattori" =
    "Randomized complete blocks with two factors",
  "Blocchi randomizzati completi a quattro fattori" =
    "Randomized complete blocks with four factors",
  "Blocchi randomizzati completi a tre fattori" =
    "Randomized complete blocks with three factors",
  "Blocchi randomizzati completi a un fattore" =
    "Randomized complete blocks with one factor",
  "Blocchi randomizzati per A e B, con il fattore C split-plot su A e B" =
    "Randomized blocks for A and B, with factor C split-plot on A and B",
  "Blocchi randomizzati per A, B split-plot su A e C split-plot su B" =
    "Randomized blocks for A, B split-plot on A and C split-plot on B",
  "Blocchi randomizzati per A, con i fattori B e C split-plot su A" =
    "Randomized blocks for A, with factors B and C split-plot on A",
  "Blocchi randomizzati per il fattore A, con il fattore B split-plot su A" =
    "Randomized blocks for factor A, with factor B split-plot on A",
  "Blocco" =
    "Block",
  "Blocco incompleto" =
    "Incomplete block",
  "Blocco Incompleto %d:" =
    "Incomplete Block %d:",
  "block, replication): un RCBD va riaperto dalla scheda RAND RCBD." =
    "block, replication): an RCBD must be reopened from the RAND RCBD tab.",
  "BLUE BLUP combinati" =
    "Combined BLUE BLUP",
  "BLUE BLUP per localita' e anno" =
    "BLUE BLUP by location and year",
  "BLUE di %s" =
    "BLUE of %s",
  "BLUE e BLUP" =
    "BLUE and BLUP",
  "BLUE e BLUP di ogni genotipo" =
    "BLUEs and BLUPs of each genotype",
  "BLUE per ambiente" =
    "BLUE by environment",
  "Box plot" =
    "Box plot",
  "C.V. e d.m.s. di ogni prova e di ogni carattere: sono i valori da " =
    "C.V. and LSD of each trial and of each trait: they are the values ",
  "Calcola" =
    "Compute",
  "calcolate qui, partendo dai file scelti in " =
    "computed here, starting from the files chosen in ",
  "Calcolo delle ANOVA di ogni prova..." =
    "Computing the ANOVA of each trial...",
  "Cambia lingua" =
    "Change language",
  "Cambia maschera" =
    "Change template",
  "Cambiare lingua?" =
    "Change language?",
  "Campi con indice >= 100" =
    "Fields with index >= 100",
  "Carattere" =
    "Trait",
  "carattere il numero di ambienti in cui il genotipo compare; in " =
    "trait the number of environments where the genotype appears; at ",
  "Carattere su cui ordinare le varieta'" =
    "Trait to sort the varieties on",
  "Carattere_1" =
    "Trait_1",
  "Carattere_2" =
    "Trait_2",
  "Caratteri" =
    "Traits",
  "caratteri" =
    "traits",
  "Caratteri corretti con le covariate" =
    "Traits adjusted for the covariates",
  "Caratteri da analizzare" =
    "Traits to analyse",
  "Caratteri da correggere con la covariata" =
    "Traits to adjust for the covariate",
  "Caratteri senza dati, ignorati nei calcoli:" =
    "Traits without data, ignored in the calculations:",
  "Caratteri, nell'ordine in cui vanno incolonnati" =
    "Traits, in the order of the columns",
  "Carica nomi entries (.txt)" =
    "Load entry names (.txt)",
  "Carica prove (Excel, CSV, TXT)" =
    "Load trials (Excel, CSV, TXT)",
  "Carica un file e fai clic su 'Genera Tabelle'" =
    "Load a file and click 'Generate Tables'",
  "Caricare il file Excel della randomizzazione." =
    "Load the Excel file of the randomization.",
  "Caricare la scheda con i dati inseriti." =
    "Load the sheet with the data entered.",
  "Caricare prima il file della randomizzazione e la scheda compilata." =
    "Load the randomization file and the filled-in sheet first.",
  "Caricare prima il file Excel della randomizzazione." =
    "Load the Excel file of the randomization first.",
  "Caricare prima la scheda con i dati inseriti." =
    "Load the sheet with the data entered first.",
  "caricato %s (copia in memoria)" =
    "loaded %s (copy in memory)",
  "carta|Foglio" =
    "Paper",
  "Cartella" =
    "Folder",
  "Cartella di destinazione" =
    "Target folder",
  "Cartella inesistente." =
    "The folder does not exist.",
  "Cartella superiore" =
    "Parent folder",
  "Casi" =
    "Cases",
  "casi aggiunti" =
    "cases added",
  "Casi vuoti da aggiungere" =
    "Empty cases to add",
  "Caso" =
    "Case",
  "casuale" =
    "random",
  "che sfrutta gli ambienti favorevoli, b < 1 genotipo adatto agli " =
    "that exploits favourable environments, b < 1 genotype suited to ",
  "Chi quadro" =
    "Chi-square",
  "Chiave" =
    "Key",
  "Chiavi di ordinamento" =
    "Sort keys",
  "Chiude il programma" =
    "Closes the program",
  "Chiudere il file?" =
    "Close the file?",
  "Chiudere il programma?" =
    "Close the program?",
  "Chiudi il file" =
    "Close the file",
  "Chiudi il programma" =
    "Close the program",
  "Ci sono differenze con la randomizzazione: vedere la scheda Controllo." =
    "There are differences from the randomization: see the Check tab.",
  "Ci sono prove senza anno o senza localita': completarle prima di eseguire l'analisi." =
    "Some trials have no year or no location: complete them before running the analysis.",
  "Ci sono prove senza anno: assegnarlo prima di eseguire l'analisi." =
    "Some trials have no year: assign it before running the analysis.",
  "Classica" =
    "Classic",
  "Classifica (barre orizzontali ordinate)" =
    "Ranking (sorted horizontal bars)",
  "Codice" =
    "Code",
  "codice genotipo" =
    "genotype code",
  "Codice prova" =
    "Trial code",
  "CODICE PROVA: " =
    "TRIAL CODE: ",
  "Codice prova: " =
    "Trial code: ",
  "Codice R del grafico, scritto da CreaStat il %s." =
    "R code of the chart, written by CreaStat on %s.",
  "coefficiente di regressione di Finlay e Wilkinson (b > 1 genotipo " =
    "Finlay and Wilkinson regression coefficient (b > 1 genotype ",
  "Colonna" =
    "Column",
  "Colonna Codice Genotipi:" =
    "Genotype Code column:",
  "Colonna del blocco incompleto" =
    "Incomplete block column",
  "Colonna del genotipo" =
    "Genotype column",
  "Colonna del nome varieta' non trovata nel file: %s" =
    "Variety name column not found in the file: %s",
  "Colonna dell'anno" =
    "Year column",
  "Colonna dell'asse X" =
    "X-axis column",
  "Colonna della localita'" =
    "Location column",
  "Colonna della ripetizione" =
    "Replicate column",
  "Colonna Genotipo (ID):" =
    "Genotype column (ID):",
  "Colonna non trovata nel file: %s" =
    "Column not found in the file: %s",
  "Colonna Ripetizione:" =
    "Replicate column:",
  "Colonna scelta due volte: %s. Genotipo, ripetizione, blocchi e fattori devono essere colonne diverse." =
    "Column chosen twice: %s. Genotype, replicate, blocks and factors must be different columns.",
  "Colonna_1" =
    "Column_1",
  "Colonna_2" =
    "Column_2",
  "Colonne con dati (quanti valori)" =
    "Columns with data (how many values)",
  "Colonne da rappresentare" =
    "Columns to plot",
  "Colonne nuove, aggiunte in fondo" =
    "New columns, added at the end",
  "Colonne senza variabilita': %s" =
    "Columns without variability: %s",
  "Colonne: %d, di cui %d per i rilievi" =
    "Columns: %d, of which %d for the measurements",
  "Colori" =
    "Colours",
  "Combinata per localita' e anno" =
    "Combined by location and year",
  "Combinato su localita' e anni, con localita' nuove ogni anno" =
    "Combined over locations and years, with new locations every year",
  "Combinato su localita' e anni, localita' nuova ogni anno" =
    "Combined over locations and years, new location every year",
  "Combinato su localita' e anni, stessa localita' e randomizzazione (colture poliennali)" =
    "Combined over locations and years, same location and randomization (perennial crops)",
  "Combinato su localita' e anni, stessa localita' e stessa randomizzazione" =
    "Combined over locations and years, same location and same randomization",
  "Combinato su localita' e anni, stessa localita' ma randomizzata ogni anno" =
    "Combined over locations and years, same location re-randomized every year",
  "Combinato su localita' e anni, stesse localita' ma randomizzate ogni anno" =
    "Combined over locations and years, same locations re-randomized every year",
  "Combined (15-30): la stessa prova in piu' localita' o in piu' anni, analizzata insieme." =
    "Combined (15-30): the same trial at several locations or in several years, analysed together.",
  "Come e' stato calcolato" =
    "How it was computed",
  "Come il box plot, con ai lati la forma della distribuzione dei valori." =
    "Like the box plot, with the shape of the distribution of the values on the sides.",
  "Come il disegno 1 con tre fattori: tutte le combinazioni A x B x C assegnate a caso a unita' omogenee, in laboratorio o in ambiente controllato, quando le combinazioni non sono troppe." =
    "Like design 1 with three factors: all A x B x C combinations assigned at random to uniform units, in the laboratory or in a controlled environment, when the combinations are not too many.",
  "Come il disegno 19 nella stessa localita' con la stessa randomizzazione negli anni (colture poliennali); il calcolo e' quello del 19, con la colonna della localita' che distingue gli anni." =
    "Like design 19 at the same location with the same randomization over the years (perennial crops); the computation is that of design 19, with the location column distinguishing the years.",
  "Come il disegno 19 nelle stesse localita' ogni anno, randomizzate di nuovo; il calcolo e' quello del 19, con la colonna della localita' che distingue localita' e anno." =
    "Like design 19 at the same locations every year, randomized again; the computation is that of design 19, with the location column distinguishing location and year.",
  "Come il disegno 19 su piu' anni, con localita' nuove ogni anno; il calcolo e' quello del 19." =
    "Like design 19 over several years, with new locations every year; the computation is that of design 19.",
  "Come il disegno 20 (split-plot) su piu' anni, con localita' nuove ogni anno; il calcolo e' quello del 20." =
    "Like design 20 (split plot) over several years, with new locations every year; the computation is that of design 20.",
  "Come il disegno 20 nella stessa localita' con la stessa randomizzazione negli anni (colture poliennali); il calcolo e' quello del 20, con la colonna della localita' che distingue gli anni." =
    "Like design 20 at the same location with the same randomization over the years (perennial crops); the computation is that of design 20, with the location column distinguishing the years.",
  "Come il disegno 20 nelle stesse localita' ogni anno, randomizzate di nuovo; il calcolo e' quello del 20, con la colonna della localita' che distingue localita' e anno." =
    "Like design 20 at the same locations every year, randomized again; the computation is that of design 20, with the location column distinguishing location and year.",
  "Come le barre delle medie, con un punto al posto della barra." =
    "Like the bar chart of means, with a point instead of the bar.",
  "come nel file riaperto" =
    "as in the reopened file",
  "come ripetizioni di quell'anno." =
    "as replicates of that year.",
  "Completamente randomizzato per A e B, il fattore C e' split-plot su A e B" =
    "Completely randomized for A and B, factor C is split-plot on A and B",
  "Completamente randomizzato per A, i fattori B e C sono split-plot su A" =
    "Completely randomized for A, factors B and C are split-plot on A",
  "Completamente randomizzato per il fattore A, il fattore B e' split-plot su A" =
    "Completely randomized for factor A, factor B is split-plot on A",
  "Componente" =
    "Component",
  "Componenti di terze parti: CreaStat e' scritto in R e usa i pacchetti " =
    "Third-party components: CreaStat is written in R and uses the packages ",
  "Componenti di varianza\n%s" =
    "Variance components\n%s",
  "Componenti principali" =
    "Principal components",
  "Componenti principali dei dati standardizzati" =
    "Principal components of the standardised data",
  "Componenti principali dei dati standardizzati (%d righe complete): PC1 %.1f%%, PC2 %.1f%% della variabilita'." =
    "Principal components of the standardized data (%d complete rows): PC1 %.1f%%, PC2 %.1f%% of the variability.",
  "Componenti principali della matrice delle correlazioni genetiche" =
    "Principal components of the genetic correlation matrix",
  "Componenti varianza" =
    "Variance components",
  "con davanti il codice della prova." =
    "preceded by the trial code.",
  "con il modello dell'analisi combinata ristretto al fattore che resta (in " =
    "with the model of the combined analysis restricted to the remaining factor (in ",
  "con il numero di genotipi. Le caselle vuote sono combinazioni anno -" =
    "with the number of genotypes. Empty cells are year - location",
  "con la base sperimentale scritta nella configurazione." =
    "with the layout base written in the configuration.",
  "Con la spunta i numeri di macchina vanno a serpentina: la prima colonna dal basso verso l'alto, la seconda dall'alto verso il basso, e cosi' via. " =
    "Ticked, the machine numbers go in a serpentine: the first column from the bottom up, the second from the top down, and so on. ",
  "con meno di tre genotipi comuni non si calcolano." =
    "with fewer than three common genotypes they are not computed.",
  "Con piu' caratteri esce una pagina per carattere: il " =
    "With several traits one page per trait comes out: the ",
  "Con questi valori di entries, blocco e replicazioni non si" =
    "With these values of entries, block and replications no",
  "Con split, combinato su localita' e anni, localita' nuova ogni anno" =
    "With split, combined over locations and years, new location every year",
  "Con split, combinato su localita' e anni, stessa localita' e randomizzazione" =
    "With split, combined over locations and years, same location and randomization",
  "Con split, combinato su localita' e anni, stessa localita' randomizzata ogni anno" =
    "With split, combined over locations and years, same location re-randomized every year",
  "Configurazione" =
    "Configuration",
  "Controllo" =
    "Check",
  "Coordinate di ogni unita' sugli assi (autovettore per la radice " =
    "Coordinates of each unit on the axes (eigenvector times the square root ",
  "Corr caratteri per ambiente" =
    "Trait corr by environment",
  "Correlazione genetica = correlazione fra i BLUE divisa per la radice " =
    "Genetic correlation = correlation between the BLUEs divided by the square ",
  "Correlazioni" =
    "Correlations",
  "Correlazioni %s fra %s\n%s" =
    "%s correlations between %s\n%s",
  "Correlazioni caratteri" =
    "Trait correlations",
  "Correlazioni di Pearson sulle coppie di valori presenti e loro p (test t con n - 2 gradi di liberta')" =
    "Pearson correlations on the available pairs of values and their p (t test with n - 2 degrees of freedom)",
  "Correlazioni di Pearson sulle coppie di valori presenti; p dal test t con n - 2 gradi di liberta'." =
    "Pearson correlations on the pairs of values present; p from the t test with n - 2 degrees of freedom.",
  "Correlazioni e covarianze genetiche fra caratteri, anche in ogni ambiente (piu' lento)" =
    "Genetic correlations and covariances between traits, also in each environment (slower)",
  "Correlazioni fra" =
    "Correlations between",
  "correlazioni fra caratteri" =
    "correlations between traits",
  "Correlazioni fra caratteri" =
    "Correlations between traits",
  "correlazioni fra caratteri in ogni ambiente" =
    "trait correlations in each environment",
  "Correlazioni fra caratteri non calcolate (servono almeno due caratteri e la casella spuntata)." =
    "Correlations between traits not computed (at least two traits and the ticked box are needed).",
  "correlazioni fra caratteri:" =
    "correlations between traits:",
  "Correlazioni non disponibili" =
    "Correlations not available",
  "Correlazioni non disponibili per questa scelta." =
    "Correlations not available for this choice.",
  "costruita dallo schema della randomizzazione (il file non l'aveva)" =
    "built from the randomization layout (the file did not have it)",
  "Cov_genetica" =
    "Cov_genetic",
  "Cov_genetica_std" =
    "Cov_genetic_std",
  "covariata %s confusa con genotipo e ripetizione: non usata" =
    "covariate %s confounded with genotype and replicate: not used",
  "covariata %s confusa con gli effetti fissi: non usata" =
    "covariate %s confounded with the fixed effects: not used",
  "covariata %s costante: non usata" =
    "covariate %s constant: not used",
  "Covariata (analisi della covarianza)" =
    "Covariate (analysis of covariance)",
  "Covariata (facoltativa)" =
    "Covariate (optional)",
  "Covariate" =
    "Covariates",
  "Covariate: %s   caratteri corretti: %s" =
    "Covariates: %s   traits adjusted: %s",
  "CRD (1-6): unita' omogenee senza blocchi, tipiche del laboratorio e dell'ambiente controllato." =
    "CRD (1-6): uniform units without blocks, typical of the laboratory and of controlled environments.",
  "Crea il grafico" =
    "Create the chart",
  "CreaStat e' chiuso: puoi chiudere questa finestra." =
    "CreaStat is closed: you can close this window.",
  "CreaStat e' software libero e open source, distribuito con la licenza MIT: chiunque puo', " =
    "CreaStat is free and open-source software, released under the MIT license: anyone may, ",
  "CreaStat, versione %s" =
    "CreaStat, version %s",
  "Creazione grafici" =
    "Charts",
  "Crescente (dal minore al maggiore)" =
    "Ascending (from smallest to largest)",
  "cui vengono ricavate tutte le tabelle delle altre pagine." =
    "from which all the tables of the other pages are derived.",
  "Cumulata_percento" =
    "Cumulative_percent",
  "Curva di densita'" =
    "Density curve",
  "d'errore comune e' la media pesata sui gradi di " =
    "variance is the mean, weighted on the degrees of ",
  "d.m.s. 5%" =
    "LSD 5%",
  "Da" =
    "From",
  "da %d a %d restano senza nome e sulla griglia portano il loro numero" =
    "%d to %d have no name and on the grid they carry their number",
  "da <b>FILES</b> il file che li contiene, poi ripetere l'elaborazione." =
    "from <b>FILES</b> the file that contains them, then run the analysis again.",
  "dal file %s" =
    "from the file %s",
  "dal foglio %s" =
    "from sheet %s",
  "dal foglio %s, che diventa %s" =
    "from sheet %s, which becomes %s",
  "Dalla media minore alla maggiore: con gli assi scambiati la maggiore sta in cima" =
    "From the smallest mean to the largest: with the axes swapped the largest is at the top",
  "Dalla scheda RAND RCBD vengono tolti la randomizzazione aperta, la scheda Dati e i dati della configurazione (nome, anno, codice, base, ripetizioni, trattamenti, numero iniziale)." =
    "The open randomization, the Data sheet and the configuration data (name, year, code, base, replicates, treatments, starting number) are removed from the RAND RCBD tab.",
  "Data" =
    "Date",
  "DATI" =
    "DATA",
  "Dati" =
    "Data",
  "Dati completi" =
    "Complete data",
  "Dati della prova e riapertura" =
    "Trial data and reopening",
  "Dati o, se non c'e', quello con la tabella piu' grande." =
    "Data or, if there is none, the one with the largest table.",
  "Dati: %d righe, le colonne usate dal grafico" =
    "Data: %d rows, the columns used by the chart",
  "dati: resta quello della griglia." =
    "matrix: the one of the grid is kept.",
  "Dati_e_Mappa" =
    "Data_and_Map",
  "Dati_prove.csv" =
    "Trial_data.csv",
  "Dati_prove.txt" =
    "Trial_data.txt",
  "Dati_prove.xlsx" =
    "Trial_data.xlsx",
  "dato modificato" =
    "value changed",
  "Decimali" =
    "Decimals",
  "Decimali (CSV e TXT)" =
    "Decimals (CSV and TXT)",
  "decimali con un doppio clic sulla cella. Larghezza e decimali " =
    "by double-clicking the cell. Width and decimals are used ",
  "Decrescente (dal maggiore al minore)" =
    "Descending (from largest to smallest)",
  "Definizione delle variabili" =
    "Definition of the variables",
  "definizione variabile aggiornata" =
    "variable definition updated",
  "dei nomi: le prime righe sono le parcelle del primo genotipo, " =
    "file: the first lines are the plots of the first genotype, ",
  "del genotipo con quel fattore. Si calcolano con la casella della sezione 3." =
    "of the genotype with that factor. They are computed with the box in section 3.",
  "del prodotto delle ereditabilita'. Unita' molto correlate classificano " =
    "root of the product of the heritabilities. Highly correlated units rank ",
  "del programma: restano quelli del file." =
    "serpentine: those of the file are kept.",
  "dell'ambiente %s" =
    "of environment %s",
  "dell'analisi combinata" =
    "of the combined analysis",
  "dell'autovalore) e quota di variabilita' spiegata da ogni asse: le prime " =
    "of the eigenvalue) and share of the variability explained by each axis: the first ",
  "della licenza restino in tutte le copie e in ogni parte sostanziale del programma, comprese " =
    "of the license are kept in all copies and in every substantial portion of the program, including ",
  "della randomizzazione: e' la scheda di un'altra prova?" =
    "of the randomization: is it the sheet of another trial?",
  "delle colonne e quello dei decimali vengono riconosciuti da soli" =
    "separator and the decimal separator are recognised automatically",
  "Dendrogramma: %s\n%s" =
    "Dendrogram: %s\n%s",
  "Densita'" =
    "Density",
  "Descrizione" =
    "Description",
  "Dev_st" =
    "SD",
  "Devianza" =
    "Sum of sq.",
  "Deviazione standard" =
    "Standard deviation",
  "deviazione standard" =
    "standard deviation",
  "di ciascuna e' calcolata sulle prove in cui c'e', e il numero " =
    "of each one is computed on the trials where it is present, and the number ",
  "di genotipi. Piu' prove nello stesso anno vengono analizzate insieme," =
    "of genotypes. Several trials in the same year are analysed together,",
  "di prove e' riportato nella tabella dei risultati." =
    "of trials is reported in the results table.",
  "di una parcella. Le righe si leggono a gruppi grandi quanto " =
    "of a plot. The lines are read in groups as large as ",
  "Diagramma di dispersione (X-Y)" =
    "Scatter plot (X-Y)",
  "Dimensione blocco" =
    "Block size",
  "Dimensione Blocco (k):" =
    "Block Size (k):",
  "Disegno" =
    "Design",
  "Disegno completamente randomizzato a due fattori" =
    "Completely randomized design with two factors",
  "Disegno completamente randomizzato a quattro fattori" =
    "Completely randomized design with four factors",
  "Disegno completamente randomizzato a tre fattori" =
    "Completely randomized design with three factors",
  "Disegno non presente nel menu: specificare direttamente il modello" =
    "Design not in the menu: write the model directly",
  "Disegno sperimentale" =
    "Experimental design",
  "Disegno Sperimentale:" =
    "Experimental Design:",
  "Disposizione per Replicazione" =
    "Layout by Replication",
  "Distanza" =
    "Distance",
  "distribuirlo, concederlo in sublicenza e venderlo, purche' la nota di copyright e il testo " =
    "distribute, sublicense and sell it, provided that the copyright notice and the text ",
  "Distribuzione dei dati" =
    "Data distribution",
  "diverse non tutte le varieta' compaiono dappertutto: la media " =
    "years not all the varieties appear everywhere: the mean ",
  "divide dopo la %d^ media" =
    "splits after mean no. %d",
  "Divisione" =
    "Split",
  "Dizionario" =
    "Dictionary",
  "Dove scrivere i valori: oltre la barra di errore" =
    "Where to write the values: beyond the error bar",
  "Due fattori a strisce incrociate (strip-plot): A orizzontale, B verticale" =
    "Two factors in crossed strips (strip-plot): A horizontal, B vertical",
  "Due fattori con split-plot, combinato su localita'" =
    "Two factors with split-plot, combined over locations",
  "due numerazioni del programma: restano quelli del file," =
    "program's two numberings: those of the file are kept,",
  "due sono quelle del biplot." =
    "two are those of the biplot.",
  "e %d ripetizioni ne servirebbero %d" =
    "and %d replicates %d would be needed",
  "e dentro ogni ambiente. Accanto alle correlazioni le covarianze genetiche, " =
    "and within each environment. Next to the correlations, the genetic covariances, ",
  "e si salva da SALVA / ESPORTA." =
    "and save it from SAVE / EXPORT.",
  "Ecovalenza_W" =
    "Ecovalence_W",
  "Effetti fissi dell'ambiente: %s" =
    "Fixed environment effects: %s",
  "Effetto dell'anno" =
    "Year effect",
  "Effetto della localita'" =
    "Location effect",
  "elaborare. Inserire i dati da 'Immissione e correzione dei dati' oppure\n" =
    "analyse. Enter the data from 'Data entry and editing' or\n",
  "Elaborazione dati" =
    "Data analysis",
  "ELABORAZIONE DATI STATISTICA" =
    "STATISTICAL DATA ANALYSIS",
  "Elaborazione matematica in corso..." =
    "Mathematical analysis in progress...",
  "Elenco delle parcelle" =
    "Plot list",
  "Elenco parcelle" =
    "Plot list",
  "Elimina" =
    "Delete",
  "Elimina casi selezionati" =
    "Delete selected cases",
  "Elimina variabile" =
    "Delete variable",
  "Entra" =
    "Open folder",
  "Entry_Display" =
    "nome",
  "Ereditabilita" =
    "Heritability",
  "Ereditabilita'" =
    "Heritability",
  "Ereditabilita' (CSV)" =
    "Heritability (CSV)",
  "Errore" =
    "Error",
  "Errore standard" =
    "Standard error",
  "errore standard" =
    "standard error",
  "errore:" =
    "error:",
  "Errore:" =
    "Error:",
  "Errore_st" =
    "SE",
  "Esci" =
    "Exit",
  "escluso:" =
    "excluded:",
  "escluso: H2 %s non superiore alla soglia %s" =
    "excluded: H2 %s not above the threshold %s",
  "Esegui ANOVA" =
    "Run ANOVA",
  "ESEGUI ELABORAZIONE" =
    "RUN ANALYSIS",
  "Esegui l'" =
    "Run the ",
  "Esegui le ANOVA e prepara le tabelle" =
    "Run the ANOVAs and prepare the tables",
  "Eseguire prima l'analisi." =
    "Run the analysis first.",
  "Eseguire prima l'ANOVA." =
    "Run the ANOVA first.",
  "Eseguire prima le ANOVA." =
    "Run the ANOVAs first.",
  "Esito" =
    "Status",
  "Esporta lo schema" =
    "Export the layout",
  "Esportazione del disegno" =
    "Export of the design",
  "Esportazione dello schema" =
    "Export of the layout",
  "Etichetta dell'asse X" =
    "X-axis label",
  "Etichetta dell'asse Y" =
    "Y-axis label",
  "Fare doppio clic su una cella per modificarla." =
    "Double-click a cell to edit it.",
  "Fattore" =
    "Factor",
  "fattore (la stessa della pagina FACTOR): da li' escono la media " =
    "ANOVA (the same as the FACTOR page): it gives the grand ",
  "Fattore A" =
    "Factor A",
  "Fattore B" =
    "Factor B",
  "Fattore C" =
    "Factor C",
  "Fattore D" =
    "Factor D",
  "Fattori ambientali" =
    "Environmental factors",
  "Fattori fissi" =
    "Fixed factors",
  "Fattoriale a due fattori in blocchi completi, tutte le combinazioni A x B sorteggiate in ogni blocco su parcelle uguali. Quando i due fattori si applicano facilmente alla stessa parcella (varieta' x densita' di semina, varieta' x dose di azoto) e interessano allo stesso modo A, B e l'interazione." =
    "Two-factor factorial in complete blocks, all A x B combinations randomized in every block on plots of the same size. When both factors are easily applied to the same plot (variety x seeding rate, variety x nitrogen rate) and A, B and the interaction are equally of interest.",
  "Fattoriale a due fattori in blocchi ripetuto in piu' localita' (o in piu' anni) e analizzato insieme, con le interazioni dei due fattori con la localita'." =
    "Two-factor factorial in blocks repeated at several locations (or in several years) and analysed together, with the interactions of the two factors with the location.",
  "Fattoriale a quattro fattori in blocchi completi; solo con pochi livelli per fattore, perche' ogni blocco contiene tutte le combinazioni." =
    "Four-factor factorial in complete blocks; only with few levels per factor, because every block contains all the combinations.",
  "Fattoriale a quattro fattori in blocchi nelle stesse localita' ogni anno, randomizzate di nuovo; la colonna della localita' distingue localita' e anno." =
    "Four-factor factorial in blocks at the same locations every year, randomized again; the location column distinguishes location and year.",
  "Fattoriale a quattro fattori in blocchi su piu' localita' o anni, con localita' nuove ogni anno." =
    "Four-factor factorial in blocks over several locations or years, with new locations every year.",
  "Fattoriale a tre fattori in blocchi completi, tutte le combinazioni su parcelle uguali. Adatto quando le combinazioni non sono troppe: con molte tesi il blocco diventa grande e poco omogeneo e conviene uno schema a parcelle suddivise." =
    "Three-factor factorial in complete blocks, all combinations on plots of the same size. Suitable when the combinations are not too many: with many treatments the block becomes large and uneven, and a split-plot layout is better.",
  "Fattoriale a tre fattori in blocchi nelle stesse localita' ogni anno, randomizzate di nuovo; la colonna della localita' distingue localita' e anno." =
    "Three-factor factorial in blocks at the same locations every year, randomized again; the location column distinguishes location and year.",
  "Fattoriale a tre fattori in blocchi su piu' localita' o anni, con localita' nuove ogni anno; la colonna della localita' ha un valore per ogni localita' e anno." =
    "Three-factor factorial in blocks over several locations or years, with new locations every year; the location column has one value for each location and year.",
  "Fattoriale completo a quattro fattori senza blocchi, su unita' omogenee in ambiente controllato. Le combinazioni crescono in fretta: conviene solo con pochi livelli per fattore." =
    "Full four-factor factorial without blocks, on uniform units in a controlled environment. The combinations grow fast: worthwhile only with few levels per factor.",
  "fenotipiche" =
    "phenotypic",
  "File   : %s\nTitolo : %s\nRighe elaborate: %d di %d   Colonne: %d\nCaratteri quantitativi con dati: %d su %d" =
    "File   : %s\nTitle  : %s\nRows analysed: %d of %d   Columns: %d\nQuantitative traits with data: %d of %d",
  "File %s salvato." =
    "File %s saved.",
  "File %s tolto dalla memoria." =
    "File %s removed from memory.",
  "File AEX / MEX della prova" =
    "AEX / MEX file of the trial",
  "file attivo" =
    "active file",
  "File attivo aggiunto all'elenco delle prove." =
    "Active file added to the list of trials.",
  "File attivo: %s | %s | %d casi, %d variabili%s" =
    "Active file: %s | %s | %d cases, %d variables%s",
  "File della randomizzazione:" =
    "Randomization file:",
  "File Excel della prova randomizzata (.xlsx)" =
    "Excel file of the randomized trial (.xlsx)",
  "File Excel della randomizzazione" =
    "Excel file of the randomization",
  "File genotipi: " =
    "Genotypes file: ",
  "File importato" =
    "Imported file",
  "File posizioni" =
    "Positions file",
  "File posizioni: " =
    "Positions file: ",
  "File presenti" =
    "Files in the folder",
  "File presenti (.xlsx, .xls, .csv, .txt)" =
    "Files in the folder (.xlsx, .xls, .csv, .txt)",
  "File TXT dei nomi (un genotipo per riga)" =
    "Names TXT file (one genotype per line)",
  "File TXT delle posizioni (numeri di campo)" =
    "Positions TXT file (field numbers)",
  "file, foglio %s" =
    "file, sheet %s",
  "finche' non si cambia la casella \"Inverti posizione numeri macchina\"." =
    "until the \"Reverse machine number position\" box is changed.",
  "fine" =
    "done",
  "fisso" =
    "fixed",
  "Foglio" =
    "Sheet",
  "fondo media, LSD, CV ed ereditabilita'." =
    "the bottom mean, LSD, CV and heritability.",
  "Fonte di variazione" =
    "Source of variation",
  "Formati gestiti" =
    "Supported formats",
  "Formato" =
    "Format",
  "Formato di salvataggio non gestito: usare .xlsx, .csv o .txt" =
    "Unsupported save format: use .xlsx, .csv or .txt",
  "Formato non gestito: .%s (usare Excel, CSV o TXT)." =
    "Unsupported format: .%s (use Excel, CSV or TXT).",
  "fra parentesi. Probabilmente e' il file di un'altra annata." =
    "in brackets. It is probably the file of another season.",
  "Frequenza" =
    "Frequency",
  "gdl errore" =
    "error df",
  "GdL_errore" =
    "df_error",
  "Genera Disegno" =
    "Generate Design",
  "Genera il tabulato" =
    "Generate the report",
  "Genera listato" =
    "Generate listing",
  "Genera prima lo schema: non c'e' ancora niente da stampare." =
    "Generate the layout first: there is nothing to print yet.",
  "Genera Tabelle" =
    "Generate Tables",
  "generale, il C.V. e la d.m.s. al 5%. Le varieta' vengono " =
    "mean, the C.V. and the 5% LSD. Varieties are ",
  "Generare o riaprire prima una randomizzazione." =
    "Generate or reopen a randomization first.",
  "Generare prima il disegno, oppure riaprire un file Excel." =
    "Generate the design first, or reopen an Excel file.",
  "Generare prima il tabulato." =
    "Generate the report first.",
  "Generare prima lo schema con 'Genera Tabelle'," =
    "Generate the layout first with 'Generate Tables',",
  "Generare prima lo schema con 'Genera Tabelle'." =
    "Generate the layout first with 'Generate Tables'.",
  "generata adesso" =
    "generated now",
  "Generatore Alpha-Lattice con Export Mappa Excel" =
    "Alpha-Lattice Generator with Excel Map Export",
  "Generatore Schema Sperimentale Random" =
    "Random Experimental Layout Generator",
  "Generatori RCBD e Alpha-Lattice, export Excel, CSV, TXT" =
    "RCBD and Alpha-Lattice generators, export to Excel, CSV, TXT",
  "genetiche" =
    "genetic",
  "Genotipi" =
    "Genotypes",
  "Genotipi da evidenziare nel grafico" =
    "Genotypes to highlight in the plot",
  "Genotipi in comune fra gli ambienti" =
    "Genotypes in common between the environments",
  "Genotipi presenti in tutti i %d ambienti: %d." =
    "Genotypes present in all %d environments: %d.",
  "Genotipi: %d   Parcelle: %d" =
    "Genotypes: %d   Plots: %d",
  "Genotipi_comuni" =
    "Common_genotypes",
  "Genotipo" =
    "Genotype",
  "Genotipo x Anno" =
    "Genotype x Year",
  "Genotipo x Anno x Localita'" =
    "Genotype x Year x Location",
  "Genotipo x Localita'" =
    "Genotype x Location",
  "genotipo x localita' e genotipo x anno x localita'." =
    "genotype x location and genotype x year x location interactions.",
  "Genotipo x Localita' entro anno" =
    "Genotype x Location within year",
  "genotipo x localita' entro anno)." =
    "genotype x location within year).",
  "gerarchico" =
    "hierarchical",
  "GL" =
    "DF",
  "Grafici in PDF" =
    "Charts in PDF",
  "Grafico" =
    "Plot",
  "Grafico a linee" =
    "Line chart",
  "Grafico a torta" =
    "Pie chart",
  "Grafico delle interazioni" =
    "Interaction plot",
  "Grafico Q-Q normale (normalita')" =
    "Normal Q-Q plot (normality)",
  "grafico_" =
    "chart_",
  "gratuitamente, usarlo, copiarlo, modificarlo, unirlo ad altri programmi, pubblicarlo, " =
    "free of charge, use, copy, modify, merge it with other programs, publish, ",
  "Griglia Campo" =
    "Field Grid",
  "Gruppo" =
    "Group",
  "gruppo omogeneo" =
    "homogeneous group",
  "h2_classica" =
    "h2_classic",
  "I 35 disegni: a che cosa servono e quando usarli" =
    "The 35 designs: what they are for and when to use them",
  "i campi sotto la tabella." =
    "the fields below the table.",
  "i dati della prova." =
    "the trial data.",
  "I dati sono i casi attivi del file aperto da FILES. Il PDF e il PNG escono su fondo bianco anche con il tema scuro." =
    "The data are the active cases of the file opened from FILES. The PDF and the PNG come out on a white background even with the dark theme.",
  "i genotipi allo stesso modo." =
    "the genotypes in the same way.",
  "i genotipi si confondono con la ripetizione o con gli altri fattori: le loro medie non si possono stimare" =
    "the genotypes are confounded with the replicate or with the other factors: their means cannot be estimated",
  "I gruppi, nell'ordine del programma: prima i numeri, poi i testi in ordine alfabetico" =
    "The groups, in the program's order: numbers first, then texts in alphabetical order",
  "I nomi vengono letti dalle prove caricate. Con prove di annate " =
    "The names are read from the loaded trials. With trials of different ",
  "I numeri che il programma scrive sotto il grafico:" =
    "The numbers the program writes below the chart:",
  "I numeri di campo del file non seguono la serpentina" =
    "The field numbers of the file do not follow the program's",
  "I numeri di campo non cambiano. La scelta vale anche per uno schema gia' generato: griglia, stampa ed esportazioni si aggiornano da soli." =
    "The field numbers do not change. The choice also applies to a layout already generated: grid, print and exports update by themselves.",
  "I numeri di macchina del file non seguono nessuna delle" =
    "The machine numbers of the file follow neither of the",
  "I numeri di parcella della scheda compilata (colonna %s) non sono quelli" =
    "The plot numbers of the filled-in sheet (column %s) are not those",
  "I numeri scritti come testo, anche con la virgola decimale, diventano numeri" =
    "Numbers written as text, even with a decimal comma, become numbers",
  "I trattamenti devono essere almeno 1." =
    "The treatments must be at least 1.",
  "I tre campi sono facoltativi. Il nome della prova e' il nome proposto " =
    "The three fields are optional. The trial name is the name proposed ",
  "I valori della colonna prendono il posto di quelli " =
    "The values of the column replace those ",
  "I valori mancanti non si possono stimare: di una combinazione dei fattori, o di un blocco intero, non c'e' nessun dato. Togliere la spunta a Stima i valori mancanti." =
    "The missing values cannot be estimated: a combination of the factors, or a whole block, has no data at all. Untick Estimate the missing values.",
  "I valori nell'ordine del programma: prima i numeri, poi i testi in ordine alfabetico" =
    "The values in the program's order: numbers first, then texts in alphabetical order",
  "Il codice R rifa' lo stesso grafico, con i dati dentro: si apre in R o in RStudio." =
    "The R code redraws the same chart, with the data inside: open it in R or RStudio.",
  "Il file %s esiste gia'. Vuoi sovrascriverlo?" =
    "The file %s already exists. Do you want to overwrite it?",
  "Il file contiene piu' fogli" =
    "The file contains several sheets",
  "Il file dei nomi e' vuoto o non si riesce a leggere." =
    "The names file is empty or cannot be read.",
  "Il file dei nomi ha %d righe ma i trattamenti sono %d: i trattamenti" =
    "The names file has %d lines but the treatments are %d: treatments",
  "Il file dei nomi ha %d righe: si usano le prime %d." =
    "The names file has %d lines: the first %d are used.",
  "Il file delle posizioni e' vuoto, non contiene numeri o non si riesce a leggere." =
    "The positions file is empty, contains no numbers or cannot be read.",
  "Il file delle posizioni ha %d numeri, ma con %d trattamenti" =
    "The positions file has %d numbers, but with %d treatments",
  "Il file deve contenere una riga per ogni entry." =
    "The file must contain one line for each entry.",
  "Il file e' vuoto." =
    "The file is empty.",
  "il file e' vuoto." =
    "the file is empty.",
  "Il file Excel su disco resta com'e'. Il file attivo aperto da FILES resta " =
    "The Excel file on disk stays as it is. The active file opened from FILES ",
  "Il file ha la sola scheda: non c'e' la griglia di campo da riscaricare." =
    "The file has only the sheet: there is no field grid to download again.",
  "Il file non contiene colonne." =
    "The file contains no columns.",
  "Il file non corrisponde alla prova aperta" =
    "The file does not match the open trial",
  "il file non e' una randomizzazione: manca la griglia di campo e non c'e' una" =
    "the file is not a randomization: the field grid is missing and there is no",
  "il file non si apre come cartella Excel (.xlsx)." =
    "the file does not open as an Excel workbook (.xlsx).",
  "Il file su disco resta dov'e'; si perdono solo le modifiche non " =
    "The file on disk stays where it is; only the changes not yet ",
  "Il foglio non contiene dati." =
    "The sheet contains no data.",
  "Il grafico" =
    "The chart",
  "Il grafico, con la grafica di base di R: sotto la diagonale le coppie di valori, sopra la correlazione di Pearson" =
    "The chart, with base R graphics: below the diagonal the pairs of values, above it the Pearson correlation",
  "Il lavoro di prima non si e' potuto riprendere:" =
    "The previous work could not be restored:",
  "Il nome non puo' essere vuoto." =
    "The name cannot be empty.",
  "il numero di campo di ogni parcella, un numero per riga" =
    "the field number of each plot, one number per line",
  "Il numero di entries deve essere multiplo di k!" =
    "The number of entries must be a multiple of k!",
  "il numero di parcella %d compare piu' di una volta." =
    "plot number %d appears more than once.",
  "Il pacchetto 'agricolae' e' necessario per la separazione delle medie." =
    "The 'agricolae' package is needed for mean separation.",
  "Il programma si ricarica nella nuova lingua. Il file attivo, le randomizzazioni e la loro configurazione restano; i risultati delle elaborazioni, dell'ANOVA e di Analisi Prove vanno rifatti." =
    "The program reloads in the new language. The active file, the randomizations and their configuration stay; the results of the analyses, of the ANOVA and of Trial Analysis must be run again.",
  "Il separatore delle colonne e quello dei decimali devono essere diversi." =
    "The column separator and the decimal separator must be different.",
  "Il tipo deve essere NUMERIC oppure TEXT." =
    "The type must be NUMERIC or TEXT.",
  "Immissione e correzione dei dati" =
    "Data entry and editing",
  "Impostare il disegno e premere 'Esegui ANOVA'." =
    "Set the design and press 'Run ANOVA'.",
  "In alcuni anni ci sono piu' prove: vengono analizzate insieme, con le " =
    "Some years have several trials: they are analysed together, with the ",
  "In Excel il file porta anche il foglio con il dizionario delle " =
    "In Excel the file also carries the sheet with the dictionary of the ",
  "In ordine dal valore maggiore al minore" =
    "In order from the largest value to the smallest",
  "In ordine dalla media maggiore alla minore" =
    "In order from the largest mean to the smallest",
  "In RAND RCBD non c'e' nessuna prova aperta." =
    "There is no trial open in RAND RCBD.",
  "incluso" =
    "included",
  "incrociato" =
    "crossed",
  "Indicare almeno una chiave." =
    "Give at least one key.",
  "Indicare cartella e nome del file." =
    "Give folder and file name.",
  "Indicare due colonne diverse per genotipo e ripetizione." =
    "Give two different columns for genotype and replicate.",
  "Indicare il nome della nuova variabile." =
    "Enter the name of the new variable.",
  "Indicare la cartella." =
    "Give the folder.",
  "Indicare numero di entries, dimensione del blocco e replicazioni." =
    "Give the number of entries, the block size and the replications.",
  "Indice" =
    "Statistic",
  "Indice medio" =
    "Mean index",
  "INDICI" =
    "INDICES",
  "Indici non calcolabili:" =
    "Indices cannot be computed:",
  "Indici percentuali sulla media di ogni campo" =
    "Percentage indices on the mean of each field",
  "Informazioni" =
    "Information",
  "Informazioni sul file" =
    "File information",
  "INSERIMENTO DATI" =
    "DATA ENTRY",
  "Inserire i rilievi da <b>Immissione e correzione dei dati</b> oppure aprire " =
    "Enter the measurements from <b>Data entry and editing</b> or open ",
  "Inserisci AEX/MEX" =
    "Insert AEX/MEX",
  "insieme al diritto di esserne riconosciuto tale. Il programma e' fornito \"cosi' com'e'\", " =
    "together with the right to be recognized as such. The program is provided \"as is\", ",
  "Intercetta" =
    "Intercept",
  "Intervallo di confidenza al 95%" =
    "95% confidence interval",
  "intervallo di confidenza al 95%" =
    "95% confidence interval",
  "Intestazione del tabulato" =
    "Report heading",
  "intestazioni delle colonne nella prima riga del primo foglio." =
    "headers in the first row of the first sheet is needed.",
  "Inverti posizione numeri macchina" =
    "Reverse machine number position",
  "Istogramma" =
    "Histogram",
  "L'anno si legge da una colonna dei file (file che contengono piu' anni)" =
    "The year is read from a column of the files (files that hold several years)",
  "L'anno viene proposto dal nome del file o dalla colonna dell'anno; " =
    "The year is proposed from the file name or from the year column; ",
  "L'ANOVA di ogni prova e' quella a blocchi randomizzati a un " =
    "The ANOVA of each trial is the one-factor randomized block ",
  "L'aspetto dei grafici del programma" =
    "The look of the program's charts",
  "L'ordinamento agisce sul file attivo; per renderlo permanente " =
    "Sorting acts on the active file; to make it permanent ",
  "l'ordine dell'elenco (la prima voce ha il numero di campo piu' basso)." =
    "the order of the list (the first item has the lowest field number).",
  "L'ordine e' quello con cui le colonne compaiono nei tabulati e nella " =
    "The order is the one in which the columns appear in the reports and in the ",
  "La base sperimentale (%d) non divide le %d parcelle: la fila in cima" =
    "The layout base (%d) does not divide the %d plots: the top row",
  "La base sperimentale deve essere almeno 1." =
    "The layout base must be at least 1.",
  "La classica prova varietale in campo: ogni blocco (ripetizione) contiene tutte le tesi una volta, in ordine casuale, e i blocchi tolgono dall'errore le differenze del terreno. Per confrontare varieta', dosi o prodotti quando le tesi non sono cosi' tante da rendere il blocco disomogeneo." =
    "The classic field variety trial: each block (replicate) contains every treatment once, in random order, and the blocks remove soil differences from the error. For comparing varieties, rates or products when the treatments are not so many as to make the block uneven.",
  "La colonna %s non contiene numeri: questo grafico vuole colonne numeriche." =
    "Column %s contains no numbers: this chart needs numeric columns.",
  "La colonna del blocco deve essere diversa da genotipo e ripetizione." =
    "The block column must differ from genotype and replicate.",
  "La legenda dei gruppi sotto la matrice" =
    "The legend of the groups below the matrix",
  "La licenza concede dei permessi ma non trasferisce il diritto d'autore, che resta all'autore " =
    "The license grants permissions but does not transfer the copyright, which remains with the author ",
  "La media per ogni valore dell'asse X (numerico, o di testo nell'ordine del programma)" =
    "The mean for each value of the X axis (numeric, or text in the program's order)",
  "La scheda compilata e' vuota." =
    "The filled-in sheet is empty.",
  "La scheda completa e' il file attivo: si elabora da ELABORAZIONE DATI" =
    "The complete sheet is the active file: analyse it from STATISTICAL DATA ANALYSIS",
  "La scheda Dati viene rifatta con la nuova maschera: quello che era" =
    "The Data sheet is rebuilt with the new template: what was written",
  "La stessa prova a blocchi a un fattore ripetuta in piu' localita' (o in piu' anni) e analizzata insieme: dice se le differenze fra le tesi si mantengono, con l'interazione tesi x localita'. I blocchi sono entro la localita'." =
    "The same one-factor block trial repeated at several locations (or in several years) and analysed together: it shows whether the differences between treatments hold, through the treatment x location interaction. The blocks are within the location.",
  "La stessa scheda con i dati inseriti (Excel, CSV o TXT)" =
    "The same sheet with the data entered (Excel, CSV or TXT)",
  "Larghezza" =
    "Width",
  "Larghezza pagina" =
    "Page width",
  "Larghezza: %s | Altezza: %s | Ripetizioni: %s | Trattamenti: %s" =
    "Width: %s | Height: %s | Replicates: %s | Treatments: %s",
  "Le correlazioni fra due ambienti si calcolano sui genotipi che hanno in comune: " =
    "The correlations between two environments are computed on the genotypes they share: ",
  "Le frecce delle colonne, allungate fino ai quattro quinti dei punti piu' lontani" =
    "The column arrows, stretched to four fifths of the farthest points",
  "Le lettere (a), (b)... distinguono come i fattori sono assegnati alle parcelle." =
    "The letters (a), (b)... distinguish how the factors are assigned to the plots.",
  "Le medie corrette non si possono stimare: il fattore si confonde con la covariata o con i blocchi." =
    "The adjusted means cannot be estimated: the factor is confounded with the covariate or with the blocks.",
  "Le medie di ogni prova e l'ANOVA da cui escono C.V. e d.m.s. vengono " =
    "The means of each trial and the ANOVA giving C.V. and LSD are ",
  "Le medie di questo fattore non si possono confrontare: le parcelle a cui e' assegnato non sono ripetute e manca il loro errore." =
    "The means of this factor cannot be compared: the plots it is assigned to are not replicated, so their error is missing.",
  "Le medie vengono divise in gruppi che non si " =
    "The means are split into groups that do not ",
  "Le ripetizioni devono essere almeno 1." =
    "The replicates must be at least 1.",
  "le ripetizioni, un gruppo per genotipo nell'ordine del file " =
    "the replicates, one group per genotype in the order of the names ",
  "le successive quelle del secondo e cosi' via." =
    "the next ones those of the second and so on.",
  "Le variabili numeriche sono tutte vuote, quindi non c'e' nulla da\n" =
    "The numeric variables are all empty, so there is nothing to\n",
  "le versioni modificate e i fork." =
    "modified versions and forks.",
  "legenda in fondo." =
    "legend at the bottom.",
  "liberta' delle varianze d'errore delle singole prove. " =
    "freedom, of the error variances of the single trials. ",
  "Licenza, copyright e diritti d'autore" =
    "License, copyright and authorship",
  "Lingua del programma" =
    "Program language",
  "Listato" =
    "Listing",
  "LISTATO  %-60s pag. %d" =
    "LISTING  %-60s page %d",
  "Listato (TXT)" =
    "Listing (TXT)",
  "Listato del file dati" =
    "Data file listing",
  "LISTATO_%s.%s" =
    "LISTING_%s.%s",
  "LISTATO_%s.txt" =
    "LISTING_%s.txt",
  "Livello" =
    "Level",
  "Livello del test" =
    "Test level",
  "Livello della LSD" =
    "LSD level",
  "Livello per la LSD" =
    "LSD level",
  "lo si riapre. CSV e TXT contengono i soli dati." =
    "it is reopened. CSV and TXT hold the data only.",
  "Localit&agrave; \\ Anno" =
    "Location \\ Year",
  "Localita" =
    "Location",
  "localita'" =
    "locations",
  "Localita'" =
    "Location",
  "Localita' diverse in ogni anno: il modello e' gerarchico (genotipo x anno e " =
    "Different locations every year: the model is hierarchical (genotype x year and ",
  "Localita' entro anno" =
    "Location within year",
  "localita' senza prove." =
    "combinations with no trial.",
  "Localita_entro_anno" =
    "Location_within_year",
  "Macchina" =
    "Machine",
  "Manca il file dei nomi." =
    "The names file is missing.",
  "Manca il file TXT dei nomi." =
    "The names TXT file is missing.",
  "Manca il file TXT delle posizioni." =
    "The positions TXT file is missing.",
  "Manca l'anno per: %s" =
    "The year is missing for: %s",
  "Manca la localita' per: %s" =
    "The location is missing for: %s",
  "Mappa delle correlazioni" =
    "Correlation map",
  "MAPPA REPLICAZIONE" =
    "MAP REPLICATION",
  "mappa. Riaprendo un file Excel tornano a video la tabella, la mappa e " =
    "map. Reopening an Excel file brings back on screen the table, the map and ",
  "Mappe delle correlazioni, dendrogrammi e biplot di tutti i caratteri" =
    "Correlation maps, dendrograms and biplots of all the traits",
  "Maschera" =
    "Template",
  "Maschera       : %s%s" =
    "Template       : %s%s",
  "Maschera       : nessuna (la scheda avra' le sole 5 colonne dello schema)" =
    "Template       : none (the sheet will only have the 5 columns of the layout)",
  "Maschera %s: %d colonne." =
    "Template %s: %d columns.",
  "Maschera delle colonne (Excel)" =
    "Column template (Excel)",
  "Matrice Dati" =
    "Data Matrix",
  "Matrice dei numeri" =
    "Matrix of the numbers",
  "Matrice di dispersione" =
    "Scatter plot matrix",
  "Matrice Distribuzioni" =
    "Distribution Matrix",
  "Media" =
    "Mean",
  "MEDIA" =
    "MEAN",
  "Media corretta" =
    "Adjusted mean",
  "Media del campo" =
    "Field mean",
  "Media del gruppo" =
    "Group mean",
  "Media dell'ambiente" =
    "Environment mean",
  "Media di ogni gruppo" =
    "Mean of each group",
  "Media di ogni gruppo (o della colonna) con la barra di errore scelta: errore standard, deviazione standard o intervallo di confidenza al 95%." =
    "Mean of each group (or of the column) with the chosen error bar: standard error, standard deviation or 95% confidence interval.",
  "Media e barra di errore (%s) di ogni gruppo" =
    "Mean and error bar (%s) of each group",
  "Media generale, varianza d'errore, gradi di liberta', ripetizioni, " =
    "Grand mean, error variance, degrees of freedom, replicates, ",
  "MEDIE" =
    "MEANS",
  "Medie" =
    "Means",
  "Medie con barre di errore (punti)" =
    "Means with error bars (points)",
  "Medie corrette per la covariata" =
    "Means adjusted for the covariate",
  "MEDIE PER LOCALITA'" =
    "MEANS BY LOCATION",
  "Medie pluri-localita' di piu' caratteri" =
    "Multi-location means of several traits",
  "MEMORIA" =
    "MEMORY",
  "meno di tre genotipi" =
    "fewer than three genotypes",
  "Menu principale" =
    "Main menu",
  "META-R e' l'analisi 'Combined by Management'). Var_GxE e' l'interazione " =
    "META-R this is the 'Combined by Management' analysis). Var_GxE is the interaction ",
  "Metodo" =
    "Method",
  "Metodo di randomizzazione (modalita' standard)" =
    "Randomization method (standard mode)",
  "Metodo: " =
    "Method: ",
  "Modalita' con posizioni" =
    "Mode with positions",
  "Modalita' standard" =
    "Standard mode",
  "Modello" =
    "Model",
  "Modello (sintassi R)" =
    "Model (R syntax)",
  "Modificare direttamente nome, tipo (NUMERIC o TEXT), larghezza e " =
    "Edit name, type (NUMERIC or TEXT), width and decimals directly ",
  "n" =
    "n",
  "n." =
    "No.",
  "N. medie" =
    "No. of means",
  "n\u00b0 Nome variet\u00e0" =
    "No. Variety name",
  "Nel diagramma di dispersione la colonna dell'asse X deve essere numerica." =
    "In the scatter plot the X-axis column must be numeric.",
  "Nel file attivo queste variabili sono vuote:<br><i>" =
    "In the active file these variables are empty:<br><i>",
  "Nel file delle posizioni il numero %d compare piu' di una volta." =
    "In the positions file the number %d appears more than once.",
  "Nel file delle posizioni ogni riga porta il numero di campo " =
    "In the positions file each line carries the field number ",
  "nel foglio non ci sono righe con ripetizione, trattamento e parcella." =
    "the sheet has no rows with replicate, treatment and plot.",
  "nell'elenco delle parcelle ci sono entries senza numero." =
    "the plot list has entries without a number.",
  "nell'elenco delle parcelle manca il numero dell'entry." =
    "the entry number is missing from the plot list.",
  "Nella griglia ci sono %d parcelle, mentre %d trattamenti x %d ripetizioni ne darebbero %d." =
    "The grid has %d plots, while %d treatments x %d replicates would give %d.",
  "nella griglia lo stesso numero di campo compare piu' volte:" =
    "in the grid the same field number appears more than once:",
  "Nella prova %s manca la colonna: %s" =
    "Trial %s has no column: %s",
  "Nella scheda compilata non trovo la colonna del numero di parcella (%s)." =
    "The plot number column (%s) is not in the filled-in sheet.",
  "nelle colonne della maschera, senza rilievi." =
    "in the template columns, without measurements.",
  "nelle unita' dei caratteri e sui dati standardizzati (come le scrive META-R)." =
    "in the units of the traits and on the standardized data (as META-R writes them).",
  "Nessun carattere e' stato combinato: vedere la scheda Singoli ambienti." =
    "No trait was combined: see the Single environments tab.",
  "Nessun carattere scelto." =
    "No trait chosen.",
  "Nessun caso utilizzabile dopo l'esclusione dei mancanti nei fattori." =
    "No usable case left after excluding missing values in the factors.",
  "nessun dato" =
    "no data",
  "Nessun dato" =
    "No data",
  "Nessun dato da elencare." =
    "No data to list.",
  "Nessun dato da rappresentare." =
    "No data to plot.",
  "nessun file" =
    "no file",
  "Nessun file attivo - aprire un file da FILES" =
    "No active file - open a file from FILES",
  "Nessun file attivo." =
    "No active file.",
  "Nessun file attivo: aprirne uno da FILES." =
    "No active file: open one from FILES.",
  "Nessun grafico: servono almeno due unita' con correlazioni." =
    "No charts: at least two units with correlations are needed.",
  "Nessuna" =
    "None",
  "nessuna" =
    "none",
  "Nessuna analisi eseguita." =
    "No analysis run yet.",
  "Nessuna componente di varianza." =
    "No variance component.",
  "Nessuna divisione da mostrare." =
    "No split to show.",
  "Nessuna elaborazione pronta: andare in PROVE DA ANALIZZARE," =
    "No analysis ready: go to TRIALS TO ANALYSE,",
  "Nessuna prova da analizzare." =
    "No trial to analyse.",
  "Nessuna prova in elenco." =
    "No trial in the list.",
  "Nessuna randomizzazione aperta.\n" =
    "No randomization open.\n",
  "Nessuna riga con genotipo e ripetizione compilati." =
    "No row with both genotype and replicate filled in.",
  "nessuna variabilita'" =
    "no variability",
  "nessuna variabilita' dentro le ripetizioni" =
    "no variability within the replicates",
  "Nessuno" =
    "None",
  "nessuno" =
    "none",
  "nessuno (tutti casuali)" =
    "none (all random)",
  "Nessuno schema da mostrare." =
    "No layout to show.",
  "Nome" =
    "Name",
  "nome" =
    "name",
  "Nome del file (senza estensione)" =
    "File name (without extension)",
  "Nome della varieta'" =
    "Variety name",
  "Nome nuova variabile" =
    "New variable name",
  "Nome prova" =
    "Trial name",
  "Nome prova: " =
    "Trial name: ",
  "nome varieta" =
    "variety name",
  "Nome varieta'" =
    "Variety name",
  "Nome variet\u00e0" =
    "Variety name",
  "Nomi insufficienti nel file." =
    "Not enough names in the file.",
  "Nomi, numeri di macchina e di campo sono quelli del file." =
    "Names, machine and field numbers are those of the file.",
  "Non c'e' ancora niente da stampare." =
    "There is nothing to print yet.",
  "Non c'e' nessun file attivo." =
    "There is no active file.",
  "non dice a quale voce corrispondono: il numero di trattamento segue" =
    "does not say which item they belong to: the treatment number follows",
  "non normale (p < 0,05)" =
    "not normal (p < 0.05)",
  "non restano gradi di liberta' per l'errore" =
    "no degrees of freedom are left for the error",
  "Non riesco a riaprire %s: %s" =
    "Cannot reopen %s: %s",
  "non trovo l'elenco delle parcelle di un Alpha-Lattice (colonne plots," =
    "the plot list of an Alpha-Lattice cannot be found (columns plots,",
  "non trovo la griglia di campo: nessun foglio ha parcelle con" =
    "the field grid cannot be found: no sheet has plots with",
  "normalita' accettata" =
    "normality accepted",
  "Note" =
    "Notes",
  "Numeri di macchina" =
    "Machine numbers",
  "Numeri di macchina: " =
    "Machine numbers: ",
  "Numeri di parcella ripetuti" =
    "Repeated plot numbers",
  "Numero del caso" =
    "Case number",
  "Numero di Colonne Blocco Incompleto (1-4):" =
    "Number of Incomplete Block Columns (1-4):",
  "Numero di Entries (t):" =
    "Number of Entries (t):",
  "numero di macchina, nome e numero di campo." =
    "machine number, name and field number.",
  "Numero di sezioni (0 = quante le ripetizioni)" =
    "Number of sections (0 = as many as the replicates)",
  "Numero di trattamento" =
    "Treatment number",
  "Numero iniziale" =
    "Starting number",
  "Numero iniziale orizzontale" =
    "Horizontal starting number",
  "Nuovo file" =
    "New file",
  "Nuovo file vuoto" =
    "New empty file",
  "nuovo file vuoto" =
    "new empty file",
  "ogni anno" =
    "each year",
  "Ogni anno analizzato sulle sue localita' e ogni localita' sui suoi anni, " =
    "Each year analysed over its locations and each location over its years, ",
  "Ogni casella e' un ambiente: dentro ci sono le prove che lo compongono," =
    "Each cell is an environment: it holds the trials that make it up,",
  "ogni colonna dal basso" =
    "each column from the bottom",
  "Ogni file e' una prova (una tabella con una riga per parcella). " =
    "Each file is a trial (a table with one row per plot). ",
  "ogni genotipo compare in una ripetizione sola: ANOVA, BLUE, BLUP, LSD ed ereditabilita' non si possono calcolare. Controllare la colonna della ripetizione." =
    "each genotype appears in one replicate only: ANOVA, BLUE, BLUP, LSD and heritability cannot be computed. Check the replicate column.",
  "ogni localita'" =
    "each location",
  "Ogni osservazione come un punto, per colonna o per gruppo; il segmento orizzontale e' la media." =
    "Each observation as a point, by column or by group; the horizontal segment is the mean.",
  "Ogni prova e' un file di dati (Excel, CSV o TXT) con una riga " =
    "Each trial is a data file (Excel, CSV or TXT) with one row ",
  "Ogni riquadro e' un anno, con le prove che lo compongono e il numero" =
    "Each box is a year, with the trials that make it up and the number",
  "Okabe-Ito (leggibile anche dai daltonici)" =
    "Okabe-Ito (readable by colour-blind people too)",
  "Oppure carica i file delle prove" =
    "Or load the trial files",
  "Oppure naviga nelle cartelle" =
    "Or browse the folders",
  "oppure riaprire una randomizzazione gia' fatta." =
    "or reopen a randomization already made.",
  "Oppure salva direttamente nella cartella" =
    "Or save directly in the folder",
  "Oppure scegli da una cartella" =
    "Or choose from a folder",
  "Ordina" =
    "Sort",
  "Ordinamento dei casi su piu' chiavi" =
    "Sorting cases on several keys",
  "ordinato su %d chiavi" =
    "sorted on %d keys",
  "Ordine" =
    "Order",
  "Origine" =
    "Origin",
  "orizzontale" =
    "landscape",
  "Osservazioni" =
    "Observations",
  "Osservazioni per media: %d%s" =
    "Observations per mean: %d%s",
  "ottiene un alpha-lattice." =
    "alpha-lattice can be obtained.",
  "p" =
    "p",
  "p_fenotipica" =
    "p_phenotypic",
  "p_genetica" =
    "p_genetic",
  "p_genotipo_BLUE" =
    "p_genotype_BLUE",
  "p_genotipo_BLUP" =
    "p_genotype_BLUP",
  "p_GxAmb" =
    "p_GxEnv",
  "p_GxAnno" =
    "p_GxYear",
  "p_GxAnno_Loc" =
    "p_GxYear_Loc",
  "Pag ... " =
    "Page ... ",
  "Pag ... 1 su ... 1" =
    "Page ... 1 of ... 1",
  "Pagina" =
    "Page",
  "Parcella" =
    "Plot",
  "parcella %d: %s / %s" =
    "plot %d: %s / %s",
  "parcella %s, %s: %s invece di %s" =
    "plot %s, %s: %s instead of %s",
  "Parcelle" =
    "Plots",
  "Parcelle a strisce (strip-plot): in ogni blocco i livelli di A sono strisce orizzontali e quelli di B strisce verticali che le incrociano. Quando tutti e due i fattori richiedono lavorazioni su strisce intere (lavorazione e concimazione, irrigazione e diserbo); l'interazione A x B e' la piu' precisa." =
    "Strip plots: in every block the levels of A are horizontal strips and those of B vertical strips crossing them. When both factors need operations on whole strips (tillage and fertilization, irrigation and weed control); the A x B interaction is the most precise.",
  "Parcelle che mancano nella scheda compilata" =
    "Plots missing from the filled-in sheet",
  "Parcelle che non sono nella randomizzazione" =
    "Plots that are not in the randomization",
  "Parcelle della randomizzazione" =
    "Plots of the randomization",
  "Parcelle ritrovate nella scheda compilata" =
    "Plots found in the filled-in sheet",
  "Parcelle ritrovate: %d su %d   valori inseriti: %d" =
    "Plots found: %d of %d   values entered: %d",
  "Parcelle sub-suddivise (split-split-plot): A sulle parcelle principali, B sulle sotto-parcelle, C sulle sotto-sotto-parcelle. Per tre fattori che richiedono parcelle di dimensione decrescente (irrigazione, concimazione, varieta' o trattamento); la precisione cresce da A a C." =
    "Split-split plots: A on the main plots, B on the sub-plots, C on the sub-sub-plots. For three factors that need plots of decreasing size (irrigation, fertilization, variety or treatment); precision increases from A to C.",
  "Parcelle suddivise (split-plot) in blocchi: A sulle parcelle principali, B sulle sotto-parcelle sorteggiate dentro ognuna. Quando A richiede parcelle grandi o e' scomodo da cambiare (irrigazione, lavorazione, epoca di semina) e B si applica a parcelle piccole (varieta'); B e A x B sono stimati con piu' precisione di A. Va bene anche per le misure ripetute negli anni sulle stesse parcelle, con l'anno come fattore B (parcelle suddivise nel tempo)." =
    "Split plots in blocks: A on the main plots, B on the sub-plots randomized within each. When A needs large plots or is awkward to change (irrigation, tillage, sowing date) and B is applied to small plots (varieties); B and A x B are estimated more precisely than A. Also suitable for measurements repeated over the years on the same plots, with the year as factor B (split plot in time).",
  "Parcelle suddivise senza blocchi: A e' applicato a unita' grandi (cella, vasca, contenitore) assegnate a caso, ognuna divisa in sotto-unita' che ricevono B. Si usa quando A non si puo' applicare a unita' piccole: A si prova contro l'errore delle unita' principali, B e A x B contro quello, piu' preciso, delle sotto-unita'." =
    "Split plots without blocks: A is applied to large units (chamber, tank, container) assigned at random, each divided into sub-units that receive B. Used when A cannot be applied to small units: A is tested against the main-unit error, B and A x B against the more precise sub-unit error.",
  "Parcelle: %d   ripetizioni: %s   trattamenti: %s" =
    "Plots: %d   replicates: %s   treatments: %s",
  "Passa dal tema chiaro a quello scuro e viceversa" =
    "Switch from the light theme to the dark one and back",
  "Passi della suddivisione" =
    "Steps of the splitting",
  "Pastello" =
    "Pastel",
  "Pendenza" =
    "Slope",
  "Per anno e per localita'" =
    "By year and by location",
  "Per due fattori e la loro interazione su unita' omogenee che non serve raggruppare in blocchi: vasi in cella climatica, piastre, prove di germinazione. Tutte le combinazioni A x B sono assegnate a caso alle unita' e A, B e A x B si provano contro un unico errore." =
    "For two factors and their interaction on uniform units that need no grouping into blocks: pots in a growth chamber, plates, germination tests. All A x B combinations are assigned at random to the units, and A, B and A x B are tested against a single error.",
  "Per il disegno 35 occorre specificare il modello." =
    "Design 35 needs the model to be written.",
  "per il file Excel e, con codice e anno, entra nell'intestazione della " =
    "for the Excel file and, with code and year, goes into the header of the ",
  "Per leggere i file .xls serve il pacchetto readxl; in alternativa salvare il file come .xlsx." =
    "Reading .xls files needs the readxl package; alternatively save the file as .xlsx.",
  "Per ogni divisione tentata: il lambda calcolato e il valore di chi " =
    "For each split attempted: the computed lambda and the chi-square ",
  "per parcella." =
    "per plot.",
  "Per questa prova non c'e' un tabulato ANOVA (dati insufficienti per l'analisi)." =
    "This trial has no ANOVA report (not enough data for the analysis).",
  "Per salvarlo in PDF (%s), come il pulsante del programma:" =
    "To save it as a PDF (%s), like the program's button:",
  "Per stimare i valori mancanti la risposta del modello deve essere y." =
    "To estimate the missing values the response of the model must be y.",
  "Per un disegno che non e' nell'elenco: si scrive direttamente il modello di R (per esempio y ~ R + A*B, anche con Error() per gli strati). Per chi conosce la sintassi dei modelli di R." =
    "For a design that is not in the list: the R model is written directly (for example y ~ R + A*B, also with Error() for the strata). For users who know the syntax of R models.",
  "Per usare un altro file con le stesse colonne (read.csv2 per i CSV con il punto e virgola):" =
    "To use another file with the same columns (read.csv2 for CSV files separated by semicolons):",
  "Percento" =
    "Percent",
  "plurale|Localita'" =
    "Locations",
  "Posizioni applicate: %d parcelle, %d ripetizioni." =
    "Positions applied: %d plots, %d replicates.",
  "Premere 'ESEGUI ELABORAZIONE'." =
    "Press 'RUN ANALYSIS'.",
  "Premere 'Genera Disegno' oppure riaprire un file Excel." =
    "Press 'Generate Design' or reopen an Excel file.",
  "Premere 'Genera il tabulato'." =
    "Press 'Generate the report'.",
  "Premere 'Genera listato'." =
    "Press 'Generate listing'.",
  "Preparare prima le prove da PROVE DA ANALIZZARE." =
    "Prepare the trials first from TRIALS TO ANALYSE.",
  "Preparazione dei dati, come nel programma" =
    "Data preparation, as in the program",
  "Presi dal file %d numeri di trattamento e %d ripetizioni che la griglia riportava diversi." =
    "Taken from the file: %d treatment numbers and %d replicates that the grid had different.",
  "Primo caso" =
    "First case",
  "programma e si installano a parte, da CRAN." =
    "program and are installed separately, from CRAN.",
  "Prospetto delle ANOVA" =
    "ANOVA overview",
  "Prova" =
    "Trial",
  "prova" =
    "trial",
  "Prova %s aggiunta." =
    "Trial %s added.",
  "Prova %s: manca la colonna '%s'." =
    "Trial %s: column '%s' is missing.",
  "Prova %s: nessun dato." =
    "Trial %s: no data.",
  "Prova %s: nessun numero di trattamento." =
    "Trial %s: no treatment number.",
  "Prova a un fattore nelle stesse localita' ogni anno, randomizzata di nuovo ogni anno (colture annuali in campi sperimentali fissi). Il calcolo e' quello del disegno 15: la colonna della localita' deve distinguere localita' e anno (FI-2023, FI-2024...), altrimenti i blocchi dei due anni si confondono." =
    "One-factor trial at the same locations every year, randomized again every year (annual crops on fixed experimental fields). The computation is that of design 15: the location column must distinguish location and year (FI-2023, FI-2024...), otherwise the blocks of the two years are mixed up.",
  "Prova a un fattore su piu' anni con localita' nuove ogni anno (aziende che cambiano, per esempio). Il calcolo e' quello del disegno 15: ogni localita' compare in un anno solo." =
    "One-factor trial over several years with new locations every year (farms that change, for example). The computation is that of design 15: each location appears in one year only.",
  "Prova su cui agire" =
    "Trial to act on",
  "Prova svuotata." =
    "Trial cleared.",
  "PROVA:  " =
    "TRIAL:  ",
  "Prova: %s" =
    "Trial: %s",
  "prove" =
    "trials",
  "Prove" =
    "Trials",
  "Prove con dato" =
    "Trials with data",
  "PROVE DA ANALIZZARE" =
    "TRIALS TO ANALYSE",
  "Prove e ambienti" =
    "Trials and environments",
  "Prove: %d   varianza d'errore comune: %s (%d gdl)\n" =
    "Trials: %d   common error variance: %s (%d df)\n",
  "Punti singoli (strip chart)" =
    "Individual points (strip chart)",
  "Punti: %d medie, calcolate su %d osservazioni." =
    "Points: %d means, computed on %d observations.",
  "punto" =
    "point",
  "punto e virgola" =
    "semicolon",
  "quadro con cui viene confrontato." =
    "value it is compared with.",
  "Quando usarlo" =
    "When to use it",
  "Quando usarlo:" =
    "When to use it:",
  "Quante volte compare ogni valore e la sua quota" =
    "How many times each value appears and its share",
  "Quante volte compare ogni valore in ogni gruppo" =
    "How many times each value appears in each group",
  "Quantili osservati" =
    "Observed quantiles",
  "Quantili teorici della normale" =
    "Theoretical normal quantiles",
  "Quattro fattori combinati su localita' e anni, localita' nuova ogni anno" =
    "Four factors combined over locations and years, new location every year",
  "Quattro fattori combinati su localita' e anni, stessa localita' randomizzata ogni anno" =
    "Four factors combined over locations and years, same location re-randomized every year",
  "Quattro fattori con B split-plot su A e C, D split-plot su B" =
    "Four factors with B split-plot on A and C, D split-plot on B",
  "Quattro fattori con B, C e D split-plot sul fattore A" =
    "Four factors with B, C and D split-plot on factor A",
  "quella del file riaperto" =
    "the one of the reopened file",
  "quella predefinita" =
    "the default one",
  "Questa e' una sintesi: vale il testo originale della licenza, qui sotto." =
    "This is a summary: the original text of the license, below, is what applies.",
  "Questo grafico richiede almeno due colonne numeriche." =
    "This chart needs at least two numeric columns.",
  "Questo grafico richiede la colonna dell'asse X." =
    "This chart needs the X-axis column.",
  "Questo grafico richiede la colonna per il raggruppamento." =
    "This chart needs the grouping column.",
  "r" =
    "r",
  "r_fenotipica" =
    "r_phenotypic",
  "r_genetica" =
    "r_genetic",
  "Raggruppa per (facoltativo)" =
    "Group by (optional)",
  "Raggruppamento delle medie in classi separate" =
    "Grouping of the means into separate classes",
  "raggruppamento e' diverso per ognuno." =
    "grouping is different for each one.",
  "RANDOMIZZAZIONE" =
    "RANDOMIZATION",
  "Randomizzazione %s: %d parcelle, %d ripetizioni%s." =
    "Randomization %s: %d plots, %d replicates%s.",
  "Randomizzazione e uscita dati" =
    "Randomization and data output",
  "Randomizzazione: %s, %d parcelle\n" =
    "Randomization  : %s, %d plots\n",
  "RCBD (7-14): prove in campo, con i blocchi che controllano le differenze del terreno." =
    "RCBD (7-14): field trials, with blocks that control soil differences.",
  "REGISTRO DI CAMPO " =
    "FIELD BOOK ",
  "Regressione lineare y = a + b x (minimi quadrati):" =
    "Linear regression y = a + b x (least squares):",
  "Regressione lineare y = a + b x di ogni colonna, con r, R2 e p" =
    "Linear regression y = a + b x of each column, with r, R2 and p",
  "Replicazione" =
    "Replication",
  "Replicazioni" =
    "Replications",
  "Replicazioni (r):" =
    "Replications (r):",
  "Report_Completo_Dati_" =
    "Complete_Data_Report_",
  "resta incompleta. Basi che tornano: %s." =
    "stays incomplete. Bases that fit: %s.",
  "Retta di regressione con equazione, r e R2" =
    "Regression line with equation, r and R2",
  "riaperta da un file Excel" =
    "reopened from an Excel file",
  "riaperto" =
    "reopened",
  "riaperto anche in RAND RCBD" =
    "also reopened in RAND RCBD",
  "Riapri da Excel" =
    "Reopen from Excel",
  "Riapri una randomizzazione gia' fatta" =
    "Reopen a randomization already made",
  "Riapri una randomizzazione gia' fatta (file Excel)" =
    "Reopen a randomization already made (Excel file)",
  "ricavata dalla griglia di campo" =
    "derived from the field grid",
  "Ricostruisci dal file" =
    "Rebuild from the file",
  "ricostruita da uno schema AEX/MEX" =
    "rebuilt from an AEX/MEX layout",
  "Rifa' lo stesso grafico del programma, su fondo bianco come il PDF." =
    "It redraws the same chart as the program, on a white background like the PDF.",
  "Righe" =
    "Rows",
  "righe che non hanno i quattro campi di uno schema AEX/MEX: %s" =
    "lines without the four fields of an AEX/MEX layout: %s",
  "righe con ripetizione, trattamento o parcella non numerici: %s" =
    "lines with non-numeric replicate, treatment or plot: %s",
  "Righe per pagina (0 = continuo)" =
    "Lines per page (0 = continuous)",
  "Righe senza numero di parcella" =
    "Rows without plot number",
  "RIP N" =
    "REP No. ",
  "RIP N\u00b0" =
    "REP No.",
  "Rip_" =
    "Rep_",
  "Ripetizione" =
    "Replicate",
  "RIPETIZIONE " =
    "REPLICATE ",
  "Ripetizione (entro prova)" =
    "Replicate (within trial)",
  "Ripetizione, trattamento o nome diversi dalla randomizzazione" =
    "Replicate, treatment or name different from the randomization",
  "ripetizione. Lo schema non e' un blocco randomizzato." =
    "replicate. The layout is not a randomized block.",
  "Ripetizioni" =
    "Replicates",
  "ripetizioni di ogni prova tenute distinte." =
    "replicates of each trial kept separate.",
  "ripetizioni identiche" =
    "identical replicates",
  "Ripetizioni ricavate dall'ordine delle righe: la prima parcella di ogni genotipo e' la R1, la seconda la R2, e cosi' via. Se il file ha la colonna della ripetizione, sceglierla in Colonna Ripetizione." =
    "Replicates taken from the row order: the first plot of each genotype is R1, the second R2, and so on. If the file has the replicate column, choose it under Replicate column.",
  "Ripetizioni: " =
    "Replicates: ",
  "Ripetizioni_medie" =
    "Mean_replicates",
  "ripresa dal file Excel riaperto" =
    "taken from the reopened Excel file",
  "SALVA / ESPORTA" =
    "SAVE / EXPORT",
  "Salva i dati elencati" =
    "Save the listed data",
  "Salva il listato" =
    "Save the listing",
  "Salva su disco" =
    "Save to disk",
  "salvare da SALVA / ESPORTA." =
    "save from SAVE / EXPORT.",
  "salvato %s" =
    "saved %s",
  "Salvato il" =
    "Saved on",
  "Salvato: %s\n%d parcelle, %d ripetizioni" =
    "Saved: %s\n%d plots, %d replicates",
  "Salvato:\n  %s\n(%d casi, %d variabili)" =
    "Saved:\n  %s\n(%d cases, %d variables)",
  "Scarica" =
    "Download",
  "Scarica i dati completi" =
    "Download the complete data",
  "Scarica i dati: " =
    "Download the data: ",
  "Scarica il codice R" =
    "Download the R code",
  "Scarica il PDF" =
    "Download the PDF",
  "Scarica il prospetto: " =
    "Download the overview: ",
  "Scarica il tabulato: " =
    "Download the report: ",
  "Scarica in Excel" =
    "Download to Excel",
  "Scarica la scheda Dati vuota" =
    "Download the empty Data sheet",
  "Scarica la scheda vuota" =
    "Download the empty sheet",
  "Scarica PNG" =
    "Download PNG",
  "Scarica tutto il file della randomizzazione con i dati" =
    "Download the whole randomization file with the data",
  "Scarica: " =
    "Download: ",
  "Scegliere almeno una colonna da rappresentare." =
    "Choose at least one column to plot.",
  "scegliere i file e premere 'Esegui le ANOVA'." =
    "choose the files and press 'Run the ANOVAs'.",
  "Scegliere il foglio con i dati da elaborare. E' gia' scelto quello chiamato " =
    "Choose the sheet with the data to analyse. Already selected: the one called ",
  "Scegliere il tipo di grafico e le colonne, poi premere 'Crea il grafico'." =
    "Choose the chart type and the columns, then press 'Create the chart'.",
  "Scegliere prima almeno un carattere." =
    "Choose at least one trait first.",
  "Scelta dei file, ruoli delle colonne e ANOVA di ogni prova" =
    "Choice of the files, column roles and ANOVA of each trial",
  "Scheda %-8s: %d righe, %d colonne, %s\n" =
    "Sheet %-9s: %d rows, %d columns, %s\n",
  "Scheda %s: %s" =
    "%s sheet: %s",
  "scheda completa della prova %s" =
    "complete sheet of trial %s",
  "Scheda Dati" =
    "Data sheet",
  "scheda Dati con ripetizione, numero di trattamento e numero di parcella." =
    "Data sheet with replicate, treatment number and plot number.",
  "Scheda Dati del file Excel" =
    "Data sheet of the Excel file",
  "Scheda Dati della prova: vuota da compilare, controllo dei dati inseriti, file completo" =
    "Trial Data sheet: empty to fill in, check of the entered data, complete file",
  "Schema ricostruito da %s: %d parcelle, %d ripetizioni, %d trattamenti, base %d." =
    "Layout rebuilt from %s: %d plots, %d replicates, %d treatments, base %d.",
  "Schema: " =
    "Layout: ",
  "schema_" =
    "layout_",
  "scritto nella scheda del file riaperto non viene ripreso." =
    "in the sheet of the reopened file is not carried over.",
  "Scrivi i valori sul grafico" =
    "Write the values on the chart",
  "se e' un Alpha-Lattice va riaperto dalla scheda RAND ALPHA-LATTICE." =
    "if it is an Alpha-Lattice it must be reopened from the RAND ALPHA-LATTICE tab.",
  "Se la base e' un'altra basta cambiarla nella configurazione: la griglia si rifa' da sola.%s" =
    "If the base is a different one just change it in the configuration: the grid is redone by itself.%s",
  "Se usi CreaStat per analisi pubblicate, per favore citalo: " =
    "If you use CreaStat for published analyses, please cite it: ",
  "Secondo Fattore (Opzionale):" =
    "Second Factor (Optional):",
  "Segnale pulito. Nessuna anova instabile estratta dal primo fattore." =
    "Clean signal. No unstable ANOVA extracted from the first factor.",
  "Selezionare almeno un carattere quantitativo." =
    "Select at least one quantitative trait.",
  "Selezionare almeno un carattere." =
    "Select at least one trait.",
  "Selezionare almeno un file." =
    "Select at least one file.",
  "Selezionare almeno una variabile." =
    "Select at least one variable.",
  "Selezionare le righe da eliminare." =
    "Select the rows to delete.",
  "Selezionare nella tabella le prove a cui assegnare i valori." =
    "Select in the table the trials to assign the values to.",
  "Selezionare nella tabella le prove da togliere." =
    "Select in the table the trials to remove.",
  "Selezionare un file Excel (.xlsx, .xls), CSV o TXT." =
    "Select an Excel (.xlsx, .xls), CSV or TXT file.",
  "Selezione dei casi attivi" =
    "Selection of the active cases",
  "Senza blocchi, A sulle unita' principali e le combinazioni B x C sulle sotto-unita': quando un solo fattore richiede unita' grandi (il regime termico di una cella, per esempio) e gli altri due si combinano dentro ognuna." =
    "Without blocks, A on the main units and the B x C combinations on the sub-units: when only one factor needs large units (the temperature regime of a chamber, for example) and the other two are combined within each.",
  "Senza blocchi, le combinazioni A x B sulle unita' principali e C sulle sotto-unita': quando due fattori si applicano insieme a unita' grandi (temperatura e fotoperiodo di una cella) e il terzo, spesso la varieta', dentro ognuna." =
    "Without blocks, the A x B combinations on the main units and C on the sub-units: when two factors are applied together to large units (temperature and photoperiod of a chamber) and the third, often the variety, within each.",
  "senza garanzie di alcun tipo: l'autore non risponde di danni derivanti dal suo uso. " =
    "without warranty of any kind: the author is not liable for any damage arising from its use. ",
  "Senza spunta ogni colonna parte dal basso: arrivati in cima a una colonna, la numerazione riprende dalla prima parcella in basso della colonna successiva. " =
    "Unticked, every column starts from the bottom: at the top of a column, the numbering resumes from the first plot at the bottom of the next column. ",
  "Separatore (CSV e TXT)" =
    "Separator (CSV and TXT)",
  "Separatore CSV" =
    "CSV separator",
  "Separazione delle medie" =
    "Mean separation",
  "Separazione medie" =
    "Mean separation",
  "sequenziale" =
    "sequential",
  "Serve almeno due ambienti (anni o localita' diversi)." =
    "At least two environments are needed (different years or locations).",
  "Serve almeno due ambienti diversi." =
    "At least two different environments are needed.",
  "Serve almeno due anni diversi per l'analisi pluriennale." =
    "At least two different years are needed for the multi-year analysis.",
  "Serve almeno due anni diversi." =
    "At least two different years are needed.",
  "Serve il file della randomizzazione con la griglia di campo." =
    "The randomization file with the field grid is needed.",
  "Serve il file Excel (.xlsx) della randomizzazione." =
    "The Excel file (.xlsx) of the randomization is needed.",
  "Serve R con il pacchetto ggplot2 (install.packages(\"ggplot2\")); si esegue tutto lo script (in RStudio: Source)." =
    "It needs R with the ggplot2 package (install.packages(\"ggplot2\")); run the whole script (in RStudio: Source).",
  "serve un file AEX o MEX, oppure Excel, CSV o TXT con le colonne dello schema." =
    "an AEX or MEX file is needed, or an Excel, CSV or TXT file with the layout columns.",
  "servono almeno 3 genotipi presenti in almeno 3" =
    "at least 3 genotypes present in at least 3",
  "Servono almeno due ambienti e la colonna del genotipo." =
    "At least two environments and the genotype column are needed.",
  "Servono almeno due ambienti inclusi" =
    "At least two included environments are needed",
  "Servono almeno due unita' da confrontare" =
    "At least two units to compare are needed",
  "servono almeno quattro colonne: ripetizione, numero di trattamento, numero di parcella e nome." =
    "at least four columns are needed: replicate, treatment number, plot number and name.",
  "Servono almeno tre righe con tutte le colonne compilate." =
    "At least three rows with all the columns filled in are needed.",
  "Servono almeno tre unita' con correlazioni genetiche complete" =
    "At least three units with complete genetic correlations are needed",
  "servono per il listato; il tipo decide se la colonna entra nei calcoli." =
    "for the listing; the type decides whether the column enters the calculations.",
  "Sezioni" =
    "Sections",
  "Sfoglia" =
    "Browse",
  "Sfoglia... (Excel, CSV o TXT)" =
    "Browse... (Excel, CSV or TXT)",
  "si" =
    "yes",
  "Si calcolano spuntando la casella nella sezione 3: nell'analisi combinata " =
    "They are computed by ticking the box in section 3: in the combined analysis ",
  "si corregge con doppio clic sulla cella, oppure selezionando le righe e usando " =
    "correct it by double-clicking the cell, or by selecting the rows and using ",
  "Si puo' ricostruire lo schema da questo file al posto della prova aperta, " =
    "The layout can be rebuilt from this file instead of the open trial, ",
  "Singola prova" =
    "Single trial",
  "Singola prova e analisi su piu' anni e localita', anche con i blocchi incompleti del disegno alpha-lattice" =
    "Single trial and analysis over several years and locations, also with the incomplete blocks of the alpha-lattice design",
  "Singoli ambienti" =
    "Single environments",
  "singolo" =
    "single",
  "Soglia di ereditabilita'" =
    "Heritability threshold",
  "Soglia di H2" =
    "H2 threshold",
  "Solo quelle presenti in tutte le prove" =
    "Only those present in all the trials",
  "Sono le variabili numeriche presenti in tutte le prove scelte." =
    "They are the numeric variables present in all the chosen trials.",
  "Sopra la diagonale la correlazione di Pearson di ogni coppia." =
    "Above the diagonal the Pearson correlation of each pair.",
  "Sottocartelle" =
    "Sub-folders",
  "Sottoprogrammi" =
    "Sub-programs",
  "sovrappongono (Scott e Knott, 1974). La varianza " =
    "overlap (Scott and Knott, 1974). The common error ",
  "Sovrascrivere?" =
    "Overwrite?",
  "Sovrascrivi" =
    "Overwrite",
  "spazi" =
    "spaces",
  "Split-plot (A sulle parcelle principali, B sulle sotto-parcelle) ripetuto in piu' localita' o anni e analizzato insieme." =
    "Split plot (A on the main plots, B on the sub-plots) repeated at several locations or years and analysed together.",
  "Split-plot a quattro fattori: A sulle parcelle principali, le combinazioni B x C x D sulle sotto-parcelle. Quando solo A richiede parcelle grandi." =
    "Four-factor split plot: A on the main plots, the B x C x D combinations on the sub-plots. When only A needs large plots.",
  "Split-plot in blocchi con A sulle parcelle principali e le combinazioni B x C sulle sotto-parcelle. Esempio: lavorazione del terreno sulle parcelle principali, varieta' x dose di azoto sulle sotto-parcelle." =
    "Split plot in blocks with A on the main plots and the B x C combinations on the sub-plots. Example: tillage on the main plots, variety x nitrogen rate on the sub-plots.",
  "Split-plot in blocchi con le combinazioni A x B sulle parcelle principali e C sulle sotto-parcelle. Esempio: irrigazione x lavorazione sulle parcelle principali, varieta' sulle sotto-parcelle." =
    "Split plot in blocks with the A x B combinations on the main plots and C on the sub-plots. Example: irrigation x tillage on the main plots, varieties on the sub-plots.",
  "Split-split-plot a quattro fattori: A sulle parcelle principali, B sulle sotto-parcelle, le combinazioni C x D sulle sotto-sotto-parcelle." =
    "Four-factor split-split plot: A on the main plots, B on the sub-plots, the C x D combinations on the sub-sub-plots.",
  "Sposta giu'" =
    "Move down",
  "Sposta su" =
    "Move up",
  "Spunta i caratteri quantitativi su cui eseguire i calcoli:" =
    "Tick the quantitative traits to run the calculations on:",
  "Sta per essere tolto dalla memoria:" =
    "About to be removed from memory:",
  "Stabilita" =
    "Stability",
  "Stabilita' e adattabilita'" =
    "Stability and adaptability",
  "Stampa" =
    "Print",
  "Stampa della griglia di campo" =
    "Printing the field grid",
  "Stampa della mappa di campo" =
    "Printing the field map",
  "Stampa i risultati" =
    "Print the results",
  "Stampa il tabulato" =
    "Print the report",
  "Stampa la griglia" =
    "Print the grid",
  "Stampa la mappa" =
    "Print the map",
  "Stampa la scheda aperta" =
    "Print the open tab",
  "Statistiche combinate" =
    "Combined statistics",
  "Statistiche descrittive" =
    "Descriptive statistics",
  "Statistiche Descrittive" =
    "Descriptive Statistics",
  "Statistiche Descrittive (CSV)" =
    "Descriptive Statistics (CSV)",
  "Stessa localita' e stessa randomizzazione negli anni: colture poliennali (erba medica, prati, arboree) rilevate sulle stesse parcelle. Il calcolo e' quello del disegno 15, con la colonna della localita' che distingue gli anni; dato che gli anni cadono sulle stesse parcelle, e' spesso preferibile il disegno 9 con l'anno come fattore B." =
    "Same location and same randomization over the years: perennial crops (alfalfa, meadows, tree crops) measured on the same plots. The computation is that of design 15, with the location column distinguishing the years; since the years fall on the same plots, design 9 with the year as factor B is often preferable.",
  "Stima i valori mancanti" =
    "Estimate the missing values",
  "Strip e Split (31-34): fattori che richiedono parcelle di dimensione diversa." =
    "Strip and Split (31-34): factors that need plots of different sizes.",
  "Strisce incrociate di A e di B, con il fattore C nelle sotto-parcelle che nascono dagli incroci. Esempio: lavorazione (strisce orizzontali) x irrigazione (strisce verticali), con le varieta' dentro ogni incrocio." =
    "Crossed strips of A and B, with factor C in the sub-plots formed by the crossings. Example: tillage (horizontal strips) x irrigation (vertical strips), with the varieties within each crossing.",
  "Sui genotipi presenti in tutti gli ambienti inclusi: ecovalenza di " =
    "On the genotypes present in all the included environments: Wricke's ",
  "Svuota" =
    "Clear",
  "Svuota l'elenco" =
    "Clear the list",
  "Svuota la prova" =
    "Clear the trial",
  "Svuota la prova aperta in questa pagina" =
    "Clear the trial open in this page",
  "Svuotare la prova?" =
    "Clear the trial?",
  "Tabella" =
    "Table",
  "Tabella CSV" =
    "CSV table",
  "Tabella da esportare" =
    "Table to export",
  "Tabella dei caratteri prova per prova, con d.m.s. e C.V." =
    "Table of the traits trial by trial, with LSD and C.V.",
  "Tabella Excel" =
    "Excel table",
  "Tabella Output (Lista)" =
    "Output Table (List)",
  "Tabella per CSV e TXT" =
    "Table for CSV and TXT",
  "Tabella Quadrati (Griglia Campo)" =
    "Plot Table (Field Grid)",
  "TABELLE" =
    "TABLES",
  "Tabelle che lavorano su un gruppo di prove invece che su una sola. " =
    "Tables that work on a group of trials instead of a single one. ",
  "Tabulato (TXT)" =
    "Report (TXT)",
  "Tabulato di testo (TXT)" =
    "Text report (TXT)",
  "tabulazione" =
    "tab",
  "Terzo Fattore (Opzionale):" =
    "Third Factor (Optional):",
  "Test %s  alpha = %.2f  (MS errore = %.4f, GL = %d)" =
    "%s test  alpha = %.2f  (error MS = %.4f, DF = %d)",
  "Test di Shapiro-Wilk di ogni colonna (da 3 a 5000 valori)" =
    "Shapiro-Wilk test of each column (from 3 to 5000 values)",
  "Test di Shapiro-Wilk: l'ipotesi e' che i dati vengano da una distribuzione normale; con p < 0,05 si rifiuta." =
    "Shapiro-Wilk test: the hypothesis is that the data come from a normal distribution; with p < 0.05 it is rejected.",
  "Tipo" =
    "Type",
  "Tipo di grafico" =
    "Chart type",
  "Tipo di grafico sconosciuto: %s" =
    "Unknown chart type: %s",
  "Titolo" =
    "Title",
  "titolo" =
    "title",
  "Titolo       : " =
    "Title        : ",
  "Titolo (vuoto = automatico)" =
    "Title (empty = automatic)",
  "titolo aggiornato" =
    "title updated",
  "Titolo del file" =
    "File title",
  "titolo|fenotipiche" =
    "Phenotypic",
  "titolo|genetiche" =
    "Genetic",
  "Togli" =
    "Remove",
  "Togli le prove selezionate" =
    "Remove the selected trials",
  "Toni di grigio" =
    "Shades of grey",
  "Trattamenti" =
    "Treatments",
  "Trattamenti e ripetizioni coincidono con quelli della griglia." =
    "Treatments and replicates match those of the grid.",
  "Trattamenti: " =
    "Treatments: ",
  "Trattamento" =
    "Treatment",
  "trattamento." =
    "number.",
  "Tre fattori a strisce: A orizzontale, B verticale, C sub-parcella" =
    "Three factors in strips: A horizontal, B vertical, C sub-plot",
  "Tre fattori combinati su localita' e anni, localita' nuova ogni anno" =
    "Three factors combined over locations and years, new location every year",
  "Tre fattori combinati su localita' e anni, stessa localita' randomizzata ogni anno" =
    "Three factors combined over locations and years, same location re-randomized every year",
  "Tutte" =
    "All",
  "Tutte le tabelle" =
    "All tables",
  "Tutti" =
    "All",
  "Tutti i casi" =
    "All cases",
  "Tutti i casi di tutte le prove selezionate in una tabella sola, " =
    "All the cases of all the selected trials in a single table, ",
  "Tutti i dati" =
    "All the data",
  "Tutti i risultati si scaricano in " =
    "All results can be downloaded in ",
  "Tutto in Excel (.xlsx)" =
    "Everything in Excel (.xlsx)",
  "Tutto in TXT" =
    "Everything in TXT",
  "Tutto torna con la randomizzazione." =
    "Everything matches the randomization.",
  "TXT dei nomi" =
    "Names TXT",
  "TXT delle posizioni" =
    "Positions TXT",
  "Ultimo caso" =
    "Last case",
  "Un carattere, varieta' per localita'" =
    "One trait, varieties by location",
  "un genotipo solo: non c'e' niente da confrontare." =
    "only one genotype: there is nothing to compare.",
  "un solo ambiente: nulla da combinare" =
    "a single environment: nothing to combine",
  "Un solo anno: si confrontano le localita' (interazione genotipo x localita')." =
    "A single year: the locations are compared (genotype x location interaction).",
  "Una colonna numerica e il raggruppamento (per esempio il genotipo): le medie dei gruppi in ordine, dalla maggiore alla minore; la linea tratteggiata e' la media generale." =
    "A numeric column and the grouping (for example the genotype): the group means in order, from the largest to the smallest; the dashed line is the grand mean.",
  "Una colonna numerica, la colonna dell'asse X (per esempio l'anno) e il raggruppamento (per esempio il genotipo): una linea di medie per gruppo. Linee parallele = nessuna interazione." =
    "A numeric column, the X-axis column (for example the year) and the grouping (for example the genotype): one line of means per group. Parallel lines = no interaction.",
  "Una colonna, di solito di testo: quante volte compare ogni valore. Con il raggruppamento le barre si dividono per gruppo." =
    "A column, usually of text: how many times each value appears. With grouping the bars are split by group.",
  "Una colonna: la quota di ogni valore sul totale." =
    "A column: the share of each value in the total.",
  "una o piu' colonne del file attivo" =
    "one or more columns of the active file",
  "Una o piu' colonne numeriche, un riquadro per colonna. Con il raggruppamento gli istogrammi dei gruppi si sovrappongono a colori." =
    "One or more numeric columns, one panel per column. With grouping the histograms of the groups overlap in colour.",
  "Una o piu' colonne numeriche: i quantili osservati contro quelli della distribuzione normale, con il test di Shapiro-Wilk. Se i punti stanno sulla retta i dati sono normali." =
    "One or more numeric columns: the observed quantiles against those of the normal distribution, with the Shapiro-Wilk test. If the points lie on the line the data are normal.",
  "Una o piu' colonne numeriche: la distribuzione dei valori come curva continua (stima a nucleo). Con il raggruppamento una curva per gruppo." =
    "One or more numeric columns: the distribution of the values as a continuous curve (kernel estimate). With grouping one curve per group.",
  "Una o piu' colonne numeriche: mediana, quartili ed estremi; il rombo bianco e' la media, i punti sono i valori anomali. Con il raggruppamento una scatola per gruppo." =
    "One or more numeric columns: median, quartiles and extremes; the white diamond is the mean, the points are the outliers. With grouping one box per group.",
  "Una riga per ogni valore di ogni colonna" =
    "One row for each value of each column",
  "Una sola localita': si confrontano gli anni (interazione genotipo x anno)." =
    "A single location: the years are compared (genotype x year interaction).",
  "una sola ripetizione" =
    "only one replicate",
  "Unita" =
    "Unit",
  "Unita_1" =
    "Unit_1",
  "Unita_2" =
    "Unit_2",
  "Usa come file attivo" =
    "Use as active file",
  "Usa modalita' avanzata (posizioni da file)" =
    "Use advanced mode (positions from file)",
  "Vai" =
    "Go",
  "Valore" =
    "Value",
  "Valore non numerico: impostato come mancante." =
    "Non-numeric value: set as missing.",
  "Valori combinati su tutti gli ambienti inclusi. Accanto a ogni " =
    "Values combined over all the included environments. Next to each ",
  "Valori inseriti" =
    "Values entered",
  "Var_errore" =
    "Var_error",
  "Var_genetica" =
    "Var_genetic",
  "Var_genetica_1" =
    "Var_genetic_1",
  "Var_genetica_2" =
    "Var_genetic_2",
  "Var_GxE" =
    "Var_GxE",
  "variabile aggiunta" =
    "variable added",
  "variabile eliminata" =
    "variable deleted",
  "Variabile risposta" =
    "Response variable",
  "Variabili" =
    "Variables",
  "variabili (tipo, larghezza, decimali), che FILES rilegge quando " =
    "variables (type, width, decimals), which FILES reads back when ",
  "Varianza" =
    "Variance",
  "Varianza_percento" =
    "Variance_percent",
  "Varianza_Shukla" =
    "Shukla_variance",
  "Varianze ed ereditabilita'" =
    "Variances and heritability",
  "varie" =
    "misc",
  "Varieta' a confronto: %d su %d\n" =
    "Varieties compared: %d of %d\n",
  "Varieta' da mettere a confronto" =
    "Varieties to compare",
  "Verranno create automaticamente le repliche (R1, R2) proporzionali alle righe presenti." =
    "The replicates (R1, R2) are created automatically, in proportion to the rows present.",
  "Verso" =
    "Orientation",
  "verticale" =
    "portrait",
  "Viene usato il file attivo del programma: aprirlo da FILES " =
    "The program's active file is used: open it from FILES ",
  "Violin plot" =
    "Violin plot",
  "virgola" =
    "comma",
  "Viridis" =
    "Viridis",
  "Vivace" =
    "Vivid",
  "Voce" =
    "Item",
  "Vuoi davvero chiudere CreaStat? I dati e i risultati che non hai salvato andranno persi." =
    "Do you really want to close CreaStat? Any data and results you have not saved will be lost.",
  "W" =
    "W",
  "W_percento" =
    "W_percent",
  "Ward, distanza = 1 - correlazione genetica" =
    "Ward, distance = 1 - genetic correlation",
  "Wricke (W, piu' bassa = piu' stabile), varianza di Shukla, " =
    "ecovalence (W, lower = more stable), Shukla's variance, "
)
