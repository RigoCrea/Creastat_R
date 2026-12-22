#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(agricolae)
library(ggplot2)
library(tidyr)
library(openxlsx)
library(DT)
library(dplyr)

ui <- fluidPage(
  titlePanel("Generatore Alpha-Lattice con Export Mappa Excel"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("n_trt", "Numero di Entries (t):", value = 0, min = 1),
      numericInput("k_size", "Dimensione Blocco (k):", value = 0, min = 1),
      numericInput("n_rep", "Replicazioni (r):", value = 0, min = 1),
      hr(),
      fileInput("file_txt", "Carica nomi entries (.txt)", 
                accept = c("text/plain", ".txt")),
      helpText("Il file deve contenere una riga per ogni entry."),
      
      hr(),
      actionButton("run", "Genera Disegno", class = "btn-primary", style="width: 100%"),
      br(), br(),
      downloadButton("downloadData", "Scarica in Excel", class = "btn-success", style="width: 100%"),
      
      # --- AGGIUNTA TESTO BY ANDREA RIGATO ---
      br(), hr(),
      tags$div(
        style = "font-size: 10px; color: #888888; margin-top: 20px;",
        "by Andrea Rigato"
      )
      # ---------------------------------------
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Tabella Output (Lista)", DT::dataTableOutput("table_output")),
        tabPanel("Anteprima Mappa 2D", 
                 h4("Disposizione per Replicazione"),
                 uiOutput("preview_maps"))
      )
    )
  )
)

server <- function(input, output) {
  
  names_data <- reactive({
    req(input$file_txt)
    readLines(input$file_txt$datapath, warn = FALSE)
  })
  
  design_data <- eventReactive(input$run, {
    validate(need(input$n_trt %% input$k_size == 0, "Il numero di entries deve essere multiplo di k!"))
    
    trt_codes <- 1:input$n_trt
    outdesign <- design.alpha(trt_codes, k = input$k_size, r = input$n_rep, serie = 2)
    df <- outdesign$book
    colnames(df)[which(colnames(df) %in% c("trt", "trts", "trats"))] <- "trt"
    
    if (!is.null(input$file_txt)) {
      names_vec <- names_data()
      validate(need(length(names_vec) >= input$n_trt, "Nomi insufficienti nel file."))
      lookup <- data.frame(trt = as.character(1:input$n_trt), Entry_Display = names_vec[1:input$n_trt])
      df$trt <- as.character(df$trt)
      df <- merge(df, lookup, by = "trt", all.x = TRUE)
    } else {
      df$Entry_Display <- as.character(df$trt)
    }
    
    df <- df[order(df$replication, df$block, df$plots), ]
    df$plot_in_block <- ave(df$plots, df$replication, df$block, FUN = seq_along)
    return(df)
  })
  
  pivot_design <- function(rep_num) {
    df <- design_data() %>% filter(replication == rep_num)
    
    map_df <- df %>%
      select(block, plot_in_block, Entry_Display) %>%
      pivot_wider(names_from = plot_in_block, values_from = Entry_Display)
    
    colnames(map_df)[1] <- paste("")
    return(map_df)
  }
  
  output$table_output <- DT::renderDataTable({ design_data() })
  
  output$preview_maps <- renderUI({
    req(design_data())
    lapply(1:input$n_rep, function(i) {
      tagList(
        h5(paste("Replicazione", i)),
        renderTable(pivot_design(i), bordered = TRUE, striped = TRUE),
        hr()
      )
    })
  })
  
  output$downloadData <- downloadHandler(
    filename = function() { paste("Alpha_Lattice_Design_", Sys.Date(), ".xlsx", sep = "") },
    content = function(file) {
      df_list <- design_data()
      wb <- createWorkbook()
      
      sheet_name <- "Dati_e_Mappa"
      addWorksheet(wb, sheet_name)
      
      writeData(wb, sheet_name, df_list, startCol = 1, startRow = 1)
      
      start_col_map <- ncol(df_list) + 3
      curr_row <- 1
      
      for(i in 1:input$n_rep) {
        writeData(wb, sheet_name, paste("MAPPA REPLICAZIONE", i), startRow = curr_row, startCol = start_col_map)
        addStyle(wb, sheet_name, style = createStyle(textDecoration = "bold", fontColour = "#FFFFFF", fgFill = "#4F81BD"), 
                 rows = curr_row, cols = start_col_map)
        
        m_data <- pivot_design(i)
        writeData(wb, sheet_name, m_data, startRow = curr_row + 1, startCol = start_col_map)
        
        addStyle(wb, sheet_name, style = createStyle(textDecoration = "bold", border = "bottom"), 
                 rows = curr_row + 1, cols = start_col_map:(start_col_map + ncol(m_data) - 1))
        
        curr_row <- curr_row + nrow(m_data) + 4
      }
      
      setColWidths(wb, sheet_name, cols = 1:50, widths = "auto")
      saveWorkbook(wb, file, overwrite = TRUE)
    }
  )
}

# Run the application 
shinyApp(ui = ui, server = server)