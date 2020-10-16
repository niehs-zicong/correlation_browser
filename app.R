library(shiny)
library(readxl)
library(DT)
library(sparklyr)
library(odbc)
library(DBI)
library(dbplyr)
library(pool)
library(dplyr)
library(shinydashboard)
library(shinyBS)
library(ggplot2)
library(clipr)
library(rclipboard)
library(writexl)
library(shinyWidgets)
library(plotly)
library(RColorBrewer)



# 
# Define UI for data upload app ----
## use dbconecnt

onStop(function() {
    dbDisconnect(db)
})
dw <- config::get('dbconnection')
db <- dbConnect(odbc(),
                      Driver = dw$driver,
                      Server = dw$server,
                      UID    = dw$uid,
                      PWD    = dw$pwd,
                      Port   = dw$port,
                      Database = dw$database
)


tbl <- dbReadTable(con = db, "chemical_ids")
print (db)
choicesListTox21Id <- as.character(paste(tbl[c("tox21_id")]$tox21_id,
                                         tbl[c("gsid")]$gsid,
                                         tbl[c("chemical_name")]$chemical_name, 
                                         tbl[c("casrn")]$casrn,
                                         tbl[c("id")]$id,
                                         sep = " || "
)
)
#initialize it with empty vectors:
# v$data <- data.frame()


ui <- fluidPage(
    setBackgroundColor(color = "#F0F8FF"),
    tags$head(tags$style(
        HTML(".shiny-notification {
              height: 100px;
              width: 800px;
              position:fixed;
              top: calc(50% - 50px);;
              left: calc(50% - 400px);;
            }"
        )
      )
      ),
    # App title ----
    titlePanel("Tox21 Correlation Browser"),
    # # Sidebar layout with input and output definitions ----
      tabsetPanel(
        tabPanel("About", 
                 br(),
                 
                 HTML("<strong>Usage:</strong> Given a chemical from the Tox21 library, 
                 the correlation browser allows one to identify other chemicals 
                 from the library that are highly correlated in terms of activity
                 across all the Tox21 assays.
                 <br> <br/>
                 This can be used to provide insight into specific 
                 Tox21 chemicals, or to generate sets of similar chemicals 
                 to be used in subsequent read across or enrichment type analysis. 
                 <br> <br/>
                 <strong>Approach:</strong> For each tox21 chemical and assay, a dose response curve
                   is computed and the following curve-based measures are generated:  
                 <ul>
                          <li>POD:	Point of departure</li>
                          <li>WAUC:	Weighted area under the curve</li>
                          <li>AC50:	Activity concentration at 50% of maximal activity</li>
                          <li>ACB:	Activity concentration at baseline</li>
                          <li>ACC:	Activity concentration at cut-off </li>
                 </ul> 
                 The correlation between each pair of chemicals across all
                 assays for each of the curve-based measures is then generated.  
                 The browser allows one to retrieve the top correlated chemicals 
                 to a given chemical using any of the measures.  In addition, 
                 the browser provides the structural similarity between each chemical 
                 pair based on the Tanimoto similarity algorithm.
                 <br> <br/> 
                 Note: For a given chemical, 
                 it may not be feasible to compute all the 
                 curve-related measures for each assay, 
                 e.g., for chemicals showing an unchanging dose response.
                 To handle this, the browser allows one to set the minimum
                 number of valid matching assays used in generating 
                 the correlation value when retrieving correlated chemicals, 
                 this is termed the Correlation N Value in the browser.   
                 <br> <br/> 
                 "),
                 br(),
                
                 img(src = "image1.png", height = 500, width = 500),
                 br(),
                 HTML("The browser is open source and code is available at:
                        <a>https://gitlab.niehs.nih.gov/bsb/correlation_browser <a/>")
                 ),
        tabPanel("Main Page", 
                 fluidPage(
                   column(6,
                          h3("Configure results to retrieve"),
                          selectizeInput("tox21IdInput",
                                         label = "Tox21.ID || Chemical.ID.GSID || Chemical.Name || CASN || id || base_purity_t0 || base_purity_t4", 
                                         choices =  c('', choicesListTox21Id), 
                                         selected = NULL, 
                                         width = "60%"),
                          bsTooltip("tox21IdInput", "select the tox21 chemical or type in the chemical key word",
                                    "right"),
                          selectizeInput("corrTypeInput",
                                         label = "correlation element",
                                         choices =  c('', 'pod', 'wauc', 'ac50', 'acb', 'acc', 'tanimoto'),
                                         selected = NULL,
                                         width = "40%"),
                          bsTooltip("corrTypeInput", "select the one of sortable elements",
                                    "right"),
                          
                          numericInput("nValueInput",
                                       label = "correlation N Value",
                                       value = 0,
                                       width = "40%"),
                          bsTooltip("nValueInput", "Enter N value threshold",
                                    "right"),
                          
                          
                          selectizeInput("topNumberInput",
                                         label = "Number of row",
                                         choices =  c('', 10, 25, 50, 100, 500, 1000),
                                         selected = 100,
                                         width = "40%"),

                          bsTooltip("topNumberInput", "Select number of rows you want to collect",
                                    "right"),

                          actionButton("startButton", label =  "Start", width = "40%",
                                       style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                          
                          checkboxGroupInput("purityCheckInput", label = h3("Purity Input Group"), 
                                             inline = TRUE,
                                             choices =  c('A', 'Ac', 'B' , 'Bc', 'C', 'Cc', 'D','ND', 'M', 'Fns', 'F', 'Z'
                                                          , 'Fc', 'I', 'W'),
                                             selected = c('A', 'Ac', 'B' , 'Bc', 'C', 'Cc', 'D')
                          ),
                          
                   ), 
                   fluidRow(
                     
                     h3("Select results to export"),
                     box(width = 6, 
                         splitLayout(
                           radioButtons("exportOptionButton", "Export Option",
                                        c('All' = "allCase", 
                                          'Correlations above threshold' = "thresholdCase",
                                           'Top N rows' = "topRowsCase",
                                           'Selected rows' = "selectRowsCase"
                                        )),
                           column(8, 
                
                                  uiOutput("radioInputUI"),
                           )
                         )
                     ),
                     column(6,
                            # downloadButton("CSVButton", label =  "CSV", width = "20%",
                            #              style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                            # downloadButton("ExcelButton", label =  "Excel", width = "20%",
                            #              style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                            downloadButton("CSVButton", label =  "CSV", width = "20%"),
                            # tags$head(tags$style(".butt{background-color:#337ab7;} .butt{color: #fff;} .butt{border-color: #2e6da4;}")),
                            downloadButton("ExcelButton", label =  "Excel", width = "20%"),
                            # tags$head(tags$style(".butt{background-color:#add8e6;} .butt{color: #337ab7;}")),
                            # br(),
                            rclipboardSetup(),
                            # br(),
                            uiOutput("clipBtn"),
                            # tags$head(tags$style(".butt{background-color:#337ab7;} .butt{color: #fff;} .butt{border-color: #2e6da4;}")),
                            # br(),
                            uiOutput("clipCarsnBtn"),
                     ),

                   ),
                   
                   mainPanel(
                     br(),
                     DTOutput('contents'),
                     br(),
                     plotlyOutput('plot',width = "250%", height = "550px")
                     # plotlyOutput('plot',width = "170%", height = "600px")
                     
                   ),
                 ),
                 )
      ),
 
)


# Define server logic to read selected file ----
server <- function(input, output, session) {
    # reactivate shiny selectinput column
    # https://shiny.rstudio.com/reference/shiny/1.2.0/updateSelectInput.html
  v <- reactiveValues(data = NULL)
  # event reactive
  #corrThresholdInput
  # next line part code ref: https://stackoverflow.com/questions/27197617/filter-data-frame-by-character-column-name-in-dplyr
  ## for the selectRowsCase, chech 
  ## https://stackoverflow.com/questions/52931732/download-selected-rows-in-dt
  ## basically (tableName)_rows_selected
    datasetInput <- reactive({
      switch(input$exportOptionButton, 
             'thresholdCase' = filter(v$data, !!as.symbol(input$corrTypeInput) >= input$corrThresholdInput),
             'topRowsCase' =  head(v$data, input$topNRows), 
             'selectRowsCase' = v$data[input$contents_rows_selected,], 
             'allCase' =  v$data, 
      )
    })
    
    output$CSVButton <- downloadHandler(

      filename = function() {paste('test', ".csv", sep = "")},

      content = function(file) {
        # sep <- switch(input$filetype, "csv" = ",", "tsv" = "\t")
        # Write to a file specified by the 'file' argument
        sep <- ','
        # sep <- ''
        write.table(datasetInput(), file, sep = sep,
                    row.names = FALSE)
      }
    )
    
    output$ExcelButton <- downloadHandler(
      ## there is dataframe issue, the xlsx is different from csv
      ## https://community.rstudio.com/t/how-to-export-r-results-to-excel/20926/2
      filename = function() {paste('test', ".xlsx", sep = "")},
      # content = function(file) {write_xlsx(mtcars, path = file)}
      content = function(file) {write_xlsx(as.data.frame(datasetInput()), path = file)}
    )
    # Add clipboard buttons
    output$clipBtn <- renderUI({
      # if (is.null(v$data))
      #   return()
      result = paste((sapply(datasetInput(), as.character)), sep = " ", collapse = ' ')
      rclipButton("clipBtn", 
                  "clip Button", 
                  clipText =  result,
                  # clipText =  datasetInput(),
                  width = "20%",
                  icon("clipboard"))

    })
    # Add clipboard buttons
    output$clipCarsnBtn <- renderUI({
      # if (is.null(v$data)) {
      if (is.null(input$topNRows)) 
        return()
      result = paste(head(v$data$casrn,input$topNRows), sep = " ", collapse = ' ')
      rclipButton("clipCarsnBtn",
                  "carsn rclipButton",
                  # clipText =  "Bisphenol",
                  clipText = result,
                  width = "20%",
                  icon("clipboard"))
    })
    
    observeEvent(input$startButton, {
    nValue = input$nValueInput
    # this 2 lines: split the tox21Idinput String by ||, then get the last
    #  list element (id) as base_id. It is the input of query 
    Split = strsplit(input$tox21IdInput, "[|| ]")
    base_id = Split[[1]][length(Split[[1]])]
    topNumber = input$topNumberInput
    corrType = input$corrTypeInput
    output$contents <- renderDT({
        
        tryCatch(
            {
                ## switch case option, expecially for tanimoto case, tanimoto does not require N value.
                ## https://www.tutorialgateway.org/r-switch-statement/
                ## https://www.guru99.com/r-if-else-elif-statement.html
              withProgress(message = "Querying data",value = 0.5, 
                           
                if (corrType == "tanimoto" ) {

                    corrNValueType = corrType
                    psqlcmd <- paste('select * from vw_tox21_log_pearson
                            where (base_chemical_id = ? or corr_chemical_id = ?) 
                            and ', corrType,' is not null
                            order by ', corrType,' desc, base_chemical_id asc, corr_chemical_id 
                            asc limit (?)')
                    top_corr <- dbSendQuery(db, psqlcmd)
                    dbBind(top_corr, list(base_id, base_id , topNumber))
                    df_result <- dbFetch(top_corr)
                    dbClearResult(top_corr)
                } else {

                    corrType_2 = paste(corrType, '_log_value',sep = "")
                    corrNValueType = paste(corrType, '_n',sep = "")
                    psqlcmd <- paste('select * from vw_tox21_log_pearson
                            where (base_chemical_id = ? or corr_chemical_id = ?) 
                            and (', corrNValueType,' >= ?)
                            and ', corrType_2,' is not null
                            and tanimoto is not null
                            order by ', corrType_2,' desc, base_chemical_id asc, corr_chemical_id 
                            asc limit (?)')
                    top_corr <- dbSendQuery(db, psqlcmd)
                    dbBind(top_corr, list(base_id, base_id , nValue,  topNumber))
                    df_result <- dbFetch(top_corr)
                    dbClearResult(top_corr)
                }
            )
                # z1 <<- df_result
              
                ### This part is for swap element if base_id == corr_chemical_id.
                ##  then swap between corr and base.
                for(i in 1:dim(df_result)[1]) {
                    if (df_result[i, 'corr_chemical_id'] == base_id)
                    {
                        df_result[i, c("base_chemical_id", "corr_chemical_id",
                                  "base_tox21_id", "corr_tox21_id",
                                  "base_chemicalname", "corr_chemicalname",
                                  "base_casrn", "corr_casrn"
                        )] <-
                            df_result[i, c("corr_chemical_id", "base_chemical_id",
                                      "corr_tox21_id", "base_tox21_id",
                                      "corr_chemicalname", "base_chemicalname",
                                      "corr_casrn", "base_casrn"
                            )]
                    }
                }

                df_result <- df_result %>% 
                  rename(
                    chemical_id = corr_chemical_id,
                    tox21_id = corr_tox21_id,
                    chemicalname = corr_chemicalname, 
                    casrn = corr_casrn,
                    wauc_correlation = wauc_log_value,
                    ac50_correlation = ac50_log_value,
                    pod_correlation = pod_log_value,
                    acb_correlation = acb_log_value,
                    acc_correlation = acc_log_value,     
                  )  %>% 
                  select(chemicalname, chemical_id, tox21_id, 
                         wauc_correlation, ac50_correlation,
                         pod_correlation,acb_correlation, 
                         acc_correlation, tanimoto, 
                         base_purity_t0, base_purity_t4, corr_purity_t0, corr_purity_t4) %>%
        
                    ## save data 3 digits limit after decimals.
                  mutate_if(is.numeric, round, digits = 3) 
                    ## rename column names

                ## TANIMOTO ave colums.
                # df_result$mean_pod_tanimoto <- rowMeans(df_result[c('pod_log_value','tanimoto')], na.rm=FALSE )
            }
            )
            # )
            error = function(e) {
                # return a safeError if a parsing error occurs
                stop(safeError(e))
            }
        v$data <- df_result
        # z3 <<- df_result
        # updateRadioButtons(session,"btn",choices  = c("Choice 1","Choice s"),selected = character(0))
        return(df_result)
    }
    )

    output$plot <- renderPlotly({
    #
      # m1 <- t(v$data)[c("corr_chemicalname","wauc_log_value", "ac50_log_value", "pod_log_value",
      #                  "acb_log_value", "acc_log_value", "tanimoto"),]
      purityList = vector(mode="list", length=15)
      names(purityList) = c('ND', 'A', 'M', 'D', 'Fns', 'F', 'Z', 'Ac'
                     , 'Fc', 'B', 'C', 'I', 'Cc', 'Bc', 'W')
      purityList[['A']] <- 1
      purityList[['Ac']] <- 1
      purityList[['B']] <- 0.9
      purityList[['Bc']] <- 0.9
      purityList[['C']] <- 0.75
      purityList[['Cc']] <- 0.75
      purityList[['D']] <- 0.5
      purityList[['ND']] <- 0.1
      purityList[['M']] <- 0.1
      purityList[['Fns']] <- 0
      purityList[['F']] <- 0.1
      purityList[['Z']] <- 0.1
      purityList[['Fc']] <- 0.1
      purityList[['I']] <- 0.1
      purityList[['W']] <- 0.1

      # purityList[['A']] <- 100
      # purityList[['Ac']] <- 100
      # purityList[['B']] <- 90
      # purityList[['Bc']] <- 90
      # purityList[['C']] <- 75
      # purityList[['Cc']] <- 75
      # purityList[['D']] <- 50
      # purityList[['ND']] <- 10
      # purityList[['M']] <- 10
      # purityList[['Fns']] <- 0
      # purityList[['F']] <- 10
      # purityList[['Z']] <- 10
      # purityList[['Fc']] <- 10
      # purityList[['I']] <- 10
      # purityList[['W']] <- 10
      
      m1 <- t(v$data %>%  select(chemicalname, wauc_correlation, ac50_correlation,
                               pod_correlation, acb_correlation, acc_correlation, tanimoto))
      p1 <- plot_ly(
        x = m1["chemicalname",],
        y = c("tanimoto"),
        z = as.matrix(t(m1["tanimoto",])),
        type = "heatmap",
        # height = "100px",
        colorbar = list(
          title = "tanimoto",
          x = -0.18,
          y = 0.5,
          len = 1
        )
      )
      p2 <- plot_ly(
        x = m1["chemicalname",],
        y = c("wauc", "ac50", "pod",
              "acb", "acc"),

        z =  m1[c("wauc_correlation", "ac50_correlation", "pod_correlation",
                 "acb_correlation", "acc_correlation"),],
        type = "heatmap",
        colorbar=list(
          title = "correlation",
          x = -0.12,
          y = 0.5,
          len = 1
        )
      )
      m2 <- t(v$data %>%  select(chemicalname, base_purity_t0, 
                                base_purity_t4, corr_purity_t0, corr_purity_t4))  
      
      purityCheck = input$purityCheckInput
      for (val in purityCheck) {
        m2[m2 == val] <- purityList[[val]]
      }
      # purityList <<- purityList
      # m2 <<- m2
      # palette <- colorRampPalette(c("darkblue", "blue", "lightblue1",
      #                               "green","yellow", "red", "darkred"))
      # set.seed(9876) 
      # hmdata <- matrix(data = sample(x = 1:10^6, size = 100*100), nrow = 100, ncol = 100)
      # p3 <- plot_ly(z = hmdata, colors = palette(50), type = "heatmap")
      
      p3 <- plot_ly(
        x = m2["chemicalname",],
        y = c("base_t0", "base_t4", "corr_t0",
              "corr_t4"),
        z =  m2[c("base_purity_t0", "base_purity_t4", "corr_purity_t0",
                  "corr_purity_t4"),],
        colors = palette(50),
        type = "heatmap",
        colorbar = list(
          title = "purity",
          x = -0.06,
          y = 0.5,
          len = 1,
          tickvals = c(1, 0.9, 0.75,0.50, 0.10),
          ticktext = c("A", "B","C","ND","W")
        )
      )

      subplot(
        p1,
        p2,
        p3,
        nrows = 3,
        heights = c(0.2, 0.5, 0.3),
        shareX = TRUE
      )
    })

    })

    observeEvent(input$exportOptionButton, {
      output$radioInputUI <- renderUI({
        if (is.null(input$exportOptionButton))
          return()
        switch(input$exportOptionButton, 
                'thresholdCase' = numericInput("corrThresholdInput",
                                                   label = "Correlations above threshold",
                                                   value = 0,
                                                   width = "60%"), 
                'topRowsCase' =  numericInput("topNRows",
                                                       label = "Top N rows",
                                                       value = 0,
                                                       width = "60%")  
                )
      })
    })
}

# Create Shiny app ----
shinyApp(ui, server)