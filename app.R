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
# library(xlsx)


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
                                         tbl[c("casn")]$casn,
                                         tbl[c("id")]$id,
                                         sep = " || "
)
)

exportThresholdCase <- function(x) {
  # Function code here
  # ...
}

exportTopRowsCase <- function(x) {
  # Function code here
  # ...
}

exportSelectRowsCase <- function(x) {
  # Function code here
  # ...
}
exportAllCase <- function(x) {
  # Function code here
  # ...
}

ui <- fluidPage(
    
    # App title ----
    titlePanel("CB"),
    # # Sidebar layout with input and output definitions ----
      tabsetPanel(
        tabPanel("About", 
                 h1("Corroleation Browser Introduction"),
                 h4("This is first demo of correlation browser from Zicong.
                        Correlation Browser is a database demo website application built by R, 
                    Shiny. User can select chemical name and dataset from the UI, 
                    and UI queries data from database by postgres, 
                    then renders table and showes in UI as a tableset."),
                 h4("The Gitlab link"),
                 a("https://gitlab.niehs.nih.gov/bsb/correlation_browser"),
                 br(),
                 h4("The application web link"),
                 a("https://sandbox-staging.ntp.niehs.nih.gov/rsconnect/connect/#/apps/16/access"),
                 ),
        tabPanel("Main Page", 
                 fluidPage(
                   column(6,
                          h1("Configure results to retrieve"),
                          selectizeInput("tox21IdInput",
                                         label = "Tox21.ID || Chemical.ID.GSID || Chemical.Name || CASN || id", 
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
                          
                          # updateSelectInput(session, inputId, label = NULL, choices = NULL,
                          #                   selected = NULL)
                          # br(),
                          actionButton("startButton", label =  "Start", width = "40%",
                                       style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                          
                   ), 
                   # box(
                   #   title = "Select results to export",
                   fluidRow(
                     
                     h1("Select results to export"),
                     box(width = 6, 
                         splitLayout(
                           radioButtons("exportOptionButton", "Export Option",
                                        c( 'Correlations above threshold' = "thresholdCase",
                                           'Top N rows' = "topRowsCase",
                                           'Selected rows' = "selectRowsCase",
                                           'All' = "allCase"
                                        )),
                           column(8, 
                
                                  uiOutput("radioInputUI"),
                                  
                           )
                         )
                     ),
                     column(6,
                            downloadButton("CSVButton", label =  "CSV", width = "20%",
                                         style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                            downloadButton("ExcelButton", label =  "Excel", width = "20%",
                                         style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                            actionButton("ClipboardButton", label =  "Clipboard", width = "20%",
                                         style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                            rclipButton("clipbtn", label =  "Clipboard", 'zicong', icon("clipboard"))
                            
                            ),

                   ),
                   
                   mainPanel(
                     # br(),
                     DTOutput('contents'),
                   ),
                 ),
                 )
      ),
 
)


# Define server logic to read selected file ----
server <- function(input, output, session) {
    # reactivate shiny selectinput column
    # https://shiny.rstudio.com/reference/shiny/1.2.0/updateSelectInput.html
  

    datasetInput <- reactive({
      switch(input$exportOptionButton, 
             #corrThresholdInput
    
             # next line part code ref: https://stackoverflow.com/questions/27197617/filter-data-frame-by-character-column-name-in-dplyr
             'thresholdCase' = filter(df_export, !!as.symbol(input$corrTypeInput) >= input$corrThresholdInput),
             'topRowsCase' =  head(df_export, input$topNRows), 
             # 'topRowsCase' =  df_export %>% top_n(input$topNRows), 
             'selectRowsCase' = df_export$chemicalname, 
             'allCase' =  df_export, 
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
      
      # filename = 'test.xlsx',
      # content = function(file) {
      #   # sep <- switch(input$filetype, "csv" = ",", "tsv" = "\t")
      #   sep <- ','
      #   # Write to a file specified by the 'file' argument
      #   write_xlsx(datasetInput(), file, sep = sep,
      #               row.names = FALSE)
      # },
      
    )

    observeEvent(input$startButton, {
    showNotification("Querying data")
    nValue = input$nValueInput
    # this 2 lines: split the tox21Idinput String by ||, then get the last
    #  list element (id) as base_id. It is the input of query 
    Split = strsplit(input$tox21IdInput, "[|| ]")
    base_id = Split[[1]][length(Split[[1]])]
    topNumber = input$topNumberInput
    # print(base_id)
    # print(corrNValueType)
    # print(corrType)
    # print(nValue)
    # print(topNumber)
    print ('input$corrTypeInput')
    print (input$corrTypeInput)
    print ('input$topNRows')
    print (input$corrThresholdInput)
    output$contents <- renderDT({
        tryCatch(
            {
                ## switch case option, expecially for tanimoto case, tanimoto does not require N value.
                ## https://www.tutorialgateway.org/r-switch-statement/
                ## https://www.guru99.com/r-if-else-elif-statement.html
                if (input$corrTypeInput == "tanimoto" ) {

                  corrType = input$corrTypeInput
                    corrNValueType = input$corrTypeInput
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

                    corrType = paste(input$corrTypeInput, '_log_value',sep = "")
                    corrNValueType = paste(input$corrTypeInput, '_n',sep = "")
                    psqlcmd <- paste('select * from vw_tox21_log_pearson
                            where (base_chemical_id = ? or corr_chemical_id = ?) 
                            and (', corrNValueType,' >= ?)
                            and ', corrType,' is not null
                            and tanimoto is not null
                            order by ', corrType,' desc, base_chemical_id asc, corr_chemical_id 
                            asc limit (?)')
                    top_corr <- dbSendQuery(db, psqlcmd)
                    dbBind(top_corr, list(base_id, base_id , nValue,  topNumber))
                    df_result <- dbFetch(top_corr)
                    dbClearResult(top_corr)
                }
               # print(psqlcmd)
                # updateActionButton(session, "startButton", "Start")
              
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
                # df_result2 <<- df_result
                ## drops the select columns 
                drops <- c("base_chemical_id","base_tox21_id","base_chemicalname","base_casrn")
                # df_result <- df_result[ , !(names(df_result) %in% drops)]
                    ## first drop those columns with those column names
                df_result <- df_result[ , !(names(df_result) %in% drops)] %>% 
                    ## save data 3 digits limit after decimals.
                    mutate_if(is.numeric, round, digits = 3) %>% 
                    ## rename column names
                    rename(
                        chemical_id = corr_chemical_id,
                        tox21_id = corr_tox21_id,
                        chemicalname = corr_chemicalname, 
                        casrn = corr_casrn,
                        wauc = wauc_log_value,
                        ac50 = ac50_log_value,
                        pod = pod_log_value,
                        acb = acb_log_value,
                        acc = acc_log_value,     
                    )
                ## TANIMOTO ave colums.
                # df_result$mean_pod_tanimoto <- rowMeans(df_result[c('pod_log_value','tanimoto')], na.rm=FALSE )
                # df_result$mean_wauc_tanimoto <- rowMeans(df_result[c("wauc_log_value",'tanimoto')], na.rm=FALSE )
                # df_result$mean_acc_tanimoto <- rowMeans(df_result[c("acc_log_value",'tanimoto')], na.rm=FALSE )
                # df_result$mean_ac50_tanimoto <- rowMeans(df_result[c("ac50_log_value",'tanimoto')], na.rm=FALSE )
                # df_result$mean_acb_tanimoto <- rowMeans(df_result[c("acb_log_value",'tanimoto')], na.rm=FALSE )
                # 
                # add columns. two ways. 
                # df_result$newColumn1 <- (df_result$pod_log_value + df_result$wauc_log_value)/2
                # df_result$newColumn3 <- rowMeans(df_result[c("pod_log_value",'wauc_log_value')], na.rm=FALSE )
                
            },
            error = function(e) {
                # return a safeError if a parsing error occurs
                stop(safeError(e))
              }
        )
        df_export <<- df_result
        return(df_result)
        # return(datatable(df_result,
        #                  extensions = 'Buttons',
        #                  options = list(
        #                     dom = 'Bliftsp',
        #                     buttons =
        #                             list('copy',
        #                             list(
        #                                  extend = 'collection',
        #                                  buttons = c('csv', 'excel', 'pdf'),
        #                                  text = 'Download'
        #                             )
        #                         )
        #          )
        #        ))
    }
    )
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
    
    observeEvent(input$ClipboardButton,  {
      # print ('hello zw')
      # datasetInput <- reactive({
      #   switch(input$exportOptionButton,
      #          'thresholdCase' = df_export$chemical_id[1],
      #          'topRowsCase' =  df_export$tox21_id[1],
      #          'selectRowsCase' = df_export$chemicalname[1],
      #          'allCase' =  df_export$casrn[1],
      #   )
      # })
      try(
        # datasetInput()
        clipr::write_clip(paste (head(df_export$casrn,10),10, sep = " ", collapse = NULL))
      )      
      })
}

# Create Shiny app ----
shinyApp(ui, server)