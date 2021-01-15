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
library(janitor)
library(textshape)
library(glue)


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
# contoxcast <- dbConnect(RSQLite::SQLite(),
#                         "/Users/wangz35/Documents/NIEHS/Shiny/activity-correlation-data/output/one/toxcastData.db")
# 
contox21 <- dbConnect(RSQLite::SQLite(),
                      "/Users/wangz35/Documents/NIEHS/Shiny/activity-correlation-data/output/one/tox21Data.db")
# 

tbl <- dbReadTable(con = db, "chemical_ids")
# get postgres view named mvw_cb_dropdown.
mvw_cb_dropdown <- dbReadTable(con = db, "mvw_cb_dropdown")
mvw_cb_dropdown$choicesListTox21Id <- paste (mvw_cb_dropdown$tox21_id,
                                             mvw_cb_dropdown$gsid,
                                             mvw_cb_dropdown$chemical_name,
                                             mvw_cb_dropdown$casrn,
                                             mvw_cb_dropdown$id,
                                             mvw_cb_dropdown$purity_t0,
                                             mvw_cb_dropdown$purity_t4,
                                             sep = " || ")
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
      tabsetPanel(id = "inTabset",
        tabPanel(title = "About", value = "panel1", 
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

                
        tabPanel( title = "Main Page", value = "panel2", 
                 fluidPage(
                   column(6,
                          h3("Configure results to retrieve"),
                          selectizeInput("tox21IdInput",
                                         label = "Tox21.ID || Chemical.ID.GSID || Chemical.Name || CASRN || id || base_purity_t0 || base_purity_t4", 
                                         choices =  c('', mvw_cb_dropdown$choicesListTox21Id), 
                                         selected = NULL, 
                                         width = "60%"),
                          bsTooltip("tox21IdInput", "select the tox21 chemical or type in the chemical key word",
                                    "right"),
                          selectizeInput("corrTypeInput",
                                         label = "correlation element",
                                         choices =  c('', 'pod' = 'pod_log_value', 'wauc' = 'wauc_log_value', 'ac50' = 'ac50_log_value',
                                                      'acb' = 'acb_log_value', 'acc' = 'acc_log_value', 'tanimoto'),
                              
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
                                         selected = 10,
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

                          selectizeInput("numberValueInput",
                                         label = "Number of row",
                                         choices =  c('', 10, 25, 50, 100),
                                         selected = 10,
                                         width = "20%"),
                          # radioButtons("valueFlagInput", label = h3("Include 'NA' value"),
                          #              choices = list("YES" = TRUE, "NO" = FALSE), 
                          #              selected = TRUE),
                          checkboxInput("valueFlagInput", label = "Eliminate 'NA' value", value = FALSE),
                          
                          actionButton("startButton2", label =  "Start", width = "20%",
                                       style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),
                          
                          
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
                   ),
                 ),
                 ),
                tabPanel(title = "Underlying data value  biological fingerprints", value = "panel3", 
                         mainPanel(
                         DTOutput('contents2'),
                         br(),
                         
                         DTOutput('contents3'),
                         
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
  
  
  
   # print (input$corrTypeInput)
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
    #use match function to search the base_id. 
    # the input$tox21IdInput is user selection, should be equal to the mvw_cb_dropdown table $choicesListTox21Id element. 
    #  which return row number column name is "id"
    base_id <<- mvw_cb_dropdown[which(mvw_cb_dropdown$choicesListTox21Id == input$tox21IdInput, arr.ind=TRUE),"id"]
    base_chemical_name <<- mvw_cb_dropdown[which(mvw_cb_dropdown$choicesListTox21Id == input$tox21IdInput, arr.ind=TRUE),"chemical_name"]
    base_tox21_id <<- mvw_cb_dropdown[which(mvw_cb_dropdown$choicesListTox21Id == input$tox21IdInput, arr.ind=TRUE),"tox21_id"]
    
    # print ("input$tox21IdInput")
    # print (input$tox21IdInput)
    # print(base_id)
    topNumber = input$topNumberInput
    corrType = input$corrTypeInput
    # print (input$corrTypeInput)


    output$contents <- renderDT({
        
        tryCatch(
            {
                ## switch case option, expecially for tanimoto case, tanimoto does not require N value.
                ## https://www.tutorialgateway.org/r-switch-statement/
                ## https://www.guru99.com/r-if-else-elif-statement.html
              ## originall used , now we use mvw_tox21_log_pearson
              withProgress(message = "Querying data",value = 0.5, 
                           
                if (corrType == "tanimoto" ) {
                    
                    corrNValueType = corrType
                    psqlcmd <- paste('select * from mvw_tox21_log_pearson
                            where (base_chemical_id = ? or corr_chemical_id = ?) 
                            and ', corrType,' is not null
                            order by ', corrType,' desc, base_chemical_id asc, corr_chemical_id 
                            asc limit (?)')
                    top_corr <- dbSendQuery(db, psqlcmd)
                    dbBind(top_corr, list(base_id, base_id , topNumber))
                    df_result <- dbFetch(top_corr)
                    dbClearResult(top_corr)
                } else {
                    # tmp_corrType = corrType
                    # corrType = paste(tmp_corrType, '_log_value',sep = "")
                  
                    corrNValueType = gsub("_log_value", "_n", corrType)
                    # corrNValueType = paste(tmp_corrType, '_n',sep = "")
                    psqlcmd <- paste('select * from mvw_tox21_log_pearson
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
            )
                # z1 <<- df_result
              
                ### This part is for swap element if base_id == corr_chemical_id.
                ##  then swap between corr and base.
                ## as long as we have new data input, we should consider swap columns.
                for(i in 1:dim(df_result)[1]) {
                    if (df_result[i, 'corr_chemical_id'] == base_id)
                    {
                        df_result[i, c("base_chemical_id", "corr_chemical_id",
                                  "base_tox21_id", "corr_tox21_id",
                                  "base_chemicalname", "corr_chemicalname",
                                  "base_casrn", "corr_casrn",
                                  "base_purity_t0","corr_purity_t0",
                                  "base_purity_t4","corr_purity_t4"
                        )] <-
                            df_result[i, c("corr_chemical_id", "base_chemical_id",
                                      "corr_tox21_id", "base_tox21_id",
                                      "corr_chemicalname", "base_chemicalname",
                                      "corr_casrn", "base_casrn",
                                      "corr_purity_t0","base_purity_t0",
                                      "corr_purity_t4","base_purity_t4"
                            )]
                    }
                }
                z2 <<- df_result
                # base_tox21_id_2 <<- df_result[1, "base_tox21_id"]
                # corr_tox21_id <<- df_result[1:100, "corr_tox21_id"]
                df_result <- df_result %>% 
                  select(corr_chemicalname, corr_chemical_id, corr_tox21_id, corr_casrn, 
                         wauc_log_value, ac50_log_value,
                         pod_log_value,acb_log_value, 
                         acc_log_value, tanimoto, 
                         corr_purity_t0, corr_purity_t4) %>%
                    ## save data 3 digits limit after decimals.
                  mutate_if(is.numeric, round, digits = 3) 
                    ## rename column names
            }
            )
                 # z_contents <<- df_result
      
            # )
            error = function(e) {
                # return a safeError if a parsing error occurs
                stop(safeError(e))
            }
        v$data <- df_result
        # rename colume names based on select columns

        # updateRadioButtons(session,"btn",choices  = c("Choice 1","Choice s"),selected = character(0))
        z3 <<- df_result
        
        z_contents3 <<- df_result %>%  select(corr_chemicalname, corr_tox21_id, corrType)
        z4 <<- df_result
        colnames(df_result) = c("chemicalname", "chemical_id", "tox21_id", "casrn", 
                                "wauc_correlation", "ac50_correlation", "pod_correlation",
                                "acb_correlation", "acc_correlation", "tanimoto",
                                "corr_purity_t0", "corr_purity_t4")
        
        return(df_result)
    }
    )

    

    
    output$plot <- renderPlotly({
    #
      # m1 <- t(v$data)[c("corr_chemicalname","wauc_log_value", "ac50_log_value", "pod_log_value",
      #                  "acb_log_value", "acc_log_value", "tanimoto"),]
      purityList = vector(mode="list", length=15)
      gradeList = c('ND', 'M', 'I','Z','D',
                    'W', 'Fns','Fc', 'F',  
                    'Cc', 'C', 'Bc','B','Ac', 'A')
      names(purityList) = gradeList
      purityList[['A']] <- 15
      purityList[['Ac']] <- 14
      purityList[['B']] <- 13
      purityList[['Bc']] <- 12
      purityList[['C']] <- 11
      purityList[['Cc']] <- 10
      
      # red color 
      purityList[['F']] <- 9
      purityList[['Fns']] <- 8
      purityList[['Fc']] <- 7
      purityList[['W']] <- 6
      # orange color
      purityList[['D']] <- 5
      purityList[['Z']] <- 43
      # blue color
      purityList[['I']] <- 3
      purityList[['M']] <- 2
      # grey color
      purityList[['ND']] <- 1    
      
      
      # m1 <- t(v$data %>%  select(chemicalname, wauc_correlation, ac50_correlation,
      #                          pod_correlation, acb_correlation, acc_correlation, tanimoto))
      m1 <- t(v$data %>%  select(corr_chemicalname, wauc_log_value, ac50_log_value,
                                 pod_log_value, acb_log_value, acc_log_value, tanimoto))  
      # rename rows name
      rownames(m1) <- c("chemicalname", "wauc_correlation", "ac50_correlation", 
                        "pod_correlation", "acb_correlation", "acc_correlation", "tanimoto")
      # m1 <<- m1


      p1 <- plot_ly(
        x = m1["chemicalname",],
        y = c("tanimoto"),
        z = as.matrix(t(m1["tanimoto",])),
        type = "heatmap",
        xgap = 1, 
        ygap = 1,
        zmin = 0,
        zmax = 1,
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
        xgap = 1, 
        ygap = 1, 
        zmin = -1,
        zmax = 1,
        type = "heatmap",
        colorbar=list(
          title = "correlation",
          x = -0.12,
          y = 0.5,
          len = 1
        )
      )
      m2 <- t(v$data %>%  select(corr_chemicalname, 
                                corr_purity_t0, corr_purity_t4))  
      # rename signle row in Matrix
      rownames(m2) <- c("chemicalname", "corr_purity_t0", "corr_purity_t4")    
      purityCheck = input$purityCheckInput
      for (val in purityCheck) {
        m2[m2 == val] <- purityList[[val]]
      }
      
      ## there are 15 elements in colorScale. A, Ac, etc. 
      colorScale <- data.frame(z = c(0,1/15,1/15,3/15,3/15,5/15,5/15,9/15,9/15,1),
                               col = c("grey","grey",
                                     "blue","blue",
                                     "orange","orange",
                                     "red","red",
                                     "green","green"
                               ))
      
      colorScale$col <- as.character(colorScale$col)
      p3 <- plot_ly(
        x = m2["chemicalname",],
        y = c(
          "purity_t0",
          "purity_t4"),
        z =  m2[c(
          "corr_purity_t0",
          "corr_purity_t4"),],
        xgap = 1, 
        ygap = 1, 
        type = "heatmap",
        colorscale = colorScale,
        ## + - 0.5 for scale range fit into words.
        zmin = 1 - 0.5,
        zmax = 15 + 0.5,
        colorbar = list(
          title = "purity",
          x = -0.06,
          y = 0.5,
          len = 1,
          tickvals = c(1:15), 
          ticktext = gradeList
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
    
    observeEvent(input$startButton2,
     {
     updateTabsetPanel(session, "inTabset",
                       selected = "panel3"
     ) 
       
     output$contents2 <- renderDT(
          {
      tryCatch(
        {
          # base_chemical_id = input$underlying_chemical 
          # base_chemical_id = base_tox21_id
          corrType = input$corrTypeInput
          numberValue = input$numberValueInput
          valueFlag = input$valueFlagInput
          underlyingType = switch(input$corrTypeInput, "ac50_log_value" = "cc2_activate_signed", "pod_log_value" = "pod_signed", "wauc_log_value" = "wauc_original_log", 
                                  "acb_log_value" = "acb_log_nof","acc_log_value" = "acc_log")        
          if (valueFlag == TRUE ) {
            # 
            # psqlcmd <- paste("SELECT *
            #       FROM tbl
            #       WHERE value IS NOT 'NA'
            #       AND [Tox21.ID] = ?
            #       AND [value_type] = ?
            #       ORDER BY [value] DESC
            #       LIMIT ?
            #       ;")
            psqlcmd <- glue_sql( "SELECT * 
                                  FROM mvw_cb_underlying_values 
                                  WHERE tox21_id = {x*}
                                  LIMIT 10;",
                                  x = base_tox21_id, 
                                  .con = db)
          } else {
            
            # psqlcmd <- paste("SELECT *
            #         FROM tbl
            #         WHERE [Tox21.ID] = ?
            #         AND [value_type] = ?
            #         ORDER BY [value] DESC
            #         LIMIT ?
            #         ;")
            psqlcmd <- glue_sql( "SELECT * 
                                  FROM mvw_cb_underlying_values 
                                  WHERE tox21_id = {x*}
                                  LIMIT 10;",
                                  x = base_tox21_id, 
                                  .con = db)
            

          }
          df_result <<- dbGetQuery(db,psqlcmd)
          recording_list = df_result["assay",]
          df_result = t(df_result %>%  
                                  select(assay, underlyingType)) %>%  
                                  row_to_names(row_number = 1)  %>% 
                                  rownames(df_result) = base_chemical_name
          x <- matrix(c( base_tox21_id,1 ), nrow = 1, dimnames = list(c(), c("corr_tox21_id", "pod_signed")))
          
          df_result <- cbind(x,  df_result)
          # top_corr <- dbSendQuery(contox21, psqlcmd)
          # dbBind(top_corr, list(base_tox21_id, value_type, numberValue))
          # df_result <- dbFetch(top_corr)
          # z_contents1 <<- df_result
          # recording_list <<- z_contents1[,"recording"]
          # df_result = t(df_result[, c("recording","value")])
          # df_result <- df_result %>%
          #   row_to_names(row_number = 1)
          # rownames(df_result) <- base_chemical_name
          # x <- matrix(c( base_tox21_id,1 ), nrow = 1, dimnames = list(c(), c("corr_tox21_id", corrType)))
          # df_result <- cbind(x,  df_result)
          # z_contents4 <<- df_result
          # df_result = t(df_result[, c("recording","value")])  %>%
          #           row_to_names(row_number = 1)  %>%
          #           rownames(df_result) = base_chemical_name
          # 
          # rownames(first_row) <- z_contents2[1, "Tox21.ID"]
          
          ## TODO convert one long row into multiple rows, each row has 10 elements.
          # df_result <- matrix(df_result, ncol = 10, byrow = TRUE)
          
          ## rename column names
        }
      )
      # )
      error = function(e) {
        # return a safeError if a parsing error occurs
        stop(safeError(e))
      }
      return(df_result)
        }
        )
     output$contents3 <- renderDT({
       tryCatch(
         {
           # base_chemical_id = input$underlying_chemical
           # base_chemical_id = base_tox21_id
           # corrType = input$corrTypeInput
           numberValue = input$numberValueInput
           # for (val in 1:nrow(z_contents3))
           # {
           #   # print(z_contents3[val, c("tox21_id")])
           #   tox21_id = z_contents3[val, c("corr_tox21_id")]
           #   psqlcmd <- paste("SELECT *
           #        FROM tbl
           #        WHERE value IS NOT 'NA'
           #        AND [Tox21.ID] = ?
           #        AND [value_type] = ?
           #        ORDER BY [value] DESC
           #        LIMIT ?
           #        ;")
           #   top_corr <- dbSendQuery(contox21, psqlcmd)
           #   ## multiple query needed, corr_tox21_id should be from 1: end.
           #   # dbBind(top_corr, list(corr_tox21_id[1], value_type, numberValue))
           #   dbBind(top_corr, list(tox21_id, value_type, numberValue))
           #   df_result <- dbFetch(top_corr)
           #   b <- df_result[, c("recording")]
           #   c = cbind(c,b)
           # }
           # d = t(c)
           # df_result = cbind(z_contents3,d)
           psqlcmd <- glue_sql( "SELECT * 
                            FROM mvw_cb_underlying_values 
                            WHERE tox21_id in ({x*}) 
                            AND assay in ({y*}) 
                            ORDER BY tox21_id 
                            ;",
                            x = corr_tox21_id, y = recording_list, 
                            .con = db)
           a1 <<- dbGetQuery(db,psqlcmd)
           df_result <- a1
           
           # y_chemicalname <<- z_contents3[,'corr_tox21_id']
           # df_result <- column_to_rownames(df_result, 'corr_chemicalname')
           # z_contents5 <<- df_result
           # df_result = rbind(z_contents4,z_contents5)x
           # z_contents4 <<- df_result
         }
       )
       # )
       error = function(e) {
         # return a safeError if a parsing error occurs
         stop(safeError(e))
       }
       return(df_result)
     }
     )
        } 
        )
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