library(shiny)
library(readxl)
library(DT)
library(sparklyr)
library(odbc)
library(DBI)
library(dbplyr)
library(pool)
library(dplyr)

# 
# Define UI for data upload app ----
## use dbconecnt

tryCatch(
onStop(function() {
    dbDisconnect(db)
})
)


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
df=data.frame(expand.grid(col1=LETTERS[1:4],col2=c('LOW','MEDIUM','HIGH')))

ui <- fluidPage(
    
    # App title ----
    titlePanel("CB"),
    
    # # Sidebar layout with input and output definitions ----
    fluidPage(
        column(8,
               selectizeInput("tox21IdInput",
                              label = "Tox21.ID || Chemical.ID.GSID || Chemical.Name || CASN || id", 
                              choices =  c('', choicesListTox21Id), 
                              selected = NULL, 
                              width = "60%"),
               selectizeInput("corrTypeInput",
                              label = "pod, wauc, ac50, acb, acc, tanimoto",
                              choices =  c('', 'pod_log_value', 'wauc_log_value', 'ac50_log_value', 'acb_log_value', 'acc_log_value', 'tanimoto'),
                              selected = NULL,
                              width = "30%"),
               
               selectizeInput("nValueInput",
                              label = "correlation N Value",
                              choices =  c('', '0', '1', '2', '5', '10','25', '50', '100', '150', '200'),
                              selected = NULL,
                              width = "30%"),
               
               selectizeInput("topNumberInput",
                              label = "Number of row",
                              choices =  c('', 10, 25, 50, 100, 500, 1000),
                              selected = 100,
                              width = "30%"),
               # updateSelectInput(session, inputId, label = NULL, choices = NULL,
               #                   selected = NULL)
               # br(),
               actionButton("startButton", "Start", width = "30%",
                            style="color: #fff; background-color: #337ab7; border-color: #2e6da4"),

        ), 
        # column(1,
        # ),
        mainPanel(
            br(),
            DTOutput('contents'),
        ),
    ),
)


# Define server logic to read selected file ----
server <- function(input, output, session) {
    # reactivate shiny selectinput column
    # https://shiny.rstudio.com/reference/shiny/1.2.0/updateSelectInput.html
    observe({
        x <- input$corrTypeInput
        # Can use character(0) to remove all choices
        if (is.null(x))
            x <- character(0)
        ##   pod_log_value', 'wauc_log_value', 'ac50_log_value', 'acb_log_value', 'acc_log_value', 'tanimoto'
        if (x == 'pod_log_value'){
            updateSelectInput(session, "nValueInput",
                              label = "pod N Value",
                              choices = c('', '0', '1', '2','3','5'),
                              selected = NULL
            )
        } else if (x == 'wauc_log_value'){
            updateSelectInput(session, "nValueInput",
                              label = "wauc N Value",
                              choices = c('', '100', '150','200'),
                              selected = NULL
            )  
        } else if (x == 'ac50_log_value'){
            updateSelectInput(session, "nValueInput",
                              label = "ac50 N Value",
                              choices = c('', '1', '2','3','5'),
                              selected = NULL
            )  
        } else if (x == 'acb_log_value'){
            updateSelectInput(session, "nValueInput",
                              label = "acb N Value",
                              choices = c('', '1', '2','3','5'),
                              selected = NULL
            )  
        } else if (x == 'acc_log_value'){
            updateSelectInput(session, "nValueInput",
                              label = "acc N Value",
                              choices = c('', '1', '2','3','5'),
                              selected = NULL
            )  
        } else if (x == 'tanimoto'){
            updateSelectInput(session, "nValueInput",
                              label = "Not exist",
                              choices = c('0'),
                              selected = NULL
            )  
        } 
        else {
            # print ('NULL') 
        }
        # Can also set the label and select items
    })
    observeEvent(input$startButton, {
    corrType = input$corrTypeInput
    corrNValueType = gsub('log_value', 'n', corrType)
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
    output$contents <- renderDT({
        # req(input$tox21IdInput)
        # req(input$corrTypeInput)
        # req(input$nValueInput)
        # req(input$topNumberInput)
        # req(input$startButton)
        tryCatch(
            {
                ## switch case option, expecially for tanimoto case, tanimoto does not require N value.
                ## https://www.tutorialgateway.org/r-switch-statement/
                ## https://www.guru99.com/r-if-else-elif-statement.html
                if (corrType == "tanimoto" ) {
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
                    psqlcmd <- paste('select * from vw_tox21_log_pearson
                            where (base_chemical_id = ? or corr_chemical_id = ?) 
                            and (', corrNValueType,' >= ?)
                            and ', corrType,' is not null
                            order by ', corrType,' desc, base_chemical_id asc, corr_chemical_id 
                            asc limit (?)')
                    top_corr <- dbSendQuery(db, psqlcmd)
                    dbBind(top_corr, list(base_id, base_id , nValue,  topNumber))
                    df_result <- dbFetch(top_corr)
                    dbClearResult(top_corr)
                }
                ### This part is for swap element if base_id == corr_chemical_id.
                ##  then swap between corr and base.
                for(ii in 1:dim(df_result)[1]) {
                    if (df_result[ii, 'corr_chemical_id'] == base_id)
                    {
                        df_result[ii, c("base_chemical_id", "corr_chemical_id",
                                  "base_tox21_id", "corr_tox21_id",
                                  "base_chemicalname", "corr_chemicalname",
                                  "base_casrn", "corr_casrn"
                        )] <-
                            df_result[ii, c("corr_chemical_id", "base_chemical_id",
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
                        casrn = corr_casrn
                    )
            },
            error = function(e) {
                # return a safeError if a parsing error occurs
                stop(safeError(e))
                # stop(paste('no result ', safeError(e)))
                # stop('no result')
                
            }
        )
        # return(df_result)
        return(datatable(df_result, 
                         extensions = 'Buttons', 
                         options = list(
                            language = list(lengthMenu = ' _MENU_  rows in one page.'),
                            # list(c(5,  -1), c("First 5 rows", "All"))
                            dom = 'Bliftsp',
                            buttons = 
                                    list('copy', 
                                    list(
                                         extend = 'collection',
                                         buttons = c('csv', 'excel', 'pdf'),
                                         text = 'Download'
                                    ),
                                    list(
                                        extend = "copy",
                                        header = FALSE,
                                        title = '',
                                        text = 'CopyCasrn',
                                        exportOptions = list(stripHtml = FALSE,
                                                             columns = c(4)
                                                             )
                                    )
                                )
                 )
               ))
    }
    )
    })
}

# Create Shiny app ----
shinyApp(ui, server)