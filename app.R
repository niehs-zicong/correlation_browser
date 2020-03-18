library(shiny)
library(readxl)
library(DT)
library(sparklyr)
library(odbc)
library(DBI)
library(dbplyr)
library(pool)
# 
# onStop(function() {
#    poolClose(pool)
# })
onStop(function() {
    # dbClearResult(top_corr)
    dbDisconnect(db)
})


serverQueryList <- function() {
    db <- dbConnect(odbc(),
                    Driver = "PostgreSQL Driver",
                    # Driver = "/usr/local/Cellar/psqlodbc/12.01.0000/lib/psqlodbcw.so",
                    Server = "ehsntpld03",
                    Database = "enricher_correlation",
                    UID = "ntp_enricher",
                    PWD = "ntp_enricher",
                    Port = 5433)
    
    # dbListTables(con = db)
    tbl <- dbReadTable(con = db, "chemical_ids")
    choicesListTox21Id = as.character(tbl[c("tox21_id")]$tox21_id)
    ServerchoicesListTox21Id2 <- as.character(paste(tbl[c("tox21_id")]$tox21_id,
                                                    tbl[c("gsid")]$gsid,
                                                    tbl[c("chemical_name")]$chemical_name,
                                                    tbl[c("casn")]$casn,
                                                    sep = " // "
    )
    )
    dbDisconnect(db)
    
}
# serverQueryList()
# Define UI for data upload app ----

## use dbconecnt
db <- dbConnect(odbc(),
                Driver = "PostgreSQL Driver",
                # Driver = "/usr/local/Cellar/psqlodbc/12.01.0000/lib/psqlodbcw.so",
                # Server = "ehsntpld03",
                Server = "10.98.105.92",
                Database = "enricher_correlation",
                UID = "ntp_enricher",
                PWD = "ntp_enricher",
                Port = 5433)
# psqlcmd <- "select * from get_top_correlation(?, ?, ?)"
# top_corr <- dbSendQuery(db, psqlcmd)
# dbBind(top_corr, list("wauc", "Tox21_110003", 10))
# df_result <- dbFetch(top_corr)
tbl <- dbReadTable(con = db, "chemical_ids")
choicesListTox21Id <- as.character(paste(tbl[c("tox21_id")]$tox21_id,
                                         tbl[c("gsid")]$gsid,
                                         tbl[c("chemical_name")]$chemical_name, 
                                         tbl[c("casn")]$casn,
                                         sep = " || "
)
)

# pool allow you connect to multiple database.
# pool <- dbPool(odbc(),
#                Driver = "PostgreSQL Driver",
#                Server = "ehsntpld03",
#                Database = "enricher_correlation",
#                UID = "ntp_enricher",
#                PWD = "ntp_enricher",
#                Port = 5433)
# conn <- poolCheckout(pool)
# psqlcmd <- "select * from get_top_correlation(?, ?, ?)" 
# top_corr <- dbSendQuery(conn, psqlcmd)
# dbBind(top_corr, list("wauc", "Tox21_110003", 10))
# df_result <<- dbFetch(top_corr)
# # poolReturn(conn)
# tbl <- dbReadTable(con = pool, "chemical_ids")


ui <- fluidPage(
    
    # App title ----
    titlePanel("CB"),
    
    # # Sidebar layout with input and output definitions ----
    fluidPage(
        column(8,
               selectizeInput("tox21IdInput",
                              label = "Tox21.ID || Chemical.ID.GSID || Chemical.Name || CASN", 
                              choices =  c('', choicesListTox21Id), 
                              selected = NULL, 
                              width = "60%"),
               selectizeInput("corrTypeInput",
                              label = "'pod', 'wauc', 'ac50', 'tanimoto'",
                              choices =  c('', 'pod', 'wauc', 'ac50', 'tanimoto'),
                              selected = NULL,
                              width = "30%"),
               selectizeInput("topNumberInput",
                              label = "10, 25, 50, 100",
                              choices =  c('', 10, 25, 50, 100),
                              selected = NULL,
                              width = "30%"),
        ),      
        
        
        
        column(1, 
               checkboxInput("header", "Header", TRUE),
        ),
        column(1, 
               
               radioButtons("sep", "Separator",
                            choices = c(Comma = ",",
                                        Semicolon = ";",
                                        Tab = "\t"),
                            selected = ","),
        ),
        column(1, 
               
               radioButtons("quote", "Quote",
                            choices = c(None = "",
                                        "Double Quote" = '"',
                                        "Single Quote" = "'"),
                            selected = '"'),
        ),
        column(1, 
               radioButtons("disp", "Display rows",
                            choices = c(Head = "head",
                                        All = "all"),
                            selected = "all"),
        ),
        mainPanel(
            DTOutput('contents'),
        ),
    ),
)


# Define server logic to read selected file ----
server <- function(input, output, session) {
    ans <- c()
    
    queryColumnByTox21Id <- function(df, file, Tox21IdInput) {
        data <- t(df[which(df$Tox21.ID == Tox21IdInput),])
        # c2 <- t(b)
        colnames(data) <- basename(file)
        return(data)
    } 
    cbindData <- function(data1, data2) {
        
        ans = cbind(data1, data2)
        return(ans)
    }
    
    # output$contents <- renderTable({
    output$contents <- renderDT({
        req(input$tox21IdInput)
        req(input$corrTypeInput)
        req(input$topNumberInput)
        
        
        corrType = input$corrTypeInput
        base_tox21_id = (strsplit(input$tox21IdInput, "[ ||]")[[1]][1])
        topNumber = input$topNumberInput
        tryCatch(
            {
                psqlcmd <- "select * from get_top_correlation_zw(?, ?, ?)"
                top_corr <- dbSendQuery(db, psqlcmd)
                dbBind(top_corr, list(corrType , base_tox21_id, topNumber))
                df_result <<- dbFetch(top_corr)
                
            },
            error = function(e) {
                # return a safeError if a parsing error occurs
                stop(safeError(e))
            }
        )
        
        if(input$disp == "head") {
            return(head(df_result))
        }
        else {
            return(df_result)
        }
        
    }
    # ,rownames = TRUE
    )
    
    
}

# Create Shiny app ----
shinyApp(ui, server)