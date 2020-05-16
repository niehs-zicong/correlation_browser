library(shiny)
# 
#   ui <- fluidPage(
#     titlePanel('File download'),
#     sidebarLayout(
#       sidebarPanel(
#         selectInput("dataset", "Choose a dataset:",
#                     choices = c("Rock", "Pressure", "Cars")),
#         radioButtons("filetype", "File type:",
#                      choices = c("csv", "tsv")),
#         downloadButton('downloadData', 'Download')
#       ),
#       mainPanel(
#         tableOutput('table')
#       )
#     )
#   )
# 
#   server <- function(input, output) {
#     datasetInput <- reactive({
#       # Fetch the appropriate data object, depending on the value
#       # of input$dataset.
#       switch(input$dataset,
#              "Rock" = rock,
#              "Pressure" = pressure,
#              "Cars" = cars)
#     })
# 
#     output$table <- renderTable({
#       datasetInput()
#     })
# 
#     # downloadHandler() takes two arguments, both functions.
#     # The content function is passed a filename as an argument, and
#     #   it should write out data to that filename.
#     output$downloadData <- downloadHandler(
# 
#       # This function returns a string which tells the client
#       # browser what name to use when saving the file.
#       filename = 'test.csv',
# 
#       # This function should write data to a file given to it by
#       # the argument 'file'.
#       content = function(file) {
#         sep <- ','
# 
#         # Write to a file specified by the 'file' argument
#         write.table(datasetInput(), file, sep = sep,
#                     row.names = FALSE)
#       }
#     )
#   }
# 
#   shinyApp(ui, server)
# 

##########



# ## Not run
# ## Not run: 
# library(rclipboard)
# library(shiny)
# 
# ui <- bootstrapPage(
# 
#   rclipboardSetup(),
# 
#   # Add a text input
#   textInput("copytext", "Copy this:", "Zlika!"),
# 
#   # UI ouputs for the copy-to-clipboard buttons
#   uiOutput("clip"),
# 
#   # A text input for testing the clipboard content.
#   textInput("paste", "Paste here:")
# 
# )
# 
# # The server
# server <- function(input, output,session) {
# 
#   # Add clipboard buttons
#   output$clip <- renderUI({
#     rclipButton("clipbtn", "rclipButton Copy", input$copytext, icon("clipboard"))
#   })
# 
# }
# 
# shinyApp(ui = ui, server = server)

# ## End(Not run)


#############


## Only run examples in interactive R sessions
# if (interactive()) {
#   
#   ui <- fluidPage(
#     downloadLink("downloadData", "Download")
#   )
#   
#   server <- function(input, output) {
#     # Our dataset
#     data <- mtcars
#     
#     output$downloadData <- downloadHandler(
#       filename = function() {
#         paste("data-", Sys.Date(), ".csv", sep="")
#       },
#       content = function(file) {
#         write.csv(data, file)
#       }
#     )
#   }
#   
#   shinyApp(ui, server)
# }


##



library(writexl)
ui <- fluidPage(
  downloadButton("dl", "Download")
)
server <- function(input, output) {
  
  data_list <- reactive({
    list(
      sheet_data = mtcars,
      sheet_head = head(mtcars)
    )
  })
  
  output$dl <- downloadHandler(
    filename = function() {"ae.xlsx"},
    content = function(file) {write_xlsx(data_list(), path = file)}
  )
} 
  shinyApp(ui, server)
