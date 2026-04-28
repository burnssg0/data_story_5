
setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
library(shiny)
library(lubridate)
library(DT)
library(shinyWidgets)

# Function for saving data to a CSV file
log_line <- function(newdata, filename = 'app_data.csv'){
  (dt <- Sys.time() %>% round %>% as.character)
  (newline <- c(dt, newdata) %>% paste(collapse=',') %>% paste0('\n'))
  cat(newline, file=filename, append=TRUE)
  print('Data stored!')
}

bar <- c(1:5)

################################################################################
################################################################################
ui <- fluidPage(
  titlePanel(h4("Data entry app")),
  tabsetPanel(
    tabPanel(h4('Farmer Info'),
             fluidRow(
               column(3, textInput('farm',
                                   label = "Farmer Name",
                                   width = '95%')),
               column(3, radioButtons('type',
                                      label = "Farm Type",
                                      choices = c('Commodity', "Market"),
                                      inline = TRUE,
                                      width = '95%')),
               column(3, radioButtons('heritage', 
                                      label = 'Heritage? (y/n)', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = TRUE, 
                                      width = '95%')),
               
               column(3, radioButtons('gens', 
                                      label = 'Multiple Generations? (y/n)', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = TRUE, 
                                      width = '95%'))),
             fluidRow(
               column(2, textInput('state', 
                                   label = "State Born In",
                                   width = '95%')), 
               column(3, textInput('city', 
                                   label = "City Born In",
                                   width = '95%'))),
             fluidRow(
               column(1, textInput('time', 
                                   label = "Time in County",
                                   width = '95%')),
               column(1, textInput('timec', 
                                   label = "Time in Current",
                                   width = '95%'))),
             fluidRow(
               column(1, textInput('age',
                                   label = "Age",
                                   width = '95%'))), 
             fluidRow(
               column(3, radioButtons('county',
                                      label = 'County', 
                                      choices = c('Franklin','Grundy'),
                                      inline = TRUE,
                                      width = "95%")))
             
             
    ),
    tabPanel(h4('Material Non-Monetary'),
             fluidRow(
               column(2, radioButtons('foodp', 
                                      label = 'Provide Food?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('foodm', 
                                      label = 'Manage Food?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
             column(4, textInput('notef', 
                                    label = 'notes',
                                    width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('soilp', 
                                      label = 'Provide Soil?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('soilm', 
                                      label = 'Manage Soil?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notes', 
                                   label = 'notes',
                                   width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('water_flowp', 
                                      label = 'Provide Water Flow?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('water_flowm', 
                                      label = 'Manage Water Flow?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notewf', 
                                   label = 'notes',
                                   width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('water_purp', 
                                      label = 'Provide Water Purification?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('water_purm', 
                                      label = 'Manage Water Purification?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notewp', 
                                   label = 'notes',
                                   width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('pollinationp', 
                                      label = 'Provide Pollination?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('pollinationm', 
                                      label = 'Manage Pollination?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notep', 
                                   label = 'notes',
                                   width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('pestp', 
                                      label = 'Provide Pest Controle?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('pestm', 
                                      label = 'Manage Pest Controle?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notepest', 
                                   label = 'notes',
                                   width = '95%'))),
             br(),
             br(),
             fluidRow(
               column(2, radioButtons('carbonp', 
                                      label = 'Provide Sequestration?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('carbonm', 
                                      label = 'Manage Carbon Sequestration?', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, textInput('notec', 
                                   label = 'notes',
                                   width = '95%')))),
    
    tabPanel(h4('Non-Material Non-Monetary'),
             fluidRow(
               column(4, sliderInput(inputId = 'Identity',
                                     label = 'Identity',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Spiritual',
                                     label = 'Spiritual',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Recreation',
                                     label = 'Recreation',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Aesthetic',
                                     label = 'Aesthetic',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Artistic',
                                     label = 'Artistic',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Educational',
                                     label = 'Educational',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1))),
             fluidRow(
               column(4, sliderInput(inputId = 'Bequest',
                                     label = 'Bequest',
                                     min = min(bar),
                                     max = max(bar),
                                     step = 1,
                                     value = 1)))),
    tabPanel(h4('Future'),
             fluidRow(
               column(4, radioButtons('Steward', 
                                      label = 'Steward', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(4, radioButtons('Inherit', 
                                      label = 'Expect Children to Inherit', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               column(2, radioButtons('farmland', 
                                      label = 'Hope to remain farmland', 
                                      choices = c('yes', 'no', 'ambiguous'), 
                                      inline = FALSE, 
                                      width = '95%')),
               br(),
               br(),
               br(),
               br(),
               br(),
               br(),
               column(8, actionButton('save',
                                      h2('Save!'),
                                      width='100%'))))
  )
)



################################################################################
################################################################################
server <- function(input, output) {
  
  # Save button ================================================================
  observeEvent(input$save, {
    newdata <- c(input$farm,
                 input$type,
                 input$county, 
                 input$city,
                 input$state, 
                 input$time, 
                 input$timec,
                 input$age,
                 input$heritage, 
                 input$gens, 
                 input$foodp, 
                 input$foodm, 
                 input$notef, 
                 input$soilp, 
                 input$soilm, 
                 input$notes, 
                 input$water_flowp, 
                 input$water_flowm, 
                 input$notewf, 
                 input$water_purp, 
                 input$water_purm, 
                 input$notewp, 
                 input$pollinationp, 
                 input$pollinationm, 
                 input$notep, 
                 input$pestp, 
                 input$pestm, 
                 input$notepest, 
                 input$carbonp, 
                 input$carbonm, 
                 input$notec, 
                 input$Identity,
                 input$Spiritual,
                 input$Recreation,
                 input$Aesthetic, 
                 input$Artistic, 
                 input$Educational, 
                 input$Bequest, 
                 input$Steward, 
                 input$Inherit,
                 input$farmland)
    log_line(newdata)
    showNotification("Save successful!")
  })
}

################################################################################
################################################################################

shinyApp(ui, server)
