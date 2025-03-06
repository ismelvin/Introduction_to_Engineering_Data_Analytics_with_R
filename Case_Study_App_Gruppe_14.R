# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

path0 <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path0, ";", col_names = TRUE)

# Shiny app
ui <- fluidPage(
  titlePanel("OEM1 Logistik- und Materialflussanalyse"),
  #Auswahl ob alle Fahrzeugtypen oder einzelne Fahrzeugtypen bei der Analyse berücksichtigt werden
  div(
    style = "display: inline-block; margin-right: 10px;",
    checkboxInput("select_all", "Alle auswählen", value = FALSE),
  ),
  div(
    style = "display: inline-block;",
    checkboxInput("Einzelnes_Fahrzeug", "Fahrzeug-ID Suche", value = FALSE),
  ),
  checkboxGroupInput("typ", 
                     "Wähle Fahrzeugtypen", 
                     choices = unique(Fahrzeug_Daten$Typ),
                     selected = character(0)),
  # Eingabefeld für Fahrzeug-ID, wenn "Einzelnes Fahrzeug" ausgewählt ist
  conditionalPanel(
    condition = "input.ebene == 'Einzelnes_Fahrzeug'",
    textInput("id", "Fahrzeug-ID", value = "1", width = NULL, placeholder = NULL),
  ),
  #Auswahl des Materialstroms (längster, kürzester oder Median)
  checkboxGroupInput("stat", 
                     "Anzeige der statistischen Materialströme", 
                     choices = c("Längster Materialstrom", 
                                 "Kürzester Materialstrom", 
                                 "Median Materialstrom"),
                     selected = "Längster Materialstrom"),
)

server <- function(input,
                   output,
                   session){
  #funktion der lle auswählen möglichkeit
  observeEvent(input$select_all, {
    # Wenn "Alle auswählen" aktiviert ist, alle Optionen aktivieren
    #if(input$select_all) {
      updateCheckboxGroupInput(session, "stat", 
                               selected = if (input$select_all) c("Längster Materialstrom", "Kürzester Materialstrom", "Median Materialstrom") else character(0))
      if (input$Einzelnes_Fahrzeug & input$select_all) {
        updateCheckboxInput(session, "Einzelnes_Fahrzeug", value = FALSE)
      }
    #} else {
      # Wenn nicht, keine Optionen auswählen
      #updateCheckboxGroupInput(session, "materialstrom", selected = character(0))
    #}
  })
  
  observeEvent(input$Einzelnes_Fahrzeug,
      if (input$select_all & input$Einzelnes_Fahrzeug) {
        updateCheckboxInput(session, "select_all", value = FALSE)     
      }
  )
}

shinyApp(ui = ui, server = server)