# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr")

# Überprüfen und installieren (falls notwendig)
for (pkg in required_packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    install.packages(pkg)
  }
  library(pkg, character.only = TRUE)
}

# Variablen
path0 <- file.path(getwd(), "Finaler_datensatz_Gruppe_14.csv")
Fahrzeug_Daten <- read_delim(path0, ";", col_names = TRUE)

# Shiny app
ui <- fluidPage(
  titlePanel("OEM1 Logistik- und Materialflussanalyse"),
  #Auswahl ob alle Fahrzeugtypen oder einzelne Fahrzeugtypen bei der Analyse berücksichtigt werden
  div(
    style = "display: inline-block; margin-right: 10px;",
    checkboxInput("select_all_Fahrzeuge", "Alle Fahrzeuge", value = FALSE),
  ),
  div(
    style = "display: inline-block;",
    checkboxInput("Einzelnes_Fahrzeug", "Fahrzeug-ID Suche", value = FALSE),
  ),
    # Eingabefeld für Fahrzeug-ID, wenn "Einzelnes Fahrzeug" ausgewählt ist
    conditionalPanel(
      condition = "input.Einzelnes_Fahrzeug == true",
      textInput("id", "Fahrzeug-ID", value = "", width = NULL, placeholder = "Fahrzeug_ID z.B.: 21-2-21-1434"),
    ),
    conditionalPanel(
      condition = "input.Einzelnes_Fahrzeug == false",
      checkboxGroupInput("typ", 
                     "Wähle Fahrzeugtypen", 
                     choices = unique(Fahrzeug_Daten$Typ),
                     selected = character(0)),
    ),
    #Auswahl des Materialstroms (längster, kürzester oder Median)
    checkboxGroupInput("stat", 
                     "Anzeige der statistischen Materialströme", 
                     choices = c("Längster Materialstrom", 
                                 "Kürzester Materialstrom", 
                                 "Median Materialstrom"),
                     selected = "Längster Materialstrom"),
    checkboxInput("select_all_Material", "Alle Materialströme", value = FALSE),
)

server <- function(input,
                   output,
                   session){
  #funktion der alle auswählen möglichkeit
  observeEvent(input$select_all_Fahrzeuge, {
    # Wenn "Alle Fahrzeuge auswählen" aktiviert ist, alle Optionen aktivieren
      updateCheckboxGroupInput(session, "typ", 
                               selected = if (input$select_all_Fahrzeuge) unique(Fahrzeug_Daten$Typ) else character(0))
      if (input$Einzelnes_Fahrzeug & input$select_all_Fahrzeuge) {
        updateCheckboxInput(session, "Einzelnes_Fahrzeug", value = FALSE)
      }
  })
  # Einzelnes Fahrzeug suchen
  observeEvent(input$Einzelnes_Fahrzeug,
      if (input$select_all_Fahrzeuge & input$Einzelnes_Fahrzeug) {
        updateCheckboxInput(session, "select_all", value = FALSE)     
      }
  )
  # Materialstrom Checkbox Logik
  observeEvent(input$select_all_Material, {
    updateCheckboxGroupInput(session, "stat",
                             selected = if (input$select_all_Material) c("Längster Materialstrom", "Kürzester Materialstrom", "Median Materialstrom")
                             else character(0))
  })
}

shinyApp(ui = ui, server = server)