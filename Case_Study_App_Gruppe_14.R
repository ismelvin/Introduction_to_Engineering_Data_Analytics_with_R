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
  checkboxInput("select_all", "Alle auswählen", value = FALSE),
  checkboxGroupInput("typ", 
                     "Wähle Fahrzeugtypen", 
                     choices = unique(Fahrzeug_Daten$Typ),
                     selected = character(0)),
  # Eingabefeld für Fahrzeug-ID, wenn "Einzelnes Fahrzeug" ausgewählt ist
  conditionalPanel(
    condition = "input.ebene == 'Einzelnes Fahrzeug (Suchleiste)'",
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
  observe({
    # Wenn "Alle auswählen" aktiviert ist, alle Optionen aktivieren
    if(input$select_all) {
      updateCheckboxGroupInput(session, "materialstrom", 
                               selected = c("Maximal", "Minimal", "Median"))
    } else {
      # Wenn nicht, keine Optionen auswählen
      updateCheckboxGroupInput(session, "materialstrom", selected = character(0))
    }
  })
}

shinyApp(ui = ui, server = server)