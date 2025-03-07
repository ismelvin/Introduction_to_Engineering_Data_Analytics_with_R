# Liste der benötigten Pakete
required_packages <- c("shiny", "leaflet", "readr","shinythemes")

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
  # Custom CSS für die Farben
  tags$style(HTML("
    body {
      background-color: LightSteelBlue;
      font-family: 'Arial', sans-serif;
    }
  ")),
  titlePanel(div(
    "OEM1 Logistik- und Materialflussanalyse",
    img(src = "Logo.png", height = "50px")
    )),
  shinythemes::themeSelector(),
  sidebarLayout(
    sidebarPanel(
      # Eingabefeld für Fahrzeug-ID
        textInput("id", "Fahrzeug-ID", value = "", width = NULL, placeholder = "Fahrzeug-ID z.B.: 21-2-21-1434"),
      #Auswahl ob alle Fahrzeugtypen oder einzelne Fahrzeugtypen bei der Analyse berücksichtigt werden
      checkboxGroupInput("typ", 
                         "Wähle Fahrzeugtypen", 
                         choices = unique(Fahrzeug_Daten$Typ),
                         selected = character(0)),
      checkboxInput("select_all", "Alle auswählen", value = FALSE),
      
      #Auswahl des Materialstroms (längster, kürzester oder Median)
      checkboxGroupInput("stat", 
                         "Anzeige der statistischen Materialströme", 
                         choices = c("Längster Materialstrom", 
                                     "Kürzester Materialstrom", 
                                     "Median Materialstrom"),
                         selected = "Längster Materialstrom"),
    ),
    mainPanel(
      # Erstelle eine einfache Karte mit einem Marker in Berlin
      leaflet() %>%
        addProviderTiles("OpenStreetMap") %>%
        addTiles() %>%  # Kartenhintergrund
        addMarkers(lng = 13.4050, lat = 52.5200, popup = "Berlin")  # Marker für Berlin
    )
  )
)

server <- function(input,
                   output,
                   session){
  #funktion der lle auswählen möglichkeit
  observe({
    # Wenn "Alle auswählen" aktiviert ist, alle Optionen aktivieren
    if(input$select_all) {
      updateCheckboxGroupInput(session, "typ", 
                               selected = unique(Fahrzeug_Daten$Typ))
    } else {
      # Wenn nicht, keine Optionen auswählen
      updateCheckboxGroupInput(session, "typ", selected = character(0))
    }
  })
}

shinyApp(ui = ui, server = server)