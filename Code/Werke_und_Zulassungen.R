# Lädt Packete
library(readr)
library(tidyverse)

# Deklariere Pfade
path0 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015_Whole.csv")
path1 <- file.path(getwd(), "Data", "Zulassungen", "Zulassungen_alle_Fahrzeuge.csv")
path2 <- file.path(getwd(), "Data", "Geodaten", "Geodaten_Gemeinden_v1.2_2017-08-22_TrR.csv")
path3 <- file.path(getwd(), "Data", "Geodaten", "OEM_Werke_2017-07-04_TrR.csv")
path4 <- file.path(getwd(), "Data", "Geodaten", "Tier1_Werke_2017-07-11_v1.2_TrR.csv")
path5 <- file.path(getwd(), "Data", "Geodaten", "Tier2_Werke_2017-07-11_v1.2_TrR.csv")
path6 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015_Werke.csv")

# Lade Datensätze
Fahrzeuge <- read_delim(path0, ";", col_names = TRUE)
Zulassungen <- read_delim(path1, ";", col_names = TRUE)
Gemeinden <- read_delim(path2, ";", col_names = TRUE)
OEM_Werke <- read_delim(path3, ";", col_names = TRUE)
Tier1_Werke <- read_delim(path4, ";", col_names = TRUE, locale = locale(encoding = "ISO-8859-1"))
Tier2_Werke <- read_delim(path5, ";", col_names = TRUE, locale = locale(encoding = "ISO-8859-1"))

# Tidy Datensätze
Tier1_Werke[45, "Werk"] <- NA
Tier1_Werke <- Tier1_Werke %>%
  filter(!if_all(everything(), is.na))
Tier2_Werke <- Tier2_Werke %>%
  select(where(~ !all(is.na(.))))

# Zulassungsorte hinzufügen
Fahrzeuge <- Fahrzeuge %>%
  left_join(Zulassungen, by = c("ID_Fahrzeug" = "IDNummer"))
Fahrzeuge$...1 <- NULL
Fahrzeuge$Zulassung <- NULL
Fahrzeuge <- rename(Fahrzeuge, Zulassung = Gemeinden)

# Deklariere Funktion

get_Werk <- function(x, y) {
  # Erstelle die neuen Spaltennamen
  spalten <- c("Bauteil", "Hersteller", "Werk", "Serie")
  neue_spalten <- paste0(y, "_", spalten)
  
  # Wende separate an
  New_x <- x %>%
    separate({{ y }}, sep = "-", into = neue_spalten) %>%
    select(-all_of(neue_spalten[c(1, 2, 4)]))  # Entferne Bauteil, Hersteller & Serie
  New_x
}

Fahrzeuge <- get_Werk(Fahrzeuge, "ID_Schaltung")
Fahrzeuge <- get_Werk(Fahrzeuge, "ID_Motor")
Fahrzeuge <- get_Werk(Fahrzeuge, "T1_Motor")
Fahrzeuge <- get_Werk(Fahrzeuge, "T2_Motor")
Fahrzeuge <- get_Werk(Fahrzeuge, "T3_Motor")
Fahrzeuge <- get_Werk(Fahrzeuge, "T4_Motor")
Fahrzeuge <- get_Werk(Fahrzeuge, "T1_Schaltung")
Fahrzeuge <- get_Werk(Fahrzeuge, "T2_Schaltung")
Fahrzeuge <- get_Werk(Fahrzeuge, "T3_Schaltung")

write_delim(Fahrzeuge, path6, delim = ";")



