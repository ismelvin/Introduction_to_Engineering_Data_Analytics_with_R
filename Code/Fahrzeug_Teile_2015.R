library(readr)
library(lubridate)
library(tidyverse)

path1 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015.csv")
path2 <- file.path(getwd(), "Data", "Fahrzeug", "Bestandteile_Fahrzeuge_OEM1_Typ11.csv")
path3 <- file.path(getwd(), "Data", "Fahrzeug", "Bestandteile_Fahrzeuge_OEM1_Typ12.csv")
path4 <- file.path(getwd(), "Data", "Fahrzeug", "Bestandteile_Fahrzeuge_OEM2_Typ21.csv")
path5 <- file.path(getwd(), "Data", "Fahrzeug", "Bestandteile_Fahrzeuge_OEM2_Typ22.csv")
path6 <- file.path(getwd(), "Erstellte_Daten", "Fahrzeuge", "Fahrzeuge_2015_Bestandteile.csv")

Fahrzeuge_2015 <- read_delim(path1, ";", col_names = TRUE)
Bestandteile_Typ11 <- read_delim(path2, ";", col_names = TRUE)
Bestandteile_Typ12 <- read_delim(path3, ";", col_names = TRUE)
Bestandteile_Typ21 <- read_delim(path4, ";", col_names = TRUE)
Bestandteile_Typ22 <- read_delim(path5, ";", col_names = TRUE)
Bestandteile_Typ22 <- rename(Bestandteile_Typ22, ...1 = X1)

Bestandteile <- union(Bestandteile_Typ11, Bestandteile_Typ12) 
Bestandteile <- union(Bestandteile, Bestandteile_Typ21)
Bestandteile <- union(Bestandteile, Bestandteile_Typ22)


Fahrzeuge_2015_mit_Bestandteilen <- left_join(Fahrzeuge_2015, Bestandteile, by = "ID_Fahrzeug")
Fahrzeuge_2015_mit_Bestandteilen$...1.y <- NULL
Fahrzeuge_2015_mit_Bestandteilen$...1.x <- NULL
Fahrzeuge_2015_mit_Bestandteilen$ID_Sitze <- NULL
Fahrzeuge_2015_mit_Bestandteilen$ID_Karosserie <- NULL
write_delim(Fahrzeuge_2015_mit_Bestandteilen, path6, delim = ";")