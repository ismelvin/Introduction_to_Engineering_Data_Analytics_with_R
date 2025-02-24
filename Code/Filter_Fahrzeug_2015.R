library(readr)
library(dplyr)
library(lubridate)
library(tidyverse)

createDate <- function(x){
  New_x <- mutate(x, Produktionsdatum = dmy(x$origin) + days(x$Produktionsdatum_Origin_01011970)) %>%
    filter(year(Produktionsdatum) == 2015) %>%
      relocate(Produktionsdatum, .before = Herstellernummer)
  New_x$Produktionsdatum_Origin_01011970 <- NULL
  New_x$origin <- NULL
  New_x
}

removeDuplicates <- function(x){
  distinct(x)
}

# Ihr müsst diese gegebenfalls anpassen
path1 <- 'C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ11.csv'
path2 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ12.csv"
path3 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM2_Typ21.csv"
path4 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM2_Typ22.csv"
path5 <- 'C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ11_2015.csv'
path6 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ12_2015.csv"
path7 <- 'C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ21_2015.csv'
path8 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_OEM1_Typ22_2015.csv"
path9 <- "C:/Users/jorda/Documents/IDA/case-study/Data/Fahrzeug/Fahrzeuge_2015.csv"

Fahrzeuge_Typ11 <- read_delim(path1, ",", col_names = TRUE)
Fahrzeuge_Typ12 <- read_delim(path2, ";", col_names = TRUE)

Fahrzeuge_Typ11_2015 <- Fahrzeuge_Typ11 %>%
                          filter(year(Produktionsdatum) == 2015)
Fahrzeuge_Typ12_2015 <- Fahrzeuge_Typ12 %>%
  filter(year(Produktionsdatum) == 2015)



Fahrzeuge_Typ21 <- read_delim(path3, ",", col_names = TRUE)
Fahrzeuge_Typ22 <- read_delim(path4, ";", col_names = TRUE)

Fahrzeuge_Typ21_2015 <- createDate(Fahrzeuge_Typ21)
Fahrzeuge_Typ22_2015 <- createDate(Fahrzeuge_Typ22)

Fahrzeuge_Typ11_2015 <- removeDuplicates(Fahrzeuge_Typ11_2015)
Fahrzeuge_Typ12_2015 <- removeDuplicates(Fahrzeuge_Typ12_2015)
Fahrzeuge_Typ21_2015 <- removeDuplicates(Fahrzeuge_Typ21_2015)
Fahrzeuge_Typ22_2015 <- removeDuplicates(Fahrzeuge_Typ22_2015)


# Just in Case
write_delim(Fahrzeuge_Typ11_2015, path5, delim = ";")
write_delim(Fahrzeuge_Typ12_2015, path6, delim = ";")
write_delim(Fahrzeuge_Typ21_2015, path7, delim = ";")
write_delim(Fahrzeuge_Typ22_2015, path8, delim = ";")

Fahrzeuge_2015 <- union(Fahrzeuge_Typ11_2015, Fahrzeuge_Typ12_2015) 
Fahrzeuge_2015 <- union(Fahrzeuge_2015, Fahrzeuge_Typ21_2015)
Fahrzeuge_2015 <- union(Fahrzeuge_2015, Fahrzeuge_Typ22_2015)
Fahrzeuge_2015 <- removeDuplicates(Fahrzeuge_2015)
Fahrzeuge_2015 <- arrange(Fahrzeuge_2015, X1)
write_delim(Fahrzeuge_2015, path9, delim = ";")




