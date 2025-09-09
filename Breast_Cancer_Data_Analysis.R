library("readxl")
library("dplyr")
library("car")
library("tibble")
library("rstatix")
library("coin")
library("openxlsx")

setwd("C:/Users/natalia.nowak/Desktop/nowy_folder/Breast_Cancer_Data_Analysis")

dane <- read_xlsx("Breast_Cancer_Wisconsin_Diagnostic_dataset.xlsx")

grouping_var <- 'Diagnosis'
dane[[grouping_var]] = as.factor(dane[[grouping_var]])
grupy <- unique(dane[[grouping_var]])
cechy <- names(dane)[!names(dane) %in% c("ID", grouping_var)]

files <- list.files("funkcje", pattern = "\\.R$", full.names = TRUE)
sapply(files, source)

shapiro_wyniki <- analiza_normalnosci(dane, grouping_var, grupy, cechy)

statystyka <- test_statystyczny(dane, grouping_var, grupy, cechy, shapiro_wyniki)

tabela <- stworz_tabele_zmienne_ciagle(dane, grouping_var, grupy, cechy, shapiro_wyniki, statystyka)

write.xlsx(tabela, "Stats_Breast_Cancer.xlsx", rowNames = FALSE)
