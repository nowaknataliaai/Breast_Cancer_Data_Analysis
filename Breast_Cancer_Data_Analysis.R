library("readxl")
library("dplyr")
library("car")
library("tibble")
library("rstatix")
library("coin")


dane <- read_xlsx("C:/Users/natalia.nowak/Desktop/Breast Cancer Data Analysis/Breast_Cancer_Wisconsin_Diagnostic_dataset.xlsx")
dane$Diagnosis = as.factor(dane$Diagnosis)

files <- list.files("C:/Users/natalia.nowak/Desktop/Breast_Cancer_Data_Analysis/Breast_Cancer_Data_Analysis/Breast_Cancer_Data_Analysis/funkcje", pattern = "\\.R$", full.names = TRUE)
sapply(files, source)

shapiro_wyniki <- analiza_normalnosci(dane, "Diagnosis")

wariancja_wyniki <- analiza_wariancji(dane, "Diagnosis", shapiro_wyniki)

statystyka <- test_statystyczny(dane, "Diagnosis", shapiro_wyniki, wariancja_wyniki)

tabela <- stworz_tabele_zmienne_ciagle(dane, "Diagnosis", shapiro_wyniki, statystyka)

library("openxlsx")
write.xlsx(tabela, "Stats_Breast_Cancer.xlsx", rowNames = FALSE)
