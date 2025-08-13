install.packages("readxl")
install.packages("car")
library("readxl")
library("dplyr")
library("car")

dane <- read_xlsx("C:/Users/natalia.nowak/Desktop/Breast_Cancer_Wisconsin_Diagnostic_dataset.xlsx")
head(dane)
summary(dane)
dane$Diagnosis = as.factor(dane$Diagnosis)

diagnoza_M = c(dane$Diagnosis=="M")
diagnoza_B = c(dane$Diagnosis=="B")

dataframe_diagnozy_M <- filter(dane, Diagnosis == "M")

dataframe_diagnozy_B <- filter(dane, Diagnosis == "B")

#Normalność rozkładu dla cech diagnozy złośliwy M
shapiro.test(dataframe_diagnozy_M$radius_mean)
shapiro.test(dataframe_diagnozy_M$texture_mean)
shapiro.test(dataframe_diagnozy_M$perimeter_mean)
shapiro.test(dataframe_diagnozy_M$area_mean)
shapiro.test(dataframe_diagnozy_M$smoothness_mean)
shapiro.test(dataframe_diagnozy_M$compactness_mean)
shapiro.test(dataframe_diagnozy_M$concavity_mean)
shapiro.test(dataframe_diagnozy_M$concave_points_mean)
shapiro.test(dataframe_diagnozy_M$symmetry_mean)
shapiro.test(dataframe_diagnozy_M$fractal_dimension_mean)

shapiro.test(dataframe_diagnozy_M$radius_se)
shapiro.test(dataframe_diagnozy_M$texture_se)
shapiro.test(dataframe_diagnozy_M$perimeter_se)
shapiro.test(dataframe_diagnozy_M$area_se)
shapiro.test(dataframe_diagnozy_M$smoothness_se)
shapiro.test(dataframe_diagnozy_M$compactness_se)
shapiro.test(dataframe_diagnozy_M$concavity_se)
shapiro.test(dataframe_diagnozy_M$concave_points_se)
shapiro.test(dataframe_diagnozy_M$symmetry_se)
shapiro.test(dataframe_diagnozy_M$fractal_dimension_se)

shapiro.test(dataframe_diagnozy_M$radius_worst)
shapiro.test(dataframe_diagnozy_M$texture_worst)
shapiro.test(dataframe_diagnozy_M$perimeter_worst)
shapiro.test(dataframe_diagnozy_M$area_worst)
shapiro.test(dataframe_diagnozy_M$smoothness_worst)
shapiro.test(dataframe_diagnozy_M$compactness_worst)
shapiro.test(dataframe_diagnozy_M$concavity_worst)
shapiro.test(dataframe_diagnozy_M$concave_points_worst) #NORMALNY
leveneTest(concave_points_worst ~ dane$Diagnosis, data=dane)##
shapiro.test(dataframe_diagnozy_M$symmetry_worst)
shapiro.test(dataframe_diagnozy_M$fractal_dimension_worst)
#Reszta nienormalna

#Normalność rozkładu dla cech diagnozy łagodny B 
shapiro.test(dataframe_diagnozy_B$radius_mean) #NORMALNY
shapiro.test(dataframe_diagnozy_B$texture_mean)
shapiro.test(dataframe_diagnozy_B$perimeter_mean) #NORMALNY
shapiro.test(dataframe_diagnozy_B$area_mean)
shapiro.test(dataframe_diagnozy_B$smoothness_mean)
shapiro.test(dataframe_diagnozy_B$compactness_mean)
shapiro.test(dataframe_diagnozy_B$concavity_mean)
shapiro.test(dataframe_diagnozy_B$concave_points_mean)
shapiro.test(dataframe_diagnozy_B$symmetry_mean) 
shapiro.test(dataframe_diagnozy_B$fractal_dimension_mean)
shapiro.test(dataframe_diagnozy_B$radius_se)
shapiro.test(dataframe_diagnozy_B$texture_se)
shapiro.test(dataframe_diagnozy_B$perimeter_se)
shapiro.test(dataframe_diagnozy_B$area_se)
shapiro.test(dataframe_diagnozy_B$smoothness_se)
shapiro.test(dataframe_diagnozy_B$compactness_se)
shapiro.test(dataframe_diagnozy_B$concavity_se)
shapiro.test(dataframe_diagnozy_B$concave_points_se)
shapiro.test(dataframe_diagnozy_B$symmetry_se)
shapiro.test(dataframe_diagnozy_B$fractal_dimension_se)

shapiro.test(dataframe_diagnozy_B$radius_worst) #NORMALNY
shapiro.test(dataframe_diagnozy_B$texture_worst)
shapiro.test(dataframe_diagnozy_B$perimeter_worst) #NORMALNY
shapiro.test(dataframe_diagnozy_B$area_worst)
shapiro.test(dataframe_diagnozy_B$smoothness_worst)
shapiro.test(dataframe_diagnozy_B$compactness_worst)
shapiro.test(dataframe_diagnozy_B$concavity_worst)
shapiro.test(dataframe_diagnozy_B$concave_points_worst) 
shapiro.test(dataframe_diagnozy_B$symmetry_worst) #NORMALNY
shapiro.test(dataframe_diagnozy_B$fractal_dimension_worst)


