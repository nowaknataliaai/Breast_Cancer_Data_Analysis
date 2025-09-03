library("ggplot2")
library("tidyr")
library("ggpubr")

cechy <- names(dane)[names(dane) != "ID" & sapply(dane, is.numeric)]

folder <- "Wykresy"
if (!dir.exists(folder))
{
  dir.create(folder)
}

#boxploty z violinplotem
for (cecha in cechy) {
  p <- ggplot(dane, aes(x = Diagnosis, y =.data[[cecha]], fill = Diagnosis)) + 
               geom_violin(trim = FALSE, alpha = 0.4, color = NA) +
               geom_boxplot(width = 0.2, outlier.shape = NA, alpha = 0.7) +
               scale_fill_manual(values = c("B" = "steelblue" ,"M" = "firebrick")) +
               labs( title = paste("Rozkład wartości:", cecha), x = "Diagnoza", y = cecha, fill = "Grupa")+
               theme_minimal(base_size = 14) +
               theme(plot.title = element_text(hjust = 0.5), legend.position = "top")
  print(p)
  ggsave(filename = file.path(folder, paste0("wykres_", cecha, ".png")), plot = p, width = 7, height = 5, dpi = 300)
  readline() }

#Liczebność obserwacji
g <- ggplot(dane, aes(x = Diagnosis, fill = Diagnosis)) +
            geom_bar() + scale_fill_manual(values = c("B" = "steelblue" ,"M" = "orange")) +
            labs(title = "Liczebność obserwacji w grupach", x = "Diagnoza", y = "Liczebność") +
            theme_minimal(base_size = 14) +
            theme(plot.title = element_text(hjust = 0.5))

print(g)


#Wykresy krzywej Gaussa dla wszystkich cech - na jednym wykresie obie grupy M i B

for (cecha in cechy) {
  wykres <- dane %>% ggplot(aes(x = get(cecha),  fill = Diagnosis))  + 
    geom_density(alpha = 0.3) +
    labs(x = "Wartość cechy", y = "Gęstość", color = "Grupa") + 
    ggtitle(paste("Rozkład wartości dla cechy ", cecha)) + 
    theme( plot.title = element_text(hjust = 0.5, face = "bold"), legend.position = "top") + 
    theme_minimal(base_size = 14) +
    scale_fill_manual(values = c("M" = "firebrick", "B" = "steelblue"))
  
  print(wykres)
  readline()}

