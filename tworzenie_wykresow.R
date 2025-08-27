library(ggplot2)

cechy <- names(dane)[names(dane) != "ID" & sapply(dane, is.numeric)]

folder <- "Wykresy"
if (!dir.exists(folder))
{
  dir.create(folder)
}

for (cecha in cechy)
{
  p <- ggplot(dane, aes(x = Diagnosis, y =.data[[cecha]], fill = Diagnosis)) + 
               geom_violin(trim = FALSE, alpha = 0.4, color = NA) +
               geom_boxplot(width = 0.2, outlier.shape = NA, alpha = 0.7) +
               scale_fill_manual(values = c("B" = "#1f77b4" ,"M" = "#ff7f0e")) +
               labs( title = paste("Rozkład wartości:", cecha), x = "Diagnoza", y = cecha, fill = "Grupa")+
               theme_minimal(base_size = 14) +
               theme(plot.title = element_text(hjust = 0.5), legend.position = "top")
  
  print(p)
  readline()
}

g <- ggplot(dane, aes(x = Diagnosis, fill = Diagnosis)) +
            geom_bar() + scale_fill_manual(values = c("B" = "#1f77b4" ,"M" = "#ff7f0e")) +
            labs(title = "Liczność obserwacji w grupach", x = "Diagnoza", y = "Liczność") +
            theme_minimal(base_size = 14) +
            theme(plot.title = element_text(hjust = 0.5))

print(g)

folder <- "wykresy_barplot"
if (!dir.exists(folder)) dir.create(folder)

for (cecha in cechy) 
{
  p <- dane %>%
    group_by(Diagnosis) %>%
    summarise(srednia = mean(.data[[cecha]], na.rm = TRUE)) %>%
    ggplot(aes(x = Diagnosis, y = srednia, fill = Diagnosis)) +
    geom_col(position = "dodge", alpha = 0.8) +
    scale_fill_manual(values = c("B" = "#1f77b4", "M" = "#ff7f0e")) +
    labs(
      title = paste("Średnia wartość:", cecha),
      x = "Diagnoza",
      y = paste("Średnia", cecha)
    ) +
    theme_minimal(base_size = 14) +
    theme(plot.title = element_text(hjust = 0.5),
          legend.position = "top")
  
  ggsave(file.path(folder, paste0("barplot_", cecha, ".png")),
         plot = p, width = 7, height = 5, dpi = 300)
}

library(corrplot)






pdf <- file.path(folder, "Wszystkie_wykresy.pdf")
pdf(pdf, width = 7, height = 5)

dev.off()
