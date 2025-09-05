
analiza_normalnosci <- function(data, category, groups, features) {
  cat("\n------------ANALIZA ROZKŁADU-------------- \n \n")
  
  shapiro_results <- data.frame(cecha = features)
  for (i in groups) {
    shapiro_results[[i]] <- NA
  }
  shapiro_results[["Wariancja"]] <- NA
  
  for (column in features) {
    for (i in groups) {
      values <- data[data[[category]] == i, column, drop = TRUE]
      shapiro_result <- shapiro.test(values)
      
      if (shapiro_result$p.value > 0.05) {
        cat("Rozkład cechy", column, "dla grupy", i, "jest normalny. \n \n")
      } else {
        cat("Rozkład cechy", column, "dla grupy", i, "NIE jest normalny. \n \n")
      }
      shapiro_results[shapiro_results$cecha == column, i] <- shapiro_result$p.value 
    }
    if (all(shapiro_results[shapiro_results$cecha == column, -1] > 0.05)) {
      var_result <- leveneTest(data[[column]] ~ data[[category]], data=data)
      cat("P-value testu jednorodności wariancji wynosi", var_result$`Pr(>F)`[1], "\n")
      
      if (var_result$`Pr(>F)`[1] > 0.05) {
        cat("Wariancje są homogeniczne. \n \n")
      } else {
        cat("Wariancje są heterogeniczne. \n \n")
      }
      shapiro_results[shapiro_results$cecha == column, "Wariancja"] <- var_result$`Pr(>F)`[1]
    }
  }
  if (all(is.na(shapiro_results$Wariancja))) { cat("Nie przeprowadzono testu jednorodności wariancji, ponieważ żadna cecha nie miała rozkładu normalnego dla wszystkich grup. \n \n") }
  cat("------------------------------------------ \n \n")
  return (shapiro_results) 
}  
