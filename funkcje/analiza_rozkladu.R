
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
    vals <- as.numeric(as.matrix(shapiro_results[shapiro_results$cecha == column, groups]))
    if (all(vals<0.05) && !any(is.na(vals))) {
      shapiro_results[shapiro_results$cecha == column, "Wariancja"]  <- analiza_wariancji(data, column, category)
    }
  }
  if (all(is.na(shapiro_results[["Wariancja"]]))) {
    cat("-------------------------------------------- \n \n")
    cat("Nie przeprowadzono testu jednorodności wariancji, ponieważ żadna cecha nie miała rozkładu normalnego dla wszystkich grup. \n \n")
    cat("-------------------------------------------- \n \n")
  } 
  return (shapiro_results)
}

