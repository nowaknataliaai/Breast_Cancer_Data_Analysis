
analiza_wariancji <- function(data, category, shapiro_results)
{
  cat("\n------------ANALIZA WARIANCJI--------------- \n \n")
  var_results <- data.frame( cecha = names(data)[names(data) != "ID" & sapply(data, is.numeric)], wariancja = NA)
  cechy <- character(0)
  
  for (i in 1:nrow(shapiro_results))
  {
    P_value <- shapiro_results[i, -1]
    if (all(P_value > 0.05))
    {
      cecha_i <- shapiro_results$cecha[i]
      var_result <- leveneTest(data[[cecha_i]] ~ data[[category]], data=data)
      cechy <- c(cechy, cecha_i)
      
      var_results[var_results$cecha == cecha_i, "wariancja"] <- var_result$`Pr(>F)`[1]
      cat("Wariancja dla cechy", cecha_i, "wynosi", var_result$`Pr(>F)`[1], "\n")
      
      if (var_result$`Pr(>F)`[1] > 0.05)
      {
        cat("Wariancje są homogeniczne. \n \n")
      }
      else
      {
        cat("Wariancje są heterogeniczne. \n \n")
      }
    }
  }
  
  if (length(cechy) == 0)
  {
    cat("Nie przeprowadzono testu jednorodności wariancji, ponieważ żadna cecha nie miała rozkładu normalnego dla wszystkich grup. \n \n")
  }
  else
  {
    cat("Przeprowadzono test jednorodności wariancji dla cech:", paste(cechy, collapse= ", "), "\n \n")
  }
  cat("-------------------------------------------- \n \n")
  return (var_results)
}
