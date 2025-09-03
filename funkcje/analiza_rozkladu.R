
analiza_normalnosci <- function(data, category)
{
  cat("\n------------ANALIZA ROZKŁADU-------------- \n \n")
  groups <- unique(data[[category]])
  
  shapiro_results <- data.frame( cecha = names(data)[names(data) != "ID" & sapply(data, is.numeric)])
  for (i in groups)
  {
    shapiro_results[[i]] <- NA
  }
  
  for (column in names(data)[!names(data) %in% c("ID", "Diagnosis")])
  {
    
    for (i in groups)
    {
      values <- data[data[[category]] == i, column, drop = TRUE]
      shapiro_result <- shapiro.test(values)
      
      if (shapiro_result$p.value > 0.05)
      {
        cat("Rozkład cechy", column, "dla grupy", i, "jest normalny. \n \n")
      }
      else
      {
        cat("Rozkład cechy", column, "dla grupy", i, "NIE jest normalny. \n \n")
      }
      
      shapiro_results[shapiro_results$cecha == column, i] <- shapiro_result$p.value 
      
    }
  }
  cat("------------------------------------------ \n \n")
  
  return (shapiro_results) 
}  
