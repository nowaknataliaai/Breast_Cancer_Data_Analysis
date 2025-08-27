
stworz_tabele_zmienne_ciagle <- function(data, category, shapiro_results, test_results)
{
  stats_results <- policz_statystyke(data, category)
  groups <- unique(data[[category]])
  
  for (column in names(shapiro_results)[-c(names(shapiro_results)== "cecha")])
  {
    shapiro_results[[column]] <- ifelse(shapiro_results[[column]] < 0.001, "<0.001", sprintf("%.3f", shapiro_results[[column]]))
  }
  test_results$P_value <- ifelse(test_results$P_value < 0.001, "<0.001", sprintf("%.3f", test_results$P_value))
  shapiro_results$cecha <- "P-Value (normalność)"
  
  
  tabela <- data.frame(matrix(NA, nrow = nrow(shapiro_results)*6 + 1, ncol = 1))
  
  colnames(tabela)[1] <- "charakterystyka"
  for (i in groups)
  {
    tabela[[i]] <- NA
    tabela[[1, i]] <- sum(data[[category]] == i)
  }
  tabela[["Overall"]] <- NA
  tabela[1, "charakterystyka"] <- "N" 
  tabela[1, "Overall"] <- length(data[[category]]) 
  
  row_index <- 2
  
  for (i in 1:nrow(shapiro_results)) 
  {
    for (j in 1:5) 
    {
      tabela[row_index, ] <- stats_results[(i - 1) * 5 + j, ]
      row_index <- row_index + 1
    }
    
    tabela[row_index, ] <- shapiro_results[i, ]
    tabela[row_index, "Overall"] <- NA
    row_index <- row_index + 1
  }
  tabela[["P-Value"]] <- NA
  tabela[["Wielkość efektu (zakres ufności)"]] <- NA
  
  for (i in 1:nrow(tabela))
  {
    for (j in 1:nrow(test_results))
    {
      if (tabela[i, "charakterystyka"] == test_results[j, "cecha"])
      {
        tabela[i, "P-Value"] <- test_results[j, "P_value"]
        tabela[i, "Wielkość efektu (zakres ufności)"] <- test_results[j, "Wielkość efektu (zakres ufności)"]
      }
    }
  }
  
  return (tabela)
}

