
policz_statystyke <- function(data, category)
{
  groups <- unique(data[[category]])
  cechy = names(data)[names(data) != "ID" & sapply(data, is.numeric)]
  results <- c()
  
  for (cecha in cechy)
  {
    wartosci <- data[[cecha]]
    results <- c(results, cecha, "Min", "Max", "Mean +- SD", "Median (Q1-Q3)")
  }
  
  stats_results <- data.frame(charakterystyka = results, stringsAsFactors = FALSE)
  stats_results[["Overall"]] <- NA
  for (i in groups)
  {
    stats_results[[i]] <- NA
  }
  
  for (cecha in 1:nrow(stats_results))
  {
    wiersz <- stats_results[cecha,]
    if (wiersz$charakterystyka %in% cechy)
    {
      column <- wiersz$charakterystyka
    }
    else
    {
      if (wiersz$charakterystyka == "Min")
      {
        stats_results[cecha, "Overall"] <- round(min(data[[column]], na.rm = TRUE), 2)
        
        for (group in groups)
        {
          stats_results[cecha, group] <-  round(min(data[[column]][data[[category]] == group], na.rm = TRUE), 2)
        }
      }
      if (wiersz$charakterystyka == "Max")
      {
        stats_results[cecha, "Overall"] <- round(max(data[[column]], na.rm = TRUE), 2)
        for (group in groups)
        {
          stats_results[cecha, group] <-  round(max(data[[column]][data[[category]] == group], na.rm = TRUE), 2)
        }
      }
      if (wiersz$charakterystyka == "Mean +- SD")
      {
        stats_results[cecha, "Overall"] <- paste0(round(mean(data[[column]], na.rm = TRUE), 2), " +- ", round(sd(data[[column]], na.rm = TRUE),2))
        for (group in groups)
        {
          stats_results[cecha, group] <-  paste0(round(mean(data[[column]][data[[category]] == group], na.rm = TRUE), 2), " +- ", round(sd(data[[column]][data[[category]] == group], na.rm = TRUE),2))
        }
      }
      if (wiersz$charakterystyka == "Median (Q1-Q3)")
      {
        stats_results[cecha, "Overall"] <- paste0(round(median(data[[column]], na.rm = TRUE), 2), " (", round(quantile(data[[column]], 0.25, na.rm = TRUE) ,2), "-", round(quantile(data[[column]], 0.75, na.rm = TRUE), 2), ")")
        for (group in groups)
        {
          stats_results[cecha, group] <-  paste0(round(median(data[[column]][data[[category]] == group], na.rm = TRUE), 2), " (", round(quantile(data[[column]][data[[category]] == group], 0.25, na.rm = TRUE) ,2), "-", round(quantile(data[[column]][data[[category]] == group], 0.75, na.rm = TRUE), 2), ")")
        }
      }
    }
  }
  
  return (stats_results)
  
}