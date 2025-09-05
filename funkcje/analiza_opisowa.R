
policz_statystyke <- function(data, category, groups, features) {
  stats_results <- c()
  result <- unlist(lapply(features, function(val) c(val, "Min", "Max", "Mean +- SD", "Median (Q1-Q3)")))
  stats_results[["charakterystyka"]] <- result
  
  overall <- c()
  vectors <- list()
  for (group in groups) {
    vectors[[group]] <- c()
  }
  for (feature in features) {
    Min <- round(min(data[[feature]], na.rm = TRUE), 2)
    Max <- round(max(data[[feature]], na.rm = TRUE), 2)
    Mean <- paste0(round(mean(data[[feature]], na.rm = TRUE), 2), " +- ", round(sd(data[[feature]], na.rm = TRUE),2))
    Median <- paste0(round(median(data[[feature]], na.rm = TRUE), 2), " (", round(quantile(data[[feature]], 0.25, na.rm = TRUE) ,2), "-", round(quantile(data[[feature]], 0.75, na.rm = TRUE), 2), ")")
    
    specification <- c(NA, Min, Max, Mean, Median)
    overall <- c(overall, specification)
    for (group in groups) {
      Min <- round(min(data[[feature]][data[[category]] == group], na.rm = TRUE), 2)
      Max <- round(max(data[[feature]][data[[category]] == group], na.rm = TRUE), 2)
      Mean <- paste0(round(mean(data[[feature]][data[[category]] == group], na.rm = TRUE), 2), " +- ", round(sd(data[[feature]][data[[category]] == group], na.rm = TRUE),2))
      Median <- paste0(round(median(data[[feature]][data[[category]] == group], na.rm = TRUE), 2), " (", round(quantile(data[[feature]][data[[category]] == group], 0.25, na.rm = TRUE) ,2), "-", round(quantile(data[[feature]][data[[category]] == group], 0.75, na.rm = TRUE), 2), ")")
      
      specification <- c(NA, Min, Max, Mean, Median)
      vectors[[group]] <- c(vectors[[group]], specification)
    }
  }
  stats_results[["Overall"]] <- overall
  for (group in groups) {
    stats_results[[group]] <- vectors[[group]]
  }
  stats_results <- data.frame(stats_results)
  return (stats_results)
}

