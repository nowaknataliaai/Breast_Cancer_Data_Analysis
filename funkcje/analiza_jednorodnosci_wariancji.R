
analiza_wariancji <- function(data, feature, category) {
      var_result <- leveneTest(data[[feature]] ~ data[[category]], data=data)
      cat("Wariancja dla cechy", feature, "wynosi", var_result$`Pr(>F)`[1], "\n")
      
      if (var_result$`Pr(>F)`[1] > 0.05) {
        cat("Wariancje są homogeniczne. \n \n")
      } else {
        cat("Wariancje są heterogeniczne. \n \n")
      }
  return (var_result$`Pr(>F)`[1])
}

