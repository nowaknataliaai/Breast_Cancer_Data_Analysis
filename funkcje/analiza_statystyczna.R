
<<<<<<< HEAD
test_statystyczny <- function(data, category, groups, features, shapiro_results) {
=======
test_statystyczny <- function(data, category, shapiro_results, var_results) {
  groups <- unique(data[[category]])
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
  nb_groups <- length(groups)
  test_results <- data.frame( cecha = features, P_value = NA, 'Wielkość efektu (Przedział ufności)' = NA, check.names = FALSE)
  
<<<<<<< HEAD
=======
  test_results <- data.frame( cecha = names(data)[names(data) != "ID" & sapply(data, is.numeric)], P_value = NA, 'Wielkość efektu (Przedział ufności)' = NA, check.names = FALSE)
  cechy <- character(0)
  
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
  if (nb_groups > 2) {
    for (i in 1:nrow(shapiro_results)) {
      cecha_i <- shapiro_results$cecha[i]
      P_value <- shapiro_results[i, -1]
      if (all(P_value > 0.05)) {
<<<<<<< HEAD
        if (shapiro_results$Wariancja[shapiro_results$cecha == cecha_i] > 0.05) {
=======
        if (var_results$wariancja[var_results$cecha == cecha_i] > 0.05) {
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
          cat("-----------TEST ANOVA------------- \n \n")
          test_result <- aov(data[[cecha_i]] ~ data[[category]], data=data)
          
          if (test_result$p.value > 0.05) {
            cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          } else {
            cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          }
<<<<<<< HEAD
          test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
          cat("----------------------------------------------- \n \n \n")
        } else {
          cat("-----------TEST KRUSKALA-WALLISA------------- \n \n")
          test_result <- kruskal.test(data[[cecha_i]] ~ data[[category]], data=data)
          
=======
         test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
         cat("----------------------------------------------- \n \n \n")
         
        } else {
          cat("-----------TEST KRUSKALA-WALLISA------------- \n \n")
          test_result <- kruskal.test(data[[cecha_i]] ~ data[[category]], data=data)
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
          if (test_result$p.value > 0.05) {
            cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          } else {
            cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          }
          test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
          cat("----------------------------------------------- \n \n \n")
        }
      } else {
        cat("-----------TEST KRUSKALA-WALLISA------------- \n \n")
        test_result <- kruskal.test(data[[cecha_i]] ~ data[[category]], data=data)
<<<<<<< HEAD
=======
        
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
        if (test_result$p.value > 0.05) {
          cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
        } else {
          cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
        }
        test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
        cat("----------------------------------------------- \n \n \n")
      }
    }
  } else {
    for (i in 1:nrow(shapiro_results)) {
      cecha_i <- shapiro_results$cecha[i]
      P_value <- shapiro_results[i, -1]
      if (all(P_value > 0.05)) {
<<<<<<< HEAD
        if (shapiro_results$Wariancja[shapiro_results$cecha == cecha_i] > 0.05) {
          cat("-----------TEST T-STUDENTA------------- \n \n")
          test_result <- t.test(data[[cecha_i]] ~ data[[category]], data=data, var.equal = TRUE)
          
=======
        if (var_results$wariancja[var_results$cecha == cecha_i] > 0.05) {
          
          cat("-----------TEST T-STUDENTA------------- \n \n")
          test_result <- t.test(data[[cecha_i]] ~ data[[category]], data=data, var.equal = TRUE)
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
          if (test_result$p.value > 0.05) {
            cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          } else {
            cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          }
          test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
          cat("----------------------------------------------- \n \n \n")
        } else {
          cat("-----------TEST WELCHA------------- \n \n")
          test_result <- t.test(data[[cecha_i]] ~ data[[category]], data=data, var.equal = FALSE)
          
          if (test_result$p.value > 0.05) {
            cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          } else {
            cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
          }
<<<<<<< HEAD
=======
          
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
          test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
          cat("----------------------------------------------- \n \n \n")
        }
      } else {
        cat("-----------TEST U MANNA WHITNEY'A------------- \n \n")
        test_result <- wilcox.test(data[[cecha_i]] ~ data[[category]], data=data)
<<<<<<< HEAD
        
=======
>>>>>>> 827ffb74fe9c2ff39f15bbf17d89e6ea54c7db0e
        if (test_result$p.value > 0.05) {
          cat("Cecha", cecha_i, "NIE różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
        } else {
          cat("Cecha", cecha_i, "różni się istotnie statystycznie pomiędzy grupami. P-value:", test_result$p.value, "\n \n")
        }
        effect <- wilcox_effsize(reformulate(category, cecha_i), data=data, ci = TRUE, nboot = 200)
        cat("Wielkość efektu ----->", effect$effsize, "Przedział ufności ---------> ( ", round(effect$conf.low, 2), "-", round(effect$conf.high, 2), " ) \n \n")
        
        test_results[test_results$cecha == cecha_i, "P_value"] <- test_result$p.value
        test_results[test_results$cecha == cecha_i, "Wielkość efektu (Przedział ufności)"] <- paste0(round(effect$effsize, 2), " (", round(effect$conf.low, 2), "-", round(effect$conf.high ,2), ")")
        cat("----------------------------------------------- \n \n \n")
      }
    }
  }
  return (test_results)
}

