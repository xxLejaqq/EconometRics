multiple_correlation_selection <- function(data, target_name = "y", 
                                           m = 2) {
  
  # 1. PRZYGOTOWANIE DANYCH
  vars <- setdiff(names(data), target_name)
  
  if (m > length(vars)) {
    m <- length(vars)
    warning(paste("Liczba zmiennych objaśniających w zbiorze 
    jest mniejsza niż m. Automatycznie ustawiono m =", m))
  }
  
  combinations <- combn(vars, m)
  
  results <- data.frame(
    Combination = character(),
    det_R = numeric(),
    det_R_star = numeric(),
    R_multiple = numeric(),
    stringsAsFactors = FALSE
  )
  
  # 2. OBLICZENIA DLA KAŻDEJ KOMBINACJI O ROZMIARZE m
  for (i in 1:ncol(combinations)) {
    selected_x <- combinations[, i]
    
    # Pełna macierz korelacji R
    R_full <- cor(data[, c(target_name, selected_x)])
    dR <- det(R_full)
    
    # Macierz korelacji R_star
    R_star <- cor(data[, selected_x])
    dR_star <- det(R_star)
    
    # Współczynnik korelacji wielorakiej
    r_mult_val <- sqrt(abs(1 - (dR / dR_star)))
    
    results[i, ] <- list(
      paste(selected_x, collapse = ", "),
      round(dR, 6),
      round(dR_star, 6),
      round(r_mult_val, 4)
    )
  }
  
  # 3. WYDRUK WYNIKÓW
  cat(sprintf("-------------- ANALIZA KORELACJI WIELORAKIEJ 
              (m = %d) ---------------\n", m))
  cat(sprintf("%-3s %-25s %-10s %-10s %-8s\n", "Nr", "Kombinacja", 
              "det(R)", "det(R*)", "Rw"))
  cat("----------------------------------------------------
      ----------------\n")
  
  for(i in 1:nrow(results)) {
    cat(sprintf("%-3d %-25s %-10.6f %-10.6f %-8.4f\n", 
                i, 
                results$Combination[i], 
                results$det_R[i], 
                results$det_R_star[i], 
                results$R_multiple[i]))
  }
  
  # Wybór najlepszej kombinacji dla danego m
  best_idx <- which.max(results$R_multiple)
  best_comb <- results$Combination[best_idx]
  max_r_mult <- results$R_multiple[best_idx]
  
  cat("------------------------------------------------
      --------------------")
  cat("\nNAJLEPSZA KOMBINACJA DO MODELU:\n")
  cat("Zestaw zmiennych:", best_comb, "\n\n")
  cat("Maksymalna wartość Rw:", round(max_r_mult, 4), "\n")
  cat("------------------------------------------------
      --------------------\n")
  
  return(invisible(results))
}

