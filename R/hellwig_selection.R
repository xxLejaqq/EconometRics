hellwig_selection <- function(data) {
  
  # 1. PRZYGOTOWANIE DANYCH
  y_name <- names(data)[1]
  x_names <- names(data)[-1]
  n_vars <- length(x_names)
  
  # 2. MACIERZE KORELACJI
  R_all <- cor(data, use = "complete.obs")
  R0 <- R_all[1, -1]
  Rmat <- R_all[-1, -1]
  
  # 3. GENEROWANIE WSZYSTKICH KOMBINACJI
  combos <- unlist(lapply(1:n_vars, function(k) {
    combn(x_names, k, simplify = FALSE)
  }), recursive = FALSE)
  
  # 4. OBLICZANIE POJEMNOŚCI H
  h_results <- sapply(combos, function(combo) {
    h_values <- sapply(combo, function(xj) {
      numerator <- R0[xj]^2
      others <- combo[combo != xj]
      denominator <- 1 + sum(abs(Rmat[xj, others]))
      return(numerator / denominator)
    })
    return(sum(h_values))
  })
  
  # 5. WYDRUK WYNIKÓW
  cat("------- METODA HELLWIGA (DOBÓR ZMIENNYCH) --------\n")
  cat("Zmienna objaśniana (Y):", y_name, "\n\n")
  
  cat("--------------- WEKTOR KORELACJI R0 --------------\n")
  for(i in seq_along(R0)) {
    cat(sprintf("%-15s | %.4f\n", names(R0)[i], R0[i]))
  }
  cat("\n")
  
  cat("--------------- MACIERZ KORELACJI R --------------\n")
  print(round(Rmat, 4))
  cat("\n")
  
  cat("----------- RANKING WSZYSTKICH KOMBINACJI --------\n")
  cat(sprintf("%-8s %-30s %-10s\n", "Nr", "Zmienne", "Wartość H"))
  cat("--------------------------------------------------\n")
  
  for(i in seq_along(combos)) {
    comb_text <- paste0("[", paste(combos[[i]], 
                                   collapse = ", "), "]")
    cat(sprintf("H_%-6d %-30s | %.4f\n", i, comb_text, 
                h_results[i]))
  }
  cat("--------------------------------------------------\n\n")
  
  # 6. WYNIK OPTYMALNY
  best_idx <- which.max(h_results)
  best_text <- paste0("[", paste(combos[[best_idx]], 
                                 collapse = ", "), "]")
  
  cat("---------------- WYNIK OPTYMALNY -----------------\n")
  cat(sprintf("Najlepszy zestaw: H_%d %s\n", best_idx, best_text))
  cat("Maksymalna wartość H:", round(h_results[best_idx], 4), "\n")
  cat("--------------------------------------------------\n")
  
  return(invisible(list(best = combos[[best_idx]], 
                        H = h_results[best_idx])))
}

