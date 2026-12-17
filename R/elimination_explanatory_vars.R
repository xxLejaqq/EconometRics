elimination_explanatory_vars <- function(data, v_star = 0.1, alpha = 0.01) {
  
  # Pobieramy nazwy potencjalnych zmiennych objaśniających 
  # (wszystkie poza Y)
  zmienne_x <- names(data)[-1]
  n <- nrow(data)
  
  # 1. ELIMINACJA ZMIENNYCH OBJAŚNIAJĄCYCH
  # Obliczamy V_i
  calc_vi <- function(x) {
    srednia <- mean(x)
    sigma <- sqrt(sum((x - srednia)^2) / length(x))
    return(sigma / abs(srednia))
  }
  
  v_factors <- sapply(data[-1], calc_vi)
  
  # Identyfikacja na podstawie nierówności: V_i <= v_star
  explanatory_vars <- names(v_factors[v_factors <= v_star])
  
  
  # Usuwanie zmiennych objaśniających
  data_clean <- if(length(explanatory_vars) > 0) {
    data[, !(names(data) %in% explanatory_vars)]
  } else {
    data
  }
  
  # 2. ANALIZA KORELACJI I ISTOTNOŚCI (r*)
  correlations <- cor(data_clean)
  
  # Wyznaczenie wartości krytycznej r_kryt (z rozkładu t-Studenta)
  t_val <- qt(1 - alpha/2, df = n - 2)
  r_kryt <- sqrt(t_val^2 / (t_val^2 + n - 2))
  
  # Wybór zmiennych silnie skorelowanych z Y 
  #(zakładamy, że Y to 1. kolumna)
  correlations_y <- correlations[1, -1]
  model_variables <- names(correlations_y[abs(correlations_y) 
                                          > r_kryt])
  
  cat("----------- ANALIZA ZMIENNOŚCI -----------\n")
  cat("Współczynniki zmienności (V_i):\n")
  print(v_factors)
  cat("\nZmienne objaśniające (V_i <= ", v_star, "):\n")
  cat(if(length(explanatory_vars) > 0) paste(explanatory_vars, 
                                             collapse = ", ") else "Brak", "\n\n")
  
  cat("----------- ANALIZA KORELACJI ------------\n")
  cat("Macierz korelacji:\n")
  print(correlations)
  
  cat("\nWartość krytyczna dla korelacji (r_kryt):", r_kryt, "\n")
  cat("\nZmienne wybrane do modelu (|r_yj| > r_kryt):\n")
  cat(if(length(model_variables) > 0) paste(model_variables, 
                                            collapse = ", ") else "Brak", "\n")
}

