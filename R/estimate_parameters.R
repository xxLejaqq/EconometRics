# Szacowanie parametrów modelu strukturalnego i błędów modelu

estimate_parameters <- function(x, y, typ, alfa = 0.05, zmienna = NULL, T = NULL) {
  
  
  # 1. PRZYGOTOWANIE DANYCH I PARAMETRÓW OKRESOWOŚCI
  if (is.matrix(x) && is.null(colnames(x))) colnames(x) <- paste0("x", seq_len(ncol(x)))
  df <- if (is.data.frame(x) || is.matrix(x)) as.data.frame(x) else data.frame(x = x)
  if (nrow(df) != length(y)) stop("x i y musza miec te sama liczbe obserwacji.")
  df$y <- as.numeric(y)
  
  czysta_forma <- sub("^.*\\.", "", typ)
  zm_z_typu    <- if (grepl("\\.", typ)) sub("\\.[^.]*$", "", typ) else NULL
  
  x_name <- if (!is.null(zmienna)) zmienna else if (!is.null(zm_z_typu)) zm_z_typu else names(df)[1]
  if (!x_name %in% names(df)) stop("Nie ma zmiennej '", x_name, "' w danych.")
  
  sub_df <- df[complete.cases(df[, c(x_name, "y")]), ]
  n <- nrow(sub_df)
  xi <- sub_df[[x_name]]
  y_val <- sub_df$y
  
  if (!is.null(T)) {
    if (!is.numeric(T) || length(T) != 1 || !is.finite(T) || T <= 0)
      stop("T musi byc dodatnia liczba.")
    T_freq <- T
  } else {
    T_univ <- max(xi, na.rm = TRUE) - min(xi, na.rm = TRUE)
    if (T_univ == 0) T_univ <- 1
    T_freq <- if (n > 20) round(T_univ / 4, 2) else round(T_univ, 2)
  }
  
  # Dynamiczna budowa formuły
  f_ml <- switch(czysta_forma,
                 "Liniowy"          = as.formula(paste("y ~", x_name)),
                 "Hiperboliczny"    = as.formula(paste("y ~ I(1 /", x_name, ")")),
                 "Wykladniczy"      = as.formula(paste("log(y) ~", x_name)),
                 "Potegowy"         = as.formula(paste("log(y) ~ log(", x_name, ")")),
                 "Logarytmiczny"    = as.formula(paste("y ~ log(", x_name, ")")),
                 "Paraboliczny"       = as.formula(paste("y ~", x_name, "+ I(", x_name, "^2)")),
                 "Wielomianowy"     = as.formula(paste("y ~", x_name, "+ I(", x_name, "^2) + I(", x_name, "^3)")),
                 "Trygonometryczny" = as.formula(sprintf(
                   "y ~ sin(2 * pi * %s / %.10g) + cos(2 * pi * %s / %.10g)", x_name, T_freq, x_name, T_freq
                 ))
  )
  
  model <- lm(f_ml, data = sub_df)
  
  # 3. EKSTRAKCJA STATYSTYK I PARAMETRÓW
  s <- summary(model)
  coef_table <- s$coefficients
  
  estymatory   <- coef_table[, 1]
  se_parametry <- coef_table[, 2]
  v_parametry  <- (se_parametry / abs(estymatory)) * 100
  b0 <- estymatory[1]
  
  log_y <- czysta_forma %in% c("Wykladniczy", "Potegowy")
  smear <- if (log_y) mean(exp(residuals(model)), na.rm = TRUE) else 1
  pred_orig <- if (log_y) exp(predict(model)) * smear else predict(model)
  
  ss_res <- sum((y_val - pred_orig)^2, na.rm = TRUE)
  ss_tot <- sum((y_val - mean(y_val))^2, na.rm = TRUE)
  r2_orig <- if (ss_tot == 0) NA_real_ else 1 - (ss_res / ss_tot)
  se_losowy <- sqrt(ss_res / (n - nrow(coef_table)))
  
  # Postacie analityczne
  wzory_z_podstawieniem <- list(
    Liniowy          = sprintf("y = %.4f + %.4f * %s", b0, estymatory[2], x_name),
    Hiperboliczny    = sprintf("y = %.4f + %.4f * (1/%s)", b0, estymatory[2], x_name),
    Wykladniczy      = sprintf("y = exp(%.4f) * exp(%.4f * %s)", b0, estymatory[2], x_name),
    Potegowy         = sprintf("y = exp(%.4f) * %s^(%.4f)", b0, x_name, estymatory[2]),
    Logarytmiczny    = sprintf("y = %.4f + %.4f * ln(%s)", b0, estymatory[2], x_name),
    Paraboliczny       = sprintf("y = %.4f + %.4f * %s + %.4f * %s^2", 
                               estymatory[1], estymatory[2], x_name, if(length(estymatory)>=3) estymatory[3] else 0, x_name),
    Wielomianowy     = sprintf("y = %.4f + %.4f * %s + %.4f * %s^2 + %.4f * %s^3",
                               estymatory[1], estymatory[2], x_name, 
                               if(length(estymatory)>=3) estymatory[3] else 0, x_name, 
                               if(length(estymatory)>=4) estymatory[4] else 0, x_name),
    Trygonometryczny = sprintf("y = %.4f + %.4f*sin(2*pi*%s/%.2f) + %.4f*cos(2*pi*%s/%.2f)",
                               estymatory[1],
                               if(length(estymatory)>=2) estymatory[2] else 0, x_name, T_freq, 
                               if(length(estymatory)>=3) estymatory[3] else 0, x_name, T_freq)
  )
  
  # 4. WYDRUK RAPORTU
  cat("--------- ANALIZA EKONOMETRYCZNA MODELU:", toupper(czysta_forma), " ---------\n")
  cat("Postac modelu:\n  ", wzory_z_podstawieniem[[czysta_forma]], "\n")
  if (log_y) {
    cat("  (prognoza na skali y ze korekta Smearingu Duana: smear =", round(smear, 4), ")\n")
  }
  
  cat("\nParametry modelu:\n")
  cat("------------------------------------------------------------\n")
  cat(sprintf("  %-12s %-10s %-10s %-10s %s\n", 
              "Parametr", "Estymator", "Blad Std.", "Blad wzgl.", "Istotnosc"))
  cat("------------------------------------------------------------\n")
  
  etykiety <- switch(czysta_forma,
                     Liniowy          = c("beta_0", "beta_1 (x)"),
                     Hiperboliczny    = c("beta_0", "beta_1 (1/x)"),
                     Paraboliczny       = c("beta_0", "beta_1 (x)", "beta_2 (x^2)"),
                     Wielomianowy     = c("beta_0", "beta_1 (x)", "beta_2 (x^2)", "beta_3 (x^3)"),
                     Trygonometryczny = c("beta_0", "beta_1 (sin)", "beta_2 (cos)"),
                     Logarytmiczny    = c("beta_0", "beta_1 (ln)"),
                     Wykladniczy      = c("beta_0", "beta_1 (x)"),
                     Potegowy         = c("beta_0", "beta_1 (ln)"))
  
  for (i in seq_len(nrow(coef_table))) {
    istotnosc <- ifelse(coef_table[i, 4] < alfa, "ISTOTNY", "nieistotny")
    cat(sprintf("  %-12s %-10.4f %-10.4f %-10.2f%% %s\n",
                etykiety[i], estymatory[i], se_parametry[i], v_parametry[i], istotnosc))
  }
  
  cat("------------------------------------------------------------\n")
  cat("\nMetryki jakosci modelu (na skali oryginalnej):\n")
  cat("------------------------------------------------------------\n")
  cat("Blad standardowy skladnika losowego (Se):", round(se_losowy, 4), "\n")
  cat("Wspolczynnik determinacji R^2:", round(r2_orig, 4), "\n")
  cat("Wspolczynnik zmiennosci losowej (Ve):", round((se_losowy / mean(y_val)) * 100, 2), "%\n")
  cat("------------------------------------------------------------\n")
  
  # 6. WIZUALIZACJA (WYKRES GGPLOT2)
  kolory <- c(
    "Liniowy"         = "#AEC7E8FF", 
    "Potegowy"        = "#FFBB78FF", 
    "Wykladniczy"     = "#98DF8AFF", 
    "Logarytmiczny"   = "#FF9896FF", 
    "Paraboliczny"      = "#C5B0D5FF", 
    "Wielomianowy"    = "#C5B0D5FF", 
    "Hiperboliczny"   = "#F7B6D2FF", 
    "Trygonometryczny"= "#9EDAE5FF"
  )
  
  x_seq_vals <- seq(min(xi, na.rm = TRUE), max(xi, na.rm = TRUE), length.out = 200)
  x_seq_df <- data.frame(x_seq_vals)
  colnames(x_seq_df) <- x_name
  
  pred_y <- if (log_y) exp(predict(model, newdata = x_seq_df)) * smear else predict(model, newdata = x_seq_df)
  x_seq_df$pred_y <- pred_y
  
  p <- ggplot2::ggplot(sub_df, ggplot2::aes(x = .data[[x_name]], y = y)) +
    ggplot2::geom_point(alpha = 0.7, size = 2, color = "#2C2C2C") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = paste("Model ekonometryczny:", czysta_forma), x = x_name, y = "y") +
    ggplot2::geom_line(data = x_seq_df, ggplot2::aes(x = .data[[x_name]], y = pred_y), 
              color = kolory[czysta_forma], linewidth = 1.4)
  
  print(p)
  
  return(invisible(model))
}
