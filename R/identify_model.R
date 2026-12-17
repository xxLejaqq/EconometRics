# Indentyfikacja typu modelu strukturalnego

identify_model <- function(x, y, pokaz = "najlepszy", kryterium = c("AIC", "BIC", "R2")) {
  kryterium <- match.arg(kryterium)
  
  # 1. PRZYGOTOWANIE DANYCH I ZMIENNYCH
  if (is.matrix(x) && is.null(colnames(x))) colnames(x) <- paste0("x", seq_len(ncol(x)))
  df <- if (is.data.frame(x) || is.matrix(x)) as.data.frame(x) else data.frame(x = x)
  if (nrow(df) != length(y)) stop("x i y musza miec te sama liczbe obserwacji.")
  df$y <- as.numeric(y)
  zmienne <- setdiff(names(df), "y")
  
  n <- nrow(df)
  
  # 2. DEFINICJA FUNKCJI POMOCNICZYCH (METRYKI)
  calc_r2 <- function(actual, predicted) {
    if (any(is.na(predicted)) || any(is.infinite(predicted))) return(NA_real_)
    ss_res <- sum((actual - predicted)^2, na.rm = TRUE)
    ss_tot <- sum((actual - mean(actual))^2, na.rm = TRUE)
    if (ss_tot == 0) return(NA_real_)
    1 - (ss_res / ss_tot)
  }
  
  calc_rmse <- function(actual, predicted) {
    sqrt(mean((actual - predicted)^2, na.rm = TRUE))
  }
  
  calc_mae <- function(actual, predicted) {
    mean(abs(actual - predicted), na.rm = TRUE)
  }
  
  okres_T <- function(xi) {
    T_univ <- max(xi, na.rm = TRUE) - min(xi, na.rm = TRUE)
    if (T_univ == 0) T_univ <- 1
    if (length(xi) > 20) round(T_univ / 4, 2) else round(T_univ, 2)
  }
  
  # 3. PROCEDURA DOPASOWANIA RÓŻNYCH FORM FUNKCYJNYCH
  dopasuj_modele <- function(xi, y_val, T_freq) {
    tmp <- list()
    r2 <- c(); aic <- c(); bic <- c(); rmse <- c(); mae <- c()
    
    # Warunki dziedziny
    ok_hyp <- all(xi != 0, na.rm = TRUE)
    ok_log <- all(xi > 0, na.rm = TRUE)
    ok_y   <- all(y_val > 0, na.rm = TRUE)
    
    # Modele podstawowe
    m_lin   <- tryCatch(lm(y_val ~ xi), error = function(e) NULL)
    m_hyp   <- if (ok_hyp) tryCatch(lm(y_val ~ I(1/xi)), error = function(e) NULL) else NULL
    m_quad  <- tryCatch(lm(y_val ~ xi + I(xi^2)), error = function(e) NULL)
    m_wiel  <- tryCatch(lm(y_val ~ xi + I(xi^2) + I(xi^3)), error = function(e) NULL)
    m_trig  <- tryCatch(lm(y_val ~ sin(2 * pi * xi / T_freq) + cos(2 * pi * xi / T_freq)), error = function(e) NULL)
    
    if (!is.null(m_lin) && !anyNA(coef(m_lin)) && df.residual(m_lin) >= 1) {
      pred <- predict(m_lin)
      r2["Liniowy"] <- calc_r2(y_val, pred); aic["Liniowy"] <- AIC(m_lin); bic["Liniowy"] <- BIC(m_lin)
      rmse["Liniowy"] <- calc_rmse(y_val, pred); mae["Liniowy"] <- calc_mae(y_val, pred)
      tmp$Liniowy <- m_lin
    }
    if (!is.null(m_hyp) && !anyNA(coef(m_hyp)) && df.residual(m_hyp) >= 1) {
      pred <- predict(m_hyp)
      r2["Hiperboliczny"] <- calc_r2(y_val, pred); aic["Hiperboliczny"] <- AIC(m_hyp); bic["Hiperboliczny"] <- BIC(m_hyp)
      rmse["Hiperboliczny"] <- calc_rmse(y_val, pred); mae["Hiperboliczny"] <- calc_mae(y_val, pred)
      tmp$Hiperboliczny <- m_hyp
    }
    if (!is.null(m_quad) && !anyNA(coef(m_quad)) && df.residual(m_quad) >= 1) {
      pred <- predict(m_quad)
      r2["Paraboliczny"] <- calc_r2(y_val, pred); aic["Paraboliczny"] <- AIC(m_quad); bic["Paraboliczny"] <- BIC(m_quad)
      rmse["Paraboliczny"] <- calc_rmse(y_val, pred); mae["Paraboliczny"] <- calc_mae(y_val, pred)
      tmp$Paraboliczny <- m_quad
    }
    if (!is.null(m_wiel) && !anyNA(coef(m_wiel)) && df.residual(m_wiel) >= 1) {
      pred <- predict(m_wiel)
      r2["Wielomianowy"] <- calc_r2(y_val, pred); aic["Wielomianowy"] <- AIC(m_wiel); bic["Wielomianowy"] <- BIC(m_wiel)
      rmse["Wielomianowy"] <- calc_rmse(y_val, pred); mae["Wielomianowy"] <- calc_mae(y_val, pred)
      tmp$Wielomianowy <- m_wiel
    }
    if (!is.null(m_trig) && !anyNA(coef(m_trig)) && df.residual(m_trig) >= 1) {
      pred <- predict(m_trig)
      r2["Trygonometryczny"] <- calc_r2(y_val, pred); aic["Trygonometryczny"] <- AIC(m_trig); bic["Trygonometryczny"] <- BIC(m_trig)
      rmse["Trygonometryczny"] <- calc_rmse(y_val, pred); mae["Trygonometryczny"] <- calc_mae(y_val, pred)
      tmp$Trygonometryczny <- m_trig
    }
    
    if (ok_log) {
      m_log <- tryCatch(lm(y_val ~ log(xi)), error = function(e) NULL)
      if (!is.null(m_log) && !anyNA(coef(m_log)) && df.residual(m_log) >= 1) {
        pred <- predict(m_log)
        r2["Logarytmiczny"] <- calc_r2(y_val, pred); aic["Logarytmiczny"] <- AIC(m_log); bic["Logarytmiczny"] <- BIC(m_log)
        rmse["Logarytmiczny"] <- calc_rmse(y_val, pred); mae["Logarytmiczny"] <- calc_mae(y_val, pred)
        tmp$Logarytmiczny <- m_log
      }
    }
    
    popr_ll <- 2 * sum(log(y_val), na.rm = TRUE)
    
    if (ok_y) {
      m_exp <- tryCatch(lm(log(y_val) ~ xi), error = function(e) NULL)
      if (!is.null(m_exp) && !anyNA(coef(m_exp)) && df.residual(m_exp) >= 1) {
        smear <- mean(exp(residuals(m_exp)), na.rm = TRUE)
        pred <- exp(predict(m_exp)) * smear
        r2["Wykladniczy"] <- calc_r2(y_val, pred)
        aic["Wykladniczy"] <- AIC(m_exp) + popr_ll
        bic["Wykladniczy"] <- BIC(m_exp) + popr_ll
        rmse["Wykladniczy"] <- calc_rmse(y_val, pred); mae["Wykladniczy"] <- calc_mae(y_val, pred)
        tmp$Wykladniczy <- m_exp
      }
    }
    
    if (ok_log && ok_y) {
      m_pow <- tryCatch(lm(log(y_val) ~ log(xi)), error = function(e) NULL)
      if (!is.null(m_pow) && !anyNA(coef(m_pow)) && df.residual(m_pow) >= 1) {
        smear <- mean(exp(residuals(m_pow)), na.rm = TRUE)
        pred <- exp(predict(m_pow)) * smear
        r2["Potegowy"] <- calc_r2(y_val, pred)
        aic["Potegowy"] <- AIC(m_pow) + popr_ll
        bic["Potegowy"] <- BIC(m_pow) + popr_ll
        rmse["Potegowy"] <- calc_rmse(y_val, pred); mae["Potegowy"] <- calc_mae(y_val, pred)
        tmp$Potegowy <- m_pow
      }
    }
    
    return(list(r2 = r2, aic = aic, bic = bic, rmse = rmse, mae = mae, modele = tmp))
  }
  
  # 4. PĘTLA OBLICZENIOWA DLA WSZYSTKICH ZMIENNYCH
  wiersze <- list(); T_lista <- list()
  
  for (col in zmienne) {
    sub_df <- df[complete.cases(df[, c(col, "y")]), ]
    if (nrow(sub_df) < 5) { warning("Zmienna ", col, ": za malo obserwacji, pomijam."); next }
    
    xi <- sub_df[[col]]
    y_val <- sub_df$y
    T_freq <- okres_T(xi)
    T_lista[[col]] <- T_freq
    
    res <- dopasuj_modele(xi, y_val, T_freq)
    
    for (m_name in names(res$r2)) {
      klucz <- if (length(zmienne) > 1) paste0(col, ".", m_name) else m_name
      wiersze[[klucz]] <- data.frame(
        Klucz = klucz, Zmienna = col, Model = m_name,
        R2 = res$r2[m_name], AIC = res$aic[m_name], BIC = res$bic[m_name],
        RMSE = res$rmse[m_name], MAE = res$mae[m_name],
        stringsAsFactors = FALSE
      )
    }
  }
  
  if (length(wiersze) == 0) stop("Nie udalo sie dopasowac zadnego modelu.")
  tab <- do.call(rbind, wiersze); rownames(tab) <- NULL
  
  tab <- tab[order(if (kryterium == "R2") -tab$R2 else tab[[kryterium]]), , drop = FALSE]
  rownames(tab) <- NULL
  najlepszy_klucz <- tab$Klucz[1]
  
  tab_pokaz <- if (pokaz == "najlepszy") tab[!duplicated(tab$Model), , drop = FALSE] else tab
  etykiety  <- tab_pokaz$Model
  
  b_r2   <- which.max(tab_pokaz$R2);   b_aic  <- which.min(tab_pokaz$AIC)
  b_bic  <- which.min(tab_pokaz$BIC);  b_rmse <- which.min(tab_pokaz$RMSE)
  b_mae  <- which.min(tab_pokaz$MAE)
  
  # 5. WYDRUK RANKINGU I PORÓWNANIE MODELI
  cat("------------------------- RANKING MODELI - POROWNANIE --------------------------\n")
  cat(sprintf("\n%-22s %10s %10s %10s %10s %10s\n", "Model", "R^2", "AIC", "BIC", "RMSE", "MAE"))
  cat("--------------------------------------------------------------------------------\n")
  
  for (i in seq_len(nrow(tab_pokaz))) {
    r <- tab_pokaz[i, ]
    r2_val   <- if (i == b_r2)   sprintf("[%s]", round(r$R2, 4))   else sprintf(" %s", round(r$R2, 4))
    aic_val  <- if (i == b_aic)  sprintf("[%s]", round(r$AIC, 2))  else sprintf(" %s", round(r$AIC, 2))
    bic_val  <- if (i == b_bic)  sprintf("[%s]", round(r$BIC, 2))  else sprintf(" %s", round(r$BIC, 2))
    rmse_val <- if (i == b_rmse) sprintf("[%s]", round(r$RMSE, 4)) else sprintf(" %s", round(r$RMSE, 4))
    mae_val  <- if (i == b_mae)  sprintf("[%s]", round(r$MAE, 4))  else sprintf(" %s", round(r$MAE, 4))
    cat(sprintf("%-22s %10s %10s %10s %10s %10s\n", etykiety[i], r2_val, aic_val, bic_val, rmse_val, mae_val))
  }
  cat("--------------------------------------------------------------------------------\n")
  cat("[ ] - najlepsza wartosc w kolumnie\n")
  
  b <- tab[1, ]
  cat("\n")
  cat("Najlepszy model (wg ", kryterium, "): ", b$Model, "\n", sep = "")
  cat(sprintf("  R^2   = %s\n", round(b$R2, 4)))
  cat(sprintf("  AIC   = %s\n", round(b$AIC, 2)))
  cat(sprintf("  BIC   = %s\n", round(b$BIC, 2)))
  cat(sprintf("  RMSE  = %s\n", round(b$RMSE, 4)))
  cat(sprintf("  MAE   = %s\n", round(b$MAE, 4)))
  cat("\n")
  
  return(invisible(list(
    tabela = tab, najlepszy = najlepszy_klucz, najlepszy_typ = b$Model,
    najlepsza_zmienna = b$Zmienna, kryterium = kryterium, T_freq = T_lista
  )))
}
