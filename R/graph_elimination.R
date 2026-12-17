graph_elimination <- function(data, alpha = 0.05) {
  
  
  # 1. PRZYGOTOWANIE DANYCH I PARAMETRÓW
  # Zakładamy, że pierwsza kolumna to Y, reszta to X
  n <- nrow(data)
  t_alfa <- qt(1 - alpha/2, n - 2)
  r_star <- sqrt(t_alfa^2 / (t_alfa^2 + n - 2))
  
  # 2. MACIERZE KORELACJI
  # X-y to wszystko poza pierwszą kolumną
  R <- cor(data[, -1])
  # R0 to korelacja pierwszej kolumny z pozostałymi
  R0 <- cor(data)[1, -1]
  
  # 3. MACIERZ ZREDUKOWANA
  R_reduced <- R
  R_reduced[abs(R) < r_star] <- 0
  diag(R_reduced) <- 0
  
  # 4. STOPNIE WIERZCHOŁKÓW
  degrees <- rowSums(R_reduced != 0)
  
  # 5. WIZUALIZACJA GRAFU
  # Tworzymy graf z macierzy z wagami (wartościami korelacji)
  g <- igraph::graph_from_adjacency_matrix(R_reduced, mode = "undirected", 
                                   weighted = TRUE)
  
  # Ustawienie estetyki
  igraph::V(g)$label.color <- "#251714" # Kolor napisów na wierzchołkach
  igraph::V(g)$color <- "#d9636c"       # Kolor wierzchołków
  igraph::V(g)$size <- 30
  igraph::V(g)$label.font <- 2
  
  # Etykiety na krawędziach (wartości korelacji)
  igraph::E(g)$label <- round(igraph::E(g)$weight, 2)
  igraph::E(g)$label.color <- "black"
  igraph::E(g)$color <- "gray80"
  igraph::E(g)$width <- 2
  
  plot(g, main = paste("Graf powiązań istotnych statystycznie 
    r* =", r_star, ")"))
  
  # 6. WYBÓR ZMIENNYCH
  clusters <- igraph::components(g)$membership
  wybrane <- c()
  
  for (i in unique(clusters)) {
    zmienne_w_peku <- names(clusters[clusters == i])
    najlepsza <- zmienne_w_peku[which.max
                                (abs(R0[zmienne_w_peku]))]
    wybrane <- c(wybrane, najlepsza)
  }
  
  # 7. WYDRUK WYNIKÓW
  cat("--------------- PODSTAWOWE STATYSTYKI --------------\n")
  cat("Statystyki: n =", n, "| t_alfa =", t_alfa, "| r* =", 
      r_star, "\n\n")
  
  cat("--------------- WEKTOR KORELACJI R0 ----------------\n")
  print(R0)
  cat("\n")
  
  cat("----------- ANALIZA STOPNI WIERZCHOŁKÓW ------------\n")
  for(i in seq_along(degrees)) {
    cat("Zmienna:", sprintf("%-4s", names(degrees)[i]), 
        "| Liczba powiązań (stopień):", degrees[i], "\n")
  }
  cat("\n")
  
  cat("---------------- MACIERZ KORELACJI -----------------\n")
  print(R)
  cat("\n")
  
  cat("---------------- MACIERZ ZREDUKOWANA ---------------\n")
  print(R_reduced)
  cat("\n")
  
  cat("----------------- WYNIK ELIMINACJI -----------------\n")
  cat("Zmienne wybrane do modelu:", paste(wybrane, collapse = 
                                            ", "), "\n")
}

