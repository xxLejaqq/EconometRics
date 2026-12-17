library(EconometRics)

dane_przyklad_1 <- data.frame(
  Y  = c(10, 10, 16, 16, 12, 14, 20, 20, 20, 22),
  X1 = c(6, 6, 10, 10, 8, 10, 12, 12, 12, 14),
  X2 = c(8, 8, 12, 12, 8, 8, 14, 16, 16, 18),
  X3 = c(14, 14, 18, 18, 18, 18, 24, 24, 26, 26),
  X4 = c(12, 12, 12, 14, 10, 12, 14, 12, 12, 10)
)

elimination_explanatory_vars(dane_przyklad_1 , v_star = 0.15, alpha = 0.01)
