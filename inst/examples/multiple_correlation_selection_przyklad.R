library(EconometRics)

dane_czekolady <- data.frame(
  a  = c(3, 1, 3, 4, 7, 4, 1, 1, 3.5, 4, 2, 2),
  b = c(3, 4, 3, 2, 3, 3, 5, 4, 5, 7, 4, 5),
  c = c(4, 5, 4, 4, 4, 4, 6, 5, 5, 5, 5, 5),
  d = c(4, 2, 4, 5, 5, 4, 1, 2, 3, 3, 3, 3),
  e = c(3, 2, 3, 4, 4, 4, 1, 2, 2, 2, 2, 2),
  f = c(2, 1, 3, 4, 6, 4, 1, 2, 3, 4, 3, 3),
  g = c(3, 1, 4, 4, 6, 5, 1, 2, 3, 4, 3, 3),
  h = c(3, 2, 3.5, 6, 7, 6, 1, 2, 4, 6, 3, 3)
)

multiple_correlation_selection(dane_czekolady, target_name = "a", m = 6)
