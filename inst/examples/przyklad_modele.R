library(EconometRics)

# Przykład modelu liniowego

library(PBImisc)
data(heights)

identify_model(x = heights$Wife, y = heights$Husband)

estimate_parameters(x = heights$Wife, y = heights$Husband, 
  typ = "Liniowy")

# Przykład modelu potęgowy

dane_eksport <- data.frame(
  X = c(119, 122, 140, 100, 110, 140, 170, 180, 180, 210, 280),
  Y = c(5.6, 5.7, 5.9, 4.9, 4.9, 5.5, 5.9, 6.7, 6.8, 7.9, 9.5))

identify_model(x = dane_eksport$X, y = dane_eksport$Y)

estimate_parameters(x = dane_eksport$X, y = dane_eksport$Y, 
                    typ = "Potegowy")

# Przykład modelu wykładniczego

dane_wykl <- data.frame(x = 1:20, y = c(3.04, 3.32, 3.60, 4.05, 4.48, 4.95, 5.43,
  6.06, 6.68, 7.95, 8.66, 9.02, 9.97, 11.64, 12.93, 13.46,14.28, 16.44, 18.31, 20.02))

identify_model(x = dane_wykl$x, y = dane_wykl$y)

estimate_parameters(x = dane_wykl$x, y = dane_wykl$y, 
  typ = "Wykladniczy")

# Przykład modelu logarytmicznego

dane_zywnosc <- data.frame(
  X = c(382, 388, 391, 415, 456, 460, 472, 478, 494, 516, 525, 554,
        575, 579, 585, 586, 590, 608, 610, 616, 618, 623, 627, 630, 635,
        640, 648, 650, 655, 662, 663, 677, 680, 690, 695, 695, 695, 720,
        721, 730, 731, 733, 745, 751, 752, 752, 769, 773, 773, 775, 785,
        788, 790, 795, 801),
  Y = c(217, 196, 303, 270, 325, 260, 300, 325, 336, 345, 325, 362,
        315, 355, 325, 370, 390, 420, 410, 383, 315, 267, 420, 300, 410,
        220, 403, 350, 390, 385, 470, 322, 540, 433, 295, 340, 500, 450,
        415, 540, 360, 450, 395, 430, 332, 397, 446, 480, 352, 410, 380,
        610, 530, 360, 305))

identify_model(x = dane_zywnosc$X, y = dane_zywnosc$Y)

estimate_parameters(x = dane_zywnosc$X, y = dane_zywnosc$Y, 
                    typ = "Logarytmiczny")

# Przykład modelu parabolicznego

dane_kina <- data.frame( t = c(1, 2, 3, 4, 5, 7, 8, 9, 10, 11),
  Y = c(185, 203, 215, 221, 231, 225, 223, 209, 193, 175))

identify_model(x = dane_kina$t, y = dane_kina$Y)

estimate_parameters(x = dane_kina$t, y = dane_kina$Y, 
  typ = "Paraboliczny")

# Przykład modelu wielomianowego

dane_koszt_calk <- data.frame(X = 1:10,Y = c(193, 226, 240, 244, 257, 
  260, 274, 297, 350, 420))

identify_model(x = dane_koszt_calk$X, y = dane_koszt_calk$Y)

estimate_parameters(x = dane_koszt_calk$X, y = dane_koszt_calk$Y, 
  typ = "Wielomianowy")

# Przykład modelu hiperbolicznego

dane_koszty <- data.frame(
  X = c(1, 1.3, 2.2, 2.6, 5.1, 9.8, 12.6, 18.5, 24.5, 50.8, 95),
  Y = c(130, 126, 120, 115, 110, 108, 112, 110, 106, 106, 110)
)

identify_model(x = dane_koszty$X, y = dane_koszty$Y)

estimate_parameters(x = dane_koszty$X, y = dane_koszty$Y, 
                    typ = "Hiperboliczny")

# Przykład modelu trygonometrycznego

dane_energia <- data.frame(t = 1:12, Y = c(301088, 290312, 
                                           285334, 292386, 286131, 266920,250796, 233755, 263373, 274233, 
                                           278115, 291084))

identify_model(x = dane_energia$t, y = dane_energia$Y)

estimate_parameters(x = dane_energia$t, y = dane_energia$Y,
                    typ = "Trygonometryczny", T = 12)
