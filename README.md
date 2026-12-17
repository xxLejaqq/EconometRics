# EconometRics

Pakiet R z funkcjami wspomagającymi analizę ekonometryczną, opracowany
w ramach pracy inżynierskiej na Politechnice Lubelskiej.

Zawiera metody doboru zmiennych objaśniających, identyfikację postaci
analitycznej modelu oraz estymację parametrów i ocenę dopasowania.

## Instalacja

### Z GitHuba

```r
devtools::install_github("xxLejaqq/EconometRics")
library(EconometRics)
```

### Lokalnie

Z katalogu nadrzędnego wobec `EconometRics/`:

```r
install.packages("EconometRics", repos = NULL, type = "source")
library(EconometRics)
```

Albo bez instalacji, w trakcie pracy:

```r
pkgload::load_all("EconometRics")
```

## Szybki start

```r
library(EconometRics)

# przykład modelu liniowego
x <- c(1, 2, 3, 4, 5, 6, 7, 8)
y <- c(2.1, 4.0, 5.8, 8.2, 10.1, 11.9, 14.2, 15.8)

identify_model(x = x, y = y)
estimate_parameters(x = x, y = y, typ = "Liniowy")
```

Model trygonometryczny z jawnie podanym okresem:

```r
t <- 1:12
energia <- c(301088, 290312, 285334, 292386, 286131, 266920,
              250796, 233755, 263373, 274233, 278115, 291084)

# porównanie konkurencyjnych postaci modelu
identify_model(x = t, y = energia)

# estymacja wybranego modelu; T = 12 wymusza okres roczny
estimate_parameters(x = t, y = energia,
                    typ = "Trygonometryczny", T = 12)
```

## Funkcje

| Funkcja | Opis |
| --- | --- |
| `elimination_explanatory_vars(data, v_star = 0.1, alpha = 0.01)` | eliminacja zmiennych o niskiej zmienności |
| `multiple_correlation_selection(data, target_name = "y", m = 2)` | analiza współczynników korelacji wielorakiej |
| `hellwig_selection(data)` | metoda Hellwiga |
| `graph_elimination(data, alpha = 0.05)` | metoda analizy grafu |
| `identify_model(x, y, pokaz = "najlepszy", kryterium = c("AIC", "BIC", "R2"))` | identyfikacja postaci modelu |
| `estimate_parameters(x, y, typ, alfa = 0.05, zmienna = NULL, T = NULL)` | estymacja parametrów i raport diagnostyczny |

## Obsługiwane typy modeli

Funkcja `estimate_parameters` przyjmuje argument `typ` o wartościach:

- `"Liniowy"`
- `"Hiperboliczny"`
- `"Wykladniczy"`
- `"Potegowy"`
- `"Logarytmiczny"`
- `"Paraboliczny"`
- `"Wielomianowy"`
- `"Trygonometryczny"`

Funkcja `identify_model` testuje te same postaci automatycznie i wybiera
najlepszą według kryterium `AIC`, `BIC` lub `R2`. Dla modelu
trygonometrycznego argument `T` w `estimate_parameters` pozwala podać
okres; przy `T = NULL` jest on wyznaczany automatycznie.

## Struktura

```
EconometRics/
├── DESCRIPTION
├── NAMESPACE
├── README.md
├── .gitignore
├── .gitattributes
├── R/
│   ├── elimination_explanatory_vars.R    # metoda eliminacji zmiennych objaśniających
│   ├── multiple_correlation_selection.R  # analiza współczynników korelacji wielorakiej
│   ├── hellwig_selection.R               # metoda Hellwiga
│   ├── graph_elimination.R               # metoda analizy grafu
│   ├── identify_model.R                  # identify_model
│   └── estimate_parameters.R             # estimate_parameters
├── man/
│   └── EconometRics-package.Rd
└── inst/
    └── examples/
        ├── elimination_explanatory_vars_przyklad.R
        ├── multiple_correlation_selection_przyklad.R
        ├── hellwig_selection_przyklad.R
        ├── graph_elimination_przyklad.R
        └── przyklad_modele.R             # przykłady wywołań dla ośmiu postaci modelu
```

## Uwagi

- Dokumentacja `man/` obejmuje na razie tylko opis pakietu; dokumentacja
  poszczególnych funkcji wymaga uzupełnienia (np. przez roxygen2).
- Zależności `ggplot2` i `igraph` są zadeklarowane w DESCRIPTION, a funkcje
  wywołują je przez `ggplot2::` i `igraph::`.
- Przykłady znajdują się w `inst/examples/` i są samodzielne - zawierają
  własne dane testowe.

## Licencja

GPL-3.
