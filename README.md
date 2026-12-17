# EconometRics

Pakiet R z funkcjami wspomagającymi analizę ekonometryczną, opracowany
w ramach pracy inżynierskiej na Politechnice Lubelskiej.

Zawiera metody doboru zmiennych objaśniających, identyfikację postaci
analitycznej modelu oraz estymację parametrów i ocenę dopasowania.

## Instalacja

### Z GitHuba

Najpierw zainstaluj `remotes`, jeśli go jeszcze nie masz:

```r
install.packages("remotes")
```

Następnie:

```r
remotes::install_github("xxLejaqq/EconometRics")
library(EconometRics)
```

### Lokalnie

Z katalogu nadrzędnego wobec `EconometRics/`:

```r
install.packages("EconometRics", repos = NULL, type = "source")
library(EconometRics)
```

Albo bez instalacji, w trakcie pracy (wymaga pakietu `pkgload`):

```r
install.packages("pkgload")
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

## Funkcje

Większość funkcji przyjmuje ramkę danych, w której **pierwsza kolumna jest zmienną objaśnianą**, a pozostałe kolumny są zmiennymi objaśniającymi.

### `elimination_explanatory_vars(data, v_star = 0.1, alpha = 0.01)`

- `data` - ramka danych: pierwsza kolumna to $Y$, pozostałe to $X$.
- `v_star` - próg współczynnika zmienności $V_i$; zmienne spełniające $V_i \le v^*$ są usuwane jako zbyt mało zróżnicowane.
- `alpha` - poziom istotności; na jego podstawie wyznaczany jest krytyczny współczynnik korelacji $r_{kryt}$ z rozkładu $t$-Studenta.

Funkcja wypisuje macierz korelacji oraz listę zmiennych, dla których $|r_{yj}| > r_{kryt}$, czyli istotnie skorelowanych ze zmienną objaśnianą.

### `multiple_correlation_selection(data, target_name = "y", m = 2)`

- `data` - ramka danych ze zmiennymi.
- `target_name` - nazwa kolumny ze zmienną objaśnianą (domyślnie `"y"`).
- `m` - liczba zmiennych objaśniających w każdej analizowanej kombinacji.

Funkcja przegląda wszystkie kombinacje $m$-elementowe, dla każdej liczy współczynnik korelacji wielorakiej $R_w$ i wskazuje zestaw o najwyższej wartości. Zwraca niewidocznie tabelę wyników.

### `hellwig_selection(data)`

- `data` - ramka danych: pierwsza kolumna to $Y$, pozostałe to $X$.

Dla każdej kombinacji predyktorów liczy indywidualne pojemności informacyjne $h_{ij}$ oraz ich sumę $H_i$, a następnie wskazuje kombinację o maksymalnym $H_i$. Zwraca niewidocznie listę `list(best, H)`.

### `graph_elimination(data, alpha = 0.05)`

- `data` - ramka danych: pierwsza kolumna to $Y$, pozostałe to $X$.
- `alpha` - poziom istotności użyty do wyznaczenia krytycznej wartości współczynnika korelacji $r^*$.

Buduje graf powiązań, wyznacza jego składowe i z każdej wybiera jedną reprezentatywną zmienną. Wypisuje macierze korelacji oraz wynik eliminacji.

### `identify_model(x, y, pokaz = "najlepszy", kryterium = c("AIC", "BIC", "R2"))`

- `x` - wektor, macierz lub ramka danych ze zmiennymi objaśniającymi (może zawierać wiele kolumn).
- `y` - wektor zmiennej objaśnianej.
- `pokaz` - `"najlepszy"` pokazuje po jednym najlepszym wariancie każdej postaci modelu; każda inna wartość pokazuje wszystkie pary zmienna-postać.
- `kryterium` - według czego wybierany jest najlepszy model: `"AIC"` (domyślnie), `"BIC"` lub `"R2"`.

Funkcja testuje osiem postaci modelu dla każdej zmiennej i zwraca niewidocznie listę z tabelą wyników, najlepszym modelem oraz wyznaczonymi okresami dla modelu trygonometrycznego.

### `estimate_parameters(x, y, typ, alfa = 0.05, zmienna = NULL, T = NULL)`

- `x` - zmienna objaśniająca (wektor, macierz lub ramka danych).
- `y` - zmienna objaśniana.
- `typ` - postać modelu, np. `"Liniowy"` lub `"Trygonometryczny"` (pełna lista poniżej).
- `alfa` - poziom istotności używany do oceny, czy parametr jest statystycznie istotny.
- `zmienna` - nazwa kolumny z `x`, jeśli `x` ma wiele kolumn; `NULL` oznacza pierwszą kolumnę.
- `T` - okres modelu trygonometrycznego; `NULL` oznacza automatyczne wyznaczenie.

Funkcja szacuje parametry metodą MNK, wypisuje raport (parametry, błędy standardowe, istotność, miary jakości) i rysuje wykres dopasowania. Zwraca niewidocznie obiekt `lm`.

## Obsługiwane typy modeli

Argument `typ` funkcji `estimate_parameters` przyjmuje następujące wartości:

| Wartość | Postać modelu |
| --- | --- |
| `"Liniowy"` | $Y = \beta_0 + \beta_1 X$ |
| `"Hiperboliczny"` | $Y = \beta_0 + \beta_1 / X$ |
| `"Wykladniczy"` | $Y = \beta_0 e^{\beta_1 X}$ |
| `"Potegowy"` | $Y = \beta_0 X^{\beta_1}$ |
| `"Logarytmiczny"` | $Y = \beta_0 + \beta_1 \ln X$ |
| `"Paraboliczny"` | $Y = \beta_0 + \beta_1 X + \beta_2 X^2$ |
| `"Wielomianowy"` | $Y = \beta_0 + \beta_1 X + \beta_2 X^2 + \beta_3 X^3$ |
| `"Trygonometryczny"` | $Y = \beta_0 + \beta_1 \sin(2\pi X/T) + \beta_2 \cos(2\pi X/T)$ |

Funkcja `identify_model` testuje te same postaci automatycznie i wybiera
najlepszą według kryterium `AIC`, `BIC` lub `R2`. Dla modelu
trygonometrycznego argument `T` w `estimate_parameters` pozwala podać
okres; przy `T = NULL` jest on wyznaczany automatycznie na podstawie
rozpiętości zmiennej objaśniającej i liczebności próby.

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
