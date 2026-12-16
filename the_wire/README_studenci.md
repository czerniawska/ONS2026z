# Sieci organizacyjne: The Wire, sezon 1
## Skrypt dla studentów (3 zajęcia × 90 min)

### O module

Analizujemy sieć rozmów postaci z 1. sezonu serialu *The Wire* jako studium przypadku sieci organizacyjnych. Idziemy od opisu (silosy, centralność), przez pozycje (brokerzy, luki strukturalne), do modeli statystycznych (QAP, ERGM, latent space, SBM).

**Dane:** `the-wire-network.csv`, czyli 1106 interakcji werbalnych z 13 odcinków. Każdy wiersz to jedna rozmowa w scenie: kto (`Vertex 1`) z kim (`Vertex 2`), w którym odcinku (`Episode`) i jak (`Speech Type`: na żywo, telefon, radio, pager).

---

### Przed pierwszymi zajęciami

1. Zainstaluj R (≥ 4.1) i RStudio.
2. Zainstaluj pakiety (raz):

```r
install.packages(c("igraph", "statnet", "ergm", "sna", "network",
                   "ggraph", "ggplot2", "intergraph", "tidygraph",
                   "dplyr", "tibble", "readr", "tidyr", "patchwork",
                   "latentnet", "sbm", "ggforce"))
```

3. Wszystkie pliki z tego folderu trzymaj w **jednym** katalogu i ustaw go jako katalog roboczy (`Session → Set Working Directory → To Source File Location`).

---

### Pliki i kolejność

| Plik | Zajęcia | Co robi |
|---|---|---|
| `00_dane_thewire.R` | 1 | Czyści dane i zapisuje `thewire_data.RData`. **Uruchom pierwszy, w całości.** |
| `00b_siec_odcinka.R` | 1 | Rozgrzewka: sieć odcinka, który obejrzeliście. Ustaw `EPIZOD`. |
| `01_silosy_hierarchia.R` | 1 | Warsztaty 1–2: silosy (E-I index), centralność vs. ranga |
| `02_brokerzy_pozycje.R` | 2 | Warsztaty 3–5: constraint, Gould-Fernandez, sieci dwudzielne |
| `03_modele_qap_ergm_lsm.R` | 3 | Warsztaty 6–8: QAP, ERGM, latent space, SBM |

Uruchamiaj kod **sekcja po sekcji**, nie cały naraz. Każdy warsztat zaczyna się od pytania badawczego: przeczytaj je przed uruchomieniem kodu. Na końcu każdego warsztatu jest sekcja **TWOJE ZADANIE**: odpowiedzi wpisuj w komentarzach.

---

### Pytania badawcze

| # | Pytanie | Narzędzie |
|---|---|---|
| 0 | Czy dane zgadzają się z tym, co widzieliście w odcinku? | sieć jednego odcinka |
| 1 | Która linia podziału bardziej tworzy silosy? | E-I index + punkt odniesienia |
| 2 | Kto ma nieformalną władzę ponad rangę? | betweenness vs. ranga |
| 3 | Kto zajmuje luki strukturalne? | constraint Burta |
| 4 | Jakie role brokerskie pełnią postacie? | Gould-Fernandez |
| 5 | Jak współczłonkostwo ma się do rozmów? | sieć dwudzielna |
| 6 | Które atrybuty wiążą się z siecią rozmów? | QAP, netlogit |
| 7 | Jakie mechanizmy generują sieć? | ERGM |
| 8 | Czy istnieje ukryta mapa bliskości? | latent space |

---

### Ściąga pojęć

**Degree:** liczba bezpośrednich kontaktów.

**Betweenness:** jak często postać leży na najkrótszej ścieżce między innymi. Wysoka betweenness = „most”, przez który płynie informacja.

**E-I index** = (E − I) / (E + I), gdzie E to wiązania między grupami, I wewnątrz grup. Od −1 (pełna segregacja) do +1 (pełna integracja). **Uwaga:** porównuj z wartością oczekiwaną przy losowym łączeniu, nie z zerem. Gdy grup jest kilka, losowa sieć ma E-I > 0.

**Homofilia:** skłonność do wiązań z podobnymi (ta sama organizacja, ranga…).

**Constraint (Burt):** na ile kontakty danej osoby znają się nawzajem. Niski constraint = pozycja w luce strukturalnej (broker). Wysoki = zamknięcie w jednej grupie.

**Role Goulda-Fernandeza:** coordinator (łączy w obrębie własnej grupy), gatekeeper i representative (na granicy własnej grupy), itinerant (łączy członków innej grupy), liaison (łączy dwie grupy, do których sam nie należy). W sieci nieskierowanej gatekeeper = representative.

**Tertius gaudens / iungens:** broker, który zyskuje na separacji kontaktów, vs. broker, który ich łączy.

**Sieć dwudzielna:** osoby × grupy. Projekcja: dwie osoby połączone, jeśli dzielą grupę.

**QAP:** test permutacyjny. Tasujemy etykiety aktorów (nie sieć!) i sprawdzamy, jak często związek jest równie silny jak w danych. `netlogit()` = wersja regresji logistycznej.

**ERGM:** model całej sieci. Współczynnik mówi, jak dany mechanizm (`edges`, `nodematch`, `absdiff`, `gwesp`) zmienia warunkowe log-odds powstania wiązania, po kontroli pozostałych. GOF sprawdza, czy model odtwarza sieć.

**Latent space:** każda postać ma ukrytą pozycję na mapie; im bliżej, tym większa szansa rozmowy. Osie nie mają znaczenia, liczą się odległości.

**SBM:** model szuka ukrytych bloków (grup lub ról) tylko na podstawie wzoru połączeń.

---

### Ograniczenia danych (pamiętaj przy interpretacji)

- To sieć tego, **co pokazano na ekranie**, nie pełna sieć komunikacji organizacji.
- Atrybuty (organizacja, ranga, jednostka) zostały **zakodowane ręcznie**. Ranga 1–5 dla policji i dla gangu to umowna skala.
- Rdzeń sieci to postacie z co najmniej 5 interakcjami (`MIN_INTERACTIONS` w skrypcie 00). Zmiana progu zmienia wyniki: sprawdź to!

---

### Najczęstsze problemy

- **`Error … as.edgelist.sna input must be…`**: pakiet `sna` przykrywa funkcje `igraph`. W skryptach używamy `igraph::degree()`, `igraph::betweenness()`. Jeśli piszesz własny kod, też dodawaj `igraph::`.
- **`cannot open file 'thewire_data.RData'`**: najpierw uruchom `00_dane_thewire.R` w tym samym katalogu.
- **ERGM się nie zbiega:** zwiększ `MCMLE.maxit` i `MCMC.samplesize` w `control.ergm()`.
- **ggraph się nie instaluje:** najpierw `install.packages("ggforce")`.
