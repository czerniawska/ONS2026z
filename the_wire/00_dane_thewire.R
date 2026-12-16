# ==============================================================================
# 00_dane_thewire.R
# Przygotowanie danych sieciowych z serialu The Wire (sezon 1)
# DANE ORYGINALNE: kodowanie interakcji werbalnych scena po scenie
#
# Ten skrypt:
#   1. Wczytuje surowy CSV z interakcjami werbalnymi
#   2. Czyści dane (duplikaty nazw, literówki)
#   3. Nadaje atrybuty postaciom (organizacja, strona, ranga)
#   4. Tworzy obiekty igraph i statnet
#   5. Zapisuje do thewire_data.RData
#
# Uruchom PRZED pozostałymi skryptami (01, 02, 03).
# ==============================================================================

# --- INSTALACJA PAKIETÓW (uruchom raz) ----------------------------------------

pakiety <- c("igraph", "statnet", "ergm", "sna", "ggraph", "ggplot2",
             "intergraph", "tidygraph", "dplyr", "tibble", "network",
             "readr")

do_instalacji <- pakiety[!pakiety %in% installed.packages()[,"Package"]]
if(length(do_instalacji) > 0) {
  install.packages(do_instalacji)
}

# --- R CRASH COURSE DLA PROGRAMISTÓW -----------------------------------------
# Jeśli znasz Pythona, oto najważniejsze różnice:
#
# 1. Indeksowanie od 1, nie od 0:  v[1] to pierwszy element
# 2. Przypisanie: x <- 5  (zamiast x = 5, choć = też działa)
# 3. Wektory: c(1, 2, 3)  (zamiast [1, 2, 3])
# 4. Piping: x |> f()  to samo co f(x)  (jak x.f() w Pythonie)
# 5. Dataframe: data.frame(a = 1:3, b = c("x","y","z"))
# 6. Dostęp do kolumny: df$kolumna  lub df[,"kolumna"]
# 7. Funkcje: function(x) { ... }
# 8. Brak nawiasów w if/for: if(warunek) { ... } for(i in 1:10) { ... }
# 9. TRUE/FALSE zamiast True/False
# 10. Komentarze: # (jak w Pythonie)
# -----------------------------------------------------------------------------

# --- ŁADOWANIE PAKIETÓW -------------------------------------------------------

library(igraph)
library(statnet)
library(sna)
library(ggraph)
library(ggplot2)
library(intergraph)
library(tidygraph)
library(dplyr)
library(tibble)
library(readr)


# ==============================================================================
# KROK 1: WCZYTANIE SUROWYCH DANYCH
# ==============================================================================
# Dane pochodzą z kodowania scen serialu The Wire, sezon 1.
# Każdy wiersz = jedna interakcja werbalna w jednej scenie.
# Kolumny: Episode, Chapter, Vertex 1, Vertex 2, Speech Type, Notes

cat("╔══════════════════════════════════════════╗\n")
cat("║   WCZYTYWANIE DANYCH THE WIRE S1        ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

raw <- read_csv("the-wire-network.csv", show_col_types = FALSE)

cat(sprintf("Surowe dane: %d interakcji w %d epizodach\n",
            nrow(raw), length(unique(raw$Episode))))


# ==============================================================================
# KROK 2: CZYSZCZENIE DANYCH
# ==============================================================================
# W surowych danych są literówki i warianty nazw.
# Ujednolicamy je do jednej wersji.

# Mapa poprawek nazw (literówki i warianty → wersja kanoniczna)
name_fixes <- c(
  # --- Literówki ---
  "Snydor"           = "Sydnor",
  # --- Warianty nazw → wersja kanoniczna ---
  "Marla Daniels"    = "Marla",
  "Levy"             = "Maury Levy",
  "Randall Frazier"  = "Frazier",
  "Reese"            = "Amanda Reese",
  "Major Reed"       = "Bobby Reed",
  # --- Skrócenia (kompatybilność ze skryptami 01-03) ---
  "Avon Barksdale"   = "Avon",
  "Stringer Bell"    = "Stringer",
  "Brianna Barksdale"= "Brianna",
  "Rhonda Pearlman"  = "Pearlman",
  "D'Angelo"         = "DAngelo",
  "Elena McNulty"    = "Elena",
  "Clarence Royce"   = "Royce",
  "Ilene Nathan"     = "Nathan",
  "Proposition Joe"  = "Prop Joe"
)

fix_name <- function(name) {
  name <- trimws(name)
  if (name %in% names(name_fixes)) name_fixes[name] else name
}

raw <- raw |>
  mutate(
    v1 = sapply(`Vertex 1`, fix_name),
    v2 = sapply(`Vertex 2`, fix_name)
  )

cat(sprintf("Po czyszczeniu nazw: %d unikalnych postaci\n",
            length(unique(c(raw$v1, raw$v2)))))


# ==============================================================================
# KROK 3: BUDOWANIE LISTY KRAWĘDZI Z WAGAMI
# ==============================================================================
# Waga = liczba scen, w których para postaci rozmawia.
# Sieć jest nieskierowana (rozmowa jest wzajemna).

edges_raw <- raw |>
  mutate(
    # Sortujemy alfabetycznie, żeby McNulty-Bunk = Bunk-McNulty
    from = pmin(v1, v2),
    to   = pmax(v1, v2)
  ) |>
  group_by(from, to) |>
  summarise(weight = n(), .groups = "drop") |>
  arrange(desc(weight))

cat(sprintf("Unikalne pary (krawędzie): %d\n", nrow(edges_raw)))
cat(sprintf("Łączna liczba interakcji: %d\n\n", sum(edges_raw$weight)))


# ==============================================================================
# KROK 4: FILTROWANIE — RDZEŃ SIECI
# ==============================================================================
# 113 postaci to za dużo na warsztaty (wiele postaci pojawia się 1-2 razy).
# Filtrujemy do postaci z >= MIN_INTERACTIONS interakcjami.
#
# PRÓG MOŻESZ ZMIENIĆ:
#   MIN_INTERACTIONS = 5  → ~53 postaci (pełna sieć z kontekstem)
#   MIN_INTERACTIONS = 10 → ~38 postaci (rdzeń fabularny)
#   MIN_INTERACTIONS = 20 → ~25 postaci (główne postacie)

MIN_INTERACTIONS <- 5

# Liczba interakcji per postać
char_activity <- bind_rows(
  raw |> count(v1) |> rename(name = v1),
  raw |> count(v2) |> rename(name = v2)
) |>
  group_by(name) |>
  summarise(total_interactions = sum(n), .groups = "drop") |>
  arrange(desc(total_interactions))

# Postacie powyżej progu
core_chars <- char_activity |>
  filter(total_interactions >= MIN_INTERACTIONS) |>
  pull(name)

cat(sprintf("Próg: >= %d interakcji → %d postaci w rdzeniu sieci\n",
            MIN_INTERACTIONS, length(core_chars)))

# Filtrujemy krawędzie: obie postacie muszą być w rdzeniu
edges <- edges_raw |>
  filter(from %in% core_chars & to %in% core_chars)

cat(sprintf("Krawędzie po filtracji: %d\n\n", nrow(edges)))


# ==============================================================================
# KROK 5: ATRYBUTY POSTACI
# ==============================================================================
# Atrybuty kodowane ręcznie na podstawie fabuły sezonu 1:
#   - organization: policja / barksdale / prawo / polityka / inne
#   - side: law / street / neutral
#   - rank: 1 (najniższy) – 5 (najwyższy)
#   - role_description: krótki opis roli fabularnej

# --- Atrybuty głównych postaci ------------------------------------------------

attributes_table <- tribble(
  ~name,                ~organization,  ~side,     ~rank, ~role_description,

  # === JEDNOSTKA DANIELSA ===
  "McNulty",            "policja",      "law",     2,     "Detektyw, boundary spanner, omija hierarchię",
  "Kima",               "policja",      "law",     2,     "Detektyw, praca pod przykryciem",
  "Freamon",            "policja",      "law",     2,     "Detektyw-analityk, kluczowy dla podsłuchu",
  "Prez",               "policja",      "law",     1,     "Detektyw, początkowo niekompetentny, potem analityk",
  "Herc",               "policja",      "law",     1,     "Detektyw, praca uliczna, agresywny",
  "Carver",             "policja",      "law",     1,     "Detektyw, praca uliczna, ambitny",
  "Sydnor",             "policja",      "law",     1,     "Detektyw, praca pod przykryciem",
  "Daniels",            "policja",      "law",     3,     "Porucznik, szef jednostki specjalnej",

  # === WYDZIAŁ ZABÓJSTW ===
  "Bunk",               "policja",      "law",     2,     "Detektyw zabójstw, przyjaciel McNulty'ego",
  "Landsman",           "policja",      "law",     3,     "Sierżant zabójstw, biurokratyczny zarządca",
  "Cole",               "policja",      "law",     2,     "Detektyw zabójstw",
  "Norris",             "policja",      "law",     2,     "Detektyw zabójstw",
  "Holley",             "policja",      "law",     2,     "Detektyw zabójstw",

  # === DOWÓDZTWO POLICJI ===
  "Rawls",              "policja",      "law",     4,     "Major, przełożony Danielsa, blokuje śledztwo",
  "Burrell",            "policja",      "law",     5,     "Zastępca komisarza, polityczny gracz",
  "Foerster",           "policja",      "law",     3,     "Pułkownik, formalny przełożony",
  "Santangelo",         "policja",      "law",     1,     "Detektyw, kret Rawlsa w jednostce",
  "Polk",               "policja",      "law",     1,     "Detektyw, leniwy, przydzielony do jednostki",
  "Mahon",              "policja",      "law",     1,     "Detektyw, przydzielony do jednostki",
  "Frazier",            "policja",      "law",     2,     "Detektyw",
  "Valchek",            "policja",      "law",     4,     "Major, gracz polityczny",

  # === PROKURATURA / SĄD ===
  "Pearlman",           "prawo",        "law",     3,     "Prokurator, współpracuje z jednostką Danielsa",
  "Phelan",             "prawo",        "law",     4,     "Sędzia, McNulty wymusił na nim śledztwo",
  "Maury Levy",         "prawo",        "street",  3,     "Prawnik organizacji Barksdale'a",
  "Nathan",             "prawo",        "law",     4,     "Prokurator",
  "Fitz",               "prawo",        "law",     3,     "Agent FBI",

  # === ORGANIZACJA BARKSDALE'A — GÓRA ===
  "Avon",               "barksdale",    "street",  5,     "Boss organizacji narkotykowej",
  "Stringer",           "barksdale",    "street",  4,     "Drugi w hierarchii, operacyjny zarządca",
  "Brianna",            "barksdale",    "street",  3,     "Matka DAngelo, siostra Avona",

  # === ORGANIZACJA BARKSDALE'A — ŚRODEK ===
  "DAngelo",            "barksdale",    "street",  3,     "Zarządca narożnika, siostrzeniec Avona",
  "Wee-Bey",            "barksdale",    "street",  3,     "Egzekutor, lojalny żołnierz Avona",
  "Stinkum",            "barksdale",    "street",  2,     "Zarządca narożnika, zabity przez Omara",
  "Bird",               "barksdale",    "street",  2,     "Zabójca, brutalny wykonawca",
  "Orlando",            "barksdale",    "street",  2,     "Zarządca klubu, figurant Avona",
  "Savino",             "barksdale",    "street",  2,     "Podwładny Barksdale'a",

  # === ORGANIZACJA BARKSDALE'A — ULICA ===
  "Bodie",              "barksdale",    "street",  2,     "Dealer narożnikowy, przywódca naturalny",
  "Poot",               "barksdale",    "street",  1,     "Dealer narożnikowy, podwładny",
  "Wallace",            "barksdale",    "street",  1,     "Dealer narożnikowy, najmłodszy, informator",

  # === NIEZALEŻNI / INFORMATORZY ===
  "Bubbles",            "inne",         "neutral", 1,     "Informator policji, narkoman, łącznik policja-ulica",
  "Omar",               "inne",         "neutral", 2,     "Niezależny bandyta, napadający na dilerów",
  "Johnny",             "inne",         "street",  1,     "Kompan Bubblesa, narkoman",
  "Brandon",            "inne",         "street",  1,     "Kompan Omara, zabity przez Barksdale'ów",

  # === POLITYKA ===
  "Clay Davis",         "polityka",     "neutral", 4,     "Senator stanowy, skorumpowany polityk",
  "Royce",              "polityka",     "neutral", 5,     "Prezydent rady miejskiej",
  "Bobby Reed",         "polityka",     "neutral", 3,     "Asystent polityczny Burrella",

  # === ŻYCIE PRYWATNE / OTOCZENIE ===
  "Shardene",           "inne",         "neutral", 1,     "Striptizerka w klubie Barksdale'a, informatorka",
  "Cheryl",             "inne",         "law",     1,     "Partnerka Kimy",
  "Donette",            "barksdale",    "street",  1,     "Dziewczyna D'Angelo",
  "Elena",              "inne",         "law",     1,     "Była żona McNulty'ego",
  "Marla",              "inne",         "law",     1,     "Żona Danielsa",
  "Mikey",              "inne",         "neutral", 1,     "Syn McNulty'ego",
  "Prop Joe",           "inne",         "street",  4,     "Niezależny boss narkotykowy, East Side",
  "Amanda Reese",       "prawo",        "law",     3,     "Prokurator",
  "Kevin Johnson",      "inne",         "street",  1,     "Nastolatek pobity przez Preza",
  "Troy Wiggins",       "policja",      "law",     1,     "Detektyw narkotykowy",
  "Day-Day",            "barksdale",    "street",  1,     "Dealer uliczny",

  # === POSTACIE EPIZODYCZNE (>= 5 interakcji, ale mniej znane) ===
  "Mrs. Broadus",       "inne",         "street",  1,     "Matka Bodiego"
)

# --- Połącz atrybuty z listą postaci rdzenia ---------------------------------

nodes <- tibble(name = core_chars) |>
  left_join(attributes_table, by = "name") |>
  left_join(char_activity, by = "name")

# Postacie bez ręcznie zakodowanych atrybutów → domyślne "inne"
nodes <- nodes |>
  mutate(
    organization = ifelse(is.na(organization), "inne", organization),
    side         = ifelse(is.na(side), "neutral", side),
    rank         = ifelse(is.na(rank), 1L, rank),
    role_description = ifelse(is.na(role_description),
                              "Postać epizodyczna", role_description)
  )

cat(sprintf("\nPostacie z atrybutami: %d\n", nrow(nodes)))
cat(sprintf("  policja:    %d\n", sum(nodes$organization == "policja")))
cat(sprintf("  barksdale:  %d\n", sum(nodes$organization == "barksdale")))
cat(sprintf("  prawo:      %d\n", sum(nodes$organization == "prawo")))
cat(sprintf("  polityka:   %d\n", sum(nodes$organization == "polityka")))
cat(sprintf("  inne:       %d\n", sum(nodes$organization == "inne")))


# ==============================================================================
# KROK 6: JEDNOSTKI POLICYJNE (unit)
# ==============================================================================
# Dodatkowy atrybut dla policjantów — przydatny w analizie silosów

unit_map <- c(
  "McNulty"     = "daniels",
  "Kima"        = "daniels",
  "Freamon"     = "daniels",
  "Prez"        = "daniels",
  "Herc"        = "daniels",
  "Carver"      = "daniels",
  "Sydnor"      = "daniels",
  "Daniels"     = "daniels",
  "Santangelo"  = "daniels",
  "Polk"        = "daniels",
  "Mahon"       = "daniels",
  "Bunk"        = "homicide",
  "Landsman"    = "homicide",
  "Cole"        = "homicide",
  "Norris"      = "homicide",
  "Holley"      = "homicide",
  "Rawls"       = "command",
  "Burrell"     = "command",
  "Foerster"    = "command",
  "Valchek"     = "command",
  "Frazier"     = "homicide",
  "Troy Wiggins" = "narcotics"
)

nodes$unit <- unit_map[nodes$name]
nodes$unit[is.na(nodes$unit)] <- NA_character_


# ==============================================================================
# KROK 7: TWORZENIE OBIEKTÓW SIECIOWYCH
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   TWORZENIE OBIEKTÓW SIECIOWYCH         ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

# --- igraph ---
g_wire <- graph_from_data_frame(edges, directed = FALSE, vertices = nodes)
g_wire <- simplify(g_wire, edge.attr.comb = list(weight = "sum"))

cat("=== Sieć The Wire S1 (igraph) ===\n")
cat(sprintf("  Węzły:      %d\n", vcount(g_wire)))
cat(sprintf("  Krawędzie:  %d\n", ecount(g_wire)))
cat(sprintf("  Gęstość:    %.3f\n", graph.density(g_wire)))
cat(sprintf("  Składowe:   %d\n", igraph::components(g_wire)$no))

# --- statnet (network) — potrzebne do ERGM ---
adj_matrix <- as_adjacency_matrix(g_wire, attr = "weight", sparse = FALSE)
net_wire <- network(adj_matrix, directed = FALSE, ignore.eval = FALSE,
                    names.eval = "weight")

# Dodanie atrybutów węzłów do obiektu network
node_order <- network.vertex.names(net_wire)
idx <- match(node_order, nodes$name)

set.vertex.attribute(net_wire, "organization", nodes$organization[idx])
set.vertex.attribute(net_wire, "unit", nodes$unit[idx])
set.vertex.attribute(net_wire, "side", nodes$side[idx])
set.vertex.attribute(net_wire, "rank", nodes$rank[idx])

cat("\n=== Sieć The Wire S1 (network/statnet) ===\n")
cat("  Gotowa do ERGM\n")


# ==============================================================================
# KROK 8: STATYSTYKI OPISOWE
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   STATYSTYKI OPISOWE                    ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

# Top 10 postaci wg degree
deg <- igraph::degree(g_wire)
cat("Top 10 postaci wg liczby kontaktów (degree):\n")
for (i in 1:min(10, length(deg))) {
  d <- sort(deg, decreasing = TRUE)[i]
  cat(sprintf("  %2d. %-20s degree = %d\n", i, names(d), d))
}

# Top 10 wg betweenness
btw <- igraph::betweenness(g_wire)
cat("\nTop 10 postaci wg betweenness:\n")
for (i in 1:min(10, length(btw))) {
  b <- sort(btw, decreasing = TRUE)[i]
  cat(sprintf("  %2d. %-20s betweenness = %.1f\n", i, names(b), b))
}

# Gęstość macierzy wg organizacji
cat("\nMacierz gęstości wg organizacji:\n")
orgs <- unique(V(g_wire)$organization)
dens_mat <- matrix(NA, length(orgs), length(orgs),
                    dimnames = list(orgs, orgs))
for (i in seq_along(orgs)) {
  for (j in seq_along(orgs)) {
    v_i <- which(V(g_wire)$organization == orgs[i])
    v_j <- which(V(g_wire)$organization == orgs[j])
    if (i == j && length(v_i) < 2) {
      dens_mat[i, j] <- NA
    } else {
      sub <- induced_subgraph(g_wire, unique(c(v_i, v_j)))
      pairs_total <- length(v_i) * length(v_j)
      if (i == j) pairs_total <- length(v_i) * (length(v_i) - 1) / 2
      e_count <- sum(
        (ends(g_wire, E(g_wire))[,1] %in% V(g_wire)$name[v_i] &
         ends(g_wire, E(g_wire))[,2] %in% V(g_wire)$name[v_j]) |
        (ends(g_wire, E(g_wire))[,1] %in% V(g_wire)$name[v_j] &
         ends(g_wire, E(g_wire))[,2] %in% V(g_wire)$name[v_i])
      )
      if (i == j) e_count <- e_count / 2
      dens_mat[i, j] <- round(e_count / pairs_total, 3)
    }
  }
}
print(dens_mat)


# ==============================================================================
# KROK 9: WIZUALIZACJA BAZOWA
# ==============================================================================

org_colors <- c(
  "policja"   = "#3498DB",
  "barksdale" = "#E74C3C",
  "prawo"     = "#2ECC71",
  "polityka"  = "#F39C12",
  "inne"      = "#95A5A6"
)

V(g_wire)$color <- org_colors[V(g_wire)$organization]
V(g_wire)$size <- V(g_wire)$rank * 3 + 5

set.seed(42)
layout_wire <- layout_with_fr(g_wire, weights = E(g_wire)$weight)

par(mar = c(1, 1, 3, 1))
plot(g_wire,
     layout = layout_wire,
     vertex.label = V(g_wire)$name,
     vertex.label.cex = 0.5,
     vertex.label.color = "black",
     vertex.frame.color = "white",
     edge.width = sqrt(E(g_wire)$weight) / 2,
     edge.color = adjustcolor("grey40", alpha = 0.4),
     main = "The Wire S1: Sieć interakcji werbalnych (dane oryginalne)")

legend("bottomleft",
       legend = names(org_colors),
       fill = org_colors,
       title = "Organizacja",
       cex = 0.7,
       bty = "n")


# ==============================================================================
# KROK 10: ZAPIS
# ==============================================================================

save(g_wire, net_wire, nodes, edges, edges_raw, raw,
     org_colors, layout_wire, char_activity,
     file = "thewire_data.RData")

cat("\n\n=== Dane zapisane do: thewire_data.RData ===\n")
cat("Obiekty:\n")
cat("  g_wire         — igraph (do wizualizacji i miar)\n")
cat("  net_wire       — statnet/network (do ERGM)\n")
cat("  nodes          — tibble z atrybutami postaci\n")
cat("  edges          — tibble z krawędziami (przefiltrowane)\n")
cat("  edges_raw      — tibble z WSZYSTKIMI krawędziami (przed filtracją)\n")
cat("  raw            — surowe dane CSV (każda interakcja osobno)\n")
cat("  char_activity  — liczba interakcji per postać\n")
cat("  org_colors     — paleta kolorów wg organizacji\n")
cat("  layout_wire    — layout FR (do powtarzalnych wizualizacji)\n")
cat("\nUruchom load('thewire_data.RData') w kolejnych skryptach.\n")
cat(sprintf("\nUWAGA: Plik CSV 'the-wire-network.csv' musi być w katalogu roboczym.\n"))
