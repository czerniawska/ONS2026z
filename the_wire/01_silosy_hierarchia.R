# ==============================================================================
# 01_silosy_hierarchia.R
# BLOK 1: Struktura — silosy, hierarchia, multipleks
# Warsztaty 1 i 2
# ==============================================================================

# Załaduj dane przygotowane w skrypcie 00
load("thewire_data.RData")
library(igraph)
library(ggraph)
library(ggplot2)
library(dplyr)
library(tibble)
library(tidygraph)

# ======================================================================
# WARSZTAT 1: Silosy
# ======================================================================
# PYTANIE BADAWCZE:
# Która linia podziału bardziej strukturyzuje sieć w The Wire:
# organizacja (policja vs. Barksdale) czy — wewnątrz policji —
# jednostka (daniels vs. homicide vs. command)?
# ======================================================================

# --- 1a. Wizualizacja sieci wg organizacji --------------------------------

# ggraph daje ładniejsze wykresy niż bazowy plot()
tg <- as_tbl_graph(g_wire) |>
  activate(nodes) |>
  mutate(
    org = organization,
    ranga = rank
  )

ggraph(tg, layout = "fr") +
  geom_edge_link(aes(width = weight), alpha = 0.3, color = "grey50") +
  geom_node_point(aes(color = org, size = ranga)) +
  geom_node_text(aes(label = name), size = 2.5, repel = TRUE) +
  scale_color_manual(values = c(
    "policja" = "#3498DB", "barksdale" = "#E74C3C",
    "prawo" = "#2ECC71", "polityka" = "#F39C12", "inne" = "#95A5A6"
  )) +
  scale_edge_width(range = c(0.3, 2)) +
  labs(title = "The Wire S1: Sieć interakcji wg organizacji",
       color = "Organizacja", size = "Ranga") +
  theme_void() +
  theme(legend.position = "right")


# --- 1b. E-I index: cała sieć wg organizacji -----------------------------

# E-I index = (E - I) / (E + I)
# E = liczba wiązań zewnętrznych (między grupami)
# I = liczba wiązań wewnętrznych (wewnątrz grup)

oblicz_ei_index <- function(graf, atrybut) {
  grupy <- vertex_attr(graf, atrybut)
  el <- as_edgelist(graf, names = FALSE)
  
  ta_sama_grupa <- grupy[el[,1]] == grupy[el[,2]]
  
  I <- sum(ta_sama_grupa)   # wewnętrzne
  E <- sum(!ta_sama_grupa)  # zewnętrzne
  
  ei <- (E - I) / (E + I)
  
  cat(sprintf("E-I index wg '%s': %.3f\n", atrybut, ei))
  cat(sprintf("  Wiązania wewnętrzne (I): %d\n", I))
  cat(sprintf("  Wiązania zewnętrzne (E): %d\n", E))
  cat(sprintf("  Interpretacja: %s\n\n",
              ifelse(ei < -0.3, "silna segregacja (silosy)",
                     ifelse(ei < 0.3, "umiarkowana", "integracja"))))
  
  return(ei)
}

ei_org <- oblicz_ei_index(g_wire, "organization")

# --- 1b'. NOWE: punkt odniesienia dla E-I index ---------------------------
# Surowy E-I index trzeba porównać z tym, co dałoby LOSOWE łączenie się
# postaci. Jeśli grupy są małe, większość możliwych par i tak jest
# "między grupami", więc losowa sieć miałaby E-I > 0.
# Oczekiwany E-I przy losowym mieszaniu = 1 - 2 * (udział par w tej samej grupie)

oczekiwany_ei <- function(graf, atrybut) {
  grupy <- vertex_attr(graf, atrybut)
  pary <- combn(length(grupy), 2)
  udzial_tych_samych <- mean(grupy[pary[1, ]] == grupy[pary[2, ]])
  ei0 <- 1 - 2 * udzial_tych_samych
  cat(sprintf("Oczekiwany E-I przy losowym łączeniu ('%s'): %.3f\n", atrybut, ei0))
  cat(sprintf("Udział par z tej samej grupy wśród WSZYSTKICH możliwych par: %.1f%%\n",
              100 * udzial_tych_samych))
  invisible(ei0)
}

ei_org_0 <- oczekiwany_ei(g_wire, "organization")
cat(sprintf("Różnica obserwowany - oczekiwany: %.3f  (im bardziej ujemna, tym silniejsze silosy)\n\n",
            ei_org - ei_org_0))

# --- 1c. E-I index: wewnątrz policji wg jednostki ------------------------

# Wyciągnij podsieć samej policji
policja_nodes <- V(g_wire)$name[V(g_wire)$organization == "policja"]
g_policja <- induced_subgraph(g_wire, policja_nodes)

# Zamień NA w unit na "brak" (żeby E-I index zadziałał)
V(g_policja)$unit[is.na(V(g_policja)$unit)] <- "brak"

ei_unit <- oblicz_ei_index(g_policja, "unit")
ei_unit_0 <- oczekiwany_ei(g_policja, "unit")


# --- 1d. Macierz gęstości ------------------------------------------------

# Gęstość wiązań wewnątrz i między grupami organizacyjnymi
macierz_gestosci <- function(graf, atrybut) {
  grupy <- vertex_attr(graf, atrybut)
  unikalne <- sort(unique(grupy))
  n <- length(unikalne)
  mat <- matrix(0, n, n, dimnames = list(unikalne, unikalne))
  
  for(i in 1:n) {
    for(j in i:n) {
      nodes_i <- which(grupy == unikalne[i])
      nodes_j <- which(grupy == unikalne[j])
      
      if(i == j) {
        # Gęstość wewnątrz grupy
        sub <- induced_subgraph(graf, nodes_i)
        mat[i,j] <- graph.density(sub)
      } else {
        # Gęstość między grupami: liczba krawędzi / max możliwych
        el <- as_edgelist(graf, names = FALSE)
        cross <- sum(
          (el[,1] %in% nodes_i & el[,2] %in% nodes_j) |
          (el[,1] %in% nodes_j & el[,2] %in% nodes_i)
        )
        max_cross <- length(nodes_i) * length(nodes_j)
        mat[i,j] <- cross / max_cross
        mat[j,i] <- mat[i,j]
      }
    }
  }
  return(round(mat, 3))
}

cat("=== Macierz gęstości wg organizacji ===\n")
md_org <- macierz_gestosci(g_wire, "organization")
print(md_org)

cat("\n=== Macierz gęstości wg jednostki (tylko policja) ===\n")
md_unit <- macierz_gestosci(g_policja, "unit")
print(md_unit)


# --- TWOJE ZADANIE --------------------------------------------------------
# 
# 1. Porównaj E-I index wg organizacji z E-I index wg jednostki w policji.
#    Który podział jest silniejszy? UWAGA: porównuj obserwowany E-I
#    z oczekiwanym (losowym), a nie z zerem.
#
# 2. Spójrz na macierz gęstości. Które pary grup mają najniższą gęstość
#    (= najsłabszy most)? Które mają najwyższą?
#
# 3. Zinterpretuj wynik: gdybyś był/a konsultantem policji Baltimore,
#    co byś powiedział/a o strukturze komunikacji?
#
# Zapisz odpowiedzi w komentarzach poniżej:
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------


# ======================================================================
# WARSZTAT 2: Centralność vs. hierarchia
# ======================================================================
# PYTANIE BADAWCZE:
# Kto ma nieformalną władzę nieproporcjonalną do pozycji formalnej?
# Kto jest formalnie wysoko, ale sieciowo peryferyjny?
# ======================================================================

# --- 2a. Obliczenie miar centralności ------------------------------------

centrality_df <- tibble(
  name          = V(g_wire)$name,
  organization  = V(g_wire)$organization,
  unit          = V(g_wire)$unit,
  rank          = V(g_wire)$rank,
  degree        = igraph::degree(g_wire),
  betweenness   = round(igraph::betweenness(g_wire, normalized = TRUE), 4),
  closeness     = round(igraph::closeness(g_wire, normalized = TRUE), 4),
  eigenvector   = round(eigen_centrality(g_wire)$vector, 4)
) |>
  arrange(desc(betweenness))

cat("\n=== Top 10 postaci wg betweenness centrality ===\n")
print(centrality_df |> head(10) |> select(name, organization, rank, degree, betweenness))

cat("\n=== Top 10 postaci wg degree centrality ===\n")
print(centrality_df |> arrange(desc(degree)) |> head(10) |> 
        select(name, organization, rank, degree, betweenness))


# --- 2b. Scatter plot: ranga vs. betweenness ------------------------------

ggplot(centrality_df, aes(x = rank, y = betweenness)) +
  geom_point(aes(color = organization, size = degree), alpha = 0.7) +
  geom_text(aes(label = name), size = 2.5, vjust = -0.8, hjust = 0.5) +
  scale_color_manual(values = c(
    "policja" = "#3498DB", "barksdale" = "#E74C3C",
    "prawo" = "#2ECC71", "polityka" = "#F39C12", "inne" = "#95A5A6"
  )) +
  labs(
    title = "Ranga formalna vs. centralność betweenness",
    subtitle = "Kto ma nieformalną władzę ponad swoją rangę?",
    x = "Ranga formalna (1 = najniższa, 5 = najwyższa)",
    y = "Betweenness centrality (znormalizowana)",
    color = "Organizacja", size = "Degree"
  ) +
  theme_minimal() +
  theme(legend.position = "right")


# --- 2c. Identyfikacja outlierów -----------------------------------------

# Osoby z wysoką betweenness i niską rangą (nieformalni liderzy)
cat("\n=== NIEFORMALNI LIDERZY (wysoka betweenness, niska ranga) ===\n")
centrality_df |>
  filter(rank <= 2, betweenness > median(betweenness, na.rm = TRUE)) |>
  select(name, organization, rank, degree, betweenness) |>
  print()

# Osoby z wysoką rangą i niską betweenness (formalni liderzy bez wpływu sieciowego)
cat("\n=== FORMALNI LIDERZY BEZ WPŁYWU SIECIOWEGO (wysoka ranga, niska betweenness) ===\n")
centrality_df |>
  filter(rank >= 4, betweenness < median(betweenness, na.rm = TRUE)) |>
  select(name, organization, rank, degree, betweenness) |>
  print()


# --- 2d. Porównanie Avon vs. Stringer ------------------------------------

cat("\n=== PORÓWNANIE: Avon Barksdale vs. Stringer Bell ===\n")
centrality_df |>
  filter(name %in% c("Avon", "Stringer")) |>
  select(name, rank, degree, betweenness, closeness, eigenvector) |>
  print()

cat("Avon: formalny lider (rank 5), ale celowo minimalizuje kontakty.\n")
cat("Stringer: zastępca (rank 4), ale centralny operacyjnie.\n")
cat("Kto ma więcej władzy? To zależy od definicji władzy.\n")


# --- TWOJE ZADANIE --------------------------------------------------------
#
# 1. Znajdź 3 postacie, które mają betweenness wyższe niż sugeruje
#    ich ranga. Kim są? Dlaczego mają taką pozycję?
#
# 2. Znajdź 2 postacie, które mają rangę wyższą niż sugeruje ich
#    betweenness. Kim są? Dlaczego są odcięte od sieci?
#
# 3. Porównaj Avona i Stringera. Który z nich jest "potężniejszy"
#    w sensie sieciowym? A w sensie formalnym? Co to mówi o władzy?
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------

cat("\n=== Koniec warsztatu 1-2 ===\n")
cat("Zapisz workspace: save.image('blok1_wyniki.RData')\n")
