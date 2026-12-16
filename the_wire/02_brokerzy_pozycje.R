# ==============================================================================
# 02_brokerzy_pozycje.R
# BLOK 2: Pozycja — brokerzy, luki strukturalne, sieci dwudzielne
# Warsztaty 3, 4 i 5
# ==============================================================================

load("thewire_data.RData")
library(igraph)
library(sna)
library(ggraph)
library(ggplot2)
library(dplyr)
library(tibble)
library(tidygraph)
library(intergraph)
library(network)

# ======================================================================
# WARSZTAT 3: Kto jest brokerem? (Constraint Burta)
# ======================================================================
# PYTANIE BADAWCZE:
# Kto w sieci The Wire zajmuje pozycję w luce strukturalnej?
# Czy ich pozycja brokerska jest zasobem czy zagrożeniem?
# ======================================================================

# --- 3a. Obliczenie constraint Burta --------------------------------------

constraint_scores <- constraint(g_wire)

broker_df <- tibble(
  name         = V(g_wire)$name,
  organization = V(g_wire)$organization,
  rank         = V(g_wire)$rank,
  degree       = igraph::degree(g_wire),
  betweenness  = round(igraph::betweenness(g_wire, normalized = TRUE), 4),
  constraint   = round(constraint_scores, 4)
) |>
  arrange(constraint)  # niski constraint = pozycja brokerska

cat("=== Top 10 postaci z NAJNIŻSZYM constraint (brokerzy) ===\n")
print(broker_df |> head(10) |> select(name, organization, rank, degree, constraint))

cat("\n=== Top 10 postaci z NAJWYŻSZYM constraint (zamknięci w grupie) ===\n")
print(broker_df |> tail(10) |> select(name, organization, rank, degree, constraint))


# --- 3b. Scatter plot: constraint vs. betweenness -------------------------

ggplot(broker_df, aes(x = constraint, y = betweenness)) +
  geom_point(aes(color = organization, size = degree), alpha = 0.7) +
  geom_text(aes(label = name), size = 2.5, vjust = -0.8) +
  scale_color_manual(values = c(
    "policja" = "#3498DB", "barksdale" = "#E74C3C",
    "prawo" = "#2ECC71", "polityka" = "#F39C12", "inne" = "#95A5A6"
  )) +
  labs(
    title = "Constraint vs. Betweenness centrality",
    subtitle = "Lewy górny róg = brokerzy łączący światy",
    x = "Constraint Burta (niski = pozycja brokerska)",
    y = "Betweenness (wysoka = łączy odcięte części sieci)"
  ) +
  theme_minimal()


# --- 3c. Ego-sieci kluczowych brokerów ------------------------------------

# Funkcja do wizualizacji ego-sieci
rysuj_ego_siec <- function(graf, postac, tytul = NULL) {
  ego_nodes <- c(postac, neighbors(graf, postac)$name)
  ego_g <- induced_subgraph(graf, ego_nodes)
  
  if(is.null(tytul)) tytul <- paste("Ego-sieć:", postac)
  
  V(ego_g)$color <- ifelse(V(ego_g)$name == postac, "#E74C3C",
                           ifelse(V(ego_g)$organization == "policja", "#3498DB",
                                  ifelse(V(ego_g)$organization == "barksdale", "#F39C12", "#95A5A6")))
  
  par(mar = c(1, 1, 3, 1))
  plot(ego_g,
       vertex.label = V(ego_g)$name,
       vertex.label.cex = 0.8,
       vertex.size = 12,
       vertex.frame.color = "white",
       edge.color = "grey60",
       main = tytul)
}

# Porównanie ego-sieci: Stringer vs. Wallace
# Stringer: kontakty w wielu grupach, niski constraint
# Wallace: kontakty w jednej grupie, wysoki constraint
par(mfrow = c(1, 2))
rysuj_ego_siec(g_wire, "Stringer", "Stringer Bell\n(niski constraint)")
rysuj_ego_siec(g_wire, "Wallace", "Wallace\n(wysoki constraint)")
par(mfrow = c(1, 1))

# --- 3d. Effective size ---------------------------------------------------

# Effective size = degree - redundancja
# Im wyższy, tym więcej "unikalnych" kontaktów (nieredundantnych)
eff_size <- tibble(
  name = V(g_wire)$name,
  degree = igraph::degree(g_wire),
  constraint = round(constraint_scores, 4),
  # Effective size ≈ degree * (1 - avg_constraint_per_contact)
  effective_size = round(igraph::degree(g_wire) - 
    sapply(V(g_wire), function(v) {
      nb <- neighbors(g_wire, v)
      if(length(nb) < 2) return(0)
      sub <- induced_subgraph(g_wire, c(v, nb))
      # redundancja = gęstość wśród sąsiadów
      nb_sub <- induced_subgraph(g_wire, nb)
      ecount(nb_sub) / (length(nb))
    }), 2)
) |> arrange(desc(effective_size))

cat("\n=== Top 10 wg effective size ===\n")
print(eff_size |> head(10))


# --- TWOJE ZADANIE --------------------------------------------------------
#
# 1. Zidentyfikuj 5 postaci z najniższym constraint. 
#    Kim są (organizacja, ranga)? Dlaczego mają niski constraint?
#
# 2. Porównaj ego-sieci Stringera i Danielsa (użyj funkcji rysuj_ego_siec).
#    Jak się różnią? Co to mówi o ich strategiach brokerskich?
#
# 3. Który z brokerów jest najbardziej narażony na ryzyko? 
#    (Przypomnij sobie fabułę — co się z nimi stało?)
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------


# ======================================================================
# WARSZTAT 4: Typologia Goulda-Fernandeza
# ======================================================================
# PYTANIE BADAWCZE:
# Jakie role brokerskie pełnią kluczowe postacie?
# Kto jest koordynatorem, a kto łącznikiem między grupami?
# ======================================================================

# --- 4a. Obliczenie ról G-F -----------------------------------------------

# Potrzebujemy obiektu 'network' z pakietu sna
# i wektora przynależności grupowej

# Przynależność grupowa: organizacja
org_membership <- network::get.vertex.attribute(net_wire, "organization")

# Funkcja brokerage z pakietu sna wymaga macierzy i wektora klas
adj_mat <- as.sociomatrix(net_wire)
cl <- as.numeric(as.factor(org_membership))

# Oblicz role brokerskie Goulda-Fernandeza
gf_results <- brokerage(adj_mat, cl)

# Wyciągnij surowe liczby
gf_raw <- gf_results$raw.nli

gf_df <- tibble(
  name         = network.vertex.names(net_wire),
  organization = org_membership,
  coordinator  = gf_raw[, "w_I"],    # łączy ludzi wewnątrz grupy
  itinerant   = gf_raw[, "w_O"],    # spoza grupy łączy osoby z tej samej grupy
  gatekeeper = gf_raw[, "b_OI"],  # kontroluje dostęp z zewnątrz do grupy
  representative    = gf_raw[, "b_IO"],   # reprezentuje grupę na zewnątrz
  liaison      = gf_raw[, "b_O"],    # łączy ludzi z dwóch innych grup
  total        = gf_raw[, "t"]       # suma wszystkich ról
) |>
  arrange(desc(total))

cat("=== Top 10 postaci wg łącznego brokerstwa G-F ===\n")
print(gf_df |> head(10))


# --- 4b. Profile brokerskie kluczowych postaci ----------------------------

kluczowe_postacie <- c("McNulty", "Bubbles", "Stringer", "Omar", 
                        "Daniels", "Kima", "Avon", "DAngelo")

cat("\n=== Profile brokerskie wybranych postaci ===\n")
profile <- gf_df |> dplyr::filter(name %in% kluczowe_postacie) |> arrange(desc(total))
print(profile)


# --- 4c. Wizualizacja profili G-F -----------------------------------------

# Przekształcenie do formatu długiego do wykresu
profile_long <- profile |>
  tidyr::pivot_longer(
    cols = c(coordinator, gatekeeper, representative, itinerant, liaison),
    names_to = "rola",
    values_to = "wartosc"
  )

ggplot(profile_long, aes(x = rola, y = wartosc, fill = organization)) +
  geom_col() +
  facet_wrap(~name, scales = "free_y", ncol = 4) +
  scale_fill_manual(values = c(
    "policja" = "#3498DB", "barksdale" = "#E74C3C",
    "prawo" = "#2ECC71", "inne" = "#95A5A6"
  )) +
  labs(
    title = "Profile brokerskie Goulda-Fernandeza",
    subtitle = "Rozkład ról brokerskich dla kluczowych postaci The Wire",
    x = "Rola brokerska", y = "Liczba triad"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 7),
        strip.text = element_text(face = "bold"))


# --- TWOJE ZADANIE --------------------------------------------------------
#
# 1. Porównaj profile McNulty'ego i Bubblesa. 
#    W jakich rolach dominuje każdy z nich? Dlaczego?
#
# 2. Porównaj Avona z Stringerem. Który jest bardziej "coordinator"
#    (łączy wewnątrz grupy), a który bardziej "gatekeeper" 
#    (kontroluje dostęp z zewnątrz)?
#
# 3. Dodaj do listy kluczowych postaci Lestera i Bunk'a.
#    Jak wyglądają ich profile G-F? Co to mówi o ich roli w śledztwie?
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------


# ======================================================================
# WARSZTAT 5: Sieć dwudzielna
# ======================================================================
# PYTANIE BADAWCZE:
# Jak wygląda sieć "współczłonkostwa organizacyjnego" w porównaniu
# z siecią bezpośrednich rozmów? Kto jest w tej samej organizacji,
# ale nie rozmawia ze sobą?
# ======================================================================

# --- 5a. Konstrukcja sieci dwudzielnej postać × organizacja ---------------

# Macierz incydencji: wiersze = postacie, kolumny = organizacje
organizacje <- sort(unique(V(g_wire)$organization))
incidence_mat <- matrix(0, nrow = vcount(g_wire), ncol = length(organizacje),
                        dimnames = list(V(g_wire)$name, organizacje))

for(i in 1:vcount(g_wire)) {
  org <- V(g_wire)$organization[i]
  incidence_mat[i, org] <- 1
}

# Sieć dwudzielna w igraph
g_bipartite <- graph_from_biadjacency_matrix(incidence_mat, directed = FALSE)

cat("=== Sieć dwudzielna postać × organizacja ===\n")
cat("Postacie:", sum(!V(g_bipartite)$type), "\n")
cat("Organizacje:", sum(V(g_bipartite)$type), "\n")


# --- 5b. Projekcja jednomodowa (postać × postać) -------------------------

# Projekcja: dwie postacie połączone, jeśli w tej samej organizacji
proj <- bipartite_projection(g_bipartite)
g_coczlonkostwo <- proj$proj1  # projekcja na postacie

cat("\nSieć współczłonkostwa:\n")
cat("Węzły:", vcount(g_coczlonkostwo), "\n")
cat("Krawędzie:", ecount(g_coczlonkostwo), "\n")
cat("Gęstość:", round(graph.density(g_coczlonkostwo), 3), "\n")


# --- 5c. Porównanie: sieć rozmów vs. sieć współczłonkostwa ---------------

# Macierz sąsiedztwa obu sieci (binarnych, tych samych węzłów)
common_nodes <- intersect(V(g_wire)$name, V(g_coczlonkostwo)$name)

# Sieć rozmów — macierz binarna
adj_rozmowy <- as_adjacency_matrix(g_wire, sparse = FALSE)
adj_rozmowy[adj_rozmowy > 0] <- 1

# Sieć współczłonkostwa — macierz binarna
adj_czlon <- as_adjacency_matrix(g_coczlonkostwo, sparse = FALSE)
adj_czlon[adj_czlon > 0] <- 1

# Upewnij się, że mają te same węzły w tej samej kolejności
adj_czlon <- adj_czlon[common_nodes, common_nodes]
adj_rozmowy_sub <- adj_rozmowy[common_nodes, common_nodes]

# Porównanie: ile par jest połączonych w obu sieciach?
obie   <- sum(adj_rozmowy_sub == 1 & adj_czlon == 1) / 2
rozmowy_only <- sum(adj_rozmowy_sub == 1 & adj_czlon == 0) / 2
czlon_only   <- sum(adj_rozmowy_sub == 0 & adj_czlon == 1) / 2
zadna  <- sum(adj_rozmowy_sub == 0 & adj_czlon == 0) / 2

cat("\n=== Porównanie sieci rozmów vs. współczłonkostwa ===\n")
cat(sprintf("Połączone w obu sieciach:            %d par\n", obie))
cat(sprintf("Tylko rozmowy (różne organizacje!):   %d par\n", rozmowy_only))
cat(sprintf("Tylko współczłonkostwo (nie rozmawiają): %d par\n", czlon_only))
cat(sprintf("Brak połączenia w żadnej:             %.0f par\n", zadna))

cat(sprintf("\nOdsetek par w tej samej organizacji, które rozmawiają: %.1f%%\n",
            100 * obie / (obie + czlon_only)))
cat("(Reszta jest w tej samej organizacji, ale NIE rozmawia ze sobą.)\n")


# --- 5d. Kto jest w tej samej organizacji, ale NIE rozmawia? ---------------

# To są "brakujące mosty" — potencjalne relacje, które nie istnieją
cat("\n=== Pary w tej samej organizacji, które NIE rozmawiają ===\n")
cat("(Pokazuję kilka przykładów z policji)\n\n")

policja_idx <- which(V(g_wire)$organization[match(common_nodes, V(g_wire)$name)] == "policja")
policja_names <- common_nodes[policja_idx]

for(i in 1:(length(policja_names)-1)) {
  for(j in (i+1):length(policja_names)) {
    n1 <- policja_names[i]
    n2 <- policja_names[j]
    if(adj_czlon[n1, n2] == 1 & adj_rozmowy_sub[n1, n2] == 0) {
      cat(sprintf("  %s — %s (ta sama organizacja, brak rozmowy)\n", n1, n2))
    }
  }
}


# --- TWOJE ZADANIE --------------------------------------------------------
#
# 1. Jaki procent par "współczłonkowskich" faktycznie ze sobą rozmawia?
#    Co to mówi o sile przynależności organizacyjnej jako predyktora
#    komunikacji?
#
# 2. Pary z listy "nie rozmawiają mimo tej samej organizacji" — 
#    czy widzisz wzorzec? Czy to ludzie z różnych jednostek? 
#    Różnych rang?
#
# 3. Podaj przykład pary, która rozmawia MIMO przynależności do
#    różnych organizacji. Kim są? Dlaczego rozmawiają?
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------

cat("\n=== Koniec warsztatu 3-5 ===\n")
cat("Zapisz workspace: save.image('blok2_wyniki.RData')\n")
