# ==============================================================================
# 00b_siec_odcinka.R
# ROZGRZEWKA: sieć odcinka, który obejrzeliście
#
# Wymaga: thewire_data.RData (najpierw uruchom 00_dane_thewire.R)
# Pakiety: igraph, ggraph, ggplot2, dplyr
#
# Pomysł: zanim zaczniemy liczyć miary na całym sezonie, sprawdzamy,
# czy dane zgadzają się z tym, co widzieliście na ekranie.
# ==============================================================================

load("thewire_data.RData")
library(igraph)
library(ggraph)
library(ggplot2)
library(dplyr)

# --- USTAW NUMER ODCINKA, KTÓRY OBEJRZELIŚCIE (1–13) -------------------------
EPIZOD <- 1


# ==============================================================================
# ZADANIE 0a: Zgadnij, zanim policzysz
# ==============================================================================
# Zanim uruchomisz kod poniżej, zapisz w komentarzu:
#   - Kto Twoim zdaniem rozmawiał z największą liczbą osób w tym odcinku?
#   - Kto był "łącznikiem" między policją a ulicą?
#   - Czy policja i organizacja Barksdale'a w ogóle ze sobą rozmawiały?
#
# MOJE PRZEWIDYWANIA: ...
# ==============================================================================


# --- Sieć jednego odcinka -----------------------------------------------------
# `raw` zawiera każdą interakcję osobno (kolumny v1, v2 = oczyszczone imiona).

odc <- raw |>
  filter(Episode == EPIZOD) |>
  transmute(from = pmin(v1, v2), to = pmax(v1, v2)) |>
  filter(from != to) |>
  count(from, to, name = "weight")

postacie <- tibble(name = sort(unique(c(odc$from, odc$to)))) |>
  left_join(nodes |> select(name, organization), by = "name") |>
  mutate(organization = ifelse(is.na(organization), "inne", organization))

g_odc <- graph_from_data_frame(odc, directed = FALSE, vertices = postacie)

cat(sprintf("Odcinek %d: %d postaci, %d par rozmówców, %d interakcji\n\n",
            EPIZOD, vcount(g_odc), ecount(g_odc), sum(E(g_odc)$weight)))

# --- Kto jest w centrum odcinka? ------------------------------------------------
miary_odc <- tibble(
  name         = V(g_odc)$name,
  organizacja  = V(g_odc)$organization,
  degree       = igraph::degree(g_odc),
  betweenness  = round(igraph::betweenness(g_odc, normalized = TRUE), 3)
) |>
  arrange(desc(betweenness))

print(head(miary_odc, 10))

# --- Wizualizacja ---------------------------------------------------------------
set.seed(42)
p_odc <- ggraph(g_odc, layout = "fr") +
  geom_edge_link(aes(width = weight), alpha = 0.35, colour = "grey50") +
  geom_node_point(aes(colour = organization,
                      size = igraph::degree(g_odc))) +
  geom_node_text(aes(label = name), size = 3, repel = TRUE) +
  scale_colour_manual(values = org_colors) +
  scale_edge_width(range = c(0.3, 2), guide = "none") +
  scale_size(range = c(2, 9), guide = "none") +
  labs(title = sprintf("The Wire S1, odcinek %d: kto z kim rozmawia", EPIZOD),
       colour = "Organizacja") +
  theme_void()
print(p_odc)
ggsave(sprintf("siec_odcinek_%02d.png", EPIZOD), p_odc, width = 9, height = 6, dpi = 150)

# --- Czy policja rozmawia z ulicą? ----------------------------------------------
el <- as_edgelist(g_odc, names = FALSE)
org <- V(g_odc)$organization
mosty <- odc[(org[el[, 1]] == "policja" & org[el[, 2]] == "barksdale") |
             (org[el[, 1]] == "barksdale" & org[el[, 2]] == "policja"), ]
cat("\nBezpośrednie rozmowy policja <-> Barksdale w tym odcinku:\n")
if (nrow(mosty) == 0) cat("  brak\n") else print(mosty)


# ==============================================================================
# ZADANIE 0b: Jak sieć rośnie przez sezon?
# ==============================================================================
# Liczymy, z iloma osobami dana postać rozmawiała w KAŻDYM odcinku.

kluczowe <- c("McNulty", "Daniels", "Kima", "Freamon", "Stringer",
              "Avon", "DAngelo", "Bubbles", "Omar")

stopien_w_odcinku <- bind_rows(
  raw |> transmute(Episode, name = v1, partner = v2),
  raw |> transmute(Episode, name = v2, partner = v1)
) |>
  filter(name %in% kluczowe, name != partner) |>
  distinct(Episode, name, partner) |>
  count(Episode, name, name = "rozmowcy")

p_czas <- ggplot(stopien_w_odcinku,
                 aes(x = Episode, y = rozmowcy, colour = name)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.5) +
  geom_vline(xintercept = EPIZOD, linetype = "dashed", colour = "grey40") +
  scale_x_continuous(breaks = 1:13) +
  labs(x = "Odcinek", y = "Liczba rozmówców w odcinku", colour = NULL,
       title = "Kto jest w centrum akcji w kolejnych odcinkach?") +
  theme_minimal()
print(p_czas)
ggsave("dynamika_sezonu.png", p_czas, width = 9, height = 5, dpi = 150)


# --- TWOJE ZADANIE --------------------------------------------------------------
# 1. Porównaj swoje przewidywania z wynikami. Gdzie się pomyliłeś/aś i dlaczego?
# 2. Kto ma najwyższą betweenness w odcinku? Czy to postać, którą
#    zapamiętałeś/aś jako "ważną"? Jeśli nie — co to mówi o różnicy między
#    ważnością fabularną a pozycją w sieci?
# 3. Avon pojawia się w danych, ale z iloma osobami rozmawia? Co to mówi
#    o jego strategii (wróci to w Warsztacie 2)?
# 4. Ograniczenie danych: sieć to "kto z kim rozmawia na ekranie".
#    Czego takie dane NIE widzą? Sprawdź: table(raw$`Speech Type`)
#    (są tam rozmowy na żywo, telefon, radio, pager). Co umyka mimo to?
#    Podpowiedź: rozkazy przekazywane przez pośredników, to, co poza kadrem,
#    a także decyzje osób, które scenarzysta postanowił pokazać lub nie.
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ODPOWIEDŹ 4: ...
# ------------------------------------------------------------------------------
