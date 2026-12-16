# ==============================================================================
# 03_modele_qap_ergm_lsm.R  (dawniej: 03_blok3_ostateczny.R)
# BLOK 3 (wersja ostateczna): Modelowanie sieci — od korelacji do geometrii
# QAP → ERGM → Latent Space Model → Blockmodel (bonus)
#
# Wymaga: thewire_data.RData (z skryptu 00_dane_thewire.R)
# Pakiety: igraph, statnet, ergm, sna, latentnet, sbm,
#          ggplot2, ggraph, patchwork, dplyr, tibble, tidygraph
# ==============================================================================

# --- Instalacja (uruchom raz) ------------------------------------------------
# install.packages(c("latentnet", "sbm"))

load("thewire_data.RData")
library(igraph)
library(statnet)
library(ergm)
library(sna)
library(ggraph)
library(ggplot2)
library(dplyr)
library(tibble)
library(tidygraph)
library(intergraph)
library(patchwork)


# ==============================================================================
#
#   CZĘŚĆ 1: QAP — EKSPERYMENT Z LOSOWYM PRZEMIANOWANIEM
#
# ==============================================================================
# WARSZTAT 6
# PYTANIE BADAWCZE:
# Które atrybuty najsilniej korelują z siecią rozmów?
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   CZĘŚĆ 1: QAP                          ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

# --- 6a. Macierze predyktorów ------------------------------------------------

n <- vcount(g_wire)
nms <- V(g_wire)$name

# Macierz rozmów (binarna)
adj <- as_adjacency_matrix(g_wire, sparse = FALSE)
adj[adj > 0] <- 1

# "Ta sama organizacja"
org <- V(g_wire)$organization
mat_org <- outer(org, org, "==") * 1
dimnames(mat_org) <- list(nms, nms)

# "Ta sama strona prawa"
side <- V(g_wire)$side
mat_side <- outer(side, side, "==") * 1
dimnames(mat_side) <- list(nms, nms)

# "Różnica rang" (wartość bezwzględna)
rnk <- V(g_wire)$rank
mat_rank_diff <- abs(outer(rnk, rnk, "-"))
dimnames(mat_rank_diff) <- list(nms, nms)


# --- 6b. QAP korelacja (pojedyncze predyktory) --------------------------------

cat("=== QAP: Korelacja macierzowa ===\n\n")

qap_org  <- gcor(adj, mat_org)
qap_side <- gcor(adj, mat_side)
qap_rank <- gcor(adj, mat_rank_diff)

cat(sprintf("Korelacja rozmowy ~ ta sama organizacja:  %.3f\n", qap_org))
cat(sprintf("Korelacja rozmowy ~ ta sama strona:       %.3f\n", qap_side))
cat(sprintf("Korelacja rozmowy ~ różnica rang:         %.3f\n", qap_rank))


# --- 6c. QAP test permutacyjny z histogramem ----------------------------------

cat("\n=== QAP test permutacyjny (organizacja, 1000 permutacji) ===\n")

qap_test <- qaptest(list(adj, mat_org), gcor, g1 = 1, g2 = 2, reps = 1000)

p_qap <- mean(qap_test$dist >= qap_test$testval)
cat(sprintf("Obserwowane r = %.3f, p = %.3f\n", qap_test$testval, p_qap))

# Histogram permutowanych korelacji
qap_hist_df <- tibble(r = qap_test$dist)

p_qap_hist <- ggplot(qap_hist_df, aes(x = r)) +
  geom_histogram(bins = 40, fill = "#94A3B8", color = "white", linewidth = 0.3) +
  geom_vline(xintercept = qap_test$testval, linetype = "dashed",
             linewidth = 1.5, color = "#EF4444") +
  annotate("text", x = qap_test$testval + 0.02, y = Inf, vjust = 2,
           label = paste0("Obserwowane r = ", round(qap_test$testval, 3)),
           color = "#EF4444", fontface = "bold", size = 5) +
  annotate("text", x = qap_test$testval + 0.02, y = Inf, vjust = 4,
           label = paste0("p = ", round(p_qap, 3)),
           color = "#EF4444", size = 4) +
  labs(
    title = "QAP: rozkład korelacji po permutacjach",
    subtitle = "Czy związek organizacji z siecią jest silniejszy niż przypadek?",
    x = "Korelacja po permutacji (losowe przypisanie etykiet)",
    y = "Liczba permutacji"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

ggsave("qap_histogram.png", p_qap_hist, width = 10, height = 6, dpi = 200, bg = "white")
cat("Zapisano: qap_histogram.png\n")


# --- 6d. QAP Logit (regresja logistyczna sieciowa) ----------------------------
# UWAGA: dla macierzy binarnej 0/1 używamy netlogit(), nie netlm()
# netlm() to OLS — problematyczny dla odpowiedzi dychotomicznej
# netlogit() to regresja logistyczna z testami permutacyjnymi

cat("\n=== QAP Logit (regresja logistyczna sieciowa) ===\n\n")

# Przygotowanie tablicy predyktorów: 3D array (K × n × n)
X <- array(NA, dim = c(3, n, n))
X[1, , ] <- mat_org
X[2, , ] <- mat_side
X[3, , ] <- mat_rank_diff
dimnames(X) <- list(c("ta_sama_org", "ta_sama_strona", "roznica_rang"), nms, nms)

qap_logit <- netlogit(adj, X, reps = 1000)
summary(qap_logit)

cat("\nInterpretacja:\n")
cat("Współczynnik 'ta_sama_org' = efekt wspólnej organizacji (log-odds)\n")
cat("Współczynnik 'ta_sama_strona' = efekt strony (po kontroli za org)\n")
cat("Współczynnik 'roznica_rang' = efekt różnicy rang\n")
cat("P-wartości z permutacji — nie z rozkładu normalnego!\n")


# --- TWOJE ZADANIE (QAP) --------------------------------------------------
#
# 1. Która zmienna ma najsilniejszy efekt w regresji logistycznej?
# 2. Czy 'strona' dodaje coś ponad 'organizację'?
# 3. Czego QAP NIE potrafi nam powiedzieć? (Wskazówka: tranzytywność)
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ----------------------------------------------------------------------


# ==============================================================================
#
#   CZĘŚĆ 2: ERGM — MODEL PRZEŁĄCZANIA KRAWĘDZI
#
# ==============================================================================
# WARSZTAT 7
# PYTANIE BADAWCZE:
# Czy homofilia organizacyjna jest istotna PO uwzględnieniu tranzytywności?
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   CZĘŚĆ 2: ERGM                         ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

# --- 7a. Model 0: edges ------------------------------------------------------

cat("MODEL 0: edges (bazowa gęstość)\n")
model0 <- ergm(net_wire ~ edges)
cat(sprintf("  edges = %.3f\n\n", coef(model0)["edges"]))


# --- 7b. Model 1: + nodematch(org) -------------------------------------------

cat("MODEL 1: + nodematch(organization)\n")
model1 <- ergm(net_wire ~ edges + nodematch("organization"))
cat(sprintf("  edges = %.3f\n", coef(model1)["edges"]))
cat(sprintf("  nodematch(org) = %.3f\n\n", coef(model1)["nodematch.organization"]))


# --- 7c. Model 2: + absdiff(rank) --------------------------------------------

cat("MODEL 2: + absdiff(rank)\n")
model2 <- ergm(net_wire ~ edges + nodematch("organization") + absdiff("rank"))
cat(sprintf("  edges = %.3f\n", coef(model2)["edges"]))
cat(sprintf("  nodematch(org) = %.3f\n", coef(model2)["nodematch.organization"]))
cat(sprintf("  absdiff(rank) = %.3f\n\n", coef(model2)["absdiff.rank"]))


# --- 7d. Model 3: + gwesp — KLUCZOWY MODEL -----------------------------------

cat("MODEL 3: + gwesp(0.5) — KLUCZOWY MODEL\n")
cat("(Estymacja MCMC — może potrwać do minuty...)\n")

model3 <- ergm(net_wire ~ edges + nodematch("organization") +
                 absdiff("rank") + gwesp(0.5, fixed = TRUE),
               control = control.ergm(MCMLE.maxit = 20,
                                       MCMC.burnin = 10000,
                                       MCMC.samplesize = 5000,
                                       seed = 42))
summary(model3)

cat("\n>>> KLUCZOWE PORÓWNANIE <<<\n")
cat(sprintf("M1: nodematch(org) = %.3f\n", coef(model1)["nodematch.organization"]))
cat(sprintf("M3: nodematch(org) = %.3f\n", coef(model3)["nodematch.organization"]))
cat("\nCzy spadł? Tak — część efektu pochłonęła tranzytywność.\n")
cat("Czy nadal istotny? Sprawdź p-wartość w summary powyżej.\n")
cat("Jeśli TAK — silosy to NIEZALEŻNY mechanizm.\n")


# --- 7e. Model 4: + nodematch(side) ------------------------------------------

cat("\nMODEL 4: + nodematch(side)\n")
model4 <- ergm(net_wire ~ edges + nodematch("organization") +
                 nodematch("side") + absdiff("rank") +
                 gwesp(0.5, fixed = TRUE),
               control = control.ergm(MCMLE.maxit = 20,
                                       MCMC.burnin = 10000,
                                       MCMC.samplesize = 5000,
                                       seed = 42))
summary(model4)


# --- 7f. Porównanie modeli ----------------------------------------------------

cat("\n=== PORÓWNANIE MODELI ERGM ===\n\n")

modele <- list("M0: edges" = model0, "M1: +org" = model1,
                "M2: +rank" = model2, "M3: +GWESP" = model3,
                "M4: +side" = model4)

porownanie <- tibble(
  model = names(modele),
  AIC = sapply(modele, AIC),
  BIC = sapply(modele, BIC),
  parametry = sapply(modele, function(m) length(coef(m)))
)
print(porownanie)

cat(sprintf("\nNajlepszy wg AIC: %s\n", porownanie$model[which.min(porownanie$AIC)]))
cat(sprintf("Najlepszy wg BIC: %s\n", porownanie$model[which.min(porownanie$BIC)]))


# --- 7g. Goodness-of-fit -----------------------------------------------------

cat("\n=== GOF (Model 3) ===\n")
gof3 <- gof(model3 ~ degree + espartners + distance)

png("ergm_gof.png", width = 1200, height = 900, res = 150)
par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot(gof3, main = "")
dev.off()
cat("Zapisano: ergm_gof.png\n")
par(mfrow = c(1, 1))


# --- 7h. Wizualizacja: cztery sieci z różnych parametrów ----------------------
# Pokazuje, co robią poszczególne terminy ERGM

cat("\n=== Symulacja: co robią poszczególne parametry ERGM ===\n")

# Tworzę pustą sieć 30-węzłową z atrybutem organizacji
sim_net <- network(30, directed = FALSE, density = 0)
org_sim <- c(rep("A", 15), rep("B", 15))
set.vertex.attribute(sim_net, "group", org_sim)

set.seed(42)

sim1 <- simulate(sim_net ~ edges, coef = c(-2.5))
sim2 <- simulate(sim_net ~ edges + nodematch("group"), coef = c(-4, 2.5))
sim3 <- simulate(sim_net ~ edges + gwesp(0.5, fixed = TRUE), coef = c(-3.5, 0.8))
sim4 <- simulate(sim_net ~ edges + nodematch("group") + gwesp(0.5, fixed = TRUE),
                 coef = c(-4.5, 2.0, 0.7))

plot_sim <- function(net, tytul) {
  g <- intergraph::asIgraph(net)
  grp <- get.vertex.attribute(net, "group")
  V(g)$group <- grp
  
  ggraph(as_tbl_graph(g), layout = "fr") +
    geom_edge_link(alpha = 0.3, color = "grey50") +
    geom_node_point(aes(color = group), size = 4) +
    scale_color_manual(values = c("A" = "#3B82F6", "B" = "#EF4444"), guide = "none") +
    labs(title = tytul) +
    theme_void() +
    theme(plot.title = element_text(face = "bold", size = 11, hjust = 0.5))
}

p_sim <- plot_sim(sim1, "Tylko edges\n(losowa rzadka)") +
  plot_sim(sim2, "+ nodematch\n(silosy)") +
  plot_sim(sim3, "+ gwesp\n(kliki)") +
  plot_sim(sim4, "+ nodematch + gwesp\n(silosy z klikami)") +
  plot_annotation(
    title = "Co robią poszczególne parametry ERGM?",
    subtitle = "Sieci symulowane z różnych zestawów parametrów",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 12, hjust = 0.5, color = "grey40")
    )
  )

ggsave("ergm_cztery_sieci.png", p_sim, width = 14, height = 7, dpi = 200, bg = "white")
cat("Zapisano: ergm_cztery_sieci.png\n")


# --- TWOJE ZADANIE (ERGM) -------------------------------------------------
#
# 1. Czy nodematch(org) jest nadal istotny w M3? Co to oznacza?
# 2. Jaki jest kierunek efektu rangi? Homofilia czy heterofilia?
# 3. Który model jest najlepszy wg AIC? Czy M4 poprawia M3?
# 4. Na GOF: co model odtwarza najlepiej, a co najgorzej?
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ODPOWIEDŹ 4: ...
# ----------------------------------------------------------------------


# ==============================================================================
#
#   CZĘŚĆ 3: LATENT SPACE MODEL — STATYSTYCZNA MAPA SPOŁECZNA
#
# ==============================================================================
# WARSZTAT 8
# PYTANIE BADAWCZE:
# Jak wygląda latentna mapa The Wire?
# Czy klastry odpowiadają organizacjom? Gdzie są brokerzy?
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   CZĘŚĆ 3: LATENT SPACE MODEL           ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

library(latentnet)

# --- 8a. Model bez kowariatów ------------------------------------------------

cat("LATENT SPACE MODEL 1: bez kowariatów\n")
cat("(Estymacja MCMC — to potrwa 1-2 minuty...)\n\n")

ls_model1 <- ergmm(net_wire ~ euclidean(d = 2),
                     seed = 42,
                     control = control.ergmm(burnin = 5000,
                                              sample.size = 2000,
                                              interval = 5))
summary(ls_model1)


# --- 8b. Wizualizacja: krzywa odległość → prawdopodobieństwo -----------------

# Estymowany intercept z modelu
alpha_hat <- coef(ls_model1)["(Intercept)"]

curve_df <- tibble(
  distance = seq(0, 6, by = 0.05),
  probability = plogis(alpha_hat - distance)
)

p_curve <- ggplot(curve_df, aes(x = distance, y = probability)) +
  geom_line(linewidth = 1.5, color = "#3B82F6") +
  geom_hline(yintercept = 0.5, linetype = "dotted", color = "grey60") +
  annotate("text", x = 4.5, y = 0.55, label = "P = 0.5", color = "grey50", size = 4) +
  labs(
    title = "Intuicja Latent Space Model",
    subtitle = "Im większa odległość w przestrzeni latentnej, tym mniejsze prawdopodobieństwo relacji",
    x = "Odległość latentna między aktorami",
    y = "Prawdopodobieństwo krawędzi"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

ggsave("lsm_krzywa.png", p_curve, width = 10, height = 6, dpi = 200, bg = "white")
cat("Zapisano: lsm_krzywa.png\n")


# --- 8c. Ekstrakcja pozycji i mapa latentna -----------------------------------

pos_latent <- ls_model1$mkl$Z

latent_df <- tibble(
  name         = network.vertex.names(net_wire),
  organization = get.vertex.attribute(net_wire, "organization"),
  rank         = get.vertex.attribute(net_wire, "rank"),
  Z1           = pos_latent[, 1],
  Z2           = pos_latent[, 2]
)

# Constraint Burta — oznaczenie brokerów
constraint_scores <- constraint(g_wire)
latent_df$constraint <- constraint_scores[match(latent_df$name, V(g_wire)$name)]
latent_df$is_broker <- latent_df$constraint < quantile(latent_df$constraint, 0.3, na.rm = TRUE)

org_colors <- c("policja" = "#3B82F6", "barksdale" = "#EF4444",
                "prawo" = "#22C55E", "polityka" = "#F59E0B", "inne" = "#94A3B8")

p_latent <- ggplot(latent_df, aes(x = Z1, y = Z2)) +
  geom_point(aes(color = organization,
                 size = ifelse(is_broker, 7, 4),
                 shape = ifelse(is_broker, 18, 16)), alpha = 0.85) +
  geom_text(
    data = latent_df |> filter(is_broker | name %in% c("Avon", "Burrell", "Wallace")),
    aes(label = name), size = 4.5, fontface = "bold", color = "grey20",
    nudge_y = 0.18, check_overlap = TRUE
  ) +
  scale_color_manual(values = org_colors, name = "Organizacja") +
  scale_size_identity() + scale_shape_identity() +
  labs(
    title = "Latentna mapa społeczna — The Wire S1",
    subtitle = "Pozycje estymowane modelem Latent Space (Hoff et al., 2002). Diamenty = brokerzy.",
    x = "Wymiar latentny 1 (bez interpretacji kierunkowej)",
    y = "Wymiar latentny 2 (bez interpretacji kierunkowej)"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"), legend.position = "right")

ggsave("latent_space_mapa.png", p_latent, width = 12, height = 8, dpi = 200, bg = "white")
cat("Zapisano: latent_space_mapa.png\n")


# --- 8d. Wersja ciemna -------------------------------------------------------

p_latent_dark <- ggplot(latent_df, aes(x = Z1, y = Z2)) +
  geom_point(aes(color = organization,
                 size = ifelse(is_broker, 7, 4),
                 shape = ifelse(is_broker, 18, 16)), alpha = 0.85) +
  geom_text(
    data = latent_df |> filter(is_broker | name %in% c("Avon", "Burrell", "Wallace")),
    aes(label = name), size = 4.5, fontface = "bold", color = "#E2E8F0",
    nudge_y = 0.18, check_overlap = TRUE
  ) +
  scale_color_manual(values = org_colors, name = "Organizacja") +
  scale_size_identity() + scale_shape_identity() +
  labs(title = "Latentna mapa społeczna — The Wire S1",
       subtitle = "Diamenty = brokerzy (niski constraint). Osie bez interpretacji kierunkowej.",
       x = "Wymiar latentny 1", y = "Wymiar latentny 2") +
  theme_minimal(base_size = 14) +
  theme(
    plot.background = element_rect(fill = "#1A1D23", color = NA),
    panel.background = element_rect(fill = "#1A1D23", color = NA),
    panel.grid = element_line(color = "#2D3748"),
    plot.title = element_text(face = "bold", color = "white"),
    plot.subtitle = element_text(color = "#94A3B8"),
    axis.text = element_text(color = "#94A3B8"),
    axis.title = element_text(color = "#94A3B8"),
    legend.text = element_text(color = "#CBD5E1"),
    legend.title = element_text(color = "#CBD5E1"),
    legend.position = "right"
  )

ggsave("latent_space_mapa_dark.png", p_latent_dark, width = 12, height = 8, dpi = 200)
cat("Zapisano: latent_space_mapa_dark.png\n")


# --- 8e. Porównanie: FR layout vs. Latent Space --------------------------------

set.seed(42)
layout_fr <- layout_with_fr(g_wire)

fr_df <- tibble(name = V(g_wire)$name, organization = V(g_wire)$organization,
                X1 = layout_fr[,1], X2 = layout_fr[,2])

p_fr <- ggplot(fr_df, aes(x = X1, y = X2)) +
  geom_point(aes(color = organization), size = 4, alpha = 0.8) +
  geom_text(aes(label = name), size = 3, color = "grey30",
            nudge_y = 0.8, check_overlap = TRUE) +
  scale_color_manual(values = org_colors, guide = "none") +
  labs(title = "Fruchterman-Reingold",
       subtitle = "Algorytm wizualizacyjny\n(optymalizuje estetykę)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey50"))

p_ls <- ggplot(latent_df, aes(x = Z1, y = Z2)) +
  geom_point(aes(color = organization), size = 4, alpha = 0.8) +
  geom_text(aes(label = name), size = 3, color = "grey30",
            nudge_y = 0.15, check_overlap = TRUE) +
  scale_color_manual(values = org_colors, guide = "none") +
  labs(title = "Latent Space Model",
       subtitle = "Model statystyczny\n(optymalizuje prawdopodobieństwo)") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", size = 14, hjust = 0.5),
        plot.subtitle = element_text(size = 10, hjust = 0.5, color = "grey50"))

p_compare <- p_fr + p_ls +
  plot_annotation(
    title = "Layout wizualizacyjny vs. model statystyczny",
    subtitle = "Te same dane, dwa podejścia — FR optymalizuje estetykę, LSM optymalizuje prawdopodobieństwo",
    theme = theme(
      plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
      plot.subtitle = element_text(size = 11, hjust = 0.5, color = "grey40")
    )
  )

ggsave("fr_vs_latentspace.png", p_compare, width = 14, height = 7, dpi = 200, bg = "white")
cat("Zapisano: fr_vs_latentspace.png\n")


# --- 8f. Model z kowariatą organizacji ----------------------------------------

cat("\nLATENT SPACE MODEL 2: + kowariata organizacji\n")

ls_model2 <- ergmm(net_wire ~ euclidean(d = 2) + nodematch("organization"),
                     seed = 42,
                     control = control.ergmm(burnin = 5000,
                                              sample.size = 2000,
                                              interval = 5))
summary(ls_model2)

cat("\n=== Porównanie BIC ===\n")
cat(sprintf("  Model 1 (bez kowariatów): BIC = %.1f\n", ls_model1$bic$overall))
cat(sprintf("  Model 2 (+ organizacja):  BIC = %.1f\n", ls_model2$bic$overall))
cat("  Niższy BIC = lepszy model.\n")
cat("  Jeśli BIC spadł — organizacja dodaje informację ponad geometrię.\n")


# --- TWOJE ZADANIE (Latent Space) ------------------------------------------
#
# 1. Na mapie latentnej: czy klastry odpowiadają organizacjom?
# 2. Gdzie są brokerzy? Czy są na granicach klastrów?
# 3. Porównaj FR z Latent Space. Co wygląda INACZEJ?
# 4. Czy kowariata organizacji poprawia model (BIC)?
#
# ODPOWIEDŹ 1: ...
# ODPOWIEDŹ 2: ...
# ODPOWIEDŹ 3: ...
# ODPOWIEDŹ 4: ...
# ----------------------------------------------------------------------


# ==============================================================================
#
#   BONUS: STOCHASTIC BLOCKMODEL (do samodzielnej pracy)
#
# ==============================================================================
# SBM odkrywa grupy algorytmicznie — nie wymaga narzuconych kategorii.
# Pytanie: czy algorytm "odkryje" podział policja/Barksdale?
# ==============================================================================

cat("\n╔══════════════════════════════════════════╗\n")
cat("║   BONUS: STOCHASTIC BLOCKMODEL          ║\n")
cat("╚══════════════════════════════════════════╝\n\n")

library(sbm)

cat("Dopasowuję SBM (1-6 bloków)...\n\n")

adj_bin <- as_adjacency_matrix(g_wire, sparse = FALSE)
adj_bin[adj_bin > 0] <- 1
diag(adj_bin) <- 0

fit_sbm <- estimateSimpleSBM(
  netMat = adj_bin,
  model = "bernoulli",
  directed = FALSE,
  estimOptions = list(plot = FALSE, verbosity = 0, nbCores = 1,
                      nbBlocksRange = c(1, 6))
)

cat(sprintf("Optymalny podział: K = %d bloków\n\n", fit_sbm$nbBlocks))

# Tabela krzyżowa: bloki vs. organizacja
cat("=== Bloki odkryte przez SBM vs. organizacja ===\n")
cross_tab <- table(
  organizacja = V(g_wire)$organization,
  blok = paste0("Blok_", fit_sbm$memberships)
)
print(cross_tab)

cat("\nCzy algorytm 'odkrył' podział policja/Barksdale?\n")
cat("Porównaj tabelę — jeśli jeden blok to głównie policja,\n")
cat("drugi to głównie Barksdale — podział jest 'realny' sieciowo.\n")

# Macierz prawdopodobieństw między blokami
cat("\n=== Macierz prawdopodobieństw Π ===\n")
pi_hat <- fit_sbm$connectParam$mean
print(round(pi_hat, 3))

cat("\nWysoka wartość na przekątnej = silos (gęsto wewnątrz).\n")
cat("Niska poza = słaby kontakt między blokami.\n")


# --- Wizualizacje SBM --------------------------------------------------------

# Macierz sąsiedztwa uporządkowana wg bloków
png("sbm_macierz.png", width = 800, height = 800, res = 150)
plot(fit_sbm, type = "data", ordered = TRUE,
     main = "SBM: macierz sąsiedztwa uporządkowana wg bloków")
dev.off()
cat("Zapisano: sbm_macierz.png\n")

# Meso-plot bloków
png("sbm_meso.png", width = 800, height = 600, res = 150)
plot(fit_sbm, type = "meso",
     main = "SBM: widok mezoskopowy bloków")
dev.off()
cat("Zapisano: sbm_meso.png\n")

# Heatmapa macierzy Π
K <- fit_sbm$nbBlocks
pi_df <- expand.grid(from = 1:K, to = 1:K)
pi_df$prob <- as.vector(pi_hat)

p_pi <- ggplot(pi_df, aes(x = factor(to), y = factor(from), fill = prob)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = round(prob, 2)), size = 6, fontface = "bold") +
  scale_fill_gradient(low = "white", high = "#3B82F6", name = "P(krawędź)") +
  scale_y_discrete(limits = rev) +
  coord_equal() +
  labs(
    title = "SBM: macierz prawdopodobieństw między blokami",
    subtitle = "Wysoka wartość na przekątnej = silos",
    x = "Blok docelowy", y = "Blok źródłowy"
  ) +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold"))

ggsave("sbm_heatmapa.png", p_pi, width = 8, height = 7, dpi = 200, bg = "white")
cat("Zapisano: sbm_heatmapa.png\n")


# ==============================================================================
#
#   SYNTEZA: PORÓWNANIE CZTERECH PODEJŚĆ
#
# ==============================================================================

cat("\n\n")
cat("╔════════════════════════════════════════════════════════════════════╗\n")
cat("║          PORÓWNANIE CZTERECH PODEJŚĆ MODELOWYCH                  ║\n")
cat("╠════════════════════════════════════════════════════════════════════╣\n")
cat("║ Model         | Pytanie               | Co losowe?              ║\n")
cat("╠════════════════════════════════════════════════════════════════════╣\n")
cat("║ QAP           | Korelacja?            | Przypisanie etykiet     ║\n")
cat("║ ERGM          | Mechanizmy?           | Cała sieć               ║\n")
cat("║ Latent Space  | Ukryta geometria?     | Pozycje w przestrzeni   ║\n")
cat("║ Blockmodel    | Jakie grupy?          | Przynależność do bloków ║\n")
cat("╠════════════════════════════════════════════════════════════════════╣\n")
cat("║                                                                  ║\n")
cat("║ QAP:     'organizacja koreluje z siecią'                         ║\n")
cat("║ ERGM:    'korelacja niezależna od tranzytywności — silosy realne' ║\n")
cat("║ Latent:  'dwa klastry, brokerzy na granicy'                      ║\n")
cat("║ SBM:     'algorytm sam odkrywa podział odpowiadający org.'       ║\n")
cat("║                                                                  ║\n")
cat("║ Razem: cztery dowody, cztery perspektywy, jeden wniosek.        ║\n")
cat("╚════════════════════════════════════════════════════════════════════╝\n")

cat("\n=== Koniec bloku 3. Zapisz: save.image('blok3_ostateczny.RData') ===\n")
