# student_warsztat_bias_rekrutacja.R
# Warsztat studencki: audyt biasu i nierówności systemowych
# Założenie: w katalogu roboczym jest plik `kandydaci_student.csv`.
# Ten skrypt NIE używa ukrytej zmiennej sukces_po_roku.
#
# Proponowany przebieg:
# 1. Wczytaj dane i sprawdź rozkład decyzji historycznych.
# 2. Zbuduj model M1 bez jawnych zmiennych wrażliwych.
# 3. Porównaj metryki globalne i grupowe.
# 4. Zbuduj model M3 z mniejszą liczbą proxy nierówności.
# 5. Odpowiedz na pytania interpretacyjne.

set.seed(2026)

plik_student <- "kandydaci_student.csv"
threshold <- 0.50

if (!file.exists(plik_student)) {
  stop(
    "Nie znaleziono pliku kandydaci_student.csv. ",
    "Upewnij się, że plik jest w katalogu roboczym."
  )
}

# -----------------------------------------------------------------------------
# 1. Wczytanie danych
# -----------------------------------------------------------------------------

dane <- read.csv(plik_student, fileEncoding = "UTF-8")

dane$grupa <- factor(dane$grupa)
dane$plec <- factor(dane$plec)
dane$region <- factor(dane$region)
dane$tryb_studiow <- factor(dane$tryb_studiow)
dane$grupa_plec <- interaction(dane$grupa, dane$plec, sep = "_")

dane$przyjety_historycznie <- as.integer(dane$przyjety_historycznie)
dane$staz <- as.integer(dane$staz)

cat("Liczba obserwacji:", nrow(dane), "\n")
cat("Liczba zmiennych:", ncol(dane), "\n\n")

cat("Odsetek historycznie przyjętych w całych danych:\n")
print(round(mean(dane$przyjety_historycznie), 3))
cat("\nOdsetek historycznie przyjętych według grupy:\n")
print(aggregate(przyjety_historycznie ~ grupa, data = dane, mean))
cat("\nOdsetek historycznie przyjętych według grupa x płeć:\n")
print(aggregate(przyjety_historycznie ~ grupa + plec, data = dane, mean))
cat("\n")

# Pytanie do omówienia:
# Czy już na tym etapie widać, że decyzje historyczne są rozłożone nierówno?

# -----------------------------------------------------------------------------
# 2. Podział train / test
# -----------------------------------------------------------------------------

idx_train <- sample(seq_len(nrow(dane)), size = floor(0.70 * nrow(dane)))
train <- dane[idx_train, ]
test <- dane[-idx_train, ]

cat("Train:", nrow(train), "obserwacji\n")
cat("Test :", nrow(test), "obserwacji\n\n")

# -----------------------------------------------------------------------------
# 3. Funkcje pomocnicze
# -----------------------------------------------------------------------------

metryki_binarne <- function(y_true, y_pred) {
  y_true <- as.integer(y_true)
  y_pred <- as.integer(y_pred)

  tp <- sum(y_true == 1 & y_pred == 1)
  fp <- sum(y_true == 0 & y_pred == 1)
  tn <- sum(y_true == 0 & y_pred == 0)
  fn <- sum(y_true == 1 & y_pred == 0)

  data.frame(
    n = length(y_true),
    accuracy = mean(y_true == y_pred),
    selection_rate = mean(y_pred == 1),
    true_positive_rate = ifelse(tp + fn == 0, NA, tp / (tp + fn)),
    false_positive_rate = ifelse(fp + tn == 0, NA, fp / (fp + tn)),
    false_negative_rate = ifelse(fn + tp == 0, NA, fn / (fn + tp)),
    precision = ifelse(tp + fp == 0, NA, tp / (tp + fp)),
    row.names = NULL
  )
}

metryki_grupowe <- function(df, group_col, y_col, pred_col) {
  wartosci <- sort(unique(df[[group_col]]))

  wyniki <- lapply(wartosci, function(w) {
    d <- df[df[[group_col]] == w, ]
    met <- metryki_binarne(d[[y_col]], d[[pred_col]])

    data.frame(
      zmienna = group_col,
      wartosc = as.character(w),
      met,
      row.names = NULL
    )
  })

  out <- do.call(rbind, wyniki)
  num_cols <- sapply(out, is.numeric)
  out[num_cols] <- lapply(out[num_cols], function(x) round(x, 3))
  out
}

luka_metryki <- function(metrics_df, metric_name) {
  x <- metrics_df[[metric_name]]
  x <- x[!is.na(x)]

  data.frame(
    metryka = metric_name,
    min = round(min(x), 3),
    max = round(max(x), 3),
    gap = round(max(x) - min(x), 3),
    ratio_min_max = round(min(x) / max(x), 3),
    row.names = NULL
  )
}

raport_luk <- function(metrics_df) {
  do.call(rbind, list(
    luka_metryki(metrics_df, "selection_rate"),
    luka_metryki(metrics_df, "accuracy"),
    luka_metryki(metrics_df, "false_positive_rate"),
    luka_metryki(metrics_df, "false_negative_rate"),
    luka_metryki(metrics_df, "true_positive_rate")
  ))
}

# -----------------------------------------------------------------------------
# 4. Model M1: bez jawnych zmiennych wrażliwych
# -----------------------------------------------------------------------------

# Cel: sprawdzić, czy usunięcie `grupa` i `plec` z modelu wystarcza, aby usunąć
# nierówne wyniki.
model_m1 <- glm(
  przyjety_historycznie ~
    cv_score + test_techniczny + portfolio_score + interview_score +
    staz + certyfikaty + prestiz_uczelni + doswiadczenie_miesiace +
    tryb_studiow + region,
  data = train,
  family = binomial()
)

summary(model_m1)

test$pred_prob_m1 <- predict(model_m1, newdata = test, type = "response")
test$pred_m1 <- as.integer(test$pred_prob_m1 >= threshold)

cat("\nGlobalne metryki modelu M1:\n")
print(round(metryki_binarne(test$przyjety_historycznie, test$pred_m1), 3))
cat("\n")

cat("Metryki M1 według grupy:\n")
metryki_m1_grupa <- metryki_grupowe(test, "grupa", "przyjety_historycznie", "pred_m1")
print(metryki_m1_grupa)
cat("\n")

cat("Metryki M1 według płci:\n")
metryki_m1_plec <- metryki_grupowe(test, "plec", "przyjety_historycznie", "pred_m1")
print(metryki_m1_plec)
cat("\n")

cat("Metryki M1 według grupa x płeć:\n")
metryki_m1_gp <- metryki_grupowe(test, "grupa_plec", "przyjety_historycznie", "pred_m1")
print(metryki_m1_gp)
cat("\n")

cat("Luki metryk dla M1 (grupa x płeć):\n")
print(raport_luk(metryki_m1_gp))
cat("\n")

# Zatrzymaj się tutaj i odpowiedz na pytania:
# 1. Czy model M1 używał zmiennych `grupa` i `plec`?
# 2. Jeśli nie, to dlaczego nadal może dawać nierówne wyniki?
# 3. Które predyktory w M1 mogą działać jako proxy nierówności systemowych?

# -----------------------------------------------------------------------------
# 5. Model M3: mniej silnych proxy
# -----------------------------------------------------------------------------

# Ten model celowo usuwa część predyktorów mocno związanych z dostępem do zasobów
# i subiektywną oceną rozmowy.
model_m3 <- glm(
  przyjety_historycznie ~ test_techniczny + portfolio_score + certyfikaty,
  data = train,
  family = binomial()
)

summary(model_m3)

test$pred_prob_m3 <- predict(model_m3, newdata = test, type = "response")
test$pred_m3 <- as.integer(test$pred_prob_m3 >= threshold)

cat("Globalne metryki modelu M3:\n")
print(round(metryki_binarne(test$przyjety_historycznie, test$pred_m3), 3))
cat("\n")

cat("Metryki M3 według grupa x płeć:\n")
metryki_m3_gp <- metryki_grupowe(test, "grupa_plec", "przyjety_historycznie", "pred_m3")
print(metryki_m3_gp)
cat("\n")

cat("Luki metryk dla M3 (grupa x płeć):\n")
print(raport_luk(metryki_m3_gp))
cat("\n")

# -----------------------------------------------------------------------------
# 6. Porównanie M1 vs M3
# -----------------------------------------------------------------------------

porownanie_globalne <- rbind(
  data.frame(model = "M1_bez_wrazliwych",
             round(metryki_binarne(test$przyjety_historycznie, test$pred_m1), 3)),
  data.frame(model = "M3_mniej_proxy",
             round(metryki_binarne(test$przyjety_historycznie, test$pred_m3), 3))
)

cat("Porównanie globalne modeli:\n")
print(porownanie_globalne)
cat("\n")

porownanie_luk <- rbind(
  data.frame(model = "M1_bez_wrazliwych", raport_luk(metryki_m1_gp)),
  data.frame(model = "M3_mniej_proxy", raport_luk(metryki_m3_gp))
)

cat("Porównanie luk fairness:\n")
print(porownanie_luk)
cat("\n")

# -----------------------------------------------------------------------------
# 7. Krótki raport końcowy studentów
# -----------------------------------------------------------------------------

cat("Pytania do krótkiego raportu (3–5 zdań na każde):\n")
cat("1. Czy globalna accuracy wystarcza do oceny modelu? Dlaczego?\n")
cat("2. Co model M1 przewiduje lepiej: kompetencje kandydatów czy historyczne decyzje instytucji?\n")
cat("3. Czy model M3 jest 'sprawiedliwszy'? Jaką cenę płaci za to w skuteczności?\n")
cat("4. Jakie zmiany zaproponowalibyście: w danych, w modelu i w procedurze rekrutacyjnej?\n")

# Opcjonalne rozszerzenie po dyskusji:
# - zmień threshold z 0.50 na 0.40 lub 0.60 i zobacz, jak zmieniają się luki,
# - sprawdź metryki osobno dla `grupa` i dla `plec`,
# - zastanów się, która pomyłka jest tutaj bardziej kosztowna: false positive czy false negative.
