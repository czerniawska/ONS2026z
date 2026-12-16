# Moduł 5: Uprzedzenia i nierówności systemowe
## Skrypt dla studentów (180 min)

### O zajęciach

Pytanie nie brzmi tylko „czy model działa?”, ale **„dla kogo działa, kogo pomija i czyje błędy utrwala?”**. Najpierw szukamy źródeł biasu w badaniu społecznym, potem przenosimy te pojęcia do pipeline'u ML, a na końcu audytujemy model rekrutacyjny w R.

---

### Pliki

| Plik | Co to jest |
|---|---|
| `kandydaci_student.csv` | 8000 kandydatów do pracy (dane syntetyczne) |
| `student_warsztat_bias_rekrutacja.R` | skrypt warsztatowy |

Oba pliki trzymaj w jednym katalogu i ustaw go jako katalog roboczy. Skrypt używa tylko bazowego R (bez dodatkowych pakietów).

**Zmienne:** `grupa` (A/B), `plec` (K/M), `region`, `tryb_studiow`, `prestiz_uczelni`, `staz`, `doswiadczenie_miesiace`, `certyfikaty`, `portfolio_score`, `test_techniczny`, `cv_score`, `interview_score` oraz target `przyjety_historycznie` (czy firma przyjęła kandydata w przeszłości).

---

### Przebieg warsztatu

1. **Base rates:** jaki odsetek przyjmowano historycznie w każdej grupie? Czy to wygląda neutralnie?
2. **Model M1:** regresja logistyczna **bez** `grupa` i `plec`. Metryki globalne.
3. **Metryki grupowe:** dla `grupa`, `plec` i przecięcia `grupa × płeć`.
   - **Checkpoint:** model nie używał zmiennych wrażliwych. Dlaczego nadal może dawać nierówne wyniki? Które zmienne mogą działać jako **proxy**?
4. **Model M3:** tylko `test_techniczny`, `portfolio_score`, `certyfikaty`. Porównaj luki z M1.
5. **Raport w parach** (5–8 min):
   - 1 zdanie: co model przewiduje naprawdę?
   - 1 zdanie: która grupa jest najbardziej narażona na błąd?
   - 3 rekomendacje: dane / model / procedura rekrutacyjna

---

### Ściąga metryk

| | Predykcja 0 | Predykcja 1 |
|---|---|---|
| **Rzeczywiste 0** | TN | FP (fałszywie przyjęty) |
| **Rzeczywiste 1** | FN (fałszywie odrzucony) | TP |

- **Accuracy** = (TP + TN) / wszyscy
- **Selection rate** = odsetek predykcji „przyjąć”
- **TPR** (equal opportunity) = TP / (TP + FN): jaki odsetek „kwalifikowanych” model przepuszcza
- **FPR** = FP / (FP + TN)
- **FNR** = FN / (FN + TP): jaki odsetek „kwalifikowanych” model odrzuca
- **Luka (gap)** = max − min metryki między grupami; **ratio** = min / max

Różne metryki odpowiadają na różne pytania o krzywdę. Przy różnych base rates nie da się wyrównać wszystkich naraz, więc wybór metryki jest decyzją normatywną, nie techniczną.

---

### Pojęcia z części teoretycznej

- **Bias vs. szum:** większa próba zmniejsza błąd losowy, ale nie naprawia systematycznego.
- **Sampling bias, non-response, social desirability, mode effects, measurement bias.**
- **Proxy variable:** zmienna, która nie jest wrażliwa, ale silnie z nią koreluje (np. region, prestiż uczelni).
- **Etykieta historyczna:** target zapisujący decyzje instytucji, a nie samo zjawisko.
- **Feedback loop:** decyzje modelu tworzą nowe dane treningowe.

---

### Rozszerzenia (dla chętnych / zadanie domowe)

- Zmień `threshold` z 0,50 na 0,40 i 0,60. Jak zmieniają się luki FPR i FNR?
- Sprawdź metryki osobno dla `grupa` i dla `plec`. Co ukrywa agregacja?
- Która pomyłka jest tu bardziej kosztowna: FP czy FN? Dla kogo?
- Napisz krótką **model card** dla M1 albo M3: zastosowanie, ograniczenia, grupy ryzyka, metryki grupowe, zalecenia wdrożeniowe.
