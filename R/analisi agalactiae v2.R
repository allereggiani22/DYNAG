# =============================================================================
# ANALISI RESISTENZA ANTIBIOTICI - S. agalactiae
# Confronto tra allevamenti (FARM) e sequenze tipo (ST)
# =============================================================================

library(readxl)
library(tidyverse)

# -----------------------------------------------------------------------------
# 1. CARICAMENTO DATI
# -----------------------------------------------------------------------------
dati <- read_excel(
  "//mo-dc2012/Doc_comuni/STREPTOCOCCUS AGALACTIAE/COLLABORAZIONE UNI-MI/Valle d'Aosta isolati per progetto IZS_ec 2.xlsx",
  sheet = "antibiogrammi",
  range = "A3:O62"
)

# -----------------------------------------------------------------------------
# 2. PREPARAZIONE: lista antibiotici e formato long
# -----------------------------------------------------------------------------
antibiotics <- names(dati)[4:15]
cat("Antibiotici inclusi nell'analisi:\n")
print(antibiotics)

dati_long <- dati %>%
  pivot_longer(
    cols      = all_of(antibiotics),
    names_to  = "antibiotic",
    values_to = "result"
  )

# Versione binaria: R vs non-R (S + I collassati insieme)
dati_long_bin <- dati_long %>%
  mutate(result_bin = if_else(result == "R", "R", "nonR"))

# -----------------------------------------------------------------------------
# 3. FUNZIONE STATISTICA (Fisher's exact test robusto)
# -----------------------------------------------------------------------------
# - simulate.p.value = TRUE: gestisce celle con conteggi molto bassi
# - tryCatch: evita crash su casi estremi
# - controllo su nrow/ncol: evita test su tabelle degeneri
safe_fisher <- function(group, result) {
  tab <- table(group, result)
  if (nrow(tab) < 2 || ncol(tab) < 2) return(NA_real_)
  tryCatch(
    fisher.test(tab, simulate.p.value = TRUE, B = 10000)$p.value,
    error = function(e) NA_real_
  )
}

# -----------------------------------------------------------------------------
# 4. TEST SU DATI COMPLETI (S / I / R)
# -----------------------------------------------------------------------------
farm_test <- dati_long %>%
  group_by(antibiotic) %>%
  summarise(p_farm = safe_fisher(FARM, result), .groups = "drop")

ST_test <- dati_long %>%
  group_by(antibiotic) %>%
  summarise(p_ST = safe_fisher(ST, result), .groups = "drop")

# -----------------------------------------------------------------------------
# 5. TEST SU DATI BINARI (R vs nonR)  ← BUG CORRETTO: ora si usa result_bin
# -----------------------------------------------------------------------------
farm_test_bin <- dati_long_bin %>%
  group_by(antibiotic) %>%
  summarise(p_farm_bin = safe_fisher(FARM, result_bin), .groups = "drop")

ST_test_bin <- dati_long_bin %>%
  group_by(antibiotic) %>%
  summarise(p_ST_bin = safe_fisher(ST, result_bin), .groups = "drop")

# -----------------------------------------------------------------------------
# 6. TABELLA FINALE con correzione per test multipli (Benjamini-Hochberg)
# -----------------------------------------------------------------------------
# BH è più potente del Bonferroni e appropriato per test correlati (stesso dataset)
final_table <- farm_test %>%
  left_join(ST_test,       by = "antibiotic") %>%
  left_join(farm_test_bin, by = "antibiotic") %>%
  left_join(ST_test_bin,   by = "antibiotic") %>%
  mutate(
    p_farm_adj     = p.adjust(p_farm,     method = "BH"),
    p_ST_adj       = p.adjust(p_ST,       method = "BH"),
    p_farm_bin_adj = p.adjust(p_farm_bin, method = "BH"),
    p_ST_bin_adj   = p.adjust(p_ST_bin,   method = "BH")
  ) %>%
  select(antibiotic,
         p_farm, p_farm_adj,
         p_ST,   p_ST_adj,
         p_farm_bin, p_farm_bin_adj,
         p_ST_bin,   p_ST_bin_adj)

cat("\n--- Tabella finale (p-value grezzi e corretti BH) ---\n")
print(final_table, n = Inf)

# Evidenzia risultati significativi dopo correzione
cat("\n--- Risultati significativi (p_adj < 0.05) ---\n")
final_table %>%
  filter(if_any(ends_with("_adj"), ~ !is.na(.x) & .x < 0.05)) %>%
  print()

# -----------------------------------------------------------------------------
# 7. HEATMAP PER FARM
# -----------------------------------------------------------------------------
heatmap_farm <- dati_long %>%
  group_by(FARM, antibiotic) %>%
  summarise(
    n      = n(),
    n_R    = sum(result == "R", na.rm = TRUE),
    perc_R = n_R / n * 100,
    .groups = "drop"
  ) %>%
  mutate(label = paste0(n_R, "/", n))

ggplot(heatmap_farm, aes(x = antibiotic, y = FARM, fill = perc_R)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = label), size = 4, fontface = "bold") +
  scale_fill_gradient(low = "white", high = "#c0392b", name = "% R",
                      limits = c(0, 100)) +
  labs(
    title    = "Resistenza antibiotica per allevamento (FARM)",
    subtitle = "Etichette: n resistenti / n totali",
    x        = "Antibiotico",
    y        = "Allevamento"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x      = element_text(angle = 45, hjust = 1),
    panel.grid       = element_blank(),
    plot.title       = element_text(face = "bold"),
    legend.position  = "right"
  )

# -----------------------------------------------------------------------------
# 8. HEATMAP PER ST
# -----------------------------------------------------------------------------
heatmap_ST <- dati_long %>%
  group_by(ST, antibiotic) %>%
  summarise(
    n      = n(),
    n_R    = sum(result == "R", na.rm = TRUE),
    perc_R = n_R / n * 100,
    .groups = "drop"
  ) %>%
  mutate(label = paste0(n_R, "/", n))

ggplot(heatmap_ST, aes(x = antibiotic, y = factor(ST), fill = perc_R)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = label), size = 3.5, fontface = "bold") +
  scale_fill_gradient(low = "white", high = "#c0392b", name = "% R",
                      limits = c(0, 100)) +
  labs(
    title    = "Resistenza antibiotica per sequenza tipo (ST)",
    subtitle = "Etichette: n resistenti / n totali",
    x        = "Antibiotico",
    y        = "ST"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x     = element_text(angle = 45, hjust = 1),
    panel.grid      = element_blank(),
    plot.title      = element_text(face = "bold"),
    legend.position = "right"
  )

# =============================================================================
# NOTE METODOLOGICHE
# =============================================================================
# 1. Fisher's exact test con simulate.p.value = TRUE è consigliato quando
#    le celle hanno conteggi attesi < 5, frequente con pochi isolati per ST.
#
# 2. La correzione BH (Benjamini-Hochberg) controlla il False Discovery Rate
#    ed è preferibile al Bonferroni quando i test sono correlati (stesso dataset).
#    Interpretazione: p_adj < 0.05 significa che ci si aspetta < 5% di falsi
#    positivi tra i risultati dichiarati significativi.
#
# 3. ATTENZIONE ALL'INDIPENDENZA: Fisher's test assume osservazioni indipendenti.
#    Se più isolati provengono dallo stesso animale, questa assunzione è violata.
#    In quel caso valutare un modello logistico misto con lme4:
#
#    library(lme4)
#    m <- glmer(result_bin == "R" ~ antibiotic + (1|FARM), 
#               data = dati_long_bin, family = binomial)
# =============================================================================
