library(readxl)
dati <- read_excel("//mo-dc2012/Doc_comuni/STREPTOCOCCUS AGALACTIAE/COLLABORAZIONE UNI-MI/Valle d'Aosta isolati per progetto IZS_ec 2.xlsx", 
                                                          sheet = "antibiogrammi", range = "A3:O62")
View(dati)

library(tidyverse)

#1. Preparazione: definizione lista antibiotici
# Estrae automaticamente tutte le colonne antibiotici (cioè tutte quelle dopo ST)
antibiotics <- names(dati)[4:15]   
antibiotics

#2. Mettiamo i dati in formato long (la base di tutto)

dati_long <- dati %>%
  pivot_longer(
    cols = all_of(antibiotics),
    names_to = "antibiotic",
    values_to = "result"
  )
view(dati_long)

# 3. Test statistico tra FARM (A vs B)

safe_fisher <- function(farm, result) {
  
  tab <- table(farm, result)
  
  if(nrow(tab) < 2 | ncol(tab) < 2){
    return(NA_real_)
  }
  
  fisher.test(tab)$p.value
}

farm_test <- dati_long %>%
  group_by(antibiotic) %>%
  summarise(
    p_value = safe_fisher(FARM, result),
    .groups = "drop"
  )

view(farm_test)

# 4. Test statistici ST ↔ Sensibilità

ST_test <- dati_long %>%
  group_by(antibiotic) %>%
  summarise(
    p_value = safe_fisher(ST, result),
    .groups = "drop"
  )


view(ST_test)

# 6. versione binaria

dati_long_bin <- dati_long %>%
  mutate(result_bin = if_else(result == "R", "R", "nonR"))

farm_test_bin <- dati_long_bin %>%
  group_by(antibiotic) %>%
  summarise(
    p_value = safe_fisher(FARM, result_bin),
    .groups = "drop"
  )

view(farm_test_bin)


ST_test_bin <- dati_long_bin %>%
  group_by(antibiotic) %>%
  summarise(
    p_value = safe_fisher(ST, result_bin),
    .groups = "drop"
  )

view(ST_test_bin)

# 7. tabella finale

final_table <- farm_test %>%
  rename(p_farm = p_value) %>%
  left_join(
    ST_test %>% rename(p_ST = p_value),
    by = "antibiotic"
  )

view(final_table)


# heatmap

heatmap_data <- dati_long %>%
  group_by(FARM, antibiotic) %>%
  summarise(
    n = n(),
    n_R = sum(result == "R"),
    perc_R = (n_R / n) * 100,
    .groups = "drop"
  )

heatmap_data <- heatmap_data %>%
  mutate(label = paste0(n_R, "/", n))

ggplot(heatmap_data, aes(x = antibiotic, y = FARM, fill = perc_R)) +
  geom_tile(color = "white") +
  geom_text(aes(label = label), size = 4) +
  scale_fill_gradient(
    low = "white",
    high = "red",
    name = "% resistant"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )
