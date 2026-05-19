source(here('R', 'librerie.R'))

dati <- read_excel("dati/Valle d'Aosta isolati per progetto IZS_ec 2.xlsx", 
                      sheet = "Analisi")
view(dati)

library(janitor)

dati <- clean_names(dati)

dati <- dati %>% mutate(
  farm = recode(farm,
                "DALBARD" = "A",
                "DALBARD REMO" = "A",
                "GLASSIER" = "B",
                "GLACIER" = "B",
                "DAMARINO" = "C",
                "ANSELMET" = "D",
                "Anselmet Julien" = "D"))

view(dati)

# Quanti time point per animale?
dati %>%
  count(cow_id, farm, name = "n_timepoints") %>%
  arrange(desc(n_timepoints)) %>%
  print(n = Inf)

# Riepilogo
dati %>%
  count(cow_id) %>%
  count(n, name = "n_animali") %>%
  rename(n_timepoints = n)

#inserisco colonna per identificativo sintetico animale

dati <- dati %>%
  group_by(farm) %>%
  mutate(animal_id = paste0(farm, match(cow_id, unique(cow_id)))) %>%
  ungroup()

#lo converto in livelli per poterlo ordinare correttamente
dati <- dati %>%
  mutate(animal_id = factor(animal_id, 
                            levels = unique(animal_id[order(farm, as.numeric(sub("[A-Z]+", "", animal_id)))])))

# Verifica
dati %>% select(farm, cow_id, animal_id) %>% distinct() %>% arrange(farm, animal_id) %>% view()

view(dati)
dati <- dati %>%
  relocate(animal_id, .after = cow_id)

#filtro per soli allevamenti A e B
dati_AB <- dati %>% filter(farm != "C") %>% 
  filter(farm != "D")

library(tidyverse)
library(ggplot2)


# Analisi MLST ------------------------------------------------------------



# Conta e proporzioni degli ST per farm
st_farm <- dati %>%
  mutate(st = factor(st)) %>%
  count(farm, st) %>%
  group_by(farm) %>%
  mutate(prop = n / sum(n),
         label = paste0(n, "\n(", round(prop * 100), "%)"))

st_farm_plot <- ggplot(st_farm, aes(x = farm, y = prop, fill = st)) +
  geom_col(position = "fill", color = "white", linewidth = 0.4) +
  geom_text(aes(label = label),
            position = position_fill(vjust = 0.5),
            size = 3.2, color = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(palette = "Set2", name = "ST") +
  labs(title = "Distribuzione degli ST per allevamento",
       x = "Allevamento", y = "Proporzione") +
  theme_minimal(base_size = 13)

st_farm_plot

# Tabella di contingenza farm × ST
tab_st <- table(dati$farm, dati$st)
tab_st

# Chi-quadro (se celle ≥ 5), altrimenti Fisher
chisq.test(tab_st)
# oppure:
fisher.test(tab_st, simulate.p.value = TRUE, B = 10000)



# Proporzione di ceppi con trasposone per farm
trasp_farm <- dati_AB %>%
  mutate(trasp_bin = ifelse(trasposone == "SI", 1, 0)) %>%
  group_by(farm) %>%
  summarise(
    n_tot   = n(),
    n_si    = sum(trasp_bin),
    prop_si = mean(trasp_bin),
    .groups = "drop"
  )

print(trasp_farm)

trasp_farm_plot <- ggplot(trasp_farm, aes(x = farm, y = prop_si, fill = farm)) +
  geom_col(color = "white", show.legend = FALSE) +
  geom_text(aes(label = paste0(n_si, "/", n_tot, "\n(",
                               round(prop_si * 100), "%)")),
            vjust = -0.4, size = 4, fontface = "bold") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
  scale_fill_brewer(palette = "Set1") +
  labs(title = "Prevalenza del trasposone per allevamento",
       x = "Allevamento", y = "% ceppi con trasposone") +
  theme_minimal(base_size = 13)

trasp_farm_plot


# Tabella farm × trasposone
tab_trasp <- table(dati_AB$farm, dati_AB$trasposone)
tab_trasp

fisher.test(tab_trasp)   # preferibile con n piccolo (63 isolati)


# Trasposone per ST (dentro ogni allevamento)
#Utile per capire se il trasposone è legato a un ST specifico:

trasp_st_farm_plot <- dati_AB %>%
  count(farm, st, trasposone) %>%
  ggplot(aes(x = factor(st), y = n, fill = trasposone)) +
  geom_col(position = "dodge", color = "white") +
  facet_wrap(~ farm, scales = "free_x") +
  scale_fill_manual(values = c("SI" = "#e74c3c", "NO" = "#2ecc71"),
                    name = "Trasposone") +
  labs(title = "Presenza del trasposone per ST e allevamento",
       x = "ST", y = "N° isolati") +
  theme_minimal(base_size = 12)

trasp_st_farm_plot

#Evoluzione temporale - Poco utile

dati_AB %>%
  mutate(st = factor(st)) %>%
  count(farm, time_points, st) %>%
  ggplot(aes(x = time_points, y = n, color = st, group = st)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  facet_wrap(~ farm) +
  scale_color_brewer(palette = "Set2", name = "ST") +
  labs(title = "Dinamica degli ST nel tempo per allevamento",
       x = "Time point", y = "N° isolati") +
  theme_minimal(base_size = 12)


#Evoluzione temporale per singolo animale

cow_tp_plot <- dati_AB %>%
  mutate(st = factor(st)) %>%
  ggplot(aes(x = time_points, y = animal_id, color = st, 
             shape = trasposone, group = animal_id)) +
  geom_line(linewidth = 0.7, color = "grey60") +
  geom_point(size = 4) +
  facet_wrap(~ farm, scales = "free_y", ncol = 1) +
  scale_color_brewer(palette = "Set2", name = "ST") +
  scale_shape_manual(values = c("NO" = 15, "SI" = 17),  # quadrato pieno / triangolo pieno
                     name = "Trasposone") +
  scale_y_discrete(limits = rev) +
  labs(title = "ST per animale nel tempo",
       x = "Time point", y = "Animale") +
  theme_minimal(base_size = 12) +
  theme(panel.spacing = unit(1, "lines"))
 

cow_tp_plot



# Analisi AMR -------------------------------------------------------------


# --- Preparazione dati lunghi ---
amr_cols <- c("amoxicillin_clavulanate", "ampicillin", "cefazolin", "ceftiofur",
              "enrofloxacin", "eritromycin", "gentamycin", "oxacillin",
              "penicillin", "pirlimycin", "rifampicin", "trimetoprim_sulfonamids")

dati_long <- dati_AB %>%
  pivot_longer(cols = all_of(amr_cols),
               names_to = "antibiotico", values_to = "SIR") %>%
  mutate(
    antibiotico = recode(antibiotico, !!!nomi_ab),  # <-- aggiunta
    SIR = factor(SIR, levels = c("S", "I", "R")),
    st  = factor(st)
  )

nomi_ab <- c(
  "amoxicillin_clavulanate"  = "AMC",
  "ampicillin"               = "AM",
  "cefazolin"                = "CZ",
  "ceftiofur"                = "CTF",
  "enrofloxacin"             = "ENR",
  "eritromycin"              = "E",
  "gentamycin"               = "GM",
  "oxacillin"                = "OX",
  "penicillin"               = "P",
  "pirlimycin"               = "PIR",
  "rifampicin"               = "RA",
  "trimetoprim_sulfonamids"  = "SXT"
)

colori_sir <- c("S" = "#2ecc71", "I" = "#f39c12", "R" = "#e74c3c")

# Labeller per ST
label_st <- dati_AB %>%
  count(st) %>%
  mutate(label = paste0("ST ", st, " (n=", n, ")"),
         st = as.character(st)) %>%  # deve matchare il tipo nel df
  select(st, label) %>%
  deframe()

# Labeller per farm
label_farm <- dati_AB %>%
  count(farm) %>%
  mutate(label = paste0("Farm ", farm, " (n=", n, ")"),
         farm = as.character(farm)) %>%
  select(farm, label) %>%
  deframe()

# --- GRAFICO 1: tutti i ceppi ---
p1 <- dati_long %>%
  count(antibiotico, SIR) %>%
  group_by(antibiotico) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = antibiotico, y = prop, fill = SIR)) +
  geom_col(position = "stack", color = "white", linewidth = 0.3) +
  geom_text(aes(label = paste0(round(prop * 100), "%")) ,
            position = position_stack(vjust = 0.5), size = 3) +
  scale_fill_manual(values = colori_sir) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  labs(title = "Profilo AMR — tutti i ceppi (n = 63)",
       x = NULL, y = "Proporzione", fill = "Interpretazione") +
  theme_minimal(base_size = 12)

# --- GRAFICO 2: per ST ---
p2 <- dati_long %>%
  mutate(st = as.character(st)) %>%
  count(st, antibiotico, SIR) %>%
  group_by(st, antibiotico) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = antibiotico, y = prop, fill = SIR)) +
  geom_col(position = "stack", color = "white", linewidth = 0.3) +
  geom_text(aes(label = paste0(round(prop * 100), "%")) ,
            position = position_stack(vjust = 0.5), size = 2.5) +
  scale_fill_manual(values = colori_sir) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  facet_wrap(~ st, ncol = 1, labeller = labeller(st = label_st)) +
  labs(title = "Profilo AMR per ST",
       x = NULL, y = "Proporzione", fill = "Interpretazione") +
  theme_minimal(base_size = 11)

# --- GRAFICO 3: per allevamento ---
p3 <- dati_long %>%
  mutate(st = as.character(st)) %>%
  count(farm, antibiotico, SIR) %>%
  group_by(farm, antibiotico) %>%
  mutate(prop = n / sum(n)) %>%
  ggplot(aes(x = antibiotico, y = prop, fill = SIR)) +
  geom_col(position = "stack", color = "white", linewidth = 0.3) +
  geom_text(aes(label = paste0(round(prop * 100), "%")) ,
            position = position_stack(vjust = 0.5), size = 2.5) +
  scale_fill_manual(values = colori_sir) +
  scale_y_continuous(labels = scales::percent) +
  scale_x_discrete(guide = guide_axis(angle = 45)) +
  facet_wrap(~ farm, ncol = 1, labeller = labeller(farm = label_farm)) +
  labs(title = "Profilo AMR per allevamento",
       x = NULL, y = "Proporzione", fill = "Interpretazione") +
  theme_minimal(base_size = 11)

# Visualizza
p1
p2
p3


# analisi statistica AMR --------------------------------------------------


dati_long %>%
  filter(antibiotico %in% c("E", "ENR", "P", "RA")) %>%
  count(antibiotico, SIR) %>%
  pivot_wider(names_from = SIR, values_from = n, values_fill = 0)

#solo per ENR e RA ho numeri sufficienti per fare analisi statistica

# Crea variabile binaria solo per ENR e RA
dati_long_bin <- dati_long %>%
  filter(antibiotico %in% c("ENR", "RA")) %>%
  mutate(non_S = ifelse(SIR == "S", 0, 1))

# Fisher per farm
dati_long_bin %>%
  group_by(antibiotico) %>%
  summarise(
    p_farm = fisher.test(table(farm, non_S))$p.value,
    .groups = "drop"
  )

# Fisher per ST
dati_long_bin %>% filter(st != 2531) %>% 
  group_by(antibiotico) %>%
  summarise(
    p_st = fisher.test(table(st, non_S), simulate.p.value = TRUE, B = 10000)$p.value,
    .groups = "drop"
  )
