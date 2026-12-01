library(dplyr)
library(tidyr)
library(tidyverse)
library(lubridate)

# 2. Lettura del dataset grezzo originale
df_raw <- read_csv("Dataset_14-day_AA_depression_symptoms_mood_and_PHQ-9.csv")

# Punto 6 prof verifica item positivi # Risponde alla domanda : 'che segno ha la correlazione con l'umore?'

cor(df_raw$q7, df_raw$happiness.score, use ='pairwise.complete.obs'
      )
cor(df_raw$q8, df_raw$happiness.score, use = 'pairwise.complete.obs'
      )
cor(df_raw$q46, df_raw$happiness.score, use = 'pairwise.complete.obs'
      )
cor(df_raw$q47, df_raw$happiness.score, use = 'pairwise.complete.obs'
      ) 


# 1. Definizione delle colonne ICD e PHQ
icd_cols <- c("q1", "q2", "q3", "q4", "q5", "q6", "q7", "q8", "q9", 
              "q10", "q11", "q12", "q13", "q14", "q16", "q46", "q47")
phq_cols <- paste0("phq", 1:9)

# 2. Finestra temporale [-14, 0]
df_window <- df_raw %>% 
  filter(phq.day >= -14 & phq.day <= 0)

# 3. Identificazione dei 118 utenti validi
utenti_validi <- df_window %>%
  filter(!is.na(happiness.score)) %>%
  filter(if_any(all_of(icd_cols), ~ !is.na(.x))) %>%
  mutate(rel_day = floor(phq.day)) %>%     # floor arrotonda per difetto all'intero
  group_by(user_id) %>%
  summarise(n_completed_days = n_distinct(rel_day), .groups = "drop") %>%
  filter(n_completed_days >= 12)

# 4. Creazione del dataset filtrato per i soli utenti validi
df_filtered <- df_window %>%
  inner_join(utenti_validi, by = "user_id") %>%
  mutate(rel_day = floor(phq.day))

# 5. STEP SEPARATO: Calcolo medie e osservazioni ICD (CON ACCORPAMENTO PONDERATO)
icd_summary <- df_filtered %>%
  group_by(user_id) %>%
  summarise(
    # Accorpamenti: c() unisce tutte le risposte dei due item e ne fa la media pesata
    q1_2 = mean(c(q1, q2), na.rm = TRUE),             n_obs_q1_2 = sum(!is.na(c(q1, q2))),
    q3_4 = mean(c(q3, q4), na.rm = TRUE),             n_obs_q3_4 = sum(!is.na(c(q3, q4))),
    q5_6 = mean(c(q5, q6), na.rm = TRUE),             n_obs_q5_6 = sum(!is.na(c(q5, q6))),
    q7_8 = mean(c(q7, q8), na.rm = TRUE),             n_obs_q7_8 = sum(!is.na(c(q7, q8))),
    q9_10 = mean(c(q9, q10), na.rm = TRUE),           n_obs_q9_10 = sum(!is.na(c(q9, q10))),
    q11_12 = mean(c(q11, q12), na.rm = TRUE),         n_obs_q11_12 = sum(!is.na(c(q11, q12))),
    q_46_47 = mean(c(q46, q47), na.rm = TRUE),        n_obs_q46_47 = sum(!is.na(c(q46, q47))),
    
    # Variabili singole non accorpate
   n_obs_q13 = sum(!is.na(q13)), q13 = mean(q13, na.rm = TRUE),
   n_obs_q14 = sum(!is.na(q14)), q14 = mean(q14, na.rm = TRUE),
   n_obs_q16 = sum(!is.na(q16)), q16 = mean(q16, na.rm = TRUE),
    .groups = "drop"
  )

# 6. Estrazione delle informazioni fisse per utente (demografiche, PHQ-9, happiness)
df_base <- df_filtered %>%
  group_by(user_id) %>%
  summarise(
    age = first(age),
    sex = first(sex),
    
    # PHQ-9 items
    across(all_of(phq_cols), first),
    
    # Totale PHQ-9 rigoroso
    PHQ9_Total = if_else(
      if_all(all_of(phq_cols), ~ !is.na(.)),
      sum(c_across(all_of(phq_cols))),
      NA_real_
    ),
    
    n_completed_days = first(n_completed_days),
    primo_giorno_gg_prima_PHQ9 = abs(min(phq.day, na.rm = TRUE)),
    ultimo_giorno_gg_prima_PHQ9 = abs(max(phq.day, na.rm = TRUE)),
    
    avg_hap_total_14d = mean(happiness.score, na.rm = TRUE),
    avg_hap_morning   = mean(happiness.score[period.name == "morning"], na.rm = TRUE),
    avg_hap_midday    = mean(happiness.score[period.name == "midday"], na.rm = TRUE),
    avg_hap_evening   = mean(happiness.score[period.name == "evening"], na.rm = TRUE),
    
    .groups = "drop"
  )

# Nuove colonne

nuove_colonne_icd <- c('q1_2', 'q3_4', 'q5_6', 'q7_8', 'q9_10', 'q_46_47', 'q11_12', 'q13', 'q14', 'q16' )

# 7. Unione finale di tutte le parti e ordinamento strutturale a 54 colonne
df_clinico_final <- df_base %>%
  inner_join(icd_summary, by = "user_id") %>%
  filter(!is.na(PHQ9_Total)) %>%
  mutate(across(c(avg_hap_morning, avg_hap_midday, avg_hap_evening, all_of(nuove_colonne_icd)), ~ ifelse(is.nan(.), NA_real_, .))) %>%
  select(
    user_id, age, sex, PHQ9_Total, 
    phq1, phq2, phq3, phq4, phq5, phq6, phq7, phq8, phq9, 
    n_completed_days, primo_giorno_gg_prima_PHQ9, ultimo_giorno_gg_prima_PHQ9, 
    avg_hap_total_14d, avg_hap_morning, avg_hap_midday, avg_hap_evening, 
    q1_2, n_obs_q1_2, q3_4, n_obs_q3_4, 
    q5_6, n_obs_q5_6, q7_8, n_obs_q7_8, 
    q9_10, n_obs_q9_10, q_46_47, n_obs_q46_47, q11_12, n_obs_q11_12, 
    q13, n_obs_q13, q14, n_obs_q14, 
    q16, n_obs_q16
  )

# Punto 5: descrittivi del campione (N = 118)
# qui tutte le righe: PHQ-9 totale, età, genere

summary(df_clinico_final$PHQ9_Total)
sd(df_clinico_final$PHQ9_Total)
summary(df_clinico_final$age)
sd(df_clinico_final$age, na.rm = TRUE)
table(df_clinico_final$sex, useNA = 'ifany')

confronti_inclusi <- df_window %>%
  group_by(user_id) %>%
  summarise(n_giorni = n_distinct(floor(phq.day)),
            across(all_of(phq_cols), first), 
            .groups = 'drop') %>%
  mutate(incluso = user_id %in% df_clinico_final$user_id,
         phq_tot = rowSums(across(all_of(phq_cols))))

nrow(confronti_inclusi)
table(confronti_inclusi$incluso)
sum(!is.na(confronti_inclusi$phq_tot))

confronti_inclusi%>%
  group_by(incluso) %>%
  summarise(
    n = n(),
    giorni_M = mean(n_giorni),
    giorni_DS = sd(n_giorni),
    phq_M = mean(phq_tot, na.rm = TRUE),
    phq_DS = sd(phq_tot, na.rm = TRUE),
    n_phq_compl = sum(!is.na(phq_tot))
  )

t.test(phq_tot ~ incluso, data = confronti_inclusi)
wilcox.test(phq_tot ~ incluso, data = confronti_inclusi)

sum(!is.na(confronti_inclusi$phq_tot))

# 7. Filtra df_filtered sui SOLI 118 utenti finali (non i 122 intermedi)
df_filtered_finale <- df_filtered %>%
  filter(user_id %in% df_clinico_final$user_id)

# 8. Quanti giorni su 14 i partecipanti hanno usato l'app?
giorni_usati <- df_filtered_finale %>%
  mutate(giorno_sum = abs(rel_day)) %>%
  group_by(user_id) %>%
  summarise(n_giorni_usati = n_distinct(giorno_sum), .groups = 'drop')

ggplot(giorni_usati, aes(x = n_giorni_usati)) +
  geom_histogram(binwidth = 1, boundary = 0.5, fill = 'steelblue', color = 'white') +
  scale_x_continuous(breaks = 1:14) +
  labs(x = 'Days with app use (out of 14)', y = 'Number of participants') +
  theme_minimal()
ggsave('istogramma_giorni_usati.pdf', width = 7, height = 5)

cat('Partecipanti con tutti e 14 i giorni:',
    sum(giorni_usati$n_giorni_usati == 14), '/', nrow(giorni_usati),
    sprintf('(%.1f%%)\n', 100*mean(giorni_usati$n_giorni_usati == 14)))

# 10. UMORE: motivazione per cui abbiamo aggregato (mattina/mezzogiorno/sera)

periodi <- c('morning', 'midday', 'evening')

griglia_umore <- df_filtered_finale %>%
  distinct(user_id) %>%
  tidyr::crossing(rel_day = unique(df_filtered_finale$rel_day), period.name = periodi)

copertura_umore_per_slot <- df_filtered_finale %>%
  filter(!is.na(happiness.score)) %>%
  distinct(user_id, rel_day, period.name) %>%
  mutate(presente = TRUE) %>%
  right_join(griglia_umore, by = c("user_id","rel_day","period.name")) %>%
  mutate(presente = replace_na(presente, FALSE)) %>%
  group_by(rel_day, period.name) %>%
  summarise(perc_presente = 100 * mean(presente), .groups = 'drop')

ggplot(copertura_umore_per_slot, aes(x = perc_presente)) +
  geom_histogram(binwidth = 5, fill = 'darkorange', color = 'white') +
  labs(x = 'Participants with available data (%)', y = 'Number of day-time slots') +
  theme_minimal()
ggsave('istogramma_copertura_umore_per_slot.pdf', width = 7, height = 5)

cat('Copertura MEDIA per singolo slot giorno-fascia (umore):',
    round(mean(copertura_umore_per_slot$perc_presente), 1), '%\n')


# 11. ITEM ICD: perché non si possono studiare giorno per giorno ----
griglia_icd <- df_filtered_finale %>%
  distinct(user_id) %>%
  tidyr::crossing(rel_day = unique(df_filtered_finale$rel_day), item = icd_cols)

copertura_icd_per_slot <- df_filtered_finale %>%
  select(user_id, rel_day, all_of(icd_cols)) %>%
  pivot_longer(all_of(icd_cols), names_to = "item", values_to = "valore") %>%
  filter(!is.na(valore)) %>%
  distinct(user_id, rel_day, item) %>%
  mutate(presente = TRUE) %>%
  right_join(griglia_icd, by = c("user_id","rel_day","item")) %>%
  mutate(presente = replace_na(presente, FALSE)) %>%
  group_by(rel_day, item) %>%
  summarise(perc_presente = 100 * mean(presente), .groups = "drop")

ggplot(copertura_icd_per_slot, aes(x = perc_presente)) +
  geom_histogram(binwidth = 5, fill = "firebrick", color = "white") +
  labs(x = "Participants with available data (%)", y = "Number of day-item slots") +
  theme_minimal()
ggsave("istogramma_copertura_icd_per_slot.pdf", width = 7, height = 5)

cat("Copertura MEDIA per singolo slot giorno-item (ICD):",
    round(mean(copertura_icd_per_slot$perc_presente), 1), "%\n")
cat("Slot con copertura sotto il 20%:",
    sum(copertura_icd_per_slot$perc_presente < 20), "/", nrow(copertura_icd_per_slot),
    sprintf(" (%.1f%%)\n", 100*mean(copertura_icd_per_slot$perc_presente < 20)))

# 11.b Punto 7: item x fascia oraria (confondimento contenuto-orario per la RQ2)

item_per_fascia <- df_filtered_finale %>%
  select(period.name, all_of(icd_cols)) %>%
  pivot_longer(all_of(icd_cols), names_to = 'item', values_to = 'valore') %>%  # N.B pivot_longer
  filter(!is.na(valore)) %>%
  count(item, period.name) %>%
  pivot_wider(names_from = period.name, values_from = n,
              values_fill = 0) %>%  # N.B pivot_wider
  select(item, morning, midday, evening)

View(item_per_fascia)

write.csv(item_per_fascia, 'item_per_fascia_csv', row.names = FALSE)


# 12. PERCHÉ AGGREGARE Q1+Q2 ECC. PER SINTOMO: confronto frequenze ----
n_obs_item <- df_filtered_finale %>%
  select(user_id, all_of(icd_cols)) %>%
  pivot_longer(all_of(icd_cols), names_to = "item", values_to = "valore") %>%
  group_by(user_id, item) %>%
  summarise(n_obs = sum(!is.na(valore)), .groups = "drop")

n_obs_sintomo <- icd_summary %>%
  filter(user_id %in% df_clinico_final$user_id) %>%   # allinea anche icd_summary ai 118
  select(user_id, starts_with("n_obs_")) %>%
  pivot_longer(-user_id, names_to = "sintomo", values_to = "n_obs")

confronto <- bind_rows(
  n_obs_item %>% transmute(n_obs, livello = "Single item (17 variables)"),
  n_obs_sintomo %>% transmute(n_obs, livello = "Aggregated symptom (10 variables)")
)

ggplot(confronto, aes(x = n_obs, fill = livello)) +
  geom_histogram(binwidth = 2, position = "identity", alpha = 0.6, color = "white") +
  labs(x = "Number of observations over 14 days", y = "Count (participant * variables)", fill = "") +
  theme_minimal()
ggsave("istogramma_confronto_item_vs_sintomo.pdf", width = 7, height = 5)

cat("Media n_obs per singolo item:", round(mean(n_obs_item$n_obs), 1), "\n")
cat("Media n_obs per sintomo aggregato:", round(mean(n_obs_sintomo$n_obs), 1), "\n")
cat("Aumento percentuale medio:",
    round(100*(mean(n_obs_sintomo$n_obs)/mean(n_obs_item$n_obs) - 1), 1), "%\n")

# 13 COVERAGE DECK IN PRIMO PIANO

n_obs_map <- c(
  Depressed_Mood = 'n_obs_q1_2',
  Loss_of_Interest_and_Enjoyment = 'n_obs_q3_4',
  Increasing_Fatigability = 'n_obs_q5_6',
  Self_Esteem_and_Self_Confidence = 'n_obs_q7_8',
  Bleak_and_Pessimistic_view_of_the_future = 'n_obs_q46_47',
  Ideas_of_Guilt_and_Unworthiness = 'n_obs_q9_10',
  Concentration_and_Attention = 'n_obs_q11_12',
  Ideas_or_Acts_of_Self_Harm_or_Suicide = 'n_obs_q16',
  Disturbed_Sleep = 'n_obs_q13',
  Diminished_Appetite = 'n_obs_q14'
)

mean_nobs_per_symptom <- sapply(n_obs_map, function(col) mean(df_clinico_final[[col]], na.rm = TRUE))

coverage_summary <- list(
  copertura_media_umore = round(mean(copertura_umore_per_slot$perc_presente),1),
  copertura_media_icd = round(mean(copertura_icd_per_slot$perc_presente), 1),
  mean_nobs_per_symptom = round(mean_nobs_per_symptom,1),
  nobs_range = round(range(mean_nobs_per_symptom), 1)
)

saveRDS(coverage_summary,'coverage_summary.rds')

cat('\n=== Riepilogo Copertura (Punto 5) ====\n')
cat('Copertura media umore per slot:',coverage_summary$copertura_media_umore, '%\n')
cat('Copertura media ICD per slot:', coverage_summary$copertura_media_icd, '%\n')
cat('N osservazioni medie per sintomo EMA (min-max):',
    coverage_summary$nobs_range[1], '-', coverage_summary$nobs_range[2], '\n')
print(coverage_summary$mean_nobs_per_symptom)


# Punto 8: affidabilità delle medie EMA - risposte in formato lungo
risposte_lunghe <- df_filtered_finale %>%
  select(user_id, all_of(icd_cols)) %>%
  pivot_longer(all_of(icd_cols), names_to = "item", values_to = "valore") %>%
  filter(!is.na(valore)) %>%
  mutate(sintomo = case_when(
    item %in% c("q1", "q2")   ~ "Depressed Mood",
    item %in% c("q3", "q4")   ~ "Loss of Interest and Enjoyment",
    item %in% c("q5", "q6")   ~ "Increased Fatigability",
    item %in% c("q7", "q8")   ~ "Reduced Self-Esteem and Self-Confidence",
    item %in% c("q9", "q10")  ~ "Ideas of Guilt and Unworthiness",
    item %in% c("q11", "q12") ~ "Reduced Concentration and Attention",
    item %in% c("q46", "q47") ~ "Bleak and Pessimistic Views of the Future",
    item == "q13"             ~ "Disturbed Sleep",
    item == "q14"             ~ "Diminished Appetite",
    item == "q16"             ~ "Ideas or Acts of Self-Harm or Suicide"
  ))

nrow(risposte_lunghe)
table(risposte_lunghe$sintomo, useNA = 'ifany')

# Punto 8: affidabilità delle medie EMA (ICC + Spearman-Brown)
library(lme4)

calcola_affidabilita <- function(nome_sintomo) {
  dati <- risposte_lunghe %>% filter(sintomo == nome_sintomo)
  mod  <- lmer(valore ~ 1 + (1 | user_id), data = dati)
  vc   <- as.data.frame(VarCorr(mod))
  icc  <- vc$vcov[1] / (vc$vcov[1] + vc$vcov[2])
  k    <- nrow(dati) / n_distinct(dati$user_id)
  rel  <- (k * icc) / (1 + (k - 1) * icc)
  data.frame(sintomo      = nome_sintomo,
             n_persone    = n_distinct(dati$user_id),
             k_medio      = round(k, 1),
             ICC          = round(icc, 2),
             affidabilita = round(rel, 2))
}

affidabilita_ema <- lapply(unique(risposte_lunghe$sintomo), calcola_affidabilita) %>%
  bind_rows() %>%
  arrange(affidabilita)

affidabilita_ema
write.csv(affidabilita_ema, "affidabilita_ema.csv", row.names = FALSE)




# Esportazione finale
write.csv(df_clinico_final, "Dataset_Clinico_ricostruito.csv", row.names = FALSE)

View(df_clinico_final)

################################
# ANALISI PRELIMINARI E DIAGNOSTICA PER NETWORK ANALYSIS
# (Collegamento direttamente a df_clinico_final)


library(psych) # Per skewness, kurtosis e descrittive
library(corrplot) # Per la matrice di correlazione
library(gridExtra) # Per l'esportazione tabelle


# -------------------------------------------
# 1. SELEZIONE DELLE VARIABILI NUMERICHE PER LA NETWORK ANALYSIS
# -------------------------------------------

df_clinico_final <- df_clinico_final %>%
 rename(
      'Little Interest' = phq1,
      'Feeling Down' = phq2,
      'Sleep Problems' = phq3,
      'Fatigue' = phq4,
      'Appetite Problems' = phq5,
      'Feeling Bad About Self' = phq6,
      'Concentration Problems' = phq7,
      'Psychomotor Changes' = phq8,
      'Thoughts of Death' = phq9
  )
  
df_clinico_final <- df_clinico_final %>%
  rename(
    'Depressed Mood' = q1_2,
    'Loss of Interest' = q3_4,
    'Increased Fatigability' = q5_6,
    'Reduced Self-Esteem' = q7_8,
    'Pessimism About Future' = q_46_47,
    'Guilt and Unworthiness' = q9_10,
    'Reduced Concentration' = q11_12,
    'Self-Harm or Suicide' = q16,
    'Disturbed Sleep' = q13,
    'Diminished Appetite' = q14,
    'Happiness Morning' = avg_hap_morning,
    'Happiness Midday' = avg_hap_midday,
    'Happiness Evening' = avg_hap_evening
  )

names(df_clinico_final)

phq_vars <- c("Little Interest", "Feeling Down", "Sleep Problems", "Fatigue",
              "Appetite Problems", "Feeling Bad About Self", "Concentration Problems",
              "Psychomotor Changes", "Thoughts of Death")

hap_vars <- c("Happiness Morning", "Happiness Midday", "Happiness Evening")

domande_icd_accorpate_vars <- c("Depressed Mood", "Loss of Interest", "Increased Fatigability",
                                "Reduced Self-Esteem", "Pessimism About Future",
                                "Guilt and Unworthiness", "Reduced Concentration",
                                "Self-Harm or Suicide", "Disturbed Sleep", "Diminished Appetite")

all(c(phq_vars, hap_vars, domande_icd_accorpate_vars) %in% names(df_clinico_final))

# Isoliamo solo i nodi che entreranno nella Network Analysis
# (Escludiamo ID, demografiche, contatori n_obs e il totale PHQ9_Total per evitare collinearità fittizia)
df_numeric <- df_clinico_final %>%
  select(all_of(phq_vars), all_of(hap_vars), all_of(domande_icd_accorpate_vars))

# ------------------------------------------------------------------------------
# 2. CONTROLLO VALORI MANCANTI (MISSING DATA)
# ------------------------------------------------------------------------------
missing_summary <- colSums(is.na(df_numeric))
cat("Valori mancanti per colonna:\n")
print(missing_summary)

# ------------------------------------------------------------------------------
# 3. MATRICE DI CORRELAZIONE E SALVATAGGIO GRAFICO
# ------------------------------------------------------------------------------
# Usiamo pairwise.complete.obs per gestire in sicurezza eventuali residui NA
cor_matrix <- cor(df_numeric, use = "pairwise.complete.obs")

pdf("Correlation_Matrix.pdf", width = 10, height = 10)

corrplot(
  cor_matrix, 
  method = "color", 
  type = "lower", 
  order = "hclust",
  addCoef.col = "black",
  number.cex = 0.75,
  tl.col = "black", 
  tl.srt = 45,
  tl.cex = 0.85,
  cl.cex = 0.8,
  mar = c(0, 0, 0, 0)
)
dev.off()

# ------------------------------------------------------------------------------
# 4. TABELLA STATISTICHE DESCRITTIVE (psych::describe)
# ------------------------------------------------------------------------------
stats_desc <- describe(df_numeric)
stats_df   <- round(stats_desc[, c("mean", "sd", "median", "skew", "kurtosis")], 2)
stats_df   <- cbind(Sintomo = rownames(stats_df), stats_df)



# ------------------------------------------------------------------------------
# 6. FUNZIONE PER ESPORTARE TABELLE PDF
# ------------------------------------------------------------------------------
save_table_pdf <- function(data_input, filename, title_text) {
  pdf(filename, height = 11, width = 8.5) # Formato A4
  
  my_theme <- ttheme_default(
    core    = list(fg_params = list(cex = 0.65)),
    colhead = list(fg_params = list(cex = 0.75, fontface = "bold"),
                   bg_params = list(fill = "grey90")),
    padding = unit(c(2.5, 2.5), "mm")
  )
  
  table_obj <- tableGrob(data_input, theme = my_theme, rows = NULL)
  
  grid.newpage()
  grid.text(title_text, y = 0.95, gp = gpar(fontsize = 13, fontface = "bold"))
  grid.draw(table_obj)
  
  dev.off()
}

# ------------------------------------------------------------------------------
# 7. GENERAZIONE PDF FINALI
# ------------------------------------------------------------------------------

library(grid)
save_table_pdf(stats_df, "Descriptive_Table_Statistics_new.pdf", "Tabella 1: Descriptive Statistics of Symptoms,Well-Being and ICD-QUESTIONS")

# ------------------------------------------------------------------------------
# 8. VERIFICA AMMISSIBILITÀ PER NETWORK ANALYSIS (VARIANZA ZERO)
# ------------------------------------------------------------------------------
zero_var <- names(df_numeric)[apply(df_numeric, 2, var, na.rm = TRUE) == 0]

if (length(zero_var) == 0) {
  cat("\n✅ Tutte le variabili hanno varianza > 0. Il dataset è pronto per la Network Analysis!\n")
} else {
  cat("\n⚠️ ATTENZIONE: Rimuovere le seguenti variabili con varianza zero prima di stimate la rete:", zero_var, "\n")
}

##############################################

# IPOTESI 1. SYSTEM COHESION & CONSTRUCT CONVERGENCE (PHQ-9 + EMA ICD)

##############################################

# 1. Caricamento dei pacchetti metodologici di riferimento

library(bootnet)
library(qgraph)

# Stima della rete 
#CorMethod = 'cor_auto' #CorMethod = 'cor_auto' rileva automaticamente che i sintomi sono ordinali (0-3)
#defult = 'EBICglasso' applica la penalizzazione per rendere la rete 'parsimoniosa' evita il rumore

data_h1 <- df_clinico_final[, c(domande_icd_accorpate_vars, phq_vars)]

# 3. Stima della rete (GGM con EBICglasso, tuning = 0.5)

network_h1 <- estimateNetwork(data_h1,
                              default = 'EBICglasso',
                              tuning = 0.5,
                              corMethod = 'cor_auto',
                              corArgs = list(forcePD = TRUE))
# PUNTO PROF. REDUNDANCY CHECK (UVA) e CONFRONTO PRE/POST
library(EGAnet)
uva_result <- UVA(
  data = data_h1,
  model = 'glasso',
  cut.off = 0.25,
  reduce = TRUE
)

cat('\n ==== Coppie ridondanti identificate da UVA ====\n')
print(uva_result$redundant)
print(uva_result$keep_remove)
cat('Nodi dopo UVA:', ncol(uva_result$reduced_data), 'su', ncol(data_h1), '\n')
data_h1_reduced <- uva_result$reduced_data

get_mean_abs2 <- function(adj, rows, cols) {
  sub <- adj[rows, cols]
  mean(abs(sub[!is.na(sub) & sub != 0]))
}

run_h1_pipeline <- function(data, phq_nodes, ema_nodes, label) {
  net <- estimateNetwork(data, default = 'EBICglasso', tuning = 0.5, corMethod = 'cor_auto')
  adj <- net$graph
  diag(adj) <- NA
  cross_mean <- get_mean_abs2(adj, phq_nodes, ema_nodes)
  within_phq <- get_mean_abs2(adj, phq_nodes, phq_nodes)
  within_ema <- get_mean_abs2(adj, ema_nodes,ema_nodes)
  cat('\n====,', label, '===\n')
  cat('N nodi:', ncol(data), '| cross:', round(cross_mean,3),
      '| within PHQ:', round(within_phq, 3), '| within EMA:', round(within_ema, 3), '\n')
  list(network = net, cross_mean = cross_mean, within_phq = within_phq, within_ema = within_ema)
}

res_full <- run_h1_pipeline(data_h1, phq_vars, domande_icd_accorpate_vars,
                            'H1 19 nodi (originale, pre-UVA')

# Punto 10: densità e media con gli zeri per blocco
get_density <- function(adj, rows, cols) {
  sub <- adj[rows, cols]
  sub <- sub[!is.na(sub)]          # toglie la diagonale (NA)
  mean(sub != 0)                   # quota di archi non nulli
}

get_mean_abs_zeri <- function(adj, rows, cols) {
  sub <- adj[rows, cols]
  mean(abs(sub[!is.na(sub)]))      # media di tutti gli archi, zeri compresi
}

adj_h1 <- network_h1$graph
diag(adj_h1) <- NA

densita_h1 <- data.frame(
  blocco = c("Within PHQ-9", "Within EMA", "Between instruments", "Whole network"),
  densita = c(get_density(adj_h1, phq_vars, phq_vars),
              get_density(adj_h1, domande_icd_accorpate_vars, domande_icd_accorpate_vars),
              get_density(adj_h1, phq_vars, domande_icd_accorpate_vars),
              get_density(adj_h1, colnames(adj_h1), colnames(adj_h1))),
  media_con_zeri = c(get_mean_abs_zeri(adj_h1, phq_vars, phq_vars),
                     get_mean_abs_zeri(adj_h1, domande_icd_accorpate_vars, domande_icd_accorpate_vars),
                     get_mean_abs_zeri(adj_h1, phq_vars, domande_icd_accorpate_vars),
                     get_mean_abs_zeri(adj_h1, colnames(adj_h1), colnames(adj_h1)))
)
densita_h1$densita        <- round(densita_h1$densita, 3)
densita_h1$media_con_zeri <- round(densita_h1$media_con_zeri, 3)
densita_h1

write.csv(densita_h1, "densita_h1.csv", row.names = FALSE)

# Punto 4: archi gemelli vs non gemelli tra strumenti
gemelli <- data.frame(
  phq = c("Little Interest", "Feeling Down", "Sleep Problems", "Fatigue",
          "Appetite Problems", "Feeling Bad About Self", "Concentration Problems",
          "Thoughts of Death"),
  ema = c("Loss of Interest", "Depressed Mood", "Disturbed Sleep", "Increased Fatigability",
          "Diminished Appetite", "Guilt and Unworthiness", "Reduced Concentration",
          "Self-Harm or Suicide")
)

calcola_gemelli <- function(adj) {
  tra       <- adj[phq_vars, domande_icd_accorpate_vars]
  w_gemelli <- adj[cbind(gemelli$phq, gemelli$ema)]  # crea matrice di 8 righe * 2 colonne
  maschera  <- matrix(FALSE, nrow(tra), ncol(tra), dimnames = dimnames(tra))
  maschera[cbind(gemelli$phq, gemelli$ema)] <- TRUE
  w_non_gem <- tra[!maschera]
  c(gemelli_media     = mean(abs(w_gemelli)),
    non_gemelli_media = mean(abs(w_non_gem)),
    gemelli_densita   = mean(w_gemelli != 0),
    non_gem_densita   = mean(w_non_gem != 0))
}

round(calcola_gemelli(adj_h1), 3)
# PUNTO 4a : H1 BOOTSTRAP CI per (Within - Cross)

stat_fun_h1 <- function(df_sample) {
  net <- estimateNetwork(df_sample[, c(domande_icd_accorpate_vars, phq_vars)],
                         default = 'EBICglasso', tuning = 0.5, corMethod = 'cor_auto',
                         corArgs = list(forcePD = TRUE))
  adj <- net$graph
  diag(adj) <- NA
  # Solo archi non nulli
  w_phq <- get_mean_abs2(adj, phq_vars, phq_vars)
  w_ema <- get_mean_abs2(adj, domande_icd_accorpate_vars,domande_icd_accorpate_vars)
  c_pe <- get_mean_abs2(adj, phq_vars, domande_icd_accorpate_vars)

  # Con gli zeri
  w_phq_z <- get_mean_abs_zeri(adj, phq_vars, phq_vars)
  w_ema_z <- get_mean_abs_zeri(adj, domande_icd_accorpate_vars, domande_icd_accorpate_vars)
  c_pe_z <- get_mean_abs_zeri(adj, phq_vars, domande_icd_accorpate_vars)
  # gemelli
  g <- calcola_gemelli(adj)
  # Il risultato: tre differenze con il nome
  c(diff_nonzero = mean(c(w_phq, w_ema))-c_pe,
    diff_zeri = mean(c(w_phq_z,w_ema_z))-c_pe_z,
    diff_gemelli = unname(g['gemelli_media'] - g['non_gemelli_media']))
  
}
# Valori osservati sul campione completo
oss_h1 <- stat_fun_h1(df_clinico_final)
oss_h1

set.seed(2024)

n_boot_h1 <- 1000
n_part <- nrow(df_clinico_final)
h1_boot <- matrix(NA, nrow = n_boot_h1, ncol = length(oss_h1),
                  dimnames = list(NULL, names(oss_h1)))
for(i in 1:n_boot_h1) {
  idx <- sample(1:n_part, n_part, replace = TRUE)
  
  h1_boot[i,] <- tryCatch({
    stat_fun_h1(df_clinico_final[idx, ])
    }, error = function(e){
      rep(NA,3)
    })
}

dim(h1_boot) # 1000 3
# Punto 4a (Continua) : Intervalli di Confidenza al 95%

colSums(!is.na(h1_boot)) # Quanti ricampionamenti riusciti per colonna

# Pass 1: limite inferiore di ogni colonna
CI_low <- apply(h1_boot,2,quantile, 0.025)
# Passo 2: limite superiore di ogni colonna
CI_high <- apply(h1_boot, 2, quantile, 0.975)
# Passo 3 la tabella dei risultati
h1_risultati <- data.frame(
  Statistic = c("Within − between instruments (retained edges)",
                    "Within − between instruments (all edges)",
                    "Matched − unmatched cross-instrument edges"),
  Observed = oss_h1,
  CI_lower = CI_low,
  CI_upper = CI_high,
  row.names = NULL
)
# Passo 4: Arrotondare e salvare
h1_risultati$Observed <- round(h1_risultati$Observed,3 )
h1_risultati$CI_lower    <- round(h1_risultati$CI_lower, 3)
h1_risultati$CI_upper   <- round(h1_risultati$CI_upper, 3)
h1_risultati
write.csv(h1_risultati, "h1_bootstrap.csv", row.names = FALSE)

full_names <- c(domande_icd_accorpate_vars, phq_vars)
stopifnot(length(full_names)==ncol(data_h1))

node_groups <- list(
  'PHQ-9 (Retrospective)' = 11:19,
  'EMA ICD (14-day Aggregated)' = 1:10
)

group_colors <- c('lightblue', 'lightgreen')


pdf('h1-network.pdf', width = 9, height = 6.5)
layout(matrix(c(1,2,3),nrow = 1), widths = c (1.9,1.6,0.45))

# 5. Visualizzazione della rete di Convergenza
par(mar = c(1,1,1,1))

graph1 <- plot(network_h1,
          layout = 'spring',
          groups = node_groups,
          color = group_colors, # Distinzione visiva degli strumenti
          labels = 1:19,
          posCol = 'blue',
          negCol = 'red',
          theme = 'classic',
          legend = FALSE,
          vsize = 8,
          label.cex = 1.4,
          details = FALSE)

# ---- Pannello 2: legenda testuale + barra colore ---------------------------
par(mar = c(1, 0, 1, 0.5))
plot.new()
plot.window(xlim = c(0, 1), ylim = c(0, 1))

y <- 0.98
line_h <- 0.045

draw_group <- function(title, idx_range, names_vec, dot_col) {
  text(0, y, title, adj = c(0, 1), font = 2, cex = 1.25)
  y <<- y - line_h * 1.3
  for (i in idx_range) {
    points(0.02, y - 0.012, pch = 21, bg = dot_col, col = 'black', cex = 1.6)
    text(0.06, y, paste0(i, ": ", names_vec[i]), adj = c(0, 1), cex = 1.05)
    y <<- y - line_h
  }
  y <<- y - line_h * 0.6
}

draw_group("EMA ICD (14-day Aggregated)", 1:10,  full_names, 'darkgreen')
draw_group("PHQ-9 (Retrospective)",       11:19, full_names, 'steelblue')

# ---- Barra colore per la correlazione parziale (blu = +, rosso = -) --------

par(mar = c(1, 0.5, 3, 1))
plot.new()
plot.window(xlim = c(0, 1), ylim = c(0, 1))

text(0, 0.98, "Partial",              adj = c(0, 1), font = 2, cex = 1.15)
text(0, 0.98 - 0.045, "Correlation", adj = c(0, 1), font = 2, cex = 1.15)


grad_top <- 0.85 
grad_bot <- 0.08
n_steps <- 100
grad_colors <- colorRampPalette(c('red', 'white', 'blue'))(n_steps)
for (i in 1:n_steps) {
  y0 <- grad_bot + (grad_top - grad_bot) * (i - 1) / n_steps
  y1 <- grad_bot + (grad_top - grad_bot) * i / n_steps
  rect(0.05, y0, 0.35, y1, col = grad_colors[i], border = NA)
}
rect(0.05, grad_bot, 0.25, grad_top, border = 'black')
text(0.42, grad_top,                 "1.0",  adj = c(0, 0.5), cex = 1.05)
text(0.42, (grad_top + grad_bot) / 2, "0.0",  adj = c(0, 0.5), cex = 1.05)
text(0.42, grad_bot,                 "-1.0", adj = c(0, 0.5), cex = 1.05)

layout(1)



#Calcolo degli indici di centralità 
#'Expected Influence' è il più adatto se ci sono relazioni negative ( come tra i sintomi e la felicità)
# ----- PAGE 2: CENTRALITY PLOT ------
centrality_Plot <- centralityPlot(network_h1,
                                  include = 'ExpectedInfluence')

set.seed(2024)
boot_edges_1<- bootnet(network_h1, 
                              ncores = parallel::detectCores() -1,
                              nBoots = 1000,
                              type = 'nonparametric'
)

edge_summary <- summary(boot_edges_1)
print(names(edge_summary))
print(head(edge_summary))

library(dplyr)
library(ggplot2)

top30_edges <- edge_summary %>%
  dplyr::ungroup()%>%
  filter(type == 'edge') %>%
  arrange(desc(abs(sample))) %>%
  slice_head(n = 30)

ggplot(top30_edges, aes(x = reorder(id,sample), y = sample)) +
  geom_point(size = 2, color = 'firebrick') +
  geom_errorbar(aes(ymin = CIlower, ymax = CIupper), width = 0.2, color = 'grey40') +
  geom_hline(yintercept = 0, linetype = 'dashed') +
  coord_flip() +
  labs(x = NULL, y = 'Edge weight (95% with bootstrap CI)') +
  theme_minimal(base_size = 11)

ggsave('bootstrap_top30_archi.pdf', width = 8, height = 10)

set.seed(2024)
boot_centrality_1 <- bootnet(network_h1, 
                                   nBoots = 1000,
                                   type = 'case',
                                   ncores = parallel::detectCores() -1,
                                   statistics = c('strength', 'expectedInfluence')
)

# Stabilità con strength ED Expected Influence (per la 5.2)
stab_plot <- plot(boot_centrality_1,
                  statistics = c("strength", "expectedInfluence"))
ggsave("h1_stability.pdf", plot = stab_plot, width = 7, height = 5)

cs_cor_auto <- corStability(boot_centrality_1)
print(cs_cor_auto)



summary(boot_centrality_1, statistics = c('strength', 'expectedInfluence'))
                          
# Test di Permutazione

set.seed(2024)
n_perm <- 5000
nodes <- colnames(data_h1)

adj_h1 <- network_h1$graph
diag(adj_h1) <- NA
obs_stat <- mean(c(res_full$within_phq,res_full$within_ema)) - res_full$cross_mean

perm_stat <- numeric(n_perm)
for(i in 1:n_perm) {
  shuffled <- sample(nodes)
  grp_phq <- shuffled[1:length(phq_vars)]
  grp_ema <- shuffled[(length(phq_vars)+1): length(nodes)]
  w_phq <- get_mean_abs2(adj_h1, grp_phq, grp_phq)
  w_ema <- get_mean_abs2(adj_h1, grp_ema, grp_ema)
  c_pe <- get_mean_abs2(adj_h1, grp_phq, grp_ema)
  perm_stat[i] <- mean(c(w_phq, w_ema)) - c_pe
}

p_val <- mean(perm_stat >= obs_stat)
cat('p permutazione (within > cross):', round(p_val,4),'\n')

# Community detection: la rete si separa in 2 cluster o converge?

library(igraph)

g <- as.igraph(qgraph(network_h1$graph, labels = colnames(data_h1), DoNotPlot = TRUE))

cat('N vertici in g:', length(V(g)), '| N variabili in data_h1:', ncol(data_h1),'\n')

V(g)$name <- colnames(data_h1)

print(names(V(g)))

E(g)$weight <- abs(E(g)$weight)
comm <- cluster_walktrap(g)
membership_df <- data.frame(node = names(V(g)), community = membership(comm))
print(membership_df)

cat('\nNumero di comunità trovate:', length(unique(membership(comm))), '\n')
cat('Modularity Q:', round(modularity(comm), 3), '\n')

# Stabilità della community (bootEGA)

boot_ega <- bootEGA(
  data = data_h1,
  corr = 'auto',
  model = 'glasso',
  algorithm = 'walktrap',
  type = 'resampling',
  iter = 1000,
  seed = 2024,
  ncores = parallel::detectCores() -1
)
boot_ega

boot_ega$EGA
stab_nodi <- itemStability(boot_ega)
stab_nodi

# Controllo : come si chiamano gli elementi nella tua versione EGAnet
names(boot_ega$EGA)
names(stab_nodi$item.stability)

# Tabella delle community (RQ1), in inglese per la tesi

comunita_rq1 <- data.frame(
  Node = names(boot_ega$EGA$wc),
  Community = boot_ega$EGA$wc,
  Stability = stab_nodi$item.stability$empirical.dimensions,
  row.names = NULL
)

comunita_rq1$Stability <- round(comunita_rq1$Stability,2)

comunita_rq1 <- comunita_rq1 %>%
  arrange(Community,desc(Stability))

comunita_rq1
write.csv(comunita_rq1, 'communities_rq1.csv', row.names = FALSE)



# IPOTESI 2 : 

library(NetworkComparisonTest)

# Step 1 - 3 dataset: 10 sintomi ICD STATICI (14gg) + umore fascia-specifico
# Rinomino l'umore con lo stesso nome in tutti e tre i dataset

data_morning <- df_clinico_final %>%
  select(all_of(domande_icd_accorpate_vars), Happiness = 'Happiness Morning')

data_midday <- df_clinico_final %>%
  select(all_of(domande_icd_accorpate_vars), Happiness = 'Happiness Midday')

data_evening <- df_clinico_final %>%
  select(all_of(domande_icd_accorpate_vars), Happiness = 'Happiness Evening')

#--- 1. Nomi completi, SENZA underscore, stesso ordine delle colonne --------
  # (10 sintomi EMA ICD, come nell'Ipotesi 1, + Happiness come 11esimo nodo)
full_names_h2 <- c(domande_icd_accorpate_vars, "Happiness")

# --- 2. Funzione di plotting riutilizzabile (stessa logica dell'Ipotesi 1) --
# graph_matrix : matrice dei pesi (network$graph)
# full_names   : vettore dei nomi completi, stesso ordine delle colonne
# node_groups  : lista nominata di indici per gruppo (es. list('A' = 1:10, 'B' = 11))
# group_colors : vettore di colori, stesso ordine di node_groups
# main_title   : titolo del pannello 1
plot_styled_network <- function(graph_matrix, full_names, node_groups, group_colors, main_title) {
  
  layout(matrix(c(1, 2, 3), nrow = 1), widths = c(2.0, 1.6, 0.5))
  
  # ---- Pannello 1: la rete, nodi numerati -----------------------------------
  par(mar = c(1, 1, 3, 1))
  n_nodes <- nrow(graph_matrix)
  qgraph(graph_matrix,
         layout    = 'spring',
         groups    = node_groups,
         color     = group_colors,
         labels    = 1:n_nodes,
         theme     = 'classic',
         posCol    = 'blue',
         negCol    = 'red',
         vsize     = 8,
         label.cex = 1.3,
         title     = main_title,
         legend    = FALSE,
         details   = FALSE)
  
  # ---- Pannello 2: legenda testuale, un blocco per gruppo -------------------
  par(mar = c(1, 0, 3, 0.5))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  
  y <- 0.98
  line_h <- 0.050
  dot_cols <- c('darkgreen', 'goldenrod3', 'steelblue')  # fino a 3 gruppi
  
  for (gi in seq_along(node_groups)) {
    gname <- names(node_groups)[gi]
    idx <- node_groups[[gi]]
    text(0, y, gname, adj = c(0, 1), font = 2, cex = 1.25)
    y <- y - line_h * 1.3
    for (i in idx) {
      points(0.015, y + 0.010, pch = 19, col = dot_cols[gi], cex = 1.5)
      text(0.05, y, paste0(i, ": ", full_names[i]), adj = c(0, 1), cex = 1.05)
      y <- y - line_h
    }
    y <- y - line_h * 0.6
  }
  
  # ---- Pannello 3: barra colore per la correlazione parziale ----------------
  par(mar = c(1, 0.5, 3, 1))
  plot.new()
  plot.window(xlim = c(0, 1), ylim = c(0, 1))
  
  text(0, 0.98, "Partial", adj = c(0, 1), font = 2, cex = 1.1)
  text(0, 0.98 - line_h * 1.15, "Correlation", adj = c(0, 1), font = 2, cex = 1.1)
  text(0, 0.98 - line_h * 2.7, "(Negative = Red,",  adj = c(0, 1), cex = 0.9, font = 3)
  text(0, 0.98 - line_h * 3.85, "Positive = Blue)", adj = c(0, 1), cex = 0.9, font = 3)
  
  grad_top <- 0.98 - line_h * 5.2
  grad_bot <- 0.08
  n_steps <- 100
  grad_colors <- colorRampPalette(c('red', 'white', 'blue'))(n_steps)
  for (i in 1:n_steps) {
    y0 <- grad_bot + (grad_top - grad_bot) * (i - 1) / n_steps
    y1 <- grad_bot + (grad_top - grad_bot) * i / n_steps
    rect(0.05, y0, 0.25, y1, col = grad_colors[i], border = NA)
  }
  rect(0.05, grad_bot, 0.25, grad_top, border = 'black')
  text(0.30, grad_top,                  "1.0",  adj = c(0, 0.5), cex = 0.78)
  text(0.30, (grad_top + grad_bot) / 2, "0.0",  adj = c(0, 0.5), cex = 0.78)
  text(0.30, grad_bot,                  "-1.0", adj = c(0, 0.5), cex = 0.78)
  
  layout(1)  # reset: senza questo, centralityPlot() e plot(boot_case) qui sotto
  # erediterebbero la griglia a 3 colonne e verrebbero schiacciati
  # nel primo pannello invece di occupare l'intera pagina successiva
}

# Step 2 - Stima delle 3 reti (stessa funzione dell'Ipotesi 1, riusata)

estimate_and_report <- function(data, label) {
  set.seed(2024)
  network <- estimateNetwork(data, default ='EBICglasso', tuning = 0.5,
                             corMethod = 'cor_auto',
                             corArgs = list(forcePD = TRUE))
  pdf(paste0('Network_H2_', label, '.pdf'), width = 16, height = 9)

  node_groups <- setNames(
    list(1:10, 11),
    c('EMA ICD (14-day Aggregated)', paste0('Happiness(',label,')'))
  )
  group_colors <- c('lightgreen', 'gold')
  
  
  plot_styled_network(network$graph,
                      full_names_h2,
                      node_groups, 
                      group_colors,
                      paste('EMA ICD (14gg) + Happiness -', label))
  
  centralityPlot(network, include = 'ExpectedInfluence')
  
  boot_case <- bootnet(network, nBoots = 1000, type = 'case', 
                       statistics = c('strength', 'expectedInfluence'),
                       ncores = parallel::detectCores() -1)
  plot(boot_case, statistics = 'expectedInfluence')
  cs <- corStability(boot_case)
  cat('\n---', label, '----\n')
  
  cat('CS expected Influence:', cs['expectedInfluence'], '\n')
  dev.off()
  return(network)
  }

net_morning <- estimate_and_report(data_morning, 'Morning')
net_midday <- estimate_and_report(data_midday, 'Midday')
net_evening <- estimate_and_report(data_evening, 'Evening')

L <- averageLayout(net_morning, net_midday, net_evening)
max_w <- max(abs(c(net_morning$graph, net_midday$graph, net_evening$graph)))

pdf("h2_networks.pdf", width = 12, height = 4.5)
par(mfrow = c(1, 3))
for (x in list(list(net_morning, "Morning"),
               list(net_midday, "Midday"),
               list(net_evening, "Evening"))) {
  qgraph(x[[1]]$graph, layout = L, labels = 1:11,
         groups = list(Symptoms = 1:10, Happiness = 11),
         color = c("lightgreen", "gold"),
         posCol = "blue", negCol = "red", theme = "classic",
         vsize = 11, label.cex = 1.6, maximum = max_w,
         legend = FALSE, title = x[[2]], title.cex = 1.6)
}
dev.off()

# PUNTO 3: Stabilità degli archi in H2

get_edges <- function(net) net$graph[upper.tri(net$graph)]

e_m <- get_edges(net_morning)
e_d <- get_edges(net_midday)
e_e <- get_edges(net_evening)

node_names <- colnames(net_morning$graph)
edge_names <- outer(node_names, node_names, paste, sep = '----')[upper.tri(net_morning$graph)]

edge_compare <- data.frame(
  edge = edge_names, 
  Morning = round(e_m, 3), Midday = round(e_d, 3), Evening = round(e_e, 3)
)
edge_compare$range <- apply(edge_compare[, c('Morning', 'Midday', 'Evening')],1,
                            function(r) max(r) - min(r))
cat('\n=== Analisi Stabilità Archi H2 (Punto 3)===\n')

for(tol in c(0.01, 0.02, 0.05)) {
  n_stable <- sum(edge_compare$range < tol)
  cat('Soglia', tol, ' -> archi stabili:', n_stable, '/', nrow(edge_compare),
      sprintf('(%.1f%%)\n', 100*n_stable / nrow(edge_compare)))
}

write.csv2(edge_compare[order(-edge_compare$range), ], 'H2_edge_stability.csv', row.names =  FALSE)



# PUNTO 4b: H2 Bootstrap CI appaito su archi happiness

stat_fun_h2 <- function(df_sample, hap_col) {
  d <- df_sample %>% select(all_of(domande_icd_accorpate_vars), Happiness = all_of(hap_col))
  net <- estimateNetwork(d, default = 'EBICglasso', tuning = 0.5, corMethod = 'cor_auto',
                         corArgs = list(forcePD = TRUE))
  mean(abs(net$graph['Happiness', domande_icd_accorpate_vars]))
}

# 1. Funzione: le 3 differenze appaiate su un campione

diff_fun_h2 <- function(df_sample) {
  hap_m <- stat_fun_h2(df_sample, 'Happiness Morning')
  hap_d <- stat_fun_h2(df_sample, 'Happiness Midday')
  hap_e <- stat_fun_h2(df_sample, 'Happiness Evening')
  c(morning_midday  = hap_m - hap_d,
    midday_evening  = hap_d - hap_e,
    morning_evening = hap_m - hap_e)
}

# 2. Valore osservato sul campione completo

oss_h2 <- diff_fun_h2(df_clinico_final)

livelli_h2 <- sapply(c('Happiness Morning', 'Happiness Midday', 'Happiness Evening'), 
                     function(h) stat_fun_h2(df_clinico_final,h))
round(livelli_h2,3)

# 3. Bootstrap

set.seed(2024)
n_boot_h2 <- 1000
h2_boot <- matrix(NA, nrow = n_boot_h2, ncol = length(oss_h2),
                  dimnames = list(NULL, names(oss_h2)))
for(i in 1:n_boot_h2){
  idx <- sample(1:n_part, n_part, replace = TRUE)
  h2_boot[i,] <- tryCatch({
    diff_fun_h2(df_clinico_final[idx,])
  }, error = function(e){rep(NA,3) })
}
sum(is.na(h2_boot[,1])) # Quanti giri falliti ? deve essere 0 o quasi

# 4. CI e tabella

CI_low_h2 <- apply(h2_boot, 2, quantile, 0.025, na.rm = TRUE)
CI_high_h2 <- apply(h2_boot,2, quantile, 0.975, na.rm = TRUE)

h2_risultati <- data.frame(
  Comparison = c('Morning - Midday', 'Midday - Evening', 'Morning - Evening'),
  Observed = oss_h2,
  CI_lower = CI_low_h2,
  CI_upper = CI_high_h2,
  row.names = NULL
)

h2_risultati[,2:4] <- round(h2_risultati[,2:4], 3)
h2_risultati
write.csv(h2_risultati, 'h2_bootstrap.csv', row.names = FALSE)

# 2. Crea la tabella mettendoli in colonna
tabella_EI <- data.frame(
  Nodo = names(centrality(net_morning)$OutExpectedInfluence),  # Prende i nomi dei tuoi 11 nodi in automatico
  Morning = round(centrality(net_morning)$OutExpectedInfluence,3),
  Midday = round(centrality(net_midday)$OutExpectedInfluence,3),
  Evening = round(centrality(net_evening)$OutExpectedInfluence,3),
  row.names = NULL           # Toglie i fastidiosi nomi delle righe laterali
)

# 3. Visualizza il risultato
print(tabella_EI)
write.csv2(tabella_EI, file = 'tabella_EI.csv', row.names = FALSE)


#NCT: Confronto a coppie, leggo solo gli archi con Happiness

run_nct <- function(data_a, data_b, label) {
  nct <- NCT(data_a, data_b, it = 1000, paired = TRUE, test.edges = TRUE, edges = "all",
             test.centrality = TRUE, centrality = "expectedInfluence")
  
  cat("\n===", label, "===\n")
  cat("Global strength invariance p-value:", nct$glstrinv.pval,
      "(nota: coinvolge anche gli archi sintomo-sintomo, congelati — non interpretarlo come 'la rete cambia')\n")
  cat('Network structure invariance p-value:', nct$nwinv.pval, '\n')
return(nct)
}

data_morning_clean <- na.omit(data_morning)
data_midday_clean <- na.omit(data_midday)
data_evening_clean <- na.omit(data_evening)

set.seed(2024)
nct_morning_midday  <- run_nct(data_morning_clean, data_midday_clean,  "Morning vs Midday")
set.seed(2024)
nct_midday_evening  <- run_nct(data_midday_clean,  data_evening_clean, "Midday vs Evening")
set.seed(2024)
nct_morning_evening <- run_nct(data_morning_clean, data_evening_clean, "Morning vs Evening")

# Controllo: come si chiamano le colonne dei p-value degli archi
names(nct_morning_midday$einv.pvals)

# Funzione: estrae i 10 archi con Happiness da un NCT
estrai_happ <- function(nct, label) {
  ep  <- nct$einv.pvals
  hap <- ep[ep$Var1 == 'Happiness' | ep$Var2 == 'Happiness', ]
  data.frame(
    Comparison = label,
    Symptom    = ifelse(hap$Var1 == 'Happiness', as.character(hap$Var2), as.character(hap$Var1)),
    p          = hap$`p-value`,
    E = hap$`Test statistic E`
  )
}

# Unisco i 3 confronti in un'unica tabella (la famiglia di 30 test)
nct_happ <- bind_rows(
  estrai_happ(nct_morning_midday, 'Morning - Midday'),
  estrai_happ(nct_midday_evening, 'Midday - Evening'),
  estrai_happ(nct_morning_evening,'Morning - Evening')
)
nrow(nct_happ)   # deve essere 30

# Correzioni sulla famiglia intera
nct_happ$p_holm <- p.adjust(nct_happ$p, method = 'holm')
nct_happ$p_BH   <- p.adjust(nct_happ$p, method = 'BH')

nct_happ[, 3:6] <- round(nct_happ[, 3:6], 3)
nct_happ %>% arrange(p)
write.csv(nct_happ, 'h2_nct_happiness.csv', row.names = FALSE)

# RQ2 - MODELLO MULTILEVEL (Livello Momentaneo)

# Step M1 : dataset lungo con fascia oraria happiness

ml_dati <- df_filtered_finale %>%
  select(user_id, rel_day,period.name, happiness.score, all_of(icd_cols)) %>%
  pivot_longer(all_of(icd_cols), names_to = 'item', values_to = 'valore') %>%
  filter(!is.na(valore), !is.na(happiness.score)) %>%
  mutate(sintomo = case_when(
      item %in% c("q1", "q2")   ~ "Depressed Mood",
      item %in% c("q3", "q4")   ~ "Loss of Interest",
      item %in% c("q5", "q6")   ~ "Increased Fatigability",
      item %in% c("q7", "q8")   ~ "Reduced Self-Esteem",
      item %in% c("q9", "q10")  ~ "Guilt and Unworthiness",
      item %in% c("q11", "q12") ~ "Reduced Concentration",
      item %in% c("q46", "q47") ~ "Pessimism About the Future",
      item == "q13"             ~ "Disturbed Sleep",
      item == "q14"             ~ "Diminished Appetite",
      item == "q16"             ~ "Self-Harm or Suicide"
  ))

nrow(ml_dati)
sum(is.na(ml_dati$sintomo)) # deve essere 0

# Il confondimento item*fascia a livelllo di sintomo
table(ml_dati$sintomo, ml_dati$period.name)

# Step M2: escludo le celle sintomo * fascia di 50 risposte (regola a priori)

ml_dati <- ml_dati %>%
  group_by(sintomo,period.name) %>%
  filter(n() >= 50) %>%
  ungroup() %>%
  mutate(period.name = factor(period.name, levels = c('morning', 'midday', 'evening')))

table(ml_dati$sintomo, ml_dati$period.name)

# Step M3: centratura sulla persona (within/between)

ml_dati <- ml_dati %>%
  group_by(user_id, sintomo) %>%
  mutate(
    sint_between = mean(valore),
    sint_within = valore - sint_between
  ) %>%
  ungroup()

# controllo: la media di sint_within deve essere 0 (o quasi)
mean(ml_dati$sint_within)
head(ml_dati %>% 
       select(user_id, valore, sintomo, sint_between, sint_within))

# Step M4 : Modello su un sintomo di prova
install.packages('lmerTest')
library(lmerTest)


fit_sintomo <- function(s) {
  d <- ml_dati %>%
    filter(sintomo == s) %>%
    droplevels()
  n_fasce <- nlevels(d$period.name)
  
# Se il sintomo è presente in una sola fascia, non c'è interazione da testare
  if (n_fasce < 2) {
    return(data.frame(Symptom = s, N_obs = nrow(d), Slots = n_fasce, 
                      Slope_within = NA, Chisq = NA, df = NA, p = NA))
  }
  m_rid <- lmer(happiness.score ~ sint_within + period.name + sint_between +
                  (1 + sint_within | user_id), data = d, REML = FALSE)
  m_com <- lmer(happiness.score ~ sint_within * period.name + sint_between +
                  (1 + sint_within | user_id), data = d, REML = FALSE)
  lrt   <- anova(m_rid, m_com)
  data.frame(
    Symptom = s,
    N_obs = nrow(d),
    Slots = n_fasce,
    Slope_within = unname(fixef(m_rid)['sint_within']),
    Chisq = lrt$Chisq[2],
    df = lrt$Df[2],
    p = lrt$`Pr(>Chisq)`[2]
  )}
sintomi <- unique(ml_dati$sintomo)
class(sintomi)
sintomi

ml_risultati <- bind_rows(lapply(sintomi, fit_sintomo))

# Correzione sulla famiglia dei sintomi testabili (le righe NA vengono ignorate)

ml_risultati$p_holm <- p.adjust(ml_risultati$p, method = 'holm')
ml_risultati$p_BH <- p.adjust(ml_risultati$p, method = 'BH')

ml_risultati[,4:9] <- round(ml_risultati[,4:9], 3)
ml_risultati %>% arrange(p)
write.csv(ml_risultati, 'rq2_multilevel.csv', row.names = FALSE) 

# IPOTESI 3. 

library(bootnet)
library(dplyr)

# Step 1 - Estrai la tabella EI dalla rete Già stimata (network_h1)

tabella_completa<- centralityTable(network_h1, standardized = FALSE)

cat('CHECK H1 — network_h1[1,2]:', network_h1$graph[1,2], '\n')
# Filtra il dataframe tenendo solo l'expected Influence

ei_table <- tabella_completa[tabella_completa$measure == 'ExpectedInfluence',]

print(names(ei_table))
print(head(ei_table))

# Step 2 - Etichetta ogni nodo per origine (PHQ vs EMA)

ei_table <- ei_table %>%
  mutate(origine = case_when(
    node %in% phq_vars ~ 'PHQ-9 (Retrospective)',
    node %in% domande_icd_accorpate_vars ~ 'EMA ICD (Ecological)',
    TRUE ~ NA_character_
  ))

# Controllo: Nessun NA ammesso qui ~ se compare, un nome non combacia

print(table(ei_table$origine, useNA = 'always'))

# Step 3 - Ranking completo : chi sono gli hub, in ordine

ei_ranked <- ei_table %>% arrange(desc(value)) %>% select(node, origine, value)
print(ei_ranked)

# Step 4 - Confronto descrittivo per gruppo (PHQ vs EMA)

confronto_gruppo <- ei_table %>%
  group_by(origine) %>%
  summarise(EI_medio = mean(value), EI_massimo = max(value),
            nodo_top = node[which.max(value)], n = n())

print(confronto_gruppo)

# Step R2: funzione per il bootstrap della RQ3 (EI media per strumento)

stat_fun_h3 <- function(df_sample) {
  net <- estimateNetwork(df_sample[, c(domande_icd_accorpate_vars, phq_vars)],
                         default = 'EBICglasso', tuning = 0.5, corMethod = 'cor_auto',
                         corArgs = list(forcePD = TRUE))
  ei <- colSums(net$graph)
  ei_ema <- mean(ei[domande_icd_accorpate_vars])
  ei_phq <- mean(ei[phq_vars])
  c(EI_EMA = ei_ema, EI_PHQ = ei_phq, Diff = ei_ema -ei_phq)
}
# Valore osservato sul campione completo
oss_h3 <- stat_fun_h3(df_clinico_final)
round(oss_h3, 3)

# Controllo : le prime due devono coincidere con EI_medio di confronto_gruppo
confronto_gruppo

# Step 3: Bootstrap sui partecipanti
set.seed(2024)

n_boot_h3 <- 1000
h3_boot <- matrix(NA, nrow = n_boot_h3, ncol = length(oss_h3),
                  dimnames = list(NULL, names(oss_h3)))

                  for (i in 1:n_boot_h3) {
                    idx <- sample(1:n_part, n_part, replace = TRUE)
                    h3_boot[i,] <- tryCatch({
                      stat_fun_h3(df_clinico_final[idx, ])
                    }, error = function(a) {rep(NA,3) })
                  }
sum(is.na(h3_boot[,1])) # giri falliti: deve essere 0 o quasi

# CI  e Tabella

CI_low_h3 <- apply(h3_boot, 2, quantile, 0.025, na.rm = TRUE)
CI_high_h3 <- apply(h3_boot, 2, quantile, 0.975, na.rm = TRUE)

h3_risultati <- data.frame(
  Statistic = c('Mean EI, EMA nodes', 'Mean EI, PHQ-9 nodes', 'Difference ( EMA - PHQ-9)'),
  Observed = oss_h3,
  CI_lower = CI_low_h3,
  CI_upper = CI_high_h3,
  row.names = NULL
)

h3_risultati[,2:4] <- round(h3_risultati[,2:4], 3)
h3_risultati
write.csv(h3_risultati, 'h3_bootstrap.csv', row.names = FALSE)
                  

# PUNTO 2 : CORRELAZIONE EI VS N_OBS MEDIO (SOLO NODI EMA ICD)
cat('\n==== Promemoria del capitolo Coverage (Punto 5 -> Punto 2 ===\n')
cov <- readRDS('coverage_summary.rds')
cat('Range di osservazioni medie per sintomo EMA:',
    cov$nobs_range[1], '-', cov$nobs_range[2],
    '-> tenere presente questo range interpretando la correlazione qui sotto \n\n')

mean_obs_df <- data.frame(
  node = domande_icd_accorpate_vars,
  mean_nobs = c(
    mean(df_clinico_final$n_obs_q1_2, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q3_4, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q5_6, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q7_8, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q46_47, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q9_10, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q11_12, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q16, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q13, na.rm = TRUE),
    mean(df_clinico_final$n_obs_q14, na.rm = TRUE)
  ),
  stringsAsFactors = FALSE
)
ei_ema_check <- ei_table %>%
  filter(origine == 'EMA ICD (Ecological)') %>%
  select(node, value) %>%
  mutate(node = as.character(node)) %>%
  inner_join(mean_obs_df, by='node')

cor_nobs_ei <- cor.test(ei_ema_check$value, ei_ema_check$mean_nobs, method = 'spearman')
cat('Correlazioni EI ~ n_obs medio (solo nodi EMA, n = 10):\n')
print(cor_nobs_ei)

# Generazione grafico

ggplot(ei_ema_check, aes(x = mean_nobs, y = value)) +
  geom_point(size = 3, color = 'darkgreen') +
  geom_text(aes(label = node), size = 3, vjust = -1, check_overlap = TRUE) +
  geom_smooth(method = 'lm', se = TRUE, color = 'grey40', linewidth = 0.6) +
  labs(title = 'Expected Influence vs n.average of Observation(only EMA ICD nodes)',
       x = 'N observation average into 14 days', y = 'Expected Influence') +
  theme_minimal(base_size = 11)

ggsave('EI_vs_nobs_check.pdf', width = 7, height = 5)


library(networktools)

group_list <- list(
  'PHQ-9' = which(colnames(data_h1) %in% phq_vars),
  'EMA ICD' = which(colnames(data_h1) %in% domande_icd_accorpate_vars)
  )

bridge_result <- bridge(network_h1$graph, communities = group_list)
plot(bridge_result, include = 'Bridge Expected Influence (1-step)')

print(sort(bridge_result$ 'Bridge Expected Influence (1-step)', decreasing = TRUE))


