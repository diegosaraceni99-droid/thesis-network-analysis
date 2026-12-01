# Convergence and Diurnal Coupling: Network Analysis of PHQ-9 and Ecological Momentary Symptoms

Analysis code for the master's thesis of **Diego Saraceni**, MSc in Cognitive Science and Decision Making, University of Milan (UNIMI).

The thesis combines a retrospective questionnaire (PHQ-9) and aggregated ecological momentary assessment (EMA) symptoms in a single network model, and addresses three research questions:

1. **RQ1 – System cohesion and construct convergence:** do the PHQ-9 items and the aggregated EMA symptoms integrate into a single network, or form two subnetworks separable by instrument?
2. **RQ2 – Diurnal ecological coupling:** does the coupling between the EMA symptoms and happiness differ between the morning, midday and evening?
3. **RQ3 – Centrality and hub identification:** do the most central nodes derive from one instrument in particular?

## Data

The analyses use the publicly available dataset of Burchert et al. (2021):

- Burchert, S., Kerber, A., Zimmermann, J., & Knaevelsrud, C. (2021). Screening accuracy of a 14-day smartphone ambulatory assessment of depression symptoms and mood dynamics in a general population sample: Comparison with the PHQ-9 depression screening. *PLOS ONE, 16*(1), e0244955. https://doi.org/10.1371/journal.pone.0244955
- Dataset: https://doi.org/10.5281/zenodo.3384860

The data are **not included** in this repository. Download the file `Dataset_14-day_AA_depression_symptoms_mood_and_PHQ-9.csv` from Zenodo and place it in the same folder as the script.

## Requirements

R 4.5.2 and the following packages:

```r
install.packages(c("tidyverse", "lubridate", "psych", "corrplot", "gridExtra",
                   "bootnet", "qgraph", "EGAnet", "igraph",
                   "NetworkComparisonTest", "lme4", "lmerTest", "networktools"))
```

## How to run

1. Download the dataset and place it in the same folder as the script.
2. Open `Analysis_Thesis.R` in RStudio and set the working directory to the script folder (*Session → Set Working Directory → To Source File Location*).
3. Run the script from top to bottom. All tables (`.csv`) and figures (`.pdf`) are written to the same folder.

All resampling procedures use the seed 2024. The bootstrap procedures re-estimate the network 1,000 times each, so the full script takes some time to run.

## Script overview

| Lines | Content | Thesis section |
|---|---|---|
| 1–112 | Data loading, check of positively worded items, observation window, sample selection, person-level EMA symptom scores and PHQ-9 total | 4.1, 4.3 |
| 114–170 | Sample description, comparison of included and excluded users, days of app use | 4.1 |
| 172–302 | Coverage of happiness and EMA items, item-by-time-slot table, observations per item vs per symptom | 4.4 |
| 305–348 | Between-person reliability of the EMA means (ICC and Spearman–Brown) | 4.4 |
| 358–499 | Descriptive statistics, correlation matrix, zero-variance check | 5.1 |
| 501–905 | **RQ1:** integrated network, unique variable analysis, block densities, matched vs unmatched edges, participant-level bootstrap, edge accuracy, centrality stability, permutation test, community detection (walktrap, bootEGA) | 5.2 |
| 908–1315 | **RQ2:** time-slot networks, edge stability, paired bootstrap, Network Comparison Test with Holm and Benjamini–Hochberg corrections, within-person multilevel models | 5.3 |
| 1317–1468 | **RQ3:** Expected Influence, participant-level bootstrap of the difference between instruments, Expected Influence vs number of observations, bridge Expected Influence | 5.4 |

## Output files

| File | Content |
|---|---|
| `istogramma_giorni_usati.pdf` | Days of app use (out of 14) |
| `istogramma_copertura_umore_per_slot.pdf` | Coverage of happiness ratings per day and time slot |
| `istogramma_copertura_icd_per_slot.pdf` | Coverage of EMA items per day and item |
| `item_per_fascia_csv` | Number of responses to each EMA item by time slot |
| `istogramma_confronto_item_vs_sintomo.pdf` | Observations per single item vs per aggregated symptom |
| `affidabilita_ema.csv` | Reliability of the EMA means |
| `Correlation_Matrix.pdf` | Zero-order Pearson correlations |
| `Descriptive_Table_Statistics_new.pdf` | Descriptive statistics |
| `densita_h1.csv`, `h1_bootstrap.csv` | RQ1: block densities and bootstrap differences |
| `h1-network.pdf`, `bootstrap_top30_archi.pdf`, `h1_stability.pdf` | RQ1: network, edge accuracy, centrality stability |
| `communities_rq1.csv` | RQ1: communities and item stability (bootEGA) |
| `Network_H2_*.pdf`, `h2_networks.pdf` | RQ2: time-slot networks |
| `H2_edge_stability.csv`, `h2_bootstrap.csv`, `tabella_EI.csv` | RQ2: edge stability, paired bootstrap, Expected Influence |
| `h2_nct_happiness.csv`, `rq2_multilevel.csv` | RQ2: Network Comparison Test and multilevel models |
| `h3_bootstrap.csv`, `EI_vs_nobs_check.pdf` | RQ3: bootstrap of Expected Influence and descriptive check |

## License

The code is released under the MIT License (see `LICENSE`).
