# ==============================================================================
# Script 04a : Agrégation départementale (df_dep) pour l'analyse spatiale
# Source : dataset_analytique_clean.csv (niveau usager)
# Sortie : df_dep (1 ligne par département 'dep')
# ==============================================================================

library(tidyverse)

# --- 0. Configuration des chemins ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"

if (!dir.exists(racine_projet)) {
  stop("Le dossier racine_projet est introuvable : ", racine_projet)
}

dir_pro <- file.path(racine_projet, "data", "processed")
dir_tab_spat <- file.path(racine_projet, "outputs", "04_analyse_spatiale", "tables")

dir.create(dir_pro, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_tab_spat, recursive = TRUE, showWarnings = FALSE)

chemin_clean <- file.path(dir_pro, "dataset_analytique_clean.csv")
stopifnot(file.exists(chemin_clean))

# --- 1. Chargement et harmonisation de la base analytique ---
df <- read_csv2(
  chemin_clean,
  col_types = cols(
    dep = col_character(),
    com = col_character(),
    date = col_date(),
    .default = col_guess()
  ),
  show_col_types = FALSE
) |>
  mutate(
    # Normalisation des codes départements (ex. "1" -> "01", conservation "2A", "2B", DOM-TOM)
    dep = str_trim(dep),
    dep = if_else(str_detect(dep, "^[0-9]$"), str_pad(dep, 2, pad = "0"), dep),
    est_grave = as.integer(grav %in% c("Tué", "Blessé hospitalisé")),
    est_tue   = as.integer(grav == "Tué"),
    est_hosp  = as.integer(grav == "Blessé hospitalisé")
  ) |>
  filter(!is.na(dep), dep != "")

# --- 2. Agrégation au niveau départemental (df_dep) ---
df_dep <- df |>
  group_by(dep) |>
  summarise(
    # --- Volumes et cibles de gravité ---
    nb_accidents       = n_distinct(num_acc),
    nb_usagers         = n(),
    nb_tues            = sum(est_tue, na.rm = TRUE),
    nb_hospitalises    = sum(est_hosp, na.rm = TRUE),
    nb_graves          = sum(est_grave, na.rm = TRUE),

    taux_grave_usager  = mean(est_grave, na.rm = TRUE) * 100,
    taux_mortalite_usr = mean(est_tue, na.rm = TRUE) * 100,
    graves_par_acc     = sum(est_grave, na.rm = TRUE) / pmax(1L, n_distinct(num_acc)),
    tues_par_acc       = sum(est_tue, na.rm = TRUE) / pmax(1L, n_distinct(num_acc)),

    # --- Axe 1 : Inégalités territoriales et infrastructures ---
    pct_hors_agglo     = mean(agg == "Hors agglomération", na.rm = TRUE) * 100,
    pct_route_dept     = mean(catr == "Route Départementale", na.rm = TRUE) * 100,
    pct_voie_comm      = mean(catr == "Voie Communales", na.rm = TRUE) * 100,
    pct_vma_rapide     = mean(vma %in% c("71-90 km/h", "91-110 km/h", "111-130 km/h"), na.rm = TRUE) * 100,
    pct_2_voies        = mean(nbv == "2 voies", na.rm = TRUE) * 100,
    pct_virage         = mean(plan != "Partie rectiligne", na.rm = TRUE) * 100,

    # --- Axe 2 : Profils de vulnérabilité et équipements de sécurité ---
    age_moyen          = mean(age, na.rm = TRUE),
    age_median         = median(age, na.rm = TRUE),
    iqr_age            = IQR(age, na.rm = TRUE),
    pct_65_plus        = mean(age >= 65, na.rm = TRUE) * 100,
    pct_15_24          = mean(age >= 15 & age <= 24, na.rm = TRUE) * 100,
    pct_pietons        = mean(catu == "Piéton", na.rm = TRUE) * 100,
    pct_2rm_edp        = mean(
      catv %in% c("< 50 cm3", "> 50 cm3 et <= 125 cm3", "> 125 cm3", "EDP"),
      na.rm = TRUE
    ) * 100,
    pct_sans_secu      = mean(presence_secu == 0, na.rm = TRUE) * 100,

    # --- Axe 3 : Temporalité et conditions exogènes ---
    pct_nuit_sans_ecl  = mean(lum == "Nuit sans éclairage", na.rm = TRUE) * 100,
    pct_meteo_degrad   = mean(atm != "Normale", na.rm = TRUE) * 100,
    pct_weekend        = mean(jour_semaine %in% c("Samedi", "Dimanche", "samedi", "dimanche"), na.rm = TRUE) * 100,
    pct_vacances       = mean(vacances_scolaires == 1, na.rm = TRUE) * 100,

    .groups = "drop"
  ) |>
  mutate(
    across(where(is.numeric) & !c(nb_accidents, nb_usagers, nb_tues, nb_hospitalises, nb_graves), ~ round(.x, 2))
  ) |>
  arrange(dep)

# --- 3. Contrôles qualité et exportation ---
stopifnot(anyDuplicated(df_dep$dep) == 0)
message("Table df_dep créée : ", nrow(df_dep), " départements et ", ncol(df_dep), " variables.")

saveRDS(df_dep, file.path(dir_pro, "df_dep.rds"))
write_csv2(df_dep, file.path(dir_pro, "df_dep.csv"))
write_csv2(df_dep, file.path(dir_tab_spat, "agregation_departements_baac2024.csv"))

message("Exportation terminée dans data/processed/ et outputs/04_analyse_spatiale/tables/.")