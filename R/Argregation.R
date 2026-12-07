# ==============================================================================
# Script 02 : Sélection statistique des variables & Agrégation par département
# ==============================================================================

library(tidyverse)
library(here)

dir_tab <- here("outputs", "02_agregation", "tables")
dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)

# --- 1. Import et filtrage sur la France métropolitaine ---
baac <- read_csv2(
  here("data", "processed", "dataset_analytique_clean.csv"),
  col_types = cols(dep = col_character(), date = col_date()),
  show_col_types = FALSE
)

baac_metro <- baac |>
  mutate(
    dep = str_pad(str_trim(dep), width = 2, side = "left", pad = "0"),
    # Variable cible binaire au niveau usager (1 = Grave, 0 = Non grave)
    grave = as.integer(grav %in% c("Tué", "Blessé hospitalisé")),
    weekend = as.integer(wday(date, week_start = 1) >= 6)
  ) |>
  filter(nchar(dep) == 2)

message("Base métropolitaine : ", nrow(baac_metro), " usagers dans ", n_distinct(baac_metro$dep), " départements.")

# --- 2. ÉTAPE A : Filtrage structurel (exclusion des variables non agrégeables) ---
vars_non_analytiques <- c(
  # Identifiants et localisation fine
  "num_acc", "id_vehicule", "num_veh", "id_usager", "dep", "com",
  "adr", "voie", "v1", "v2", "pr", "pr1", "lat", "long",
  # Variable réponse (et sa source)
  "grav", "grave",
  # Variables brutes déjà transformées en variables analytiques plus propres
  "an", "an_nais", "date", "hrmn", "heure_exacte", "jour_semaine",
  "secu1", "secu2", "secu3", "tranche_age"
)

vars_candidates <- setdiff(names(baac_metro), vars_non_analytiques)
message("Variables candidates après filtrage structurel : ", length(vars_candidates))

# --- 3. ÉTAPE B : Tests statistiques de sélection (lien avec 'grave') ---

# Fonction simple pour calculer le V de Cramér (taille d'effet du Chi-2)
cramer_v <- function(x, y) {
  tab <- table(x, y)
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE))
  n <- sum(tab)
  k <- min(nrow(tab) - 1, ncol(tab) - 1)
  v <- sqrt(unname(chi2$statistic) / (n * k))
  list(stat = v, p_value = chi2$p.value)
}

# On teste chaque variable candidate face à 'grave'
audit_selection <- map_dfr(vars_candidates, function(var) {
  valeurs <- baac_metro[[var]]

  if (is.numeric(valeurs) && n_distinct(valeurs, na.rm = TRUE) > 2) {
    # Variable quantitative -> Corrélation de Spearman
    test <- suppressWarnings(cor.test(valeurs, baac_metro$grave, method = "spearman", exact = FALSE))
    tibble(
      variable      = var,
      type          = "Quantitative",
      test_utilise  = "Spearman",
      taille_effet  = abs(unname(test$estimate)),
      p_value       = test$p.value
    )
  } else {
    # Variable qualitative (ou binaire 0/1) -> Chi-2 + V de Cramér
    res <- cramer_v(valeurs, baac_metro$grave)
    tibble(
      variable      = var,
      type          = "Qualitative",
      test_utilise  = "Chi-2 (V de Cramér)",
      taille_effet  = res$stat,
      p_value       = res$p_value
    )
  }
}) |>
  mutate(
    # Critère de sélection : significatif (p < 0.05) ET taille d'effet >= 0.05
    retenue = p_value < 0.05 & taille_effet >= 0.05
  ) |>
  arrange(desc(taille_effet))

# Affichage et export du tableau justificatif pour ton rapport
print(audit_selection, n = 40)
write_csv2(audit_selection, file.path(dir_tab, "audit_selection_variables.csv"))
message(
  "Variables retenues statistiquement (p < 0.05 et taille d'effet >= 0.05) : ",
  sum(audit_selection$retenue), " sur ", nrow(audit_selection)
)

# --- 4. ÉTAPE C : Agrégation par département sur les variables retenues ---
# Dans audit_selection, passe le seuil à 0.10 :
# retenue = p_value < 0.05 & taille_effet >= 0.10

df_dep <- baac_metro |>
  group_by(dep) |>
  summarise(
    # Volume (contexte uniquement)
    nb_usagers   = n(),
    nb_accidents = n_distinct(num_acc),

    # VARIABLE RÉPONSE QUANTITATIVE (Y)
    taux_gravite = mean(grave) * 100,

    # INDICATEURS EXPLICATIFS (X) issus des variables retenues (taille d'effet >= 0.10)
    pct_sans_collision      = mean(col == "Sans collision") * 100,
    pct_collision_frontale  = mean(col == "Deux véhicules - frontale") * 100,
    pct_obstacle_fixe       = mean(obs != "Sans obstacle") * 100,
    pct_2rm                 = mean(catv %in% c("< 50 cm3", "> 50 cm3 et <= 125 cm3", "> 125 cm3", "> 50 cm3")) * 100,
    pct_hors_chaussee       = mean(situ != "Sur chaussée") * 100,
    pct_vma_elevee          = mean(vma %in% c("71-90 km/h", "91-110 km/h", "111-130 km/h")) * 100,
    pct_route_dep           = mean(catr == "Route Départementale") * 100,
    pct_hors_agglo          = mean(agg == "Hors agglomération") * 100,
    pct_bidirectionnelle    = mean(circ == "Bidirectionnelle") * 100,
    pct_chaussee_2_voies    = mean(nbv == "2 voies") * 100,
    larrout_moyenne         = mean(larrout, na.rm = TRUE),
    pct_trajet_loisir       = mean(trajet == "Promenade - loisirs") * 100,
    pct_en_courbe           = mean(plan != "Partie rectiligne") * 100,
    pct_pietons             = mean(catu == "Piéton") * 100,
    pct_nuit_sans_eclairage = mean(lum == "Nuit sans éclairage") * 100,

    .groups = "drop"
  )

# --- 5. Export de la table agrégée ---
glimpse(df_dep)
write_csv2(df_dep, here("data", "processed", "dataset_departements.csv"))
message("Table agrégée sauvegardée dans data/processed/dataset_departements.csv")