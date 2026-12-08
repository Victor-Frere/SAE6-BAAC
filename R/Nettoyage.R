# ==============================================================================
# Import et préparation des données BAAC (Version complète et automatisée)
# ==============================================================================

# --- 1. Librairies ---
library(tidyverse)
library(janitor)
library(VIM)

# Racine du projet (chemin réseau UNC)
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"

if (!dir.exists(racine_projet)) {
  stop("Le dossier racine_projet est introuvable : ", racine_projet)
}

# Création des dossiers de sortie
dir_fig <- file.path(racine_projet, "outputs", "01_data_cleaning", "figures")
dir_tab <- file.path(racine_projet, "outputs", "01_data_cleaning", "tables")
dir_pro <- file.path(racine_projet, "data", "processed")

dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_pro, recursive = TRUE, showWarnings = FALSE)

# --- 1.1 Importation et Normalisation ---

importer_baac <- function(nom_fichier) {
  chemin <- file.path(racine_projet, "data", "raw", nom_fichier)
  if (!file.exists(chemin)) {
    stop("Fichier introuvable : ", chemin)
  }
  read_csv2(
    chemin,
    col_types = cols(.default = col_character()),
    locale = locale(encoding = "UTF-8"),
    show_col_types = FALSE
  ) |>
    clean_names()
}

caracteristiques_raw <- importer_baac("caract-2024.csv")
lieux_raw            <- importer_baac("lieux-2024.csv")
vehicules_raw        <- importer_baac("vehicules-2024.csv")
usagers_raw          <- importer_baac("usagers-2024.csv")

# --- 1.2 Contrôle des Identifiants & Gestion des Doublons ---

caracteristiques_clean <- caracteristiques_raw |>
  distinct(num_acc, .keep_all = TRUE)

lieux_clean <- lieux_raw |>
  left_join(select(caracteristiques_clean, num_acc, adr), by = "num_acc") |>
  mutate(
    match_adr = !is.na(voie) & !is.na(adr) &
      str_squish(str_to_lower(voie)) == str_squish(str_to_lower(adr)),
    nb_na = rowSums(is.na(pick(everything())))
  ) |>
  group_by(num_acc) |>
  slice_max(order_by = match_adr, n = 1, with_ties = TRUE) |>
  slice_min(order_by = nb_na, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(-adr, -match_adr, -nb_na)

vehicules_clean <- vehicules_raw |>
  mutate(
    num_acc = na_if(str_trim(num_acc), ""),
    cle_veh = coalesce(na_if(str_trim(id_vehicule), ""), na_if(str_trim(num_veh), ""))
  ) |>
  filter(!is.na(num_acc), !is.na(cle_veh)) |>
  distinct(num_acc, cle_veh, .keep_all = TRUE)

usagers_clean <- usagers_raw |>
  mutate(
    num_acc   = na_if(str_trim(num_acc), ""),
    id_usager = na_if(str_trim(id_usager), ""),
    cle_veh   = coalesce(na_if(str_trim(id_vehicule), ""), na_if(str_trim(num_veh), ""))
  ) |>
  filter(!is.na(num_acc), !is.na(cle_veh), !is.na(id_usager)) |>
  distinct(num_acc, cle_veh, id_usager, .keep_all = TRUE)

# --- 1.3 Fusion Relationnelle ---

accidents_clean <- left_join(
  caracteristiques_clean,
  lieux_clean,
  by = "num_acc",
  relationship = "one-to-one"
)

baac_merged <- usagers_clean |>
  left_join(
    select(vehicules_clean, -any_of(c("id_vehicule", "num_veh"))),
    by = c("num_acc", "cle_veh"),
    relationship = "many-to-one"
  ) |>
  left_join(
    accidents_clean,
    by = "num_acc",
    relationship = "many-to-one"
  ) |>
  select(-cle_veh)

message("Fusion terminée : ", nrow(baac_merged), " usagers pour ", n_distinct(baac_merged$num_acc), " accidents.")

# --- 1.4 Typage, Référentiels & Valeurs Aberrantes ---

codes_secu <- c(0, 1, 2, 3, 4, 5, 6, 7, 9)
labels_secu <- c(
  "Aucun équipement", "Ceinture", "Casque", "Dispositif enfants",
  "Gilet réfléchissant", "Airbag (2RM/3RM)", "Gants (2RM/3RM)",
  "Gants + Airbag (2RM/3RM)", "Autre"
)

modalites_baac <- list(
  lum = list(codes = 1:5, labels = c("Plein jour", "Crépuscule ou aube", "Nuit sans éclairage", "Nuit sans éclairage", "Nuit avec éclairage public allumé")),
  agg = list(codes = 1:2, labels = c("Hors agglomération", "En agglomération")),
  int = list(codes = 1:9, labels = c("Hors intersection", "Intersection 4 branches ou +", "Intersection 3 branches", "Intersection 3 branches", "Intersection 4 branches ou +", "Giratoire", "Autre intersection", "Autre intersection", "Autre intersection")),
  atm = list(codes = 1:9, labels = c("Normale", "Pluie légère", "Route modifiée", "Route modifiée", "Visibilité altérée", "Autre", "Visibilité altérée", "Temps couvert", "Autre")),
  col = list(codes = 1:7, labels = c("Deux véhicules - frontale", "Deux véhicules - par l'arrière", "Deux véhicules - par le coté", "Trois véhicules et plus - en chaîne", "Trois véhicules et plus - collisions multiples", "Autre collision", "Sans collision")),
  catr = list(codes = c(1:7, 9), labels = c("Autoroute", "Route nationale", "Route Départementale", "Voie Communales", "Autre", "Autre", "Routes de métropole urbaine", "Autre")),
  circ = list(codes = 1:4, labels = c("A sens unique", "Bidirectionnelle", "A chaussées séparées", "Avec voies d'affectation variable")),
  vosp = list(codes = 0:3, labels = c("Sans objet", "Piste cyclable", "Bande cyclable", "Voie réservée")),
  prof = list(codes = 1:4, labels = c("Plat", "Pente", "Côte", "Côte")),
  plan = list(codes = 1:4, labels = c("Partie rectiligne", "En courbe à gauche", "En courbe à droite", "En « S »")),
  surf = list(codes = 1:9, labels = c("Normale", rep("Surface modifiée", 8))),
  infra = list(codes = 0:9, labels = c("Aucun", "Souterrain - Pont", "Souterrain - Pont", "Autres", "Autres", "Carrefour aménagé", "Autres", "Autres", "Chantier", "Autres")),
  situ = list(codes = c(0:6, 8), labels = c("Aucun", "Sur chaussée", "Sur accotement", "Sur accotement", "Sur trottoir", "Sur piste cyclable", "Sur autre voie spéciale", "Autres")),
  senc = list(codes = 1:3, labels = c("Sens croissant", "Sens décroissant", "Absence de repère")),
  catv = list(
    codes = c(1:21, 30:43, 50, 60, 80, 99),
    labels = c(
      "Vélo", "< 50 cm3", "Autre véhicule", "Scooter immatriculé (inutilisé)", "Motocyclette (inutilisé)",
      "Side-car (inutilisé)", "Véhicule léger seul", "VL + caravane (inutilisé)", "VL + remorque (inutilisé)",
      "Véhicule utilitaire", "VU + caravane (inutilisé)", "VU + remorque (inutilisé)", "Poids Lourd",
      "Poids Lourd", "Poids Lourd", "Tracteur", "Tracteur", "Transport en commun (inutilisé)",
      "Tramway (inutilisé)", "Autre véhicule", "Tracteur", "< 50 cm3", "> 50 cm3 et <= 125 cm3",
      "> 50 cm3 et <= 125 cm3", "> 125 cm3", "> 125 cm3", "< 50 cm3", "> 50 cm3", "Transport commun",
      "Transport commun", "Transport commun", "Transport commun", "< 50 cm3", "> 50 cm3 et <= 125 cm3",
      "> 125 cm3", "EDP", "EDP", "Vélo", "Autre véhicule"
    )
  ),
  obs = list(codes = 0:17, labels = c("Sans obstacle", "Véhicule en stationnement", "Arbre", "Glissière", "Glissière", "Glissière", "Bâtiment, mur, pile de pont", "Poteau", "Poteau", "Autre obstacle fixe", "Autre obstacle fixe", "Muret", "Autre obstacle fixe", "Fossé, talus, paroi rocheuse", "Muret", "Autre obstacle fixe", "Sans obstacle", "Muret")),
  obsm = list(codes = c(0, 1, 2, 4, 5, 6, 9), labels = c("Aucun", "Piéton", "Véhicule", "Véhicule", "Autre", "Autre", "Autre")),
  choc = list(codes = 0:9, labels = c("Aucun", "Avant", "Avant droit", "Avant gauche", "Arrière", "Arrière droit", "Arrière gauche", "Côté droit", "Côté gauche", "Chocs multiples (tonneaux)")),
  manv = list(codes = 1:26, labels = c("Sans changement de direction", "Même sens, même file", "Entre 2 files", "En marche arrière", "À contresens", "En franchissant le terre-plein central", "Dans le couloir bus, dans le même sens", "Dans le couloir bus, dans le sens inverse", "En s'insérant", "En faisant demi-tour sur la chaussée", "Changeant de file à gauche", "Changeant de file à droite", "Déporté à gauche", "Déporté à droite", "Tournant à gauche", "Tournant à droite", "Dépassant à gauche", "Dépassant à droite", "Traversant la chaussée", "Manœuvre de stationnement", "Manœuvre d'évitement", "Ouverture de porte", "Arrêté (hors stationnement)", "En stationnement (avec occupants)", "Circulant sur trottoir", "Autres manœuvres")),
  motor = list(codes = 1:6, labels = c("Hydrocarbures", "Hybride électrique", "Electrique", "Autre", "Humaine", "Autre")),
  place = list(codes = 1:10, labels = c("Place 1 (Conducteur)", paste("Place", 2:9), "Piéton (non applicable)")),
  catu = list(codes = 1:3, labels = c("Conducteur", "Passager", "Piéton")),
  grav = list(codes = 1:4, labels = c("Indemne", "Tué", "Blessé hospitalisé", "Blessé léger")),
  sexe = list(codes = 1:2, labels = c("Masculin", "Féminin")),
  trajet = list(codes = c(1:5, 9), labels = c("Domicile - travail", "Domicile - école", "Courses - achats", "Utilisation professionnelle", "Promenade - loisirs", "Autre")),
  secu1 = list(codes = codes_secu, labels = labels_secu),
  secu2 = list(codes = codes_secu, labels = labels_secu),
  secu3 = list(codes = codes_secu, labels = labels_secu),
  locp = list(codes = 0:8, labels = c("Sans objet", "A + 50 m du passage piéton", "A - 50 m du passage piéton", "Sans signalisation lumineuse", "Avec signalisation lumineuse", "Sur trottoir", "Sur accotement", "Sur refuge ou BAU", "Sur contre allée")),
  actp = list(codes = c("1", "2", "3", "4", "5", "6", "9", "A"), labels = c("Sens véhicule heurtant", "Sens inverse du véhicule", "Traversant", "Masqué", "Jouant - courant", "Avec animal", "Autre", "Monte/descend du véhicule")),
  etatp = list(codes = 1:3, labels = c("Seul", "Accompagné", "En groupe"))
)

baac_typed <- baac_merged
for (col in names(modalites_baac)) {
  if (col %in% names(baac_typed)) {
    baac_typed[[col]] <- factor(
      baac_typed[[col]],
      levels = as.character(modalites_baac[[col]]$codes),
      labels = modalites_baac[[col]]$labels
    )
  }
}

numeric_cols <- c("lat", "long", "larrout", "lartpc", "vma", "an", "an_nais", "jour", "mois", "occutc", "nbv", "pr", "pr1", "v1")

baac_typed <- baac_typed |>
  mutate(
    across(
      all_of(numeric_cols),
      ~ suppressWarnings(parse_number(.x, na = c("", "-1", "NA", "N/A", "NULL", "#VALEURMULTI"), locale = locale(decimal_mark = ",")))
    )
  ) |>
  mutate(
    v1      = na_if(v1, -1),
    pr      = if_else(!is.na(pr) & pr < 0, NA_real_, pr),
    pr1     = if_else(!is.na(pr1) & pr1 < 0, NA_real_, pr1),
    larrout = if_else(!is.na(larrout) & larrout <= 0, NA_real_, larrout),
    an_nais = if_else(between(an_nais, 1900, an), an_nais, NA_real_),
    vma     = if_else(between(vma, 20, 130), vma, NA_real_),
    nbv     = if_else(between(nbv, 1, 12), nbv, NA_real_),
    lat     = if_else(between(lat, -51, 52), lat, NA_real_),
    long    = if_else(between(long, -179, 173), long, NA_real_)
  ) |>
  mutate(
    vma = cut(
      vma,
      breaks = c(19, 30, 50, 70, 90, 110, 130),
      labels = c("<= 30 km/h", "31-50 km/h", "51-70 km/h", "71-90 km/h", "91-110 km/h", "111-130 km/h")
    ),
    nbv = factor(
      case_when(
        nbv == 1 ~ "1 voie",
        nbv == 2 ~ "2 voies",
        nbv == 3 ~ "3 voies",
        nbv == 4 ~ "4 voies",
        nbv >= 5 ~ "5 voies et +"
      ),
      levels = c("1 voie", "2 voies", "3 voies", "4 voies", "5 voies et +")
    )
  )

write_csv2(baac_typed, file.path(dir_pro, "dataset_pre_traitement.csv"))

# --- 1.5 Fonctions Graphiques (NA & Diagnostic LM en français) ---

plot_na_pct <- function(data, titre, sous_titre = NULL) {
  df_na <- data |>
    summarise(across(everything(), ~ mean(is.na(.x)) * 100)) |>
    pivot_longer(everything(), names_to = "variable", values_to = "pct_na") |>
    mutate(variable = fct_reorder(variable, pct_na))

  if (is.null(sous_titre)) {
    sous_titre <- paste0(nrow(data), " observations | ", ncol(data), " variables")
  }

  ggplot(df_na, aes(x = pct_na, y = variable)) +
    geom_segment(
      aes(x = 0, xend = pct_na, yend = variable),
      color = "#6C7293",
      linewidth = 0.7
    ) +
    geom_point(color = "#2E315E", size = 2.4) +
    geom_text(
      aes(label = sprintf("%.1f %%", pct_na)),
      hjust = -0.15,
      size = 3.1,
      color = "#1F2937"
    ) +
    scale_x_continuous(
      limits = c(0, 118),
      breaks = seq(0, 100, by = 20),
      labels = function(x) paste0(x, " %"),
      expand = c(0.01, 0)
    ) +
    labs(
      title = titre,
      subtitle = sous_titre,
      x = "Part de valeurs manquantes (%)",
      y = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid = element_blank(),
      axis.line.x = element_line(color = "#9CA3AF", linewidth = 0.5),
      axis.text.y = element_text(size = 9.5, color = "#111827"),
      axis.text.x = element_text(size = 9.5, color = "#374151"),
      plot.title = element_text(face = "bold", size = 13, color = "#111827"),
      plot.subtitle = element_text(size = 10, color = "#4B5563", margin = margin(b = 10)),
      plot.margin = margin(12, 18, 12, 12)
    )
}

tracer_diagnostic_lm_fr <- function(modele, nom_var) {
  ajustes <- fitted(modele)
  residus <- residuals(modele)
  res_std <- rstandard(modele)
  rac_abs <- sqrt(abs(res_std))
  levier  <- hatvalues(modele)
  cook    <- cooks.distance(modele)

  par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.2, 1.5), oma = c(0, 0, 2.2, 0), bg = "white")

  # 1. Linéarité et homoscédasticité
  plot(
    ajustes, residus,
    pch = 16, cex = 0.65, col = rgb(0.18, 0.19, 0.37, 0.45),
    main = "Résidus vs Valeurs prédites",
    xlab = "Valeurs prédites",
    ylab = "Résidus"
  )
  abline(h = 0, lty = 2, col = "#DC2626", lwd = 1.2)
  if (length(ajustes) >= 10) {
    lines(lowess(ajustes, residus), col = "#2563EB", lwd = 1.8)
  }

  # 2. Normalité des résidus
  qqnorm(
    res_std,
    pch = 16, cex = 0.65, col = rgb(0.18, 0.19, 0.37, 0.45),
    main = "QQ-plot des résidus standardisés",
    xlab = "Quantiles théoriques (loi normale)",
    ylab = "Résidus standardisés"
  )
  qqline(res_std, col = "#DC2626", lwd = 1.5)

  # 3. Dispersion de la variance
  plot(
    ajustes, rac_abs,
    pch = 16, cex = 0.65, col = rgb(0.18, 0.19, 0.37, 0.45),
    main = "Dispersion : Racine(|Résidus std.|) vs Prédites",
    xlab = "Valeurs prédites",
    ylab = "Racine(|Résidus standardisés|)"
  )
  if (length(ajustes) >= 10) {
    lines(lowess(ajustes, rac_abs), col = "#2563EB", lwd = 1.8)
  }

  # 4. Points influents (Distance de Cook vs Levier)
  plot(
    levier, cook,
    pch = 16, cex = 0.65, col = rgb(0.18, 0.19, 0.37, 0.45),
    main = "Influence : Distance de Cook vs Levier",
    xlab = "Levier (influence géométrique)",
    ylab = "Distance de Cook"
  )
  seuil_cook <- 4 / max(1, length(cook))
  abline(h = seuil_cook, lty = 2, col = "#DC2626", lwd = 1.2)

  mtext(
    paste0("Diagnostic de régression linéaire — Variable imputée : ", nom_var),
    outer = TRUE, cex = 1.15, font = 2, col = "#111827"
  )
}

# Graphique 1 : Avant règles métier
ggsave(
  file.path(dir_fig, "miss_var_avant_regles.png"),
  plot_na_pct(baac_typed, "Valeurs manquantes avant règles métier"),
  width = 10, height = max(7.5, 0.22 * ncol(baac_typed)), dpi = 150, bg = "white"
)

# --- RÈGLES MÉTIERS DÉTERMINISTES ---

# 1. Équipements de sécurité
au_moins_une_secu <- !is.na(baac_typed$secu1) | !is.na(baac_typed$secu2) | !is.na(baac_typed$secu3)

baac_typed <- baac_typed |>
  mutate(
    across(
      c(secu1, secu2, secu3),
      ~ factor(if_else(au_moins_une_secu & is.na(.x), "Aucun équipement", as.character(.x)), levels = labels_secu)
    )
  )

# 2. Piétons
baac_typed <- baac_typed |>
  mutate(
    across(c(etatp, locp, actp), ~ fct_expand(.x, "Sans objet")),
    across(
      c(etatp, locp, actp),
      ~ if_else(!is.na(catu) & catu != "Piéton", factor("Sans objet", levels = levels(.x)), .x)
    )
  )

# 3. Transports en commun : 0 pour les autres véhicules
baac_typed <- baac_typed |>
  mutate(
    occutc = if_else(!is.na(catv) & catv != "Transport commun", 0, occutc)
  )

# 4. Suppression de lartpc et larrout
baac_typed <- select(baac_typed, -any_of(c("lartpc", "larrout")))

# Graphique 2 : Après règles métier
ggsave(
  file.path(dir_fig, "miss_var_apres_regles.png"),
  plot_na_pct(baac_typed, "Valeurs manquantes après règles métier"),
  width = 10, height = max(7.5, 0.22 * ncol(baac_typed)), dpi = 150, bg = "white"
)

# --- IMPUTATION SÉQUENTIELLE ---

vars_exclues <- c("num_acc", "id_vehicule", "num_veh", "id_usager", "adr", "voie", "v1", "v2", "pr", "pr1", "dep", "com", "hrmn", "lat", "long")

vars_a_imputer <- baac_typed |>
  summarise(across(everything(), ~ sum(is.na(.x)))) |>
  pivot_longer(everything(), names_to = "var", values_to = "n_na") |>
  filter(n_na > 0, !var %in% vars_exclues) |>
  arrange(n_na) |>
  pull(var)

df_imputed <- baac_typed

for (var_cible in vars_a_imputer) {
  n_na <- sum(is.na(df_imputed[[var_cible]]))
  message("\n--- Traitement de : ", var_cible, " (", n_na, " NA) ---")

  predicteurs <- names(df_imputed)[map_lgl(df_imputed, ~ !anyNA(.x))]
  predicteurs <- setdiff(predicteurs, c(var_cible, vars_exclues))
  predicteurs <- predicteurs[map_lgl(df_imputed[predicteurs], ~ is.numeric(.x) || (is.factor(.x) && nlevels(.x) < 30))]

  if (length(predicteurs) == 0) {
    message("Aucun prédicteur complet disponible pour ", var_cible, ". Variable ignorée.")
    next
  }

  # CAS 1 : Variable Qualitative -> Imputation par KNN
  if (is.factor(df_imputed[[var_cible]])) {
    message("Méthode : KNN (variable qualitative)")
    set.seed(2026)

    lignes_obs <- which(!is.na(df_imputed[[var_cible]]))
    lignes_na  <- which(is.na(df_imputed[[var_cible]]))
    donneurs   <- if (length(lignes_obs) > 2500) sample(lignes_obs, 2500) else lignes_obs

    sous_table <- df_imputed[c(donneurs, lignes_na), c(var_cible, predicteurs)]
    res_knn <- VIM::kNN(sous_table, variable = var_cible, dist_var = predicteurs, k = 5, imp_var = FALSE)

    df_imputed[[var_cible]][lignes_na] <- res_knn[[var_cible]][(length(donneurs) + 1):nrow(res_knn)]
    message("Imputation KNN terminée pour ", var_cible)
  }

  # CAS 2 : Variable Quantitative -> Sélection R² + BIC + Diagnostics FR + Imputation automatique
  else if (is.numeric(df_imputed[[var_cible]])) {
    message("Méthode : Régression linéaire (tri R² + step BIC)")

    if (var_cible == "occutc") {
      df_imputed$occutc[df_imputed$catv != "Transport commun" & is.na(df_imputed$occutc)] <- 0
      lignes_obs <- which(df_imputed$catv == "Transport commun" & !is.na(df_imputed$occutc))
      lignes_na  <- which(df_imputed$catv == "Transport commun" & is.na(df_imputed$occutc))
    } else {
      lignes_obs <- which(!is.na(df_imputed[[var_cible]]))
      lignes_na  <- which(is.na(df_imputed[[var_cible]]))
    }

    if (length(lignes_na) == 0 || length(lignes_obs) < 30) {
      message("Pas assez de données observées ou aucun NA cible pour ", var_cible, ". Ignorée.")
      next
    }

    set.seed(2026)
    idx_train  <- if (length(lignes_obs) > 15000) sample(lignes_obs, 15000) else lignes_obs
    data_train <- df_imputed[idx_train, c(var_cible, predicteurs)]

    predicteurs_valides <- predicteurs[map_lgl(data_train[predicteurs], ~ n_distinct(.x) > 1)]

    scores_r2 <- tibble(variable = predicteurs_valides) |>
      mutate(
        r2 = map_dbl(variable, ~ summary(lm(reformulate(.x, response = var_cible), data = data_train))$r.squared)
      ) |>
      arrange(desc(r2))

    preds_r2 <- scores_r2 |> filter(r2 >= 0.01) |> pull(variable)
    if (length(preds_r2) == 0) {
      message("Aucun prédicteur n'explique au moins 1 % de la variance de ", var_cible, ". Variable ignorée.")
      next
    }

    data_step      <- data_train[, c(var_cible, preds_r2)]
    modele_vide    <- lm(reformulate("1", response = var_cible), data = data_step)
    modele_complet <- lm(reformulate(preds_r2, response = var_cible), data = data_step)

    modele <- step(
      modele_vide,
      scope = list(lower = modele_vide, upper = modele_complet),
      direction = "both",
      k = log(nrow(data_step)),
      trace = 0
    )

    r2_adj <- summary(modele)$adj.r.squared
    message("Formule retenue (BIC) : ", deparse(formula(modele)))
    message("R² ajusté du modèle : ", round(r2_adj, 3))

    idx_plot    <- if (nrow(data_step) > 2000) sample(seq_len(nrow(data_step)), 2000) else seq_len(nrow(data_step))
    modele_plot <- lm(formula(modele), data = data_step[idx_plot, ])

    chemin_png <- file.path(dir_fig, paste0("diagnostic_lm_", var_cible, ".png"))
    png(filename = chemin_png, width = 1400, height = 1000, res = 140)
    tracer_diagnostic_lm_fr(modele_plot, var_cible)
    dev.off()
    message("Graphique sauvegardé dans : ", chemin_png)

    tracer_diagnostic_lm_fr(modele_plot, var_cible)
    par(mfrow = c(1, 1))

    predictions <- predict(modele, newdata = df_imputed[lignes_na, ])
    if (var_cible == "occutc") {
      predictions <- pmax(1, round(predictions))
    } else if (var_cible == "an_nais") {
      predictions <- round(predictions)
    }
    df_imputed[[var_cible]][lignes_na] <- predictions
    message("-> ", var_cible, " imputée avec succès.")
  }
}

# Graphique 3 : Après imputations
ggsave(
  file.path(dir_fig, "miss_var_apres_imputations.png"),
  plot_na_pct(df_imputed, "Valeurs manquantes après imputations"),
  width = 10, height = max(7.5, 0.22 * ncol(df_imputed)), dpi = 150, bg = "white"
)

# Nettoyage final ciblé
baac_final <- df_imputed |>
  drop_na(-any_of(vars_exclues))

message(
  "Nettoyage final : ", nrow(df_imputed) - nrow(baac_final),
  " lignes supprimées. Base finale : ", nrow(baac_final), " lignes."
)

write_csv2(baac_final, file.path(dir_pro, "dataset_imputed.csv"))

# --- 1.6 Construction de la base analytique ---

jours_feries_2024 <- as.Date(c(
  "2024-01-01", "2024-04-01", "2024-05-01", "2024-05-08", "2024-05-09",
  "2024-05-20", "2024-07-14", "2024-08-15", "2024-11-01", "2024-11-11", "2024-12-25"
))

dates_vacances_2024 <- c(
  seq(as.Date("2024-02-10"), as.Date("2024-03-10"), by = "day"),
  seq(as.Date("2024-04-06"), as.Date("2024-05-12"), by = "day"),
  seq(as.Date("2024-07-06"), as.Date("2024-09-01"), by = "day"),
  seq(as.Date("2024-10-19"), as.Date("2024-11-03"), by = "day"),
  seq(as.Date("2024-12-21"), as.Date("2025-01-05"), by = "day")
)

baac_final <- baac_final |>
  mutate(
    an = if_else(an < 100, an + 2000, an),
    age = an - an_nais,
    tranche_age = cut(age, breaks = c(-Inf, 14, 24, 44, 64, Inf), labels = c("0-14", "15-24", "25-44", "45-64", "65+")),
    date = make_date(an, mois, jour),
    jour_semaine = wday(date, label = TRUE, abbr = FALSE, week_start = 1),
    hrmn_clean = str_pad(str_replace_all(hrmn, "[^0-9]", ""), 4, pad = "0"),
    heure = as.integer(str_sub(hrmn_clean, 1, 2)),
    heure_exacte = paste0(str_sub(hrmn_clean, 1, 2), ":", str_sub(hrmn_clean, 3, 4)),
    tranche_horaire = case_when(
      heure < 6   ~ "00h-06h",
      heure < 12  ~ "06h-12h",
      heure < 18  ~ "12h-18h",
      heure <= 23 ~ "18h-24h",
      TRUE ~ NA_character_
    ),
    jours_feries = as.integer(date %in% jours_feries_2024),
    vacances_scolaires = as.integer(date %in% dates_vacances_2024),
    presence_secu = as.integer(
      (secu1 != "Aucun équipement" & !is.na(secu1)) |
      (secu2 != "Aucun équipement" & !is.na(secu2)) |
      (secu3 != "Aucun équipement" & !is.na(secu3))
    )
  ) |>
  select(-hrmn_clean, -heure)

write_csv2(baac_final, file.path(dir_pro, "dataset_analytique_clean.csv"))
message("Base analytique sauvegardée avec succès !")