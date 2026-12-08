# ==============================================================================
# Script 03 : Statistiques descriptives univariées, bivariées et tests (Usagers)
# Axes :
#   1. Inégalités Territoriales et Typologie des Infrastructures
#   2. Profils de Vulnérabilité des Usagers et Équipements de Sécurité
#   3. Temporalité, Calendrier et Facteurs Exogènes
# ==============================================================================

library(tidyverse)
library(here)

# --- 0. Configuration des chemins et dossiers de sortie ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"
base_dir <- if (dir.exists(racine_projet)) racine_projet else here::here()

dir_fig <- file.path(base_dir, "outputs", "03_statistiques_descriptives", "figures")
dir_tab <- file.path(base_dir, "outputs", "03_statistiques_descriptives", "tables")

for (ax in c("00_global", "axe1_territoires_infra", "axe2_vulnerabilite_securite", "axe3_temporalite_exogenes")) {
  dir.create(file.path(dir_fig, ax), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(dir_tab, ax), recursive = TRUE, showWarnings = FALSE)
}

# --- 1. Import et préparation des variables analytiques ---
chemin_clean <- file.path(base_dir, "data", "processed", "dataset_analytique_clean.csv")
stopifnot(file.exists(chemin_clean))

df <- read_csv2(
  chemin_clean,
  col_types = cols(dep = col_character(), com = col_character(), date = col_date()),
  show_col_types = FALSE
) |>
  mutate(
    # Cible binaire (gravité importante : Tué ou Blessé hospitalisé vs reste)
    grave_bin = factor(
      if_else(grav %in% c("Tué", "Blessé hospitalisé"), "Grave (Tué/Hosp.)", "Non grave (Indemne/Léger)"),
      levels = c("Non grave (Indemne/Léger)", "Grave (Tué/Hosp.)")
    ),
    grav = factor(grav, levels = c("Indemne", "Blessé léger", "Blessé hospitalisé", "Tué")),
    tranche_age = factor(tranche_age, levels = c("0-14", "15-24", "25-44", "45-64", "65+")),
    tranche_horaire = factor(tranche_horaire, levels = c("00h-06h", "06h-12h", "12h-18h", "18h-24h")),
    presence_secu_lbl = factor(presence_secu, levels = c(0, 1), labels = c("Aucun équipement", "Équipement présent")),
    vacances_lbl = factor(vacances_scolaires, levels = c(0, 1), labels = c("Hors vacances", "Vacances scolaires")),
    ferie_lbl = factor(jours_feries, levels = c(0, 1), labels = c("Jour non férié", "Jour férié")),
    mois_lbl = factor(
      mois,
      levels = 1:12,
      labels = c("Janv.", "Févr.", "Mars", "Avr.", "Mai", "Juin", "Juil.", "Août", "Sept.", "Oct.", "Nov.", "Déc.")
    ),
    jour_semaine = factor(
      str_to_sentence(as.character(jour_semaine)),
      levels = c("Lundi", "Mardi", "Mercredi", "Jeudi", "Vendredi", "Samedi", "Dimanche")
    ),
    saison = factor(
      case_when(
        mois %in% c(12, 1, 2)  ~ "Hiver",
        mois %in% c(3, 4, 5)   ~ "Printemps",
        mois %in% c(6, 7, 8)   ~ "Été",
        mois %in% c(9, 10, 11) ~ "Automne"
      ),
      levels = c("Hiver", "Printemps", "Été", "Automne")
    )
  )

message("Base chargée : ", nrow(df), " usagers et ", ncol(df), " variables.")

# --- 2. Fonctions utilitaires : univariée, bivariée et tests cohérents ---

# Thème ggplot propre en français (sans quadrillage inutile)
theme_baac_fr <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid = element_blank(),
      axis.line = element_line(color = "#9CA3AF", linewidth = 0.5),
      axis.text = element_text(color = "#1F2937"),
      plot.title = element_text(face = "bold", size = base_size + 2, color = "#111827"),
      plot.subtitle = element_text(size = base_size - 1, color = "#4B5563", margin = margin(b = 8)),
      legend.position = "top",
      plot.margin = margin(10, 14, 10, 10)
    )
}

# Mode / classe modale pour variable discrète ou continue
calculer_mode <- function(x, classes = 10) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(NA_character_)
  if (is.numeric(x) && n_distinct(x) > 15) {
    br <- seq(min(x), max(x), length.out = classes + 1)
    inter <- cut(x, breaks = br, include.lowest = TRUE)
    tab <- sort(table(inter), decreasing = TRUE)
    paste0("Classe ", names(tab)[1], " (n=", tab[1], ")")
  } else {
    tab <- sort(table(x), decreasing = TRUE)
    paste0(names(tab)[1], " (n=", tab[1], ")")
  }
}

# Résumé univarié quantitatif (position + dispersion, adapté symétrie/asymétrie)
resume_quanti_univarie <- function(data, vars_num) {
  map_dfr(vars_num, function(v) {
    x <- data[[v]]
    x <- x[!is.na(x)]
    moy <- mean(x)
    med <- median(x)
    et  <- sd(x)
    iqr <- IQR(x)
    # Indicateur simple d'asymétrie de Pearson : 3*(moyenne - médiane)/écart-type
    asym <- if (et > 0) 3 * (moy - med) / et else 0
    tibble(
      variable = v,
      n = length(x),
      moyenne = round(moy, 2),
      ecart_type = round(et, 2),
      variance = round(var(x), 2),
      min = round(min(x), 2),
      q25 = round(quantile(x, 0.25), 2),
      mediane = round(med, 2),
      q75 = round(quantile(x, 0.75), 2),
      max = round(max(x), 2),
      etendue = round(max(x) - min(x), 2),
      iqr = round(iqr, 2),
      mode_ou_classe = calculer_mode(x),
      asym_pearson = round(asym, 2),
      indicateurs_recommandes = if (abs(asym) < 0.5) "Moyenne + Écart-type" else "Médiane + IQR"
    )
  })
}

# Résumé univarié qualitatif (effectifs et %)
resume_quali_univarie <- function(data, vars_quali) {
  map_dfr(vars_quali, function(v) {
    data |>
      count(modalite = as.character(.data[[v]]), name = "effectif") |>
      mutate(
        variable = v,
        pct = round(effectif / sum(effectif) * 100, 2)
      ) |>
      arrange(desc(effectif)) |>
      select(variable, modalite, effectif, pct)
  })
}

# Graphique univarié barre horizontale (%)
tracer_bar_univarie <- function(data, var, titre, sous_titre = NULL, fichier_sortie) {
  df_plot <- data |>
    count(modalite = as.character(.data[[var]]), name = "n") |>
    mutate(
      pct = n / sum(n) * 100,
      modalite = fct_reorder(modalite, pct)
    )

  p <- ggplot(df_plot, aes(x = pct, y = modalite)) +
    geom_col(fill = "#2E315E", width = 0.72) +
    geom_text(aes(label = sprintf("%.1f %% (n=%s)", pct, format(n, big.mark = " "))), hjust = -0.08, size = 3.2, color = "#111827") +
    scale_x_continuous(limits = c(0, max(df_plot$pct) * 1.28), labels = function(x) paste0(x, " %")) +
    labs(title = titre, subtitle = sous_titre, x = "Part des usagers (%)", y = NULL) +
    theme_baac_fr()

  ggsave(fichier_sortie, p, width = 9.5, height = max(4.5, 0.45 * nrow(df_plot) + 1.5), dpi = 150, bg = "white")
}

# Graphique univarié quantitatif (histogramme + médiane/moyenne)
tracer_hist_quanti <- function(data, var, titre, xlab, fichier_sortie, binwidth = NULL) {
  moy <- mean(data[[var]], na.rm = TRUE)
  med <- median(data[[var]], na.rm = TRUE)

  p <- ggplot(data, aes(x = .data[[var]])) +
    { if (is.null(binwidth)) geom_histogram(bins = 30, fill = "#2E315E", color = "white")
      else geom_histogram(binwidth = binwidth, fill = "#2E315E", color = "white") } +
    geom_vline(xintercept = med, color = "#DC2626", linetype = "dashed", linewidth = 1) +
    geom_vline(xintercept = moy, color = "#2563EB", linetype = "solid", linewidth = 0.9) +
    labs(
      title = titre,
      subtitle = sprintf("Ligne rouge pointillée : Médiane = %.1f | Trait bleu : Moyenne = %.1f", med, moy),
      x = xlab,
      y = "Nombre d'usagers"
    ) +
    theme_baac_fr()

  ggsave(fichier_sortie, p, width = 9, height = 5.2, dpi = 150, bg = "white")
}

# Test Qualitatif x Qualitatif adapté au grand échantillon : Chi-2 (ou Fisher si effectif < 5) + V de Cramér
tester_quali_quali <- function(x, y) {
  tab <- table(x, y)
  chi2_res <- suppressWarnings(chisq.test(tab, correct = FALSE))
  min_exp <- min(chi2_res$expected)

  # Fisher exact si effectif théorique < 5 et dimensions raisonnables
  if (min_exp < 5 && nrow(tab) <= 15 && ncol(tab) <= 15) {
    ft <- tryCatch(fisher.test(tab, simulate.p.value = TRUE, B = 2000), error = function(e) NULL)
    p_val <- if (!is.null(ft)) ft$p.value else chi2_res$p.value
    methode <- if (!is.null(ft)) "Fisher exact (effectif théorique < 5)" else "Chi-2 de Pearson"
  } else {
    p_val <- chi2_res$p.value
    methode <- "Chi-2 de Pearson"
  }

  k <- min(nrow(tab) - 1, ncol(tab) - 1)
  cramer_v <- if (k > 0 && sum(tab) > 0) sqrt(unname(chi2_res$statistic) / (sum(tab) * k)) else NA_real_

  interpretation_v <- case_when(
    is.na(cramer_v) ~ "Indéterminé",
    cramer_v < 0.05  ~ "Lien très faible / marginal",
    cramer_v < 0.10  ~ "Lien faible",
    cramer_v < 0.20  ~ "Lien modéré",
    TRUE             ~ "Lien marqué / fort"
  )

  tibble(
    methode = methode,
    statistique = round(unname(chi2_res$statistic), 2),
    ddl = unname(chi2_res$parameter),
    min_effectif_theorique = round(min_exp, 2),
    p_value = p_val,
    cramer_v = round(cramer_v, 4),
    intensite_effet = interpretation_v
  )
}

# Lot de tests Qualitatif x Qualitatif avec correction Benjamini-Hochberg (FDR)
executer_tests_quali <- function(data, paires) {
  map_dfr(paires, function(paire) {
    v1 <- paire[1]
    v2 <- paire[2]
    res <- tester_quali_quali(data[[v1]], data[[v2]])
    mutate(res, variable_x = v1, variable_y = v2, .before = 1)
  }) |>
    mutate(p_value_bh = p.adjust(p_value, method = "BH")) |>
    arrange(desc(cramer_v))
}

# Croisement Quantitatif x Qualitatif : statistiques conditionnelles + tests cohérents (Kruskal / Wilcoxon / Bartlett / Welch)
analyser_quanti_quali <- function(data, var_num, var_grp, prefixe_nom, dir_fig_ax, dir_tab_ax) {
  df_sub <- data |> filter(!is.na(.data[[var_num]]), !is.na(.data[[var_grp]]))

  stats_grp <- df_sub |>
    group_by(groupe = as.character(.data[[var_grp]])) |>
    summarise(
      n = n(),
      moyenne = round(mean(.data[[var_num]]), 2),
      ecart_type = round(sd(.data[[var_num]]), 2),
      mediane = round(median(.data[[var_num]]), 2),
      q25 = round(quantile(.data[[var_num]], 0.25), 2),
      q75 = round(quantile(.data[[var_num]], 0.75), 2),
      iqr = round(IQR(.data[[var_num]]), 2),
      .groups = "drop"
    )

  write_csv2(stats_grp, file.path(dir_tab_ax, paste0("biv_stats_", prefixe_nom, ".csv")))

  # Boxplot comparatif en français
  p_box <- ggplot(df_sub, aes(x = reorder(.data[[var_grp]], .data[[var_num]], FUN = median), y = .data[[var_num]], fill = .data[[var_grp]])) +
    geom_boxplot(outlier.alpha = 0.12, show.legend = FALSE) +
    coord_flip() +
    labs(
      title = paste0("Distribution de « ", var_num, " » selon « ", var_grp, " »"),
      subtitle = "Médiane (trait central), boîte interquartile (Q25–Q75) et points extrêmes",
      x = NULL,
      y = var_num
    ) +
    theme_baac_fr()

  ggsave(file.path(dir_fig_ax, paste0("biv_box_", prefixe_nom, ".png")), p_box, width = 9, height = max(4.5, 0.45 * n_distinct(df_sub[[var_grp]]) + 1.5), dpi = 150, bg = "white")

  # Tests d'homoscédasticité et de différence entre groupes
  nb_groupes <- n_distinct(df_sub[[var_grp]])
  formule <- reformulate(var_grp, response = var_num)

  if (nb_groupes == 2) {
    bart <- bartlett.test(formule, data = df_sub)
    welc <- t.test(formule, data = df_sub, var.equal = FALSE)
    wilc <- wilcox.test(formule, data = df_sub, exact = FALSE)

    res_tests <- tibble(
      variable_quanti = var_num,
      variable_groupe = var_grp,
      nb_groupes = 2L,
      test_variance = "Bartlett",
      stat_variance = round(unname(bart$statistic), 2),
      p_variance = bart$p.value,
      test_principal = "Wilcoxon-Mann-Whitney (robuste grand n)",
      stat_principal = round(unname(wilc$statistic), 2),
      p_principal = wilc$p.value,
      test_complementaire = "Welch (comparaison moyennes)",
      stat_complementaire = round(unname(welc$statistic), 2),
      p_complementaire = welc$p.value,
      ecart_medianes_max_min = round(max(stats_grp$mediane) - min(stats_grp$mediane), 2),
      ecart_moyennes_max_min = round(max(stats_grp$moyenne) - min(stats_grp$moyenne), 2)
    )
  } else if (nb_groupes >= 3) {
    bart <- bartlett.test(formule, data = df_sub)
    welc <- oneway.test(formule, data = df_sub, var.equal = FALSE)
    krus <- kruskal.test(formule, data = df_sub)

    res_tests <- tibble(
      variable_quanti = var_num,
      variable_groupe = var_grp,
      nb_groupes = nb_groupes,
      test_variance = "Bartlett",
      stat_variance = round(unname(bart$statistic), 2),
      p_variance = bart$p.value,
      test_principal = "Kruskal-Wallis (robuste grand n)",
      stat_principal = round(unname(krus$statistic), 2),
      p_principal = krus$p.value,
      test_complementaire = "ANOVA de Welch (comparaison moyennes)",
      stat_complementaire = round(unname(welc$statistic), 2),
      p_complementaire = welc$p.value,
      ecart_medianes_max_min = round(max(stats_grp$mediane) - min(stats_grp$mediane), 2),
      ecart_moyennes_max_min = round(max(stats_grp$moyenne) - min(stats_grp$moyenne), 2)
    )
  } else {
    res_tests <- tibble()
  }

  res_tests
}

# Graphique bivarié barres empilées à 100 % (variable explicative vs gravité)
tracer_bar_100_grav <- function(data, var_x, titre, fichier_sortie) {
  df_p <- data |>
    mutate(x = as.character(.data[[var_x]])) |>
    count(x, grav, name = "n") |>
    group_by(x) |>
    mutate(pct = n / sum(n) * 100) |>
    ungroup()

  p <- ggplot(df_p, aes(x = x, y = pct, fill = grav)) +
    geom_col(position = "fill", width = 0.72) +
    scale_y_continuous(labels = function(y) paste0(round(y * 100), " %")) +
    scale_fill_manual(
      values = c(
        "Indemne" = "#93C5FD",
        "Blessé léger" = "#3B82F6",
        "Blessé hospitalisé" = "#F59E0B",
        "Tué" = "#DC2626"
      )
    ) +
    labs(title = titre, x = NULL, y = "Part des usagers (%)", fill = "Gravité") +
    theme_baac_fr() +
    theme(axis.text.x = element_text(angle = 25, hjust = 1))

  ggsave(fichier_sortie, p, width = 9.5, height = 5.5, dpi = 150, bg = "white")
}

# ==============================================================================
# 3. ANALYSE UNIVARIÉE GLOBALE (Cible gravité et âge)
# ==============================================================================
message("--- Analyse univariée globale ---")

tab_quanti_global <- resume_quanti_univarie(df, c("age", "occutc"))
write_csv2(tab_quanti_global, file.path(dir_tab, "00_global", "univ_quantitatives.csv"))

tab_quali_global <- resume_quali_univarie(df, c("grav", "grave_bin", "catu", "agg", "catr", "vma", "presence_secu_lbl", "lum", "atm"))
write_csv2(tab_quali_global, file.path(dir_tab, "00_global", "univ_qualitatives.csv"))

tracer_hist_quanti(df, "age", "Distribution de l'âge des usagers accidentés (2024)", "Âge (années)", file.path(dir_fig, "00_global", "univ_hist_age.png"), binwidth = 2)
tracer_bar_univarie(df, "grav", "Répartition des usagers selon la gravité (2024)", "Base usagers nettoyée (n = 125 187)", file.path(dir_fig, "00_global", "univ_bar_grav.png"))

# ==============================================================================
# 4. AXE 1 : INÉGALITÉS TERRITORIALES ET TYPOLOGIE DES INFRASTRUCTURES
# ==============================================================================
message("--- Axe 1 : Territoires et Infrastructures ---")
ax1_fig <- file.path(dir_fig, "axe1_territoires_infra")
ax1_tab <- file.path(dir_tab, "axe1_territoires_infra")

vars_axe1 <- c("agg", "catr", "vma", "nbv", "circ", "prof", "plan", "surf", "infra", "situ")
write_csv2(resume_quali_univarie(df, vars_axe1), file.path(ax1_tab, "univ_infra.csv"))

for (v in c("agg", "catr", "vma", "nbv")) {
  tracer_bar_univarie(df, v, paste0("Répartition selon « ", v, " »"), "Axe 1 — Infrastructures et contexte routier", file.path(ax1_fig, paste0("univ_", v, ".png")))
  tracer_bar_100_grav(df, v, paste0("Gravité des usagers selon « ", v, " »"), file.path(ax1_fig, paste0("biv_grav_", v, ".png")))
}

# Tests bivariés Axe 1 : gravité vs infrastructures + liens entre variables d'infrastructure
paires_axe1 <- c(
  lapply(vars_axe1, function(v) c(v, "grav")),
  lapply(vars_axe1, function(v) c(v, "grave_bin")),
  list(
    c("agg", "catr"), c("agg", "vma"), c("agg", "nbv"),
    c("catr", "vma"), c("catr", "nbv"), c("vma", "nbv"),
    c("circ", "nbv"), c("plan", "situ")
  )
)

tests_axe1 <- executer_tests_quali(df, paires_axe1)
write_csv2(tests_axe1, file.path(ax1_tab, "tests_bivaries_axe1.csv"))

# Synthèse descriptive par département (pour lecture territoriale)
synth_dep <- df |>
  group_by(dep) |>
  summarise(
    nb_usagers = n(),
    nb_accidents = n_distinct(num_acc),
    pct_grave = round(mean(grave_bin == "Grave (Tué/Hosp.)") * 100, 2),
    pct_hors_agglo = round(mean(agg == "Hors agglomération") * 100, 2),
    pct_vma_elevee = round(mean(vma %in% c("71-90 km/h", "91-110 km/h", "111-130 km/h")) * 100, 2),
    age_median = median(age, na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(desc(pct_grave))
write_csv2(synth_dep, file.path(ax1_tab, "synthese_departements.csv"))

# ==============================================================================
# 5. AXE 2 : PROFILS DE VULNÉRABILITÉ DES USAGERS ET ÉQUIPEMENTS DE SÉCURITÉ
# ==============================================================================
message("--- Axe 2 : Vulnérabilité et Sécurité ---")
ax2_fig <- file.path(dir_fig, "axe2_vulnerabilite_securite")
ax2_tab <- file.path(dir_tab, "axe2_vulnerabilite_securite")

vars_axe2 <- c("catu", "catv", "tranche_age", "sexe", "trajet", "presence_secu_lbl")
write_csv2(resume_quali_univarie(df, vars_axe2), file.path(ax2_tab, "univ_usagers_secu.csv"))

for (v in c("catu", "catv", "tranche_age", "presence_secu_lbl")) {
  tracer_bar_univarie(df, v, paste0("Répartition selon « ", v, " »"), "Axe 2 — Profils d'usagers et sécurité", file.path(ax2_fig, paste0("univ_", v, ".png")))
  tracer_bar_100_grav(df, v, paste0("Gravité des usagers selon « ", v, " »"), file.path(ax2_fig, paste0("biv_grav_", v, ".png")))
}

# Tests Qualitatif x Qualitatif Axe 2
paires_axe2 <- c(
  lapply(vars_axe2, function(v) c(v, "grav")),
  lapply(vars_axe2, function(v) c(v, "grave_bin")),
  list(
    c("catu", "presence_secu_lbl"),
    c("catv", "presence_secu_lbl"),
    c("catu", "tranche_age"),
    c("catu", "trajet")
  )
)
write_csv2(executer_tests_quali(df, paires_axe2), file.path(ax2_tab, "tests_quali_axe2.csv"))

# Tests Quantitatif (age) x Qualitatif (grav, grave_bin, catu, presence_secu_lbl)
tests_age_axe2 <- bind_rows(
  analyser_quanti_quali(df, "age", "grav", "age_grav", ax2_fig, ax2_tab),
  analyser_quanti_quali(df, "age", "grave_bin", "age_grave_bin", ax2_fig, ax2_tab),
  analyser_quanti_quali(df, "age", "catu", "age_catu", ax2_fig, ax2_tab),
  analyser_quanti_quali(df, "age", "presence_secu_lbl", "age_secu", ax2_fig, ax2_tab)
)
write_csv2(tests_age_axe2, file.path(ax2_tab, "tests_age_axe2.csv"))

# ==============================================================================
# 6. AXE 3 : TEMPORALITÉ, CALENDRIER ET FACTEURS EXOGÈNES
# ==============================================================================
message("--- Axe 3 : Temporalité et Facteurs exogènes ---")
ax3_fig <- file.path(dir_fig, "axe3_temporalite_exogenes")
ax3_tab <- file.path(dir_tab, "axe3_temporalite_exogenes")

vars_axe3 <- c("mois_lbl", "saison", "jour_semaine", "tranche_horaire", "lum", "atm", "vacances_lbl", "ferie_lbl")
write_csv2(resume_quali_univarie(df, vars_axe3), file.path(ax3_tab, "univ_tempo_exogenes.csv"))

for (v in c("jour_semaine", "tranche_horaire", "lum", "atm", "vacances_lbl")) {
  tracer_bar_univarie(df, v, paste0("Répartition selon « ", v, " »"), "Axe 3 — Temporalité et facteurs exogènes", file.path(ax3_fig, paste0("univ_", v, ".png")))
  tracer_bar_100_grav(df, v, paste0("Gravité des usagers selon « ", v, " »"), file.path(ax3_fig, paste0("biv_grav_", v, ".png")))
}

paires_axe3 <- c(
  lapply(vars_axe3, function(v) c(v, "grav")),
  lapply(vars_axe3, function(v) c(v, "grave_bin")),
  list(
    c("lum", "tranche_horaire"),
    c("atm", "surf"),
    c("vacances_lbl", "trajet"),
    c("jour_semaine", "tranche_horaire")
  )
)
write_csv2(executer_tests_quali(df, paires_axe3), file.path(ax3_tab, "tests_bivaries_axe3.csv"))

# ==============================================================================
# Complément Axe 3 : Série journalière (vacances + jours fériés) & Heure (0-23h)
# ==============================================================================

# --- 1. Nombre d'accidents par jour avec vacances scolaires et jours fériés ---
accidents_par_jour <- df |>
  group_by(date) |>
  summarise(
    nb_accidents = n_distinct(num_acc),
    nb_usagers   = n(),
    est_ferie    = first(jours_feries) == 1,
    est_vacances = first(vacances_scolaires) == 1,
    .groups = "drop"
  ) |>
  arrange(date)

write_csv2(accidents_par_jour, file.path(ax3_tab, "accidents_par_jour_2024.csv"))

# Construction des intervalles continus de vacances scolaires pour les bandes de fond
periodes_vacances <- accidents_par_jour |>
  mutate(groupe_vac = cumsum(est_vacances != lag(est_vacances, default = FALSE))) |>
  filter(est_vacances) |>
  group_by(groupe_vac) |>
  summarise(
    debut = min(date) - 0.5,
    fin   = max(date) + 0.5,
    .groups = "drop"
  )

jours_feries_pts <- accidents_par_jour |> filter(est_ferie)

p_jour <- ggplot(accidents_par_jour, aes(x = date, y = nb_accidents)) +
  # Bandes de fond pour les vacances scolaires
  geom_rect(
    data = periodes_vacances,
    aes(xmin = debut, xmax = fin, ymin = -Inf, ymax = Inf, fill = "Vacances scolaires"),
    inherit.aes = FALSE,
    alpha = 0.25
  ) +
  # Courbe journalière du nombre d'accidents
  geom_line(aes(color = "Accidents / jour"), linewidth = 0.55) +
  # Points spécifiques pour les 11 jours fériés
  geom_point(
    data = jours_feries_pts,
    aes(x = date, y = nb_accidents, shape = "Jour férié"),
    color = "#DC2626",
    size = 2.6
  ) +
  scale_fill_manual(name = NULL, values = c("Vacances scolaires" = "#93C5FD")) +
  scale_color_manual(name = NULL, values = c("Accidents / jour" = "#1E293B")) +
  scale_shape_manual(name = NULL, values = c("Jour férié" = 16)) +
  scale_x_date(date_breaks = "1 month", date_labels = "%b") +
  labs(
    title = "Évolution journalière du nombre d'accidents corporels en 2024",
    subtitle = "Bandes bleues : vacances scolaires | Points rouges : jours fériés légaux",
    x = "Mois (2024)",
    y = "Nombre d'accidents distincts"
  ) +
  theme_baac_fr()

ggsave(file.path(ax3_fig, "univ_accidents_par_jour_calendrier.png"), p_jour, width = 11, height = 5.2, dpi = 150, bg = "white")

# --- 2. Répartition par heure (00h à 23h) plutôt que par tranche horaire ---
df <- df |>
  mutate(
    heure_num = as.integer(str_sub(heure_exacte, 1, 2)),
    heure_lbl = factor(sprintf("%02dh", heure_num), levels = sprintf("%02dh", 0:23))
  )

# Tableau univarié par heure (usagers et accidents distincts)
tab_heure <- df |>
  group_by(heure_lbl) |>
  summarise(
    nb_accidents  = n_distinct(num_acc),
    nb_usagers    = n(),
    pct_accidents = round(n_distinct(num_acc) / n_distinct(df$num_acc) * 100, 2),
    pct_usagers   = round(n() / nrow(df) * 100, 2),
    pct_grave     = round(mean(grave_bin == "Grave (Tué/Hosp.)") * 100, 2),
    .groups = "drop"
  )
write_csv2(tab_heure, file.path(ax3_tab, "univ_biv_par_heure.csv"))

# Graphique univarié : nombre d'accidents par heure (00h à 23h)
p_heure_univ <- ggplot(tab_heure, aes(x = heure_lbl, y = nb_accidents)) +
  geom_col(fill = "#2E315E", width = 0.75) +
  geom_text(aes(label = sprintf("%.1f%%", pct_accidents)), vjust = -0.35, size = 2.7, color = "#1F2937") +
  scale_y_continuous(limits = c(0, max(tab_heure$nb_accidents) * 1.12)) +
  labs(
    title = "Répartition horaire des accidents corporels en 2024 (00h à 23h)",
    subtitle = "Nombre d'accidents distincts et part relative par heure de la journée",
    x = "Heure de l'accident",
    y = "Nombre d'accidents"
  ) +
  theme_baac_fr()

ggsave(file.path(ax3_fig, "univ_accidents_par_heure.png"), p_heure_univ, width = 10.5, height = 5, dpi = 150, bg = "white")

# Graphique bivarié : gravité des usagers par heure (00h à 23h)
tracer_bar_100_grav(
  df,
  "heure_lbl",
  "Gravité des usagers selon l'heure de l'accident (00h à 23h)",
  file.path(ax3_fig, "biv_grav_par_heure.png")
)

# Test statistique Chi-2 + V de Cramér sur l'heure exacte (24 modalités)
tests_heure <- executer_tests_quali(
  df,
  list(c("heure_lbl", "grav"), c("heure_lbl", "grave_bin"), c("lum", "heure_lbl"))
)
write_csv2(tests_heure, file.path(ax3_tab, "tests_par_heure.csv"))

message("Script 03 terminé avec succès ! Résultats dans : ", file.path(base_dir, "outputs", "03_statistiques_descriptives"))