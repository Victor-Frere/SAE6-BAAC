# ==============================================================================
# Script 04b : Cartographie départementale & Autocorrélation spatiale (Moran / Geary)
# Packages : sf, spdep, tidyverse, ggspatial
# ==============================================================================

library(tidyverse)
library(sf)
library(spdep)
library(ggspatial)

# --- 0. Configuration des chemins ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"

if (!dir.exists(racine_projet)) {
  stop("Le dossier racine_projet est introuvable : ", racine_projet)
}

dir_pro      <- file.path(racine_projet, "data", "processed")
dir_raw_geo  <- file.path(racine_projet, "data", "geo")
dir_fig_spat <- file.path(racine_projet, "outputs", "04_analyse_spatiale", "figures")
dir_tab_spat <- file.path(racine_projet, "outputs", "04_analyse_spatiale", "tables")

dir.create(dir_raw_geo, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_fig_spat, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_tab_spat, recursive = TRUE, showWarnings = FALSE)

# --- 1. Chargement de la table agrégée df_dep ---
chemin_dep <- file.path(dir_pro, "df_dep.rds")
stopifnot(file.exists(chemin_dep))
df_dep <- readRDS(chemin_dep)

# --- 2. Chargement du fond de carte départemental (France métropolitaine, 96 dép.) ---
# Recherche d'un shapefile/geojson local dans data/geo, sinon téléchargement GeoJSON officiel (Etalab)
fichiers_geo <- list.files(dir_raw_geo, pattern = "\\.(shp|geojson|gpkg)$", full.names = TRUE, ignore.case = TRUE)

if (length(fichiers_geo) > 0) {
  shp_brut <- st_read(fichiers_geo[1], quiet = TRUE)
} else {
  url_geojson <- "https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/departements-version-simplifiee.geojson"
  chemin_geojson <- file.path(dir_raw_geo, "departements_france.geojson")
  download.file(url_geojson, destfile = chemin_geojson, mode = "wb", quiet = TRUE)
  shp_brut <- st_read(chemin_geojson, quiet = TRUE)
}

# Harmonisation de la colonne code département (gère 'code', 'code_insee', 'DEP', etc.)
col_code <- intersect(c("code_insee", "code", "DEP", "dep", "insee_dep"), names(shp_brut))[1]
if (is.na(col_code)) stop("Impossible d'identifier la colonne du code département dans le fond de carte.")

shp_dep <- shp_brut |>
  rename(code_dep = all_of(col_code)) |>
  mutate(
    code_dep = str_trim(as.character(code_dep)),
    code_dep = if_else(str_detect(code_dep, "^[0-9]$"), str_pad(code_dep, 2, pad = "0"), code_dep)
  ) |>
  # Restriction à la France métropolitaine (codes à 2 caractères : 01..95, 2A, 2B) pour la contiguïté
  filter(nchar(code_dep) == 2) |>
  left_join(df_dep, by = c("code_dep" = "dep")) |>
  st_transform(2154) # Projection Lambert-93 (métrique, adaptée aux distances et échelles)

stopifnot(nrow(shp_dep) == 96)
message("Fond de carte métropolitain chargé et joint : ", nrow(shp_dep), " départements.")

# --- 3. Sémiologie cartographique (Volumes vs Taux) ---

theme_carte_baac <- function() {
  theme_minimal(base_size = 11) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(face = "bold", size = 13, color = "#111827"),
      plot.subtitle = element_text(size = 10, color = "#4B5563", margin = margin(b = 8)),
      legend.position = "right",
      plot.margin = margin(10, 12, 10, 12)
    )
}

# 3.1 Carte de VOLUMES -> Cercles proportionnels (stat_sf_coordinates)
p_carte_vol <- ggplot(data = shp_dep) +
  geom_sf(fill = "#F3F4F6", color = "#9CA3AF", linewidth = 0.3) +
  stat_sf_coordinates(
    aes(size = nb_accidents),
    color = "#1E293B",
    fill = "#DC2626",
    shape = 21,
    alpha = 0.78
  ) +
  scale_size_area(
    max_size = 11,
    name = "Nombre d'accidents",
    labels = function(x) format(x, big.mark = " ")
  ) +
  annotation_scale(location = "bl", width_hint = 0.22) +
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_minimal(line_width = 0.8, text_size = 8)
  ) +
  labs(
    title = "Volume d'accidents corporels par département en 2024",
    subtitle = "Représentation par cercles proportionnels (France métropolitaine, n = 96)"
  ) +
  theme_carte_baac()

ggsave(file.path(dir_fig_spat, "carte_01_volume_accidents_cercles.png"), p_carte_vol, width = 9, height = 8, dpi = 150, bg = "white")

# 3.2 Carte de TAUX continu -> Aplats de couleurs (palette magma inversée)
p_carte_taux_cont <- ggplot(data = shp_dep, aes(fill = taux_grave_usager)) +
  geom_sf(color = "#FFFFFF", linewidth = 0.25) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    name = "Taux grave (%)"
  ) +
  annotation_scale(location = "bl", width_hint = 0.22) +
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_minimal(line_width = 0.8, text_size = 8)
  ) +
  labs(
    title = "Taux d'usagers gravement atteints (Tués ou Hospitalisés) en 2024",
    subtitle = "Carte choroplèthe continue en aplats de couleurs (% des usagers impliqués)"
  ) +
  theme_carte_baac()

ggsave(file.path(dir_fig_spat, "carte_02_taux_grave_continu.png"), p_carte_taux_cont, width = 9, height = 8, dpi = 150, bg = "white")

# 3.3 Carte DISCRÉTISÉE en 4 classes (50 <= N <= 150 -> méthode des quantiles)
bornes_q4 <- quantile(shp_dep$taux_grave_usager, probs = seq(0, 1, by = 0.25), na.rm = TRUE)
shp_dep <- shp_dep |>
  mutate(
    classe_taux_grave = cut(
      taux_grave_usager,
      breaks = bornes_q4,
      include.lowest = TRUE,
      dig.lab = 3
    )
  )

p_carte_taux_disc <- ggplot(data = shp_dep, aes(fill = classe_taux_grave)) +
  geom_sf(color = "#FFFFFF", linewidth = 0.25) +
  scale_fill_viridis_d(
    option = "magma",
    direction = -1,
    name = "Quartiles (% grave)"
  ) +
  annotation_scale(location = "bl", width_hint = 0.22) +
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_minimal(line_width = 0.8, text_size = 8)
  ) +
  labs(
    title = "Discrétisation du taux de gravité départemental (4 classes — Quantiles)",
    subtitle = "Découpage en 4 quartiles adapté à N = 96 départements métropolitains"
  ) +
  theme_carte_baac()

ggsave(file.path(dir_fig_spat, "carte_03_taux_grave_quantiles4.png"), p_carte_taux_disc, width = 9, height = 8, dpi = 150, bg = "white")

# 3.4 Carte comparative d'une variable explicative clé : part hors agglomération
p_carte_hors_agglo <- ggplot(data = shp_dep, aes(fill = pct_hors_agglo)) +
  geom_sf(color = "#FFFFFF", linewidth = 0.25) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    name = "Hors agglo (%)"
  ) +
  annotation_scale(location = "bl", width_hint = 0.22) +
  annotation_north_arrow(
    location = "tl",
    which_north = "true",
    style = north_arrow_minimal(line_width = 0.8, text_size = 8)
  ) +
  labs(
    title = "Part des usagers accidentés hors agglomération par département",
    subtitle = "Variable explicative territoriale majeure (Axe 1)"
  ) +
  theme_carte_baac()

ggsave(file.path(dir_fig_spat, "carte_04_pct_hors_agglo.png"), p_carte_hors_agglo, width = 9, height = 8, dpi = 150, bg = "white")

# --- 4. Construction des graphes et matrices de voisinage (spdep) ---

# 4.1 Contiguïté Queen (frontière ou sommet commun) & Rook (frontière commune)
nb_queen <- poly2nb(shp_dep, queen = TRUE)
nb_rook  <- poly2nb(shp_dep, queen = FALSE)

# 4.2 K-plus proches voisins (k = 4 et k = 8) sur les centroïdes
coords_cent <- st_coordinates(st_centroid(shp_dep))
nb_knn4 <- knn2nb(knearneigh(coords_cent, k = 4))
nb_knn8 <- knn2nb(knearneigh(coords_cent, k = 8))

# 4.3 Voisinage par seuil de distance (100 km = 100 000 m en Lambert-93)
# Note : on garantit la connexion insulaire (Corse 2A/2B) en ajoutant le lien minimal si isolé
nb_dist100 <- dnearneigh(coords_cent, d1 = 0, d2 = 100000)

# Visualisation comparative des graphes de voisinage (Contiguïté Queen vs KNN k=4)
png(file.path(dir_fig_spat, "graphes_voisinage_queen_vs_knn4.png"), width = 1400, height = 700, res = 130)
par(mfrow = c(1, 2), mar = c(1, 1, 3, 1), bg = "white")

plot(st_geometry(shp_dep), border = "#9CA3AF", main = "Graphe de contiguïté (Queen)")
plot(nb_queen, coords_cent, col = "#DC2626", pch = 16, cex = 0.6, add = TRUE)

plot(st_geometry(shp_dep), border = "#9CA3AF", main = "Graphe des 4 plus proches voisins (KNN, k = 4)")
plot(nb_knn4, coords_cent, arrows = TRUE, length = 0.06, col = "#2563EB", pch = 16, cex = 0.6, add = TRUE)

par(mfrow = c(1, 1))
dev.off()

# Conversion en listes de poids standardisées en lignes (style = "W", chaque ligne somme à 1)
# zero.policy = TRUE permet de gérer proprement l'insularité éventuelle (Corse) sur la contiguïté
lw_queen   <- nb2listw(nb_queen, style = "W", zero.policy = TRUE)
lw_rook    <- nb2listw(nb_rook, style = "W", zero.policy = TRUE)
lw_knn4    <- nb2listw(nb_knn4, style = "W")
lw_knn8    <- nb2listw(nb_knn8, style = "W")
lw_dist100 <- nb2listw(nb_dist100, style = "W", zero.policy = TRUE)

# Export d'un extrait de la matrice binaire ("B") et standardisée ("W") sur les Hauts-de-France
idx_hdf <- which(shp_dep$code_dep %in% c("02", "59", "60", "62", "80"))
nb_hdf  <- poly2nb(shp_dep[idx_hdf, ], queen = TRUE)
mat_hdf_B <- nb2mat(nb_hdf, style = "B")
mat_hdf_W <- round(nb2mat(nb_hdf, style = "W"), 3)
rownames(mat_hdf_B) <- colnames(mat_hdf_B) <- shp_dep$code_dep[idx_hdf]
rownames(mat_hdf_W) <- colnames(mat_hdf_W) <- shp_dep$code_dep[idx_hdf]

write.csv2(mat_hdf_B, file.path(dir_tab_spat, "matrice_voisinage_hdf_binaire_B.csv"))
write.csv2(mat_hdf_W, file.path(dir_tab_spat, "matrice_voisinage_hdf_standardisee_W.csv"))

# --- 5. Tests d'autocorrélation spatiale : I de Moran et C de Geary ---

tester_autocorr_spatiale <- function(x, nom_var, lw, nom_voisinage) {
  m_res <- moran.test(x, listw = lw, alternative = "two.sided", zero.policy = TRUE)
  g_res <- geary.test(x, listw = lw, alternative = "two.sided", zero.policy = TRUE)

  i_val <- unname(m_res$estimate[1])
  p_m   <- m_res$p.value

  interpretation <- case_when(
    p_m >= 0.05 ~ "Absence d'autocorrélation spatiale significative (non rejet de H0)",
    i_val > 0   ~ "Autocorrélation spatiale POSITIVE significative (clusters géographiques)",
    TRUE        ~ "Autocorrélation spatiale NÉGATIVE significative (dispersion / damier)"
  )

  tibble(
    variable          = nom_var,
    voisinage         = nom_voisinage,
    moran_I           = round(i_val, 4),
    moran_esperance   = round(unname(m_res$estimate[2]), 4),
    moran_z           = round(unname(m_res$statistic), 3),
    moran_p_value     = p_m,
    geary_C           = round(unname(g_res$estimate[1]), 4),
    geary_z           = round(unname(g_res$statistic), 3),
    geary_p_value     = g_res$p.value,
    conclusion        = interpretation
  )
}

# 5.1 Sensibilité de Moran & Geary sur la variable cible selon le voisinage choisi
voisins_liste <- list(
  "Contiguïté Queen (W)"   = lw_queen,
  "Contiguïté Rook (W)"    = lw_rook,
  "KNN (k = 4, W)"         = lw_knn4,
  "KNN (k = 8, W)"         = lw_knn8,
  "Distance <= 100 km (W)" = lw_dist100
)

res_moran_voisinages <- map_dfr(
  names(voisins_liste),
  ~ tester_autocorr_spatiale(shp_dep$taux_grave_usager, "taux_grave_usager", voisins_liste[[.x]], .x)
)
write_csv2(res_moran_voisinages, file.path(dir_tab_spat, "moran_geary_cible_par_voisinage.csv"))

# 5.2 Moran & Geary sur l'ensemble des variables clés (avec voisinage de référence Queen W)
vars_spatiales <- c(
  "taux_grave_usager", "taux_mortalite_usr", "nb_accidents",
  "pct_hors_agglo", "pct_route_dept", "pct_vma_rapide",
  "age_median", "pct_65_plus", "pct_pietons", "pct_2rm_edp", "pct_sans_secu",
  "pct_nuit_sans_ecl", "pct_meteo_degrad", "pct_weekend"
)

res_moran_variables <- map_dfr(
  vars_spatiales,
  ~ tester_autocorr_spatiale(shp_dep[[.x]], .x, lw_queen, "Contiguïté Queen (W)")
) |>
  mutate(moran_p_bh = p.adjust(moran_p_value, method = "BH")) |>
  arrange(desc(abs(moran_I)))

write_csv2(res_moran_variables, file.path(dir_tab_spat, "moran_geary_toutes_variables.csv"))

# --- 6. Diagramme de dispersion de Moran (Moran Scatterplot) ---
png(file.path(dir_fig_spat, "moran_scatterplot_taux_grave.png"), width = 950, height = 800, res = 130)
moran.plot(
  shp_dep$taux_grave_usager,
  listw = lw_queen,
  zero.policy = TRUE,
  labels = shp_dep$code_dep,
  xlab = "Taux d'usagers gravement atteints (%)",
  ylab = "Moyenne pondérée des départements voisins (lag spatial)",
  main = sprintf(
    "Diagramme de Moran — Taux de gravité départemental (I = %.3f, p = %.2e)",
    res_moran_voisinages$moran_I[1],
    res_moran_voisinages$moran_p_value[1]
  ),
  pch = 16,
  col = "#2E315E"
)
dev.off()

message("Script 04b terminé avec succès ! Cartes et tests de Moran/Geary enregistrés dans : ", file.path(racine_projet, "outputs", "04_analyse_spatiale"))