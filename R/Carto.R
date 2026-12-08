# ==============================================================================
# Cartographie côte à côte : Volume d'accidents & Taux de gravité (lat, long)
# Avec filtre sur le nombre minimal d'usagers par maille
# ==============================================================================

library(tidyverse)
library(sf)
library(patchwork)

# --- 0. Paramètres et chemins ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"
base_dir      <- if (dir.exists(racine_projet)) racine_projet else getwd()

dir_pro      <- file.path(base_dir, "data", "processed")
dir_fig_spat <- file.path(base_dir, "outputs", "04_analyse_spatiale", "figures")
dir.create(dir_fig_spat, recursive = TRUE, showWarnings = FALSE)

# Paramètres réglables de la grille et du filtre
taille_maille_m <- 10000 # 10 km x 10 km en projection Lambert-93 (EPSG:2154)
seuil_usagers   <- 10    # Nombre minimal d'usagers dans la maille pour fiabiliser le taux

# Chargement de la base analytique nettoyée si 'df' n'est pas déjà en mémoire
if (!exists("df")) {
  chemin_clean <- file.path(dir_pro, "dataset_analytique_clean.csv")
  stopifnot(file.exists(chemin_clean))
  df <- read_csv2(
    chemin_clean,
    col_types = cols(dep = col_character(), com = col_character(), date = col_date(), .default = col_guess()),
    show_col_types = FALSE
  )
}

# Chargement du fond de carte départemental 'shp_dep' (EPSG:2154) si absent
if (!exists("shp_dep")) {
  stop("L'objet spatial 'shp_dep' doit être chargé (ex. via le script 04b).")
}
shp_dep <- st_transform(shp_dep, 2154)

# --- 1. Préparation des points géolocalisés (accidents uniques vs usagers) ---
acc_unique_geo <- df |>
  filter(!is.na(lat), !is.na(long)) |>
  distinct(num_acc, .keep_all = TRUE) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep)

usr_geo <- df |>
  filter(!is.na(lat), !is.na(long)) |>
  mutate(est_grave = as.integer(grav %in% c("Tué", "Blessé hospitalisé"))) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep)

# --- 2. Construction de la grille et agrégation par maille ---
grille <- st_make_grid(shp_dep, cellsize = taille_maille_m, square = TRUE) |>
  st_sf() |>
  st_intersection(st_union(shp_dep)) |>
  mutate(id_maille = row_number())

nb_acc_maille <- st_join(acc_unique_geo, grille, join = st_intersects) |>
  st_drop_geometry() |>
  filter(!is.na(id_maille)) |>
  count(id_maille, name = "nb_accidents")

stats_usr_maille <- st_join(usr_geo, grille, join = st_intersects) |>
  st_drop_geometry() |>
  filter(!is.na(id_maille)) |>
  group_by(id_maille) |>
  summarise(
    nb_usagers = n(),
    nb_graves  = sum(est_grave, na.rm = TRUE),
    taux_grave = mean(est_grave, na.rm = TRUE) * 100,
    .groups = "drop"
  )

# Table complète des mailles avec au moins 1 accident
grille_toutes <- grille |>
  inner_join(nb_acc_maille, by = "id_maille") |>
  left_join(stats_usr_maille, by = "id_maille") |>
  mutate(
    nb_usagers = replace_na(nb_usagers, 0L),
    taux_grave = replace_na(taux_grave, 0)
  )

# Sous-ensemble filtré selon le nombre minimal d'usagers
grille_filtree <- grille_toutes |>
  filter(nb_usagers >= seuil_usagers)

message(
  "Mailles actives : ", nrow(grille_toutes),
  " | Mailles retenues (nb_usagers >= ", seuil_usagers, ") : ", nrow(grille_filtree)
)

# --- 3. Construction des deux cartes ---
theme_carte_cote <- function() {
  theme_minimal(base_size = 10.5) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(face = "bold", size = 12, color = "#111827"),
      plot.subtitle = element_text(size = 9.5, color = "#4B5563"),
      legend.position = "right",
      plot.margin = margin(6, 8, 6, 8)
    )
}

# Carte gauche : Nombre d'accidents distincts (filtrée sur nb_usagers >= seuil_usagers)
p_gauche <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = grille_filtree, aes(fill = nb_accidents), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    trans = "log10",
    name = "Accidents\n(log10)",
    labels = function(x) format(round(x), big.mark = " ")
  ) +
  labs(
    title = "A. Nombre d'accidents distincts",
    subtitle = paste0("Mailles de ", taille_maille_m / 1000, " km (≥ ", seuil_usagers, " usagers)")
  ) +
  theme_carte_cote()

# Carte droite : Taux de gravité (%) (filtrée sur nb_usagers >= seuil_usagers)
p_droite <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = grille_filtree, aes(fill = taux_grave), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    name = "Taux grave (%)",
    labels = function(x) paste0(round(x), " %")
  ) +
  labs(
    title = "B. Taux d'usagers graves (%)",
    subtitle = paste0("Tués ou hospitalisés (≥ ", seuil_usagers, " usagers / maille)")
  ) +
  theme_carte_cote()

# --- 4. Affichage et sauvegarde côte à côte ---
cartes_cote_a_cote <- (p_gauche | p_droite) +
  plot_annotation(
    title = "Répartition spatiale des accidents corporels et de leur gravité en 2024",
    subtitle = paste0(
      "Localisation (lat, long) — Filtre appliqué : au moins ", seuil_usagers, " usagers par maille"
    ),
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, color = "#111827"),
      plot.subtitle = element_text(size = 10.5, color = "#374151")
    )
  )

print(cartes_cote_a_cote)

ggsave(
  filename = file.path(dir_fig_spat, paste0("cartes_cote_a_cote_acc_grav_min", seuil_usagers, "usr.png")),
  plot = cartes_cote_a_cote,
  width = 16,
  height = 7.5,
  dpi = 150,
  bg = "white"
)