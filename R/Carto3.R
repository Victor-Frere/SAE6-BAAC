# ==============================================================================
# Script 04e : Génération des 3 cartes améliorées sur maillage hexagonal
# (Sans tracé autoroutier — autonome et immunisé contre les conflits filter/NSE)
# ==============================================================================

library(tidyverse)
library(sf)
library(patchwork)

# --- 0. Chemins et répertoires ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"
base_dir      <- if (dir.exists(racine_projet)) racine_projet else getwd()

dir_pro      <- file.path(base_dir, "data", "processed")
dir_raw_geo  <- file.path(base_dir, "data", "geo")
dir_fig_amel <- file.path(base_dir, "outputs", "04_analyse_spatiale", "figures", "ameliorations")
dir.create(dir_raw_geo, recursive = TRUE, showWarnings = FALSE)
dir.create(dir_fig_amel, recursive = TRUE, showWarnings = FALSE)

# --- 1. Chargement des données BAAC nettoyées ---
chemin_clean <- file.path(dir_pro, "dataset_analytique_clean.csv")
stopifnot(file.exists(chemin_clean))

df_baac <- read_delim(
  chemin_clean,
  delim = ";",
  locale = locale(decimal_mark = ",", grouping_mark = "."),
  col_types = cols(
    dep = col_character(),
    com = col_character(),
    date = col_date(),
    .default = col_guess()
  ),
  show_col_types = FALSE
)

# --- 2. Chargement du fond départemental métropolitain (EPSG:2154) ---
chemin_geojson <- file.path(dir_raw_geo, "departements_france.geojson")
if (!file.exists(chemin_geojson)) {
  download.file(
    "https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/departements-version-simplifiee.geojson",
    destfile = chemin_geojson, mode = "wb", quiet = TRUE
  )
}

shp_brut <- st_read(chemin_geojson, quiet = TRUE)
col_code <- intersect(c("code", "code_insee", "DEP", "dep", "insee_dep", "code_dep"), names(shp_brut))[1]
if (is.na(col_code)) {
  stop("Colonne code département introuvable dans departements_france.geojson.")
}

codes_vec <- trimws(as.character(shp_brut[[col_code]]))
codes_vec <- ifelse(grepl("^[0-9]$", codes_vec), sprintf("%02d", as.integer(codes_vec)), codes_vec)

shp_dep <- shp_brut
shp_dep[["code_dep"]] <- codes_vec
shp_dep <- shp_dep[!is.na(shp_dep[["code_dep"]]) & nchar(shp_dep[["code_dep"]]) == 2, ]
shp_dep <- st_transform(shp_dep, 2154)

stopifnot("code_dep" %in% names(shp_dep), nrow(shp_dep) > 0)

# --- 3. Préparation des couches géolocalisées (accidents uniques & usagers) ---
df_geo <- df_baac |>
  dplyr::filter(!is.na(lat), !is.na(long)) |>
  mutate(
    est_grave      = as.integer(grav %in% c("Tué", "Blessé hospitalisé")),
    est_hors_agglo = as.integer(agg == "Hors agglomération"),
    est_nuit_se    = as.integer(lum == "Nuit sans éclairage"),
    est_vulnerable = as.integer(
      catu == "Piéton" | catv %in% c("Vélo", "< 50 cm3", "> 50 cm3 et <= 125 cm3", "> 125 cm3", "EDP")
    )
  )

acc_pts <- df_geo |>
  distinct(num_acc, .keep_all = TRUE) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep, .predicate = st_intersects)

usr_pts <- df_geo |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep, .predicate = st_intersects)

# --- 4. Fonction d'agrégation sur maillage HEXAGONAL (square = FALSE) ---
agreger_hex <- function(emprise_sf, cellsize_m) {
  emprise_union <- st_union(emprise_sf)

  grille_hex <- st_make_grid(emprise_sf, cellsize = cellsize_m, square = FALSE) |>
    st_sf() |>
    st_filter(emprise_union, .predicate = st_intersects) |>
    mutate(id_hex = row_number())

  nb_acc <- st_join(acc_pts, grille_hex, join = st_intersects) |>
    st_drop_geometry() |>
    dplyr::filter(!is.na(id_hex)) |>
    count(id_hex, name = "nb_accidents")

  stats_usr <- st_join(usr_pts, grille_hex, join = st_intersects) |>
    st_drop_geometry() |>
    dplyr::filter(!is.na(id_hex)) |>
    group_by(id_hex) |>
    summarise(
      nb_usagers      = n(),
      taux_grave      = mean(est_grave, na.rm = TRUE) * 100,
      pct_hors_agglo  = mean(est_hors_agglo, na.rm = TRUE) * 100,
      pct_nuit_se     = mean(est_nuit_se, na.rm = TRUE) * 100,
      pct_vulnerables = mean(est_vulnerable, na.rm = TRUE) * 100,
      .groups = "drop"
    )

  res <- grille_hex |>
    inner_join(nb_acc, by = "id_hex") |>
    left_join(stats_usr, by = "id_hex") |>
    mutate(nb_usagers = replace_na(nb_usagers, 0L))

  return(res)
}

theme_hex_propre <- function(base_size = 11) {
  theme_void(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 1.5, color = "#0F172A", margin = margin(b = 3)),
      plot.subtitle = element_text(size = base_size - 1.5, color = "#475569", margin = margin(b = 8)),
      legend.position = "right",
      plot.margin = margin(10, 10, 10, 10)
    )
}

# Grille nationale en hexagones de 6 km
message("Calcul du maillage hexagonal national (6 km)...")
hex_nat_6km <- agreger_hex(shp_dep, cellsize_m = 6000)

# ==============================================================================
# CARTE 1 : amel_01_typologie_points_noirs_2.png (Volume x Gravité, 6 km)
# ==============================================================================
g1_hex <- hex_nat_6km[hex_nat_6km$nb_usagers >= 15, ]

med_vol  <- median(g1_hex$nb_accidents, na.rm = TRUE)
med_grav <- median(g1_hex$taux_grave, na.rm = TRUE)

g1_hex$profil_risque <- factor(
  case_when(
    g1_hex$nb_accidents >= med_vol & g1_hex$taux_grave >= med_grav ~ "1. Point noir (Volume élevé + Gravité élevée)",
    g1_hex$nb_accidents >= med_vol & g1_hex$taux_grave <  med_grav ~ "2. Flux urbain (Volume élevé + Gravité faible)",
    g1_hex$nb_accidents <  med_vol & g1_hex$taux_grave >= med_grav ~ "3. Axe létal (Volume faible + Gravité élevée)",
    TRUE                                                           ~ "4. Risque modéré (Volume faible + Gravité faible)"
  ),
  levels = c(
    "1. Point noir (Volume élevé + Gravité élevée)",
    "2. Flux urbain (Volume élevé + Gravité faible)",
    "3. Axe létal (Volume faible + Gravité élevée)",
    "4. Risque modéré (Volume faible + Gravité faible)"
  )
)

p_amel_01_2 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = g1_hex, aes(fill = profil_risque), color = NA, alpha = 0.92) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.30) +
  scale_fill_manual(
    name = "Typologie spatiale",
    values = c(
      "1. Point noir (Volume élevé + Gravité élevée)"    = "#DC2626",
      "2. Flux urbain (Volume élevé + Gravité faible)"   = "#2563EB",
      "3. Axe létal (Volume faible + Gravité élevée)"    = "#F59E0B",
      "4. Risque modéré (Volume faible + Gravité faible)" = "#E2E8F0"
    )
  ) +
  labs(
    title = "Amélioration 1 — Croisement Volume × Gravité : identification des « points noirs »",
    subtitle = "Découpage selon les médianes nationales (mailles hexagonales de 6 km avec ≥ 15 usagers)"
  ) +
  theme_hex_propre(11)

ggsave(
  filename = file.path(dir_fig_amel, "amel_01_typologie_points_noirs_2.png"),
  plot     = p_amel_01_2,
  width    = 11.5,
  height   = 8.5,
  dpi      = 220,
  bg       = "white"
)
message("OK -> amel_01_typologie_points_noirs_2.png")

# ==============================================================================
# CARTE 2 : amel_04_facteurs_thematiques_3panneaux_2.png (3 facteurs, 6 km)
# ==============================================================================
g4_hex <- hex_nat_6km[hex_nat_6km$nb_usagers >= 15, ]

p_f1 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.20) +
  geom_sf(data = g4_hex, aes(fill = pct_hors_agglo), color = NA, alpha = 0.92) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.28) +
  scale_fill_viridis_c(
    option = "cividis", direction = -1, limits = c(0, 100),
    name = "% Hors agglo", labels = function(x) paste0(round(x), " %")
  ) +
  labs(
    title = "A. Hors agglomération (%)",
    subtitle = "Exposition rurale / réseau rapide"
  ) +
  theme_hex_propre(10)

p_f2 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.20) +
  geom_sf(data = g4_hex, aes(fill = pct_nuit_se), color = NA, alpha = 0.92) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.28) +
  scale_fill_viridis_c(
    option = "mako", direction = -1, limits = c(0, 100),
    name = "% Nuit s/ écl.", labels = function(x) paste0(round(x), " %")
  ) +
  labs(
    title = "B. Nuit sans éclairage (%)",
    subtitle = "Défaut de visibilité nocturne"
  ) +
  theme_hex_propre(10)

p_f3 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.20) +
  geom_sf(data = g4_hex, aes(fill = pct_vulnerables), color = NA, alpha = 0.92) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.28) +
  scale_fill_viridis_c(
    option = "plasma", direction = -1,
    name = "% Vulnérables", labels = function(x) paste0(round(x), " %")
  ) +
  labs(
    title = "C. Usagers vulnérables (%)",
    subtitle = "Piétons, 2RM, vélos et EDP"
  ) +
  theme_hex_propre(10)

p_amel_04_2 <- (p_f1 | p_f2 | p_f3) +
  plot_annotation(
    title = "Amélioration 4 — Géographie des trois facteurs structurels de risque (2024)",
    subtitle = "Mailles hexagonales de 6 km avec ≥ 15 usagers impliqués",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, color = "#0F172A"),
      plot.subtitle = element_text(size = 10.5, color = "#475569")
    )
  )

ggsave(
  filename = file.path(dir_fig_amel, "amel_04_facteurs_thematiques_3panneaux_2.png"),
  plot     = p_amel_04_2,
  width    = 18.5,
  height   = 7.2,
  dpi      = 220,
  bg       = "white"
)
message("OK -> amel_04_facteurs_thematiques_3panneaux_2.png")

# ==============================================================================
# CARTE 3 : amel_05_zoom_regional_3km_2.png (Zoom Hauts-de-France, 3 km)
# ==============================================================================
deps_zoom       <- c("02", "59", "60", "62", "80")
nom_region_zoom <- "Hauts-de-France"

shp_zoom <- shp_dep[shp_dep[["code_dep"]] %in% deps_zoom, ]

message("Calcul du maillage hexagonal régional (3 km)...")
hex_zoom_all <- agreger_hex(shp_zoom, cellsize_m = 3000)
hex_zoom_3km <- hex_zoom_all[hex_zoom_all$nb_usagers >= 5, ]

villes_rep <- tibble(
  ville = c("Lille", "Amiens", "Arras", "Dunkerque", "Calais", "Valenciennes", "Beauvais", "Saint-Quentin"),
  lon   = c(3.0573, 2.2957, 2.7775, 2.3768, 1.8587, 3.5233, 2.0833, 3.2876),
  lat   = c(50.6292, 49.8941, 50.2910, 51.0344, 50.9513, 50.3591, 49.4295, 49.8489)
) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(2154) |>
  st_filter(shp_zoom, .predicate = st_intersects)

p_z1_hex <- ggplot() +
  geom_sf(data = shp_zoom, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.35) +
  geom_sf(data = hex_zoom_3km, aes(fill = nb_accidents), color = NA, alpha = 0.92) +
  geom_sf(data = shp_zoom, fill = NA, color = "#475569", linewidth = 0.45) +
  geom_sf(data = villes_rep, shape = 21, fill = "white", color = "#0F172A", size = 2.4, stroke = 0.8) +
  geom_sf_text(data = villes_rep, aes(label = ville), nudge_y = 4500, size = 3.2, fontface = "bold", color = "#0F172A") +
  scale_fill_viridis_c(
    option = "magma", direction = -1, trans = "log10",
    name = "Accidents\n(log10)", labels = function(x) format(round(x), big.mark = " ")
  ) +
  labs(
    title = "A. Volume d'accidents (hexagones de 3 km)",
    subtitle = "Concentration métropolitaine et axes routiers"
  ) +
  theme_hex_propre(11)

p_z2_hex <- ggplot() +
  geom_sf(data = shp_zoom, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.35) +
  geom_sf(data = hex_zoom_3km, aes(fill = taux_grave), color = NA, alpha = 0.92) +
  geom_sf(data = shp_zoom, fill = NA, color = "#475569", linewidth = 0.45) +
  geom_sf(data = villes_rep, shape = 21, fill = "white", color = "#0F172A", size = 2.4, stroke = 0.8) +
  geom_sf_text(data = villes_rep, aes(label = ville), nudge_y = 4500, size = 3.2, fontface = "bold", color = "#0F172A") +
  scale_fill_viridis_c(
    option = "magma", direction = -1,
    name = "Taux grave (%)", labels = function(x) paste0(round(x), " %")
  ) +
  labs(
    title = "B. Taux d'usagers graves (%)",
    subtitle = "Sévérité accrue sur les axes périurbains et ruraux"
  ) +
  theme_hex_propre(11)

p_amel_05_2 <- (p_z1_hex | p_z2_hex) +
  plot_annotation(
    title = paste0("Amélioration 5 — Zoom régional haute résolution (3 km) : ", nom_region_zoom),
    subtitle = "Mailles hexagonales de 3 km avec au moins 5 usagers impliqués et repères urbains",
    theme = theme(
      plot.title = element_text(face = "bold", size = 14, color = "#0F172A"),
      plot.subtitle = element_text(size = 10.5, color = "#475569")
    )
  )

ggsave(
  filename = file.path(dir_fig_amel, "amel_05_zoom_regional_3km_2.png"),
  plot     = p_amel_05_2,
  width    = 16,
  height   = 8,
  dpi      = 220,
  bg       = "white"
)
message("OK -> amel_05_zoom_regional_3km_2.png")

message("Terminé ! Les 3 cartes sont enregistrées dans : ", dir_fig_amel)