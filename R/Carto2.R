# ==============================================================================
# Script 04c : Cartographie spatiale avancée (5 améliorations sur lat/long)
# ==============================================================================

library(tidyverse)
library(sf)
library(patchwork)

# --- 0. Configuration des chemins et paramètres ---
racine_projet <- "//ad.univ-lille.fr/Etudiants/Homedir-etu/441296/Documents/BUT3/SAE 6 Final repository/SAE6-BAAC"
base_dir      <- if (dir.exists(racine_projet)) racine_projet else getwd()

dir_pro      <- file.path(base_dir, "data", "processed")
dir_raw_geo  <- file.path(base_dir, "data", "geo")
dir_fig_amel <- file.path(base_dir, "outputs", "04_analyse_spatiale", "figures", "ameliorations")
dir.create(dir_fig_amel, recursive = TRUE, showWarnings = FALSE)

# Chargement de la base analytique nettoyée si absente
if (!exists("df")) {
  chemin_clean <- file.path(dir_pro, "dataset_analytique_clean.csv")
  stopifnot(file.exists(chemin_clean))
  df <- read_csv2(
    chemin_clean,
    col_types = cols(dep = col_character(), com = col_character(), date = col_date(), .default = col_guess()),
    show_col_types = FALSE
  )
}

# Chargement du fond départemental métropolitain (EPSG:2154) si absent
if (!exists("shp_dep")) {
  chemin_geojson <- file.path(dir_raw_geo, "departements_france.geojson")
  if (!file.exists(chemin_geojson)) {
    dir.create(dir_raw_geo, recursive = TRUE, showWarnings = FALSE)
    download.file(
      "https://raw.githubusercontent.com/gregoiredavid/france-geojson/master/departements-version-simplifiee.geojson",
      destfile = chemin_geojson, mode = "wb", quiet = TRUE
    )
  }
  shp_brut <- st_read(chemin_geojson, quiet = TRUE)
  col_code <- intersect(c("code_insee", "code", "DEP", "dep", "insee_dep"), names(shp_brut))[1]
  shp_dep <- shp_brut |>
    rename(code_dep = all_of(col_code)) |>
    mutate(
      code_dep = str_trim(as.character(code_dep)),
      code_dep = if_else(str_detect(code_dep, "^[0-9]$"), str_pad(code_dep, 2, pad = "0"), code_dep)
    ) |>
    filter(nchar(code_dep) == 2) |>
    st_transform(2154)
} else {
  shp_dep <- st_transform(shp_dep, 2154)
}

# --- 1. Préparation des couches géolocalisées (Accidents uniques vs Usagers) ---
df_geo <- df |>
  filter(!is.na(lat), !is.na(long)) |>
  mutate(
    est_grave      = as.integer(grav %in% c("Tué", "Blessé hospitalisé")),
    est_tue        = as.integer(grav == "Tué"),
    est_hosp       = as.integer(grav == "Blessé hospitalisé"),
    est_hors_agglo = as.integer(agg == "Hors agglomération"),
    est_nuit_se    = as.integer(lum == "Nuit sans éclairage"),
    est_vulnerable = as.integer(
      catu == "Piéton" | catv %in% c("Vélo", "< 50 cm3", "> 50 cm3 et <= 125 cm3", "> 125 cm3", "EDP")
    )
  )

acc_unique_geo <- df_geo |>
  distinct(num_acc, .keep_all = TRUE) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep)

usr_geo <- df_geo |>
  st_as_sf(coords = c("long", "lat"), crs = 4326, remove = FALSE) |>
  st_transform(2154) |>
  st_filter(shp_dep)

# Fonction générique d'agrégation sur grille carrée (en mètres, EPSG:2154)
agreger_grille <- function(emprise_sf, cellsize_m) {
  grille <- st_make_grid(emprise_sf, cellsize = cellsize_m, square = TRUE) |>
    st_sf() |>
    st_intersection(st_union(emprise_sf)) |>
    mutate(id_maille = row_number())

  nb_acc <- st_join(acc_unique_geo, grille, join = st_intersects) |>
    st_drop_geometry() |>
    filter(!is.na(id_maille)) |>
    count(id_maille, name = "nb_accidents")

  stats_usr <- st_join(usr_geo, grille, join = st_intersects) |>
    st_drop_geometry() |>
    filter(!is.na(id_maille)) |>
    group_by(id_maille) |>
    summarise(
      nb_usagers       = n(),
      nb_graves        = sum(est_grave, na.rm = TRUE),
      nb_tues          = sum(est_tue, na.rm = TRUE),
      taux_grave       = mean(est_grave, na.rm = TRUE) * 100,
      taux_mortalite   = mean(est_tue, na.rm = TRUE) * 100,
      pct_hors_agglo   = mean(est_hors_agglo, na.rm = TRUE) * 100,
      pct_nuit_se      = mean(est_nuit_se, na.rm = TRUE) * 100,
      pct_vulnerables  = mean(est_vulnerable, na.rm = TRUE) * 100,
      .groups = "drop"
    )

  grille |>
    inner_join(nb_acc, by = "id_maille") |>
    left_join(stats_usr, by = "id_maille") |>
    mutate(nb_usagers = replace_na(nb_usagers, 0L))
}

theme_carte_propre <- function(base_size = 10.5) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid = element_blank(),
      axis.text = element_blank(),
      axis.title = element_blank(),
      plot.title = element_text(face = "bold", size = base_size + 1.5, color = "#111827"),
      plot.subtitle = element_text(size = base_size - 1, color = "#4B5563", margin = margin(b = 6)),
      legend.position = "right",
      plot.margin = margin(8, 10, 8, 10)
    )
}

# Grille nationale 10 km x 10 km
grille_nat_10km <- agreger_grille(shp_dep, cellsize_m = 10000)

# ==============================================================================
# AMÉLIORATION 1 : Typologie bivariée Volume × Gravité (4 profils / Points noirs)
# ==============================================================================
g1 <- grille_nat_10km |>
  filter(nb_usagers >= 15) |>
  mutate(
    med_vol  = median(nb_accidents, na.rm = TRUE),
    med_grav = median(taux_grave, na.rm = TRUE),
    profil_risque = factor(
      case_when(
        nb_accidents >= med_vol & taux_grave >= med_grav ~ "1. Point noir (Volume élevé + Gravité élevée)",
        nb_accidents >= med_vol & taux_grave <  med_grav ~ "2. Flux urbain (Volume élevé + Gravité faible)",
        nb_accidents <  med_vol & taux_grave >= med_grav ~ "3. Axe létal (Volume faible + Gravité élevée)",
        TRUE                                             ~ "4. Risque modéré (Volume faible + Gravité faible)"
      ),
      levels = c(
        "1. Point noir (Volume élevé + Gravité élevée)",
        "2. Flux urbain (Volume élevé + Gravité faible)",
        "3. Axe létal (Volume faible + Gravité élevée)",
        "4. Risque modéré (Volume faible + Gravité faible)"
      )
    )
  )

p_amel_1 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = g1, aes(fill = profil_risque), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_manual(
    name = "Typologie spatiale",
    values = c(
      "1. Point noir (Volume élevé + Gravité élevée)"    = "#DC2626",
      "2. Flux urbain (Volume élevé + Gravité faible)"   = "#3B82F6",
      "3. Axe létal (Volume faible + Gravité élevée)"    = "#F59E0B",
      "4. Risque modéré (Volume faible + Gravité faible)" = "#E2E8F0"
    )
  ) +
  labs(
    title = "Amélioration 1 — Croisement Volume × Gravité : identification des « points noirs »",
    subtitle = "Découpage selon les médianes nationales (mailles de 10 km avec ≥ 15 usagers)"
  ) +
  theme_carte_propre()

ggsave(file.path(dir_fig_amel, "amel_01_typologie_points_noirs.png"), p_amel_1, width = 10.5, height = 8, dpi = 150, bg = "white")

# ==============================================================================
# AMÉLIORATION 2 : Taux de mortalité pure (Tués) vs Taux d'usagers graves
# ==============================================================================
g2 <- grille_nat_10km |> filter(nb_usagers >= 20)

p_amel_2a <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = g2, aes(fill = taux_mortalite), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_viridis_c(option = "inferno", direction = -1, name = "Mortalité (%)", labels = function(x) paste0(round(x, 1), " %")) +
  labs(title = "A. Taux de mortalité pure (Tués uniquement)", subtitle = "Part des usagers décédés (≥ 20 usagers / maille)") +
  theme_carte_propre()

p_amel_2b <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = g2, aes(fill = taux_grave - taux_mortalite), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_viridis_c(option = "viridis", direction = -1, name = "Hospitalisés (%)", labels = function(x) paste0(round(x), " %")) +
  labs(title = "B. Taux de blessés hospitalisés (hors tués)", subtitle = "Traumatismes lourds non mortels (≥ 20 usagers / maille)") +
  theme_carte_propre()

p_amel_2 <- (p_amel_2a | p_amel_2b) +
  plot_annotation(
    title = "Amélioration 2 — Décomposition de la gravité : Mortalité fatale vs Hospitalisation",
    subtitle = "Neutralisation des petits effectifs (seuil ≥ 20 usagers par maille de 10 km)",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5))
  )

ggsave(file.path(dir_fig_amel, "amel_02_mortalite_vs_hospitalises.png"), p_amel_2, width = 16, height = 7.5, dpi = 150, bg = "white")

# ==============================================================================
# AMÉLIORATION 3 : Taux de gravité avec filtre strict (≥ 25) + opacité pondérée
# ==============================================================================
g3 <- grille_nat_10km |> filter(nb_usagers >= 25)

p_amel_3 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.25) +
  geom_sf(data = g3, aes(fill = taux_grave, alpha = log10(nb_usagers)), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.35) +
  scale_fill_viridis_c(option = "magma", direction = -1, name = "Taux grave (%)", labels = function(x) paste0(round(x), " %")) +
  scale_alpha_continuous(range = c(0.45, 1), name = "Fiabilité\nlog10(usagers)") +
  labs(
    title = "Amélioration 3 — Taux de gravité fiabilisé (≥ 25 usagers) et pondéré par l'effectif",
    subtitle = "L'opacité renforce visuellement les mailles à fort volume d'observation"
  ) +
  theme_carte_propre()

ggsave(file.path(dir_fig_amel, "amel_03_taux_grave_pondere_effectif.png"), p_amel_3, width = 10, height = 8, dpi = 150, bg = "white")

# ==============================================================================
# AMÉLIORATION 4 : Cartes thématiques des 3 facteurs exogènes/structurels majeurs
# ==============================================================================
g4 <- grille_nat_10km |> filter(nb_usagers >= 15)

p_t1 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.2) +
  geom_sf(data = g4, aes(fill = pct_hors_agglo), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.3) +
  scale_fill_viridis_c(option = "cividis", direction = -1, name = "% Hors agglo") +
  labs(title = "A. Hors agglomération (%)", subtitle = "Exposition rurale / réseau rapide") +
  theme_carte_propre(9.5)

p_t2 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.2) +
  geom_sf(data = g4, aes(fill = pct_nuit_se), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.3) +
  scale_fill_viridis_c(option = "mako", direction = -1, name = "% Nuit s/ écl.") +
  labs(title = "B. Nuit sans éclairage (%)", subtitle = "Défaut de visibilité nocturne") +
  theme_carte_propre(9.5)

p_t3 <- ggplot() +
  geom_sf(data = shp_dep, fill = "#F8FAFC", color = "#E2E8F0", linewidth = 0.2) +
  geom_sf(data = g4, aes(fill = pct_vulnerables), color = NA) +
  geom_sf(data = shp_dep, fill = NA, color = "#64748B", linewidth = 0.3) +
  scale_fill_viridis_c(option = "plasma", direction = -1, name = "% Vulnérables") +
  labs(title = "C. Usagers vulnérables (%)", subtitle = "Piétons, 2RM, vélos et EDP") +
  theme_carte_propre(9.5)

p_amel_4 <- (p_t1 | p_t2 | p_t3) +
  plot_annotation(
    title = "Amélioration 4 — Géographie des trois facteurs structurels de risque (2024)",
    subtitle = "Mailles de 10 km avec ≥ 15 usagers impliqués",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5))
  )

ggsave(file.path(dir_fig_amel, "amel_04_facteurs_thematiques_3panneaux.png"), p_amel_4, width = 18, height = 6.5, dpi = 150, bg = "white")

# ==============================================================================
# AMÉLIORATION 5 : Zoom régional haute résolution (mailles de 3 km) + villes repères
# Exemple paramétrable : Hauts-de-France ("02", "59", "60", "62", "80")
# (Pour Auvergne-Rhône-Alpes : c("01","03","07","15","26","38","42","43","63","69","73","74"))
# ==============================================================================
deps_zoom <- c("02", "59", "60", "62", "80")
nom_region_zoom <- "Hauts-de-France"

shp_zoom <- shp_dep |> filter(code_dep %in% deps_zoom)
grille_zoom_3km <- agreger_grille(shp_zoom, cellsize_m = 3000) |>
  filter(nb_usagers >= 5)

# Repères des principales villes de la zone pour faciliter la lecture
villes_rep <- tibble(
  ville = c("Lille", "Amiens", "Arras", "Dunkerque", "Calais", "Valenciennes", "Beauvais", "Saint-Quentin"),
  lon   = c(3.0573, 2.2957, 2.7775, 2.3768, 1.8587, 3.5233, 2.0833, 3.2876),
  lat   = c(50.6292, 49.8941, 50.2910, 51.0344, 50.9513, 50.3591, 49.4295, 49.8489)
) |>
  st_as_sf(coords = c("lon", "lat"), crs = 4326) |>
  st_transform(2154) |>
  st_filter(shp_zoom)

p_z1 <- ggplot() +
  geom_sf(data = shp_zoom, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.4) +
  geom_sf(data = grille_zoom_3km, aes(fill = nb_accidents), color = NA) +
  geom_sf(data = shp_zoom, fill = NA, color = "#475569", linewidth = 0.5) +
  geom_sf(data = villes_rep, shape = 21, fill = "white", color = "#111827", size = 2.2) +
  geom_sf_text(data = villes_rep, aes(label = ville), nudge_y = 4500, size = 3, fontface = "bold", color = "#111827") +
  scale_fill_viridis_c(option = "magma", direction = -1, trans = "log10", name = "Accidents\n(log10)") +
  labs(title = "A. Volume d'accidents (mailles 3 km)", subtitle = "Concentration métropolitaine et axes routiers") +
  theme_carte_propre()

p_z2 <- ggplot() +
  geom_sf(data = shp_zoom, fill = "#F8FAFC", color = "#CBD5E1", linewidth = 0.4) +
  geom_sf(data = grille_zoom_3km, aes(fill = taux_grave), color = NA) +
  geom_sf(data = shp_zoom, fill = NA, color = "#475569", linewidth = 0.5) +
  geom_sf(data = villes_rep, shape = 21, fill = "white", color = "#111827", size = 2.2) +
  geom_sf_text(data = villes_rep, aes(label = ville), nudge_y = 4500, size = 3, fontface = "bold", color = "#111827") +
  scale_fill_viridis_c(option = "magma", direction = -1, name = "Taux grave (%)", labels = function(x) paste0(round(x), " %")) +
  labs(title = "B. Taux d'usagers graves (%)", subtitle = "Sévérité accrue sur les axes périurbains et ruraux") +
  theme_carte_propre()

p_amel_5 <- (p_z1 | p_z2) +
  plot_annotation(
    title = paste0("Amélioration 5 — Zoom régional haute résolution (3 km) : ", nom_region_zoom),
    subtitle = "Mailles de 3 km × 3 km avec au moins 5 usagers impliqués et repères urbains",
    theme = theme(plot.title = element_text(face = "bold", size = 13.5))
  )

ggsave(file.path(dir_fig_amel, "amel_05_zoom_regional_3km.png"), p_amel_5, width = 15, height = 7.5, dpi = 150, bg = "white")

message("Les 5 cartes améliorées ont été enregistrées dans : ", dir_fig_amel)