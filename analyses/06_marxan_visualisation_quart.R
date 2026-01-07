path <- fichiers_sorties[[ENJ]]
path_fig <- here(path, "figures")

################################################
# Préparation des données pour le graphifque ----
################################################

# Listes de projection ####
###########################

# Éléments à afficher ; variable e ####
#######################################
datum <- project(he, "epsg:4326", method = "near")

marxan_output <- here(path, "output_derived") |> 
  list.files(pattern = "tif$", full.names = T) |> 
  rast()

# Richesses spécifiques ----
bool <- max(values(datum, na.rm = T)) <= 15
e <- if (bool) {
  datum |> as.factor() |> st_as_stars()
} else  {
  datum |> st_as_stars()
}

e_prj  <- list(
  wgs84 = e, 
  lam93 = st_transform(e, 2154)
)

# Sorties Marxan ----
#####################

mo       <- marxan_output$CBG
# mo[mo == 0] <- NA
i        <- mo |> 
  as.factor() |>  # i en facteur modifie la sortie graphique !!!
  st_as_stars()
names(i) <- names(marxan_output$CBG)
i$CBG    <- i$CBG |> as.numeric()

i_prj  <- list(
  wgs84 = st_transform(i, 4326), 
  lam93 = st_transform(i, 2154)
)

# Mailles Forts Enjeux ----
###########################

j <- marxan_output$forts_enjeux |> 
  as.factor() |> 
  st_as_stars() |> 
  st_as_sf()
names(j)[[1]] <- names(marxan_output$forts_enjeux)
j$forts_enjeux <- j$forts_enjeux |> as.numeric()
j <- j |> filter(forts_enjeux == 1)

j_prj  <- list(
  wgs84 = st_transform(j, 4326), 
  lam93 = st_transform(j, 2154)
)

pos <- j_prj[[prj]] |> st_intersects(zm_prj[[prj]]) |> lengths() > 0
j_prj_filtered <- j_prj[[prj]][pos, ]

# source(here("analyses", "11_import_visualisation.R"))

##############################
# Graphique : sans maxima ----
##############################

plot_enjeux <- if (bool){
  RSP_plot_00(datum = e_prj[[prj]][zm_prj[[prj]]]) 
} else {
  RSP_plot_02(datum = e_prj[[prj]][zm_prj[[prj]]])
}

# x11()
# plot_enjeux

# Graphiques des sorties de Marxan ----
#######################################

plot_marxan_00 <- MRX_plot_00(datum = i_prj[[prj]][zm_prj[[prj]]]) +
  
  # Réseau de ZPF
  ###############
new_scale_fill() + 
  new_scale_color() +
geom_sf(
  data  = zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326), 
  aes(col = "darkgreen"), 
  fill = NA,
  linewidth  = 1
) + 
  scale_color_manual(
    values = "darkgreen", 
    labels = "ZPF effectives", 
    guide  = guide_legend(
      title = NULL,
      theme = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  new_scale_color() +
  
  geom_sf(
    data  = zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326), 
    aes(col = "green"), 
    fill = NA,
    linewidth  = 1
  ) + 
  scale_color_manual(
    values = "green", 
    labels = "ZPF potentielles", 
    guide  = guide_legend(
      title = NULL,
      theme = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  new_scale_color() +
  
  # Mailles prioritaires
  ######################

  geom_sf(
    data     = j_prj_filtered, 
    aes(fill = factor(forts_enjeux)), 
    size     = 3
  ) + 
  scale_fill_manual(
    values = c("black"),
    labels = c("Maille prioritaire"),
    guide  = guide_legend(
      title        = NULL,  
      override.aes = list(fill = "black"),
      theme        = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  )

# x11()
# plot_marxan_00

plot_marxan_01 <- MRX_plot_01() + 
  # Réseau de ZPF
  ###############
new_scale_fill() + 
  new_scale_color() +
  geom_sf(
    data  = zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326), 
    aes(col = "darkgreen"), 
    fill = NA,
    linewidth  = 1
  ) + 
  scale_color_manual(
    values = "darkgreen", 
    labels = "ZPF effectives", 
    guide  = guide_legend(
      title = NULL,
      theme = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  new_scale_color() +
  
  geom_sf(
    data  = zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326), 
    aes(col = "green"), 
    fill = NA,
    linewidth  = 1
  ) + 
  scale_color_manual(
    values = "green", 
    labels = "ZPF potentielles", 
    guide  = guide_legend(
      title = NULL,
      theme = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  new_scale_color() +
  
  # Mailles prioritaires
  ######################

geom_sf(
  data     = j_prj_filtered, 
  aes(fill = factor(forts_enjeux)), 
  size     = 3
) + 
  scale_fill_manual(
    values = c("black"),
    labels = c("Maille prioritaire"),
    guide  = guide_legend(
      title        = NULL,  
      override.aes = list(fill = "black"),
      theme        = theme(
        legend.text = element_text(family = "Arial", size = font_size)
      )
    )
  )

# x11()
# plot_marxan_01

source(here("analyses", "17_histogramme_cbg.R"), local = T)

plot_priorisation <- plot_marxan_00 +
  inset_element(
    p_hist,
    left   = ifelse(FAC == "ATL", 0.03, 0.50),
    bottom = ifelse(FAC == "ATL", 0.01, 0.01),
    right  = ifelse(FAC == "ATL", 0.57, 0.97),
    top    = ifelse(FAC == "ATL", 0.16, 0.16)
  )

# Sauvegarde ----
#################

p_all <- plot_enjeux + 
  plot_priorisation + 
  plot_layout(guides = "collect") & theme(legend.justification = "top")

sorties <- list(
  RSP = plot_enjeux,
  CBG = plot_priorisation, 
  ALL = p_all
)

n <- marxan_file_names[[1]]

# richesse spécifique
file_name <- here(path_fig, tfn(n, "RSP", prj, ext = "png"))

ggexport(
  sorties$RSP,
  filename = file_name,
  width    = 2700,
  height   = ifelse(FAC == "ATL", 2000, 1500),
  res      = 150
)

# irremplaçabilité
file_name <- here(path_fig, tfn(n, "CBG", prj, ext = "png"))

ggexport(
  sorties$CBG,
  filename = file_name,
  width  = 2700,
  height = ifelse(FAC == "ATL", 2000, 1500),
  res    = 150
)

# les deux
file_name <- here(path_fig, tfn(n, "ALL", prj, ext = "png"))

ggexport(
  sorties$ALL,
  filename = file_name,
  width  = 3500,
  height = ifelse(FAC == "ATL", 1500, 1110),
  res    = 100
)