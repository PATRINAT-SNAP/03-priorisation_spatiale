# Chemin vers les fichiers de sorties marxan et les fichiers de sortie
path <- fichiers_sorties[[ENJ]]
path_fig <- here(path, "figures")

# Données brutes de richesses d'enjeux
datum <- project(he, rast(carroyage_3nm[[FAC]]), method = "near")

# Données brutes de priorisation
marxan_output <- here(path, "output_derived") |> 
  list.files(pattern = "tif$", full.names = T) |> 
  rast()

# Factorisation pour la visualisation
d <- datum 
d[d == 0] <- NA
e <- d |> as.factor()|> st_as_stars()

# Projection de e : l'élément de visualisation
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

pos <- j_prj[[prj]] |> st_intersects(em_prj[[prj]]) |> lengths() > 0
j_prj_filtered <- j_prj[[prj]][pos, ]

# Plot des richesses d'enjeux
plot_enjeux <- RSP_plot_00(datum = e_prj[[prj]][em_prj[[prj]]])

# Graphiques des sorties de Marxan ----
#######################################

# 1. Priorisation
# 2. Priorisation avec AMP
# 3. Priorisation avec ZPF

# 4. co-occurrence
# 5. co-occurrence avec ZPF

plot_marxan_00 <- MRX_plot_00(datum = i_prj[[prj]][em_prj[[prj]]]) +
  new_scale_fill() + 
  geom_sf(
    data     = j_prj_filtered, 
    aes(fill = factor(forts_enjeux)), 
    col      = NA
  ) + 
  scale_fill_manual(
    values = c("red"),
    labels = c("Maille prioritaire"),
    guide  = guide_legend(
      title = NULL,  
      override.aes = list(fill = "red", col = NA),
      theme = theme(
        legend.text = element_text(family = "Arial", size = 15)
      )
    )
  ) + 
  geom_sf(data = facades_sf[[FAC]], col = NA, fill = "grey") +
  geom_sf(data = cm_prj[[prj]], col = NA, fill = "grey") +
  geom_sf(
    data = em_prj[[prj]], # zee[[FAC]] avant
    fill = NA,
    col  = "darkgrey",
    lwd  = 0.2
  )

plot_marxan_AMP <- MRX_plot_00(datum = i_prj[[prj]][em_prj[[prj]]]) +
  new_scale_fill() + 
  geom_sf(
    data     = j_prj_filtered, 
    aes(fill = factor(forts_enjeux)), 
    col      = NA
  ) + 
  scale_fill_manual(
    values = c("red"),
    labels = c("Maille prioritaire"),
    guide  = guide_legend(
      title = NULL,  
      override.aes = list(fill = "red", col = NA),
      theme = theme(
        legend.text = element_text(family = "Arial", size = 15)
      )
    )
  ) +
  geom_sf(data = facades_sf[[FAC]], col = NA, fill = "grey") +
  geom_sf(data = cm_prj[[prj]], col = NA, fill = "grey") +
  geom_sf(
    data = em_prj[[prj]], # zee[[FAC]] avant
    fill = NA,
    col  = "darkgrey",
    lwd  = 0.2
  ) +
  new_scale_color() +
  geom_sf(
    data = amp[[FAC]],
    aes(col = "darkblue"),
    fill = NA,
    linewidth = .5
  ) +
  scale_color_manual(
    values = "darkblue",
    labels = "Réseau des AMP",
    guide  = guide_legend(
      title = NULL,
      theme(legend.text = element_text(family = "Arial", size = font_size))
    )
  ) +
  new_scale_color() +
  {
    if (FAC == "MED") geom_sf(
        data = pelagos_no_hole[[prj]], 
        aes(col = "black"), 
        fill = NA, 
        size = .5
      )
  } +
  {
    if (FAC == "MED") scale_color_manual(
      values   = "black", 
      labels   = "Sanctuaire Pelagos", 
      guide    = guide_legend(
        title  = NULL,
        theme  = theme(
          legend.text = element_text(family = "Arial", size = 15)
        ), 
        order  = 9
      )
    )
  }

plot_marxan_ZPF <- MRX_plot_00(datum = i_prj[[prj]][em_prj[[prj]]]) + # Mailles prioritaires
new_scale_fill() + 
  geom_sf(
    data     = j_prj_filtered, 
    aes(fill = factor(forts_enjeux)), 
    col      = NA
  ) +
  scale_fill_manual(
    values = c("red"),
    labels = c("Maille prioritaire"),
    guide  = guide_legend(
      title = NULL,  
      override.aes = list(fill = "red", col = NA),
      theme = theme(
        legend.text = element_text(family = "Arial", size = 15)
      )
    )
  ) +

  # ZPF Étudiées ----
geom_sf(
  data = zpf[[FAC]]$ETUDE, 
  col  = "black", 
  fill = NA, 
  size = 1.1
) +
new_scale_color() + 
  geom_sf(
    data    = zpf[[FAC]]$ETUDE, 
    aes(col = "beige"), 
    fill    = NA
  ) +
  scale_color_manual(
    values   = "beige", 
    labels   = "Réseau de ZPF\nÉtudiées", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        legend.text = element_text(family = "Arial", size = 15)
      ), 
      order  = 5
    )
  ) + 
  # ZPF Horizon UNOC ----
geom_sf(
  data = zpf[[FAC]]$HORIZON, 
  col  = "black", 
  fill = NA, 
  size = 1.1
) +
new_scale_color() + 
  geom_sf(
    data    = zpf[[FAC]]$HORIZON, 
    aes(col = "lightgreen"), 
    fill    = NA
  ) +
  scale_color_manual(
    values   = "lightgreen", 
    labels   = "Réseau de ZPF\nUNOC 2026", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        legend.text = element_text(family = "Arial", size = 15)
      ), 
      order  = 6
    )
  ) +
  # ZPF Reconnues ----
new_scale_color() + 
  geom_sf(
    data    = zpf[[FAC]]$RECONNUE, 
    aes(col = "darkgreen"), 
    fill    = NA
  ) +
  scale_color_manual(
    values   = "darkgreen", 
    labels   = "Réseau de ZPF\nExistantes", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        legend.text = element_text(family = "Arial", size = 15)
      ), 
      order  = 7
    )
  )

source(here("analyses", "17_histogramme_cbg.R"), local = T)

plot_priorisation_01 <- plot_marxan_00 +
  inset_element(
    p_hist,
    left   = ifelse(FAC == "ATL", 0.03, 0.50),
    bottom = ifelse(FAC == "ATL", 0.01, 0.01),
    right  = ifelse(FAC == "ATL", 0.57, 0.97),
    # top    = ifelse(FAC == "ATL", 0.16, 0.16)
    top    = ifelse(FAC == "ATL", 0.18, 0.24)
  )

plot_priorisation_02 <- plot_marxan_AMP +
  inset_element(
    p_hist,
    left   = ifelse(FAC == "ATL", 0.03, 0.50),
    bottom = ifelse(FAC == "ATL", 0.01, 0.01),
    right  = ifelse(FAC == "ATL", 0.57, 0.97),
    # top    = ifelse(FAC == "ATL", 0.16, 0.16)
    top    = ifelse(FAC == "ATL", 0.18, 0.24)
  )

plot_priorisation_03 <- plot_marxan_ZPF +
  inset_element(
    p_hist,
    left   = ifelse(FAC == "ATL", 0.03, 0.50),
    bottom = ifelse(FAC == "ATL", 0.01, 0.01),
    right  = ifelse(FAC == "ATL", 0.57, 0.97),
    # top    = ifelse(FAC == "ATL", 0.16, 0.16)
    top    = ifelse(FAC == "ATL", 0.18, 0.24)
  )

# Sauvegarde ----
#################

# p_all_01 <- plot_enjeux + 
#   plot_priorisation_01 + 
#   plot_layout(guides = "collect") & theme(legend.justification = "top")
# 
# p_all_02 <- plot_enjeux + 
#   plot_priorisation_02 + 
#   plot_layout(guides = "collect") & theme(legend.justification = "top")
# 
# p_all_03 <- plot_enjeux + 
#   plot_priorisation_03 + 
#   plot_layout(guides = "collect") & theme(legend.justification = "top")

# sorties <- list(
#   RSP    = plot_enjeux,
#   CBG    = plot_priorisation_01, 
#   AMP    = plot_priorisation_02,
#   ZPF    = plot_priorisation_03,
#   ALL_01 = p_all_01, 
#   ALL_02 = p_all_02, 
#   ALL_03 = p_all_03
# )

sorties <- list(
  CBG    = plot_priorisation_01, 
  AMP    = plot_priorisation_02,
  ZPF    = plot_priorisation_03
)

n <- marxan_file_names[[1]]

# my_widths <- rep(2700, 4) |> c(rep(3500, 3))
# my_lengths <- rep(ifelse(FAC == "ATL", 2000, 1500), 4) |> 
#   c(rep(ifelse(FAC == "ATL", 1500, 1110), 3))
# my_resolutions <- rep(150, 4) |> c(rep(100, 3))

my_widths      <- rep(2700, 3)
my_lengths     <- rep(ifelse(FAC == "ATL", 2000, 1500), 3)
my_resolutions <- rep(150, 3)

Mapply(
  \(w, l, r, np) {
    
    # np <- "RSP"
    # w  <- 2700
    # l  <- 2000
    # r  <- 150
    
    
    p <- sorties[[np]]
    
    file_name <- here(path_fig, tfn(n, np, prj, ext = "png"))
    
    ggexport(
      sorties[[np]],
      filename = file_name,
      width    = w,
      height   = l,
      res      = r
    )
    
  }, 
  my_widths, 
  my_lengths,
  my_resolutions, 
  names(sorties)
)
